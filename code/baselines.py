"""Baselines, at function and file level, for each Code Processing Model.

zero_shot          the unit's code alone (75-word cap at function level,
                   uncapped at file level)
translation_rules  the zero-shot prompt with a catalog of 44 COBOL construct
                   descriptions, based on the IBM Enterprise COBOL and CICS
                   documentation, placed in front
few_shot           the zero-shot prompt with the 2 most similar other evaluated
                   units (cosine similarity of text-embedding-3-large code
                   embeddings, leave-one-out) and their developer comments in
                   front; for granite-34b the lower-ranked example is dropped,
                   then the other, when they do not fit its 8K window

All use the Code Processing Model with the code-processing system prompt.
Outputs: output/generations/{level}/{model}/{arm}.jsonl

Run: python baselines.py --level function --arms zero_shot translation_rules few_shot
"""

from __future__ import annotations

import argparse
import json

import numpy as np

import artifacts as A
import config as C
import llm
import prompts as P
import store as S

ARMS = ["zero_shot", "translation_rules", "few_shot"]
K = 2
EMBED_CHARS = 20000      # under the embedding model's input limit
CHUNK = 50


# --- prompts ----------------------------------------------------------------

def zero_shot_prompt(level, code, cap=C.FUNCTION_CAP) -> str:
    if level == "function":
        return P.FUNCTION_ZERO_SHOT.format(code=code, cap=cap)
    return P.FILE_ZERO_SHOT.format(code=code)


def translation_rules_prompt(level, code, cap=C.FUNCTION_CAP) -> str:
    if level == "function":
        return P.TRANSLATION_RULES_FUNCTION.format(
            catalog=P.TRANSLATION_RULES_CATALOG, code=code, cap=cap)
    return P.TRANSLATION_RULES_FILE.format(catalog=P.TRANSLATION_RULES_CATALOG, code=code)


def few_shot_prompt(u, nbrs, code, ref, ntok, level, model_key, cap=C.FUNCTION_CAP):
    """(prompt, example ids used)."""
    template = P.FEW_SHOT_FUNCTION if level == "function" else P.FEW_SHOT_FILE
    answer = C.cap_tokens(cap) if level == "function" else C.FILE_MAX_TOKENS
    budget = C.OLLAMA_NUM_CTX - answer - 200
    shots = [v for v, _ in nbrs[u]]
    while True:
        ex = "\n\n".join(P.FEW_SHOT_EXAMPLE.format(i=i + 1, code=str(code[v]).strip(),
                                                   summary=str(ref[v]).strip())
                         for i, v in enumerate(shots))
        prompt = template.format(examples=ex, code=code[u], cap=cap)
        need = ntok[u] + sum(ntok[v] + len(str(ref[v])) // 4 for v in shots) + 150
        if not C.is_local(C.CODE_MODELS[model_key]) or need <= budget or not shots:
            return prompt, shots
        shots = shots[:-1]


# --- retrieval --------------------------------------------------------------

def embeddings(ids, texts, cache):
    have = {}
    if cache.exists():
        for r in map(json.loads, open(cache)):
            have[r["id"]] = r["e"]
    todo = [(i, t) for i, t in zip(ids, texts) if i not in have]
    for s in range(0, len(todo), 32):
        chunk = todo[s:s + 32]
        vecs = llm.embed([str(t)[:EMBED_CHARS] for _, t in chunk])
        with cache.open("a") as fh:
            for (i, _), e in zip(chunk, vecs):
                have[i] = e
                fh.write(json.dumps({"id": i, "e": e}) + "\n")
    E = np.array([have[i] for i in ids], dtype=float)
    return E / np.linalg.norm(E, axis=1, keepdims=True)


def neighbours(ids, texts, cache) -> dict[str, list[tuple[str, float]]]:
    """unit -> its K most similar other units (the unit itself excluded)."""
    E = embeddings(ids, texts, cache)
    sim = E @ E.T
    np.fill_diagonal(sim, -np.inf)
    return {u: [(ids[j], float(sim[i, j])) for j in np.argsort(-sim[i])[:K]]
            for i, u in enumerate(ids)}


# --- runs -------------------------------------------------------------------

def units_for(level):
    if level == "function":
        fns = A.load_functions()
        ids = A.reference_functions(fns)
        meta = fns.set_index("unit_id")
    else:
        files = A.load_files()
        ids = A.reference_files(files)
        meta = files.set_index("file_id")
    return ids, meta


def generate(level, model_key, arm, prompts_of, units, max_tokens):
    path = S.gen_path(level, model_key, arm)
    done = S.load_done(path)
    todo = [u for u in units if u not in done]
    print(f"[{level}/{model_key}/{arm}] {len(todo)} to generate")
    for ch in range(0, len(todo), CHUNK):
        part = todo[ch:ch + CHUNK]
        res = llm.run_batch([(u, prompts_of[u][0]) for u in part],
                            C.CODE_MODELS[model_key], P.CODE_SYSTEM, max_tokens)
        S.append(path, [S.record(u, level, model_key, arm, r, examples=prompts_of[u][1])
                        for u, r in res.items()])
        done.update({u: r.text for u, r in res.items() if r.text})
    return done


def retry_degenerate_local(level, model_key, arm, prompts_of, done):
    """Local model only: an unusable answer whose prompt fits the window is
    regenerated with the largest answer budget the window allows."""
    model = C.CODE_MODELS[model_key]
    if level != "file" or not C.is_local(model):
        return
    path = S.gen_path(level, model_key, arm)
    for u, text in list(done.items()):
        if not A.degenerate(text):
            continue
        tok = llm.count_tokens_local(prompts_of[u][0], model, P.CODE_SYSTEM)
        if tok >= C.OLLAMA_NUM_CTX:
            continue          # the input itself does not fit
        r = llm.complete(prompts_of[u][0], model, P.CODE_SYSTEM,
                         max(128, C.OLLAMA_NUM_CTX - tok - 16))
        S.append(path, [S.record(u, level, model_key, arm, r, examples=prompts_of[u][1])])


def run(level, model_key, arms):
    ids, meta = units_for(level)
    max_tokens = (C.cap_tokens(C.FUNCTION_CAP) if level == "function"
                  else C.FILE_BASELINE_MAX_TOKENS)
    if "zero_shot" in arms:
        prompts_of = {u: (zero_shot_prompt(level, meta.at[u, "code"]), []) for u in ids}
        done = generate(level, model_key, "zero_shot", prompts_of, ids, max_tokens)
        retry_degenerate_local(level, model_key, "zero_shot", prompts_of, done)
    if "translation_rules" in arms:
        prompts_of = {u: (translation_rules_prompt(level, meta.at[u, "code"]), [])
                      for u in ids}
        generate(level, model_key, "translation_rules", prompts_of, ids,
                 C.cap_tokens(C.FUNCTION_CAP) if level == "function" else C.FILE_MAX_TOKENS)
    if "few_shot" in arms:
        cache = C.OUTPUT / f"embeddings_{level}.jsonl"
        cache.parent.mkdir(parents=True, exist_ok=True)
        nbrs = neighbours(ids, [meta.at[u, "code"] for u in ids], cache)
        prompts_of = {u: few_shot_prompt(u, nbrs, meta.code, meta.reference, meta.n_tokens,
                                         level, model_key) for u in ids}
        generate(level, model_key, "few_shot", prompts_of, ids,
                 C.cap_tokens(C.FUNCTION_CAP) if level == "function" else C.FILE_MAX_TOKENS)


def main() -> None:
    ap = argparse.ArgumentParser()
    ap.add_argument("--level", choices=["function", "file"], required=True)
    ap.add_argument("--models", nargs="*", default=list(C.CODE_MODELS))
    ap.add_argument("--arms", nargs="*", default=ARMS, choices=ARMS)
    a = ap.parse_args()
    for m in a.models:
        run(a.level, m, a.arms)


if __name__ == "__main__":
    main()
