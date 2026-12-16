"""File level explanations, generated bottom-up over the inter-file call graph.

Short path  The Code Processing Model receives the file's code, its file name
            and PROGRAM-ID, and, when the file calls other programs of the
            project, a one-line role for each called program. A file that calls
            no other program gets the same prompt without that block.
Long path   Used when the short-path prompt does not fit the Code Processing
            Model's window (only granite-34b, 8K). The Text Processing Model
            writes the file explanation from the file's paragraph explanations
            (function level output), the paragraph call relations, the DATA
            DIVISION and the called-program roles.
Roles       After each wave, every explained file that other files call is
            condensed by the Text Processing Model into one sentence, which is
            what its callers receive.

Outputs: output/generations/file/{model}/ours.jsonl and roles.jsonl,
output/generations/file/granite-34b/routing.json.

Run: python file_level.py --models granite-34b llama-3.3-70b
     python file_level.py --projects REPO ...   # every file of these projects
"""

from __future__ import annotations

import argparse
import json
from collections import defaultdict
from concurrent.futures import ThreadPoolExecutor

import artifacts as A
import config as C
import function_level
import llm
import prompts as P
import store as S

CHUNK = 50
NO_CALLED_PROGRAMS = "(this file calls no other file in the project)"


def role_block(uid, edges, index, roles) -> str:
    return "\n".join(f"{A.file_label(index[c])}: {roles[c]}"
                     for c in edges.get(uid, []) if roles.get(c))


def short_prompt(f, roles_text: str) -> str:
    if not roles_text:
        return P.FILE_SHORT_NO_CALLS.format(filename=f.filename,
                                            program_id=A.file_program_id(f), code=f.code)
    return P.FILE_SHORT.format(filename=f.filename, program_id=A.file_program_id(f),
                               code=f.code, called_programs=roles_text)


def long_prompt(f, members, fn_text, roles_text: str) -> str:
    """members: the file's paragraph rows, in file order."""
    blocks, rels = [], []
    for m in members:
        t = fn_text.get(m.unit_id)
        if not t:
            continue
        nm = A.short_name(m)
        blocks.append(f"{nm}: {t}")
        called = A.names_text(m.called_paragraphs)
        if called != "(none)":
            rels.append(f"{nm} -> {called}")
    return P.FILE_LONG.format(
        unit_word="paragraph", program_id=A.file_program_id(f), filename=f.filename,
        function_explanations="\n".join(blocks) or "(none)",
        relationships="\n".join(rels) or "(no internal calls)",
        variables=A.nonblank_or(f.data_division),
        called_programs=roles_text or NO_CALLED_PROGRAMS)


def role_prompt(f, explanation: str) -> str:
    return P.FILE_ROLE.format(program_id=A.file_label(f), explanation=explanation)


def routing_path(model_key: str):
    return S.gen_path("file", model_key, "routing").with_suffix(".json")


def route_long(model_key, units, index, prompt_of) -> set[str]:
    """Files whose short-path prompt does not fit the local model's window.

    Measured with the model's own tokenizer, for files above 4,000 tokens; a
    file goes to the long path when prompt + answer room exceeds the window.
    Measurements are cached in routing.json.
    """
    if not C.is_local(C.CODE_MODELS[model_key]):
        return set()
    p = routing_path(model_key)
    routing = json.loads(p.read_text()) if p.exists() else {}
    probe = [u for u in units if int(index[u].n_tokens) > 4000 and u not in routing]
    if probe:
        def count(u):
            return u, llm.count_tokens_local(prompt_of(u), C.CODE_MODELS[model_key],
                                             P.CODE_SYSTEM)
        with ThreadPoolExecutor(C.OLLAMA_CONCURRENCY) as pool:
            for u, t in pool.map(count, probe):
                routing[u] = {"file": index[u].filename, "tokens": t,
                              "merged": t + C.ANSWER_ROOM > C.OLLAMA_NUM_CTX}
        p.write_text(json.dumps(routing, indent=1))
    return {u for u in units if routing.get(u, {}).get("merged")}


def run(model_key, files, fns, targets) -> None:
    edges, index = A.build_file_graph(files)
    need = A.file_closure(edges, targets)
    callees = {c for u in need for c in edges.get(u, [])}
    by_file = defaultdict(list)
    for r in fns.itertuples():
        by_file[(r.repo, r.file_path)].append(r)
    fn_text = function_level.final_explanations(model_key)

    opath = S.gen_path("file", model_key, "ours")
    rpath = S.gen_path("file", model_key, "roles")
    ours, roles = S.load_done(opath), S.load_done(rpath)

    def sp(u):
        return short_prompt(index[u], role_block(u, edges, index, roles))

    def lp(u):
        f = index[u]
        return long_prompt(f, by_file.get((f.repo, f.file_path), []), fn_text,
                           role_block(u, edges, index, roles))

    waves = A.bottom_up_waves(edges, need)
    print(f"[{model_key}] {len(targets)} targets, {len(need)} files with callees, "
          f"{len(waves)} waves")
    for wi, wave in enumerate(waves, 1):
        todo = [u for u in wave if u not in ours]
        long_ = route_long(model_key, todo, index, sp)
        for is_long in (False, True):
            group = [u for u in todo if (u in long_) == is_long]
            if is_long and group:
                missing = [u for u in group
                           if not any(fn_text.get(m.unit_id) for m in
                                      by_file.get((index[u].repo, index[u].file_path), []))]
                if missing:
                    print(f"  warning: {len(missing)} long-path files have no paragraph "
                          "explanations; run function_level.py --all first")
            model = C.TEXT_MODEL if is_long else C.CODE_MODELS[model_key]
            system = P.TEXT_SYSTEM if is_long else P.CODE_SYSTEM
            make = lp if is_long else sp
            for ch in range(0, len(group), CHUNK):
                jobs = [(u, make(u)) for u in group[ch:ch + CHUNK]]
                res = llm.run_batch(jobs, model, system, C.FILE_MAX_TOKENS)
                S.append(opath, [S.record(u, "file", model_key, "ours", r,
                                          path="long" if is_long else "short")
                                 for u, r in res.items()])
                ours.update({u: r.text for u, r in res.items() if r.text})
            if group:
                print(f"  wave {wi}: {'long' if is_long else 'short'} {len(group)}")
        need_role = [u for u in wave if u in callees and ours.get(u) and u not in roles]
        if need_role:
            jobs = [(u, role_prompt(index[u], ours[u])) for u in need_role]
            res = llm.run_batch(jobs, C.TEXT_MODEL, P.TEXT_SYSTEM, C.FILE_ROLE_MAX_TOKENS)
            S.append(rpath, [S.record(u, "file", model_key, "roles", r)
                             for u, r in res.items()])
            roles.update({u: r.text.strip() for u, r in res.items() if r.text})


def main() -> None:
    ap = argparse.ArgumentParser()
    ap.add_argument("--models", nargs="*", default=list(C.CODE_MODELS))
    ap.add_argument("--projects", nargs="*",
                    help="explain every file of these projects (input to project level)")
    a = ap.parse_args()
    files, fns = A.load_files(), A.load_functions()
    targets = (list(files[files.repo.isin(a.projects)].file_id) if a.projects
               else A.reference_files(files))
    for m in a.models:
        run(m, files, fns, targets)


if __name__ == "__main__":
    main()
