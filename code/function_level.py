"""Function (paragraph) level explanations.

Step 1  The Code Processing Model explains each paragraph from its code, its
        variable declarations and the names of the paragraphs it calls.
Step 2  For a paragraph that calls others, the Text Processing Model merges its
        step-1 explanation with the step-1 explanations of its direct callees.
        A paragraph that calls nothing keeps its step-1 explanation.

Outputs: output/generations/function/{model}/step1.jsonl and merged.jsonl.

Run: python function_level.py --models granite-34b llama-3.3-70b
"""

from __future__ import annotations

import argparse

import artifacts as A
import config as C
import llm
import prompts as P
import store as S

CHUNK = 200


def step1_prompt(row, graph, names, cap: int = C.FUNCTION_CAP) -> str:
    called = [names.get(c, c) for c in graph.get(row.unit_id, [])]
    return P.FUNCTION_CODE.format(
        unit_word="paragraph",
        program_id=row.program_id if isinstance(row.program_id, str) else row.filename,
        filename=row.filename,
        function_name=row.function_name,
        code=row.code,
        variables=A.text_or(row.variables),
        called=", ".join(called) or "(none)",
        cap=cap,
    )


def merge_prompt(uid, step1, graph, names, cap: int = C.FUNCTION_CAP) -> str:
    terms = "\n".join(f"{names.get(c, c)}: {step1[c]}"
                      for c in graph.get(uid, []) if step1.get(c)) or "(none)"
    return P.FUNCTION_TEXT.format(unit_word="paragraph", main_explanation=step1[uid],
                                  term_explanations=terms, cap=cap)


def final_explanations(model_key: str) -> dict[str, str]:
    """unit_id -> merged explanation, or the step-1 one where no merge applies."""
    step1 = S.load_done(S.gen_path("function", model_key, "step1"))
    merged = S.load_done(S.gen_path("function", model_key, "merged"))
    return {u: merged.get(u) or step1.get(u) for u in step1}


def run(model_key: str, fns, units: list[str], cap: int = C.FUNCTION_CAP) -> None:
    graph = A.build_call_graph(fns)
    names = dict(zip(fns.unit_id, fns.function_name))
    rows = {r.unit_id: r for r in fns.itertuples()}

    path1 = S.gen_path("function", model_key, "step1")
    step1 = S.load_done(path1)
    todo = [u for u in units if u not in step1]
    print(f"[{model_key}] step 1: {len(todo)} to generate, {len(step1)} done")
    for ch in range(0, len(todo), CHUNK):
        jobs = [(u, step1_prompt(rows[u], graph, names, cap)) for u in todo[ch:ch + CHUNK]]
        res = llm.run_batch(jobs, C.CODE_MODELS[model_key], P.CODE_SYSTEM,
                            C.cap_tokens(cap))
        S.append(path1, [S.record(u, "function", model_key, "step1", r)
                         for u, r in res.items()])
        step1.update({u: r.text for u, r in res.items() if r.text})

    path2 = S.gen_path("function", model_key, "merged")
    merged = S.load_done(path2)
    todo = [u for u in units if graph.get(u) and u in step1 and u not in merged]
    print(f"[{model_key}] step 2: {len(todo)} to merge, {len(merged)} done")
    for ch in range(0, len(todo), CHUNK):
        jobs = [(u, merge_prompt(u, step1, graph, names, cap)) for u in todo[ch:ch + CHUNK]]
        res = llm.run_batch(jobs, C.TEXT_MODEL, P.TEXT_SYSTEM, C.FUNCTION_MERGE_MAX_TOKENS)
        S.append(path2, [S.record(u, "function", model_key, "merged", r)
                         for u, r in res.items()])


def main() -> None:
    ap = argparse.ArgumentParser()
    ap.add_argument("--models", nargs="*", default=list(C.CODE_MODELS))
    ap.add_argument("--all", action="store_true",
                    help="explain every paragraph, not only those the evaluation needs")
    a = ap.parse_args()
    fns, files = A.load_functions(), A.load_files()
    if a.all:
        units = list(fns.unit_id)
    else:
        keep = A.function_closure(fns, files, A.build_call_graph(fns))
        units = [u for u in fns.unit_id if u in keep]
    print(f"{len(units)} paragraphs")
    for m in a.models:
        run(m, fns, units)


if __name__ == "__main__":
    main()
