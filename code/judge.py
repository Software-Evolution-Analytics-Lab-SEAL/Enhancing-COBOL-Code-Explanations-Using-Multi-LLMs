"""LLM-as-a-judge (deepseek-chat-v3-0324) at function, file and project level.

Function  Correctness, Completeness, Clarity on 0-10, given the paragraph's
          code, the code of the paragraphs it calls (up to 3 hops), its
          variable declarations and the developer comment.
File      The same three criteria, given the file's code, its paragraph call
          relations, external references, DATA DIVISION, the explanations of
          the files it calls (our file-level explanations under the same Code
          Processing Model) and the developer comment.
Project   Pairwise: which of two descriptions better explains the project, and
          whether they are conceptually similar. Every pair is judged in both
          presentation orders; a pair whose two orders disagree is judged 10
          more times (5 per order, distinct seeds) and settled by majority, a
          5-5 split being a tie.

Outputs: output/judgments/{level}/{model}/{arm}.jsonl and
output/judgments/project/{model}.jsonl

Run: python judge.py function --models granite-34b --arms ours zero_shot
     python judge.py file --models granite-34b --arms ours zero_shot
     python judge.py file --models granite-34b --arms claude_code
     python judge.py project --models granite-34b --opponents reference claude_code
"""

from __future__ import annotations

import argparse
import json
import re
from collections import Counter

import artifacts as A
import config as C
import function_level
import llm
import project_level
import prompts as P
import store as S

DIM = ["correctness", "completeness", "clarity"]
_RATING = {k: re.compile(rf"{k.upper()}_RATING\s*:\s*(\d{{1,2}})", re.I) for k in DIM}
_RATIONALE = {k: re.compile(rf"{k.upper()}_RATIONALE\s*:\s*(.+)", re.I) for k in DIM}
CLAUDE_CODE = "claude-code"
CHUNK = 100
REVOTES = 10


def parse(text: str) -> dict:
    out = {}
    for k in DIM:
        m = _RATING[k].search(text or "")
        out[k] = int(m.group(1)) if m else None
        m = _RATIONALE[k].search(text or "")
        out[f"{k}_rationale"] = m.group(1).strip()[:400] if m else None
    out["parse_ok"] = all(out[k] is not None for k in DIM)
    return out


def arm_texts(level, model_key, arm) -> dict[str, str]:
    if arm == "ours":
        if level == "function":
            return function_level.final_explanations(model_key)
        return S.load_done(S.gen_path("file", model_key, "ours"))
    if arm == "claude_code":
        return S.load_done(S.gen_path(level, CLAUDE_CODE, "claude_code"))
    return S.load_done(S.gen_path(level, model_key, arm))


def _judge(level, model_key, arm, units, user_of, system):
    path = S.judge_path(level, model_key, arm)
    done = S.load_judgments(path)
    todo = [u for u in units if u not in done]
    print(f"[{level}/{model_key}/{arm}] {len(todo)} to judge")
    for ch in range(0, len(todo), CHUNK):
        jobs = [(u, user_of(u)) for u in todo[ch:ch + CHUNK]]
        res = llm.run_batch(jobs, C.JUDGE_MODEL, system, C.JUDGE_MAX_TOKENS)
        rows = []
        for u, r in res.items():
            v = parse(r.text)
            v["unit_id"] = u
            rows.append(v)
        S.append(path, rows)


# --- function ---------------------------------------------------------------

def function_judge_user(u, fns_meta, graph, names, summary) -> str:
    code = fns_meta["code"]
    callee = "\n\n".join(f"* {names.get(t, t)}\n{code.get(t, '')}"
                         for t in A.reachable(graph, u) if code.get(t)) or "(none)"
    return P.JUDGE_FUNCTION_USER.format(
        unit_word="function", code=code[u], called_code=callee,
        variables=str(fns_meta["variables"].get(u, ""))[:4000],
        reference=fns_meta["reference"].get(u, ""), summary=summary)


def function_judge_system() -> str:
    return P.JUDGE_FUNCTION_SYSTEM.format(unit_word="function", scale=P.SCALE[0],
                                          range=P.SCALE[1])


def judge_function(model_key, arm):
    fns = A.load_functions()
    graph = A.build_call_graph(fns)
    meta = {c: dict(zip(fns.unit_id, fns[c])) for c in ("code", "variables", "reference")}
    names = dict(zip(fns.unit_id, fns.function_name))
    texts = arm_texts("function", model_key, arm)
    units = [u for u in A.reference_functions(fns) if texts.get(u)]
    _judge("function", model_key, arm, units,
           lambda u: function_judge_user(u, meta, graph, names, texts[u]),
           function_judge_system())


# --- file -------------------------------------------------------------------

def file_judge_user(f, called_evidence, summary) -> str:
    return P.JUDGE_FILE_USER.format(
        code=f.code,
        relationships=A.text_or(f.call_relations),
        external=A.external_references(f),
        variables=A.text_or(f.data_division)[:6000],
        called_programs=called_evidence, reference=f.reference, summary=summary)


def file_judge_system() -> str:
    return P.JUDGE_FILE_SYSTEM.format(scale=P.SCALE[0], range=P.SCALE[1])


def called_evidence(uid, edges, index, ours) -> str:
    """Full explanations of the files uid calls, from our file-level output."""
    return "\n\n".join(f"{A.file_label(index[c])}: {ours[c]}"
                       for c in edges.get(uid, []) if ours.get(c)) \
        or "(this file calls no other file in the project)"


def judge_file(model_key, arm):
    """Claude Code's file explanations are judged once under each code model's
    context; their mean is its file-level score."""
    files = A.load_files()
    edges, index = A.build_file_graph(files)
    ours = S.load_done(S.gen_path("file", model_key, "ours"))
    texts = arm_texts("file", model_key, arm)
    units = [u for u in A.reference_files(files) if texts.get(u)]
    _judge("file", model_key, arm, units,
           lambda u: file_judge_user(index[u], called_evidence(u, edges, index, ours),
                                     texts[u]),
           file_judge_system())


# --- project ----------------------------------------------------------------

_BETTER = re.compile(r"^BETTER\s*:\s*(FIRST|SECOND)", re.I | re.M)
_SIMILAR = re.compile(r"^SIMILAR\s*:\s*(YES|NO)", re.I | re.M)
_REASON = re.compile(r"^REASON\s*:\s*(.+)$", re.I | re.M)


def parse_pairwise(text):
    b, s, r = (_BETTER.search(text or ""), _SIMILAR.search(text or ""),
               _REASON.search(text or ""))
    return {"better": b.group(1).upper() if b else None,
            "similar": s.group(1).upper() if s else None,
            "reason": r.group(1).strip()[:400] if r else None,
            "parse_ok": bool(b and s)}


def winner(r) -> str:
    return "ours" if (r["better"] == "FIRST") == (r["order"] == "ours_first") else "other"


def _pairwise(job, seed=None):
    repo, opp, order, first, second, extra = job
    r = llm.complete(P.JUDGE_PROJECT_USER.format(first=str(first).strip(),
                                                 second=str(second).strip()),
                     model=C.JUDGE_MODEL, system=P.JUDGE_PROJECT_SYSTEM,
                     max_tokens=C.JUDGE_PROJECT_MAX_TOKENS, seed=seed)
    out = parse_pairwise(r.text)
    out.update({"repo": repo, "opponent": opp, "order": order, **extra})
    return out


def judge_project(model_key, opponents, references):
    from concurrent.futures import ThreadPoolExecutor
    ours = project_level.load_projects(model_key)
    others = {"reference": references,
              "claude_code": {p.stem: p.read_text().strip() for p in
                              (C.OUTPUT / "generations" / "project" / CLAUDE_CODE).glob("*.txt")
                              if p.read_text().strip()}}
    out = C.OUTPUT / "judgments" / "project"
    out.mkdir(parents=True, exist_ok=True)
    path, rpath = out / f"{model_key}.jsonl", out / f"{model_key}_revote.jsonl"

    def load(p):
        return [r for r in map(json.loads, open(p)) if r.get("parse_ok")] if p.exists() else []

    done = {(r["repo"], r["opponent"], r["order"]) for r in load(path)}
    jobs = []
    for repo, text in ours.items():
        for opp in opponents:
            other = others[opp].get(repo)
            if not other:
                continue
            for order in ("ours_first", "ours_second"):
                if (repo, opp, order) not in done:
                    a, b = (text, other) if order == "ours_first" else (other, text)
                    jobs.append((repo, opp, order, a, b, {}))
    with ThreadPoolExecutor(C.CONCURRENCY) as pool:
        res = list(pool.map(_pairwise, jobs))
    S.append(path, res)

    by = {}
    for r in load(path):
        by.setdefault((r["repo"], r["opponent"]), {})[r["order"]] = r
    split = [k for k, v in by.items() if len(v) == 2
             and winner(v["ours_first"]) != winner(v["ours_second"])]
    rdone = {(r["repo"], r["opponent"], r["run"]) for r in load(rpath)}
    jobs = []
    for repo, opp in split:
        other = others[opp][repo]
        for i in range(REVOTES):
            if (repo, opp, i) in rdone:
                continue
            order = "ours_first" if i < REVOTES // 2 else "ours_second"
            a, b = (ours[repo], other) if order == "ours_first" else (other, ours[repo])
            jobs.append(((repo, opp, order, a, b, {"run": i, "seed": C.SEED + 1000 + i}),
                         C.SEED + 1000 + i))
    with ThreadPoolExecutor(C.CONCURRENCY) as pool:
        res = list(pool.map(lambda j: _pairwise(*j), jobs))
    S.append(rpath, res)


def project_verdicts(model_key) -> dict[tuple[str, str], str]:
    """(repo, opponent) -> ours / other / tie."""
    out = C.OUTPUT / "judgments" / "project"
    rows = [r for r in map(json.loads, open(out / f"{model_key}.jsonl")) if r.get("parse_ok")]
    rp = out / f"{model_key}_revote.jsonl"
    votes = {}
    if rp.exists():
        for r in map(json.loads, open(rp)):
            if r.get("parse_ok"):
                votes.setdefault((r["repo"], r["opponent"]), Counter())[winner(r)] += 1
    by = {}
    for r in rows:
        by.setdefault((r["repo"], r["opponent"]), {})[r["order"]] = r
    verdict = {}
    for k, v in by.items():
        if len(v) != 2:
            continue
        a, b = winner(v["ours_first"]), winner(v["ours_second"])
        if a == b:
            verdict[k] = a
        else:
            c = votes.get(k, Counter())
            verdict[k] = ("ours" if c["ours"] > c["other"]
                          else "other" if c["other"] > c["ours"] else "tie")
    return verdict


def main() -> None:
    ap = argparse.ArgumentParser()
    ap.add_argument("level", choices=["function", "file", "project"])
    ap.add_argument("--models", nargs="*", default=list(C.CODE_MODELS))
    ap.add_argument("--arms", nargs="*",
                    default=["ours", "zero_shot", "translation_rules", "few_shot"])
    ap.add_argument("--opponents", nargs="*", default=["reference", "claude_code"])
    ap.add_argument("--references", default=str(C.PROJECT_REFERENCES))
    a = ap.parse_args()
    for m in a.models:
        if a.level == "project":
            judge_project(m, a.opponents, project_level.load_references(a.references))
            continue
        for arm in a.arms:
            if a.level == "function" and arm == "claude_code":
                judge_function(CLAUDE_CODE, arm)    # model-independent context
            elif a.level == "function":
                judge_function(m, arm)
            else:
                judge_file(m, arm)


if __name__ == "__main__":
    main()
