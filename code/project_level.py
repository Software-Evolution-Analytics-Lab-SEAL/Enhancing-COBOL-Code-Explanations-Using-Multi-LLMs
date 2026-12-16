"""Project level explanations from file explanations and the inter-file calls.

The Code Processing Model receives every file explanation of the project
(file level output, sorted by file name) and the calls between the project's
files, and writes one paragraph for the project.

Run first: python file_level.py --projects REPO ... (every file explained)
Outputs: output/generations/project/{model}.jsonl

Run: python project_level.py --models granite-34b
"""

from __future__ import annotations

import argparse
import json
from pathlib import Path

import pandas as pd

import artifacts as A
import config as C
import llm
import prompts as P
import store as S

NO_CALLS = "(no calls between files in this project were found)"


def load_references(path=C.PROJECT_REFERENCES) -> dict[str, str]:
    """repo -> project-level reference (README-based description), from a CSV
    or XLSX with a project column (project, repo or 'repo name') and a
    reference column (readme_reference or reference)."""
    path = Path(path)
    df = pd.read_excel(path) if path.suffix in (".xlsx", ".xls") else pd.read_csv(path)
    repo_col = next(c for c in ("project", "repo", "repo name") if c in df.columns)
    ref_col = next(c for c in ("readme_reference", "reference") if c in df.columns)
    return dict(zip(df[repo_col], df[ref_col]))


def blocks(repo, files, ours, edges, index):
    """(file explanations, dependency lines, n explained, n files)."""
    ids = [f.file_id for f in files.itertuples() if f.repo == repo]
    name = {u: str(index[u].filename) for u in ids}
    order = sorted(ids, key=name.get)
    expl = [f"{name[u]}: {ours[u].strip()}" for u in order
            if ours.get(u) and not A.degenerate(ours[u])]
    dep = []
    for u in order:
        inside = [c for c in edges.get(u, []) if c in set(ids)]
        if inside:
            dep.append(f"{name[u]} calls " + ", ".join(sorted(name[c] for c in inside)))
    return "\n\n".join(expl), "\n".join(dep) or NO_CALLS, len(expl), len(ids)


def project_prompt(repo, files, ours, edges, index) -> str:
    expl, dep, _, n_files = blocks(repo, files, ours, edges, index)
    return P.PROJECT_TEXT.format(project_name=repo, n_files=n_files,
                                 file_explanations=expl, dependencies=dep)


def project_path(model_key: str) -> Path:
    p = C.OUTPUT / "generations" / "project"
    p.mkdir(parents=True, exist_ok=True)
    return p / f"{model_key}.jsonl"


def load_projects(model_key: str) -> dict[str, str]:
    p = project_path(model_key)
    return ({r["repo"]: r["text"] for r in map(json.loads, open(p)) if r.get("text")}
            if p.exists() else {})


def run(model_key, repos, files) -> None:
    edges, index = A.build_file_graph(files)
    ours = S.load_done(S.gen_path("file", model_key, "ours"))
    done = load_projects(model_key)
    model = C.CODE_MODELS[model_key]
    jobs = [(r, project_prompt(r, files, ours, edges, index)) for r in repos if r not in done]
    if C.is_local(model):
        for repo, prompt in jobs:
            t = llm.count_tokens_local(prompt, model, P.PROJECT_SYSTEM)
            if t + C.PROJECT_MAX_TOKENS > C.OLLAMA_NUM_CTX:
                print(f"  warning: {repo} prompt is {t} tokens and may not fit")
    res = llm.run_batch(jobs, model, P.PROJECT_SYSTEM, C.PROJECT_MAX_TOKENS)
    with project_path(model_key).open("a") as fh:
        for repo, r in res.items():
            fh.write(json.dumps({"repo": repo, "model": model_key, "text": r.text,
                                 "prompt_tokens": r.prompt_tokens,
                                 "completion_tokens": r.completion_tokens,
                                 "cost_usd": r.cost_usd, "latency_s": r.latency_s,
                                 "error": r.error}) + "\n")
    print(f"[{model_key}] {len(res)} projects generated")


def main() -> None:
    ap = argparse.ArgumentParser()
    ap.add_argument("--models", nargs="*", default=list(C.CODE_MODELS))
    ap.add_argument("--references", default=str(C.PROJECT_REFERENCES))
    a = ap.parse_args()
    repos = list(load_references(a.references))
    files = A.load_files()
    for m in a.models:
        run(m, repos, files)


if __name__ == "__main__":
    main()
