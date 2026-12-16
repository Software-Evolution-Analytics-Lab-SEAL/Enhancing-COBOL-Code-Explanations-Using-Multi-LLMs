"""Claude Code (Haiku 4.5) with repository access, at every level.

Each batch is one headless `claude -p` session started inside the project's
comment-stripped source folder (output/claude_code/source/{repo}, one file per
program, written from the `code` column of data/extracted/files.csv), with the Read,
Glob, Grep and Write tools. A batch covers up to 15 evaluated units of one
project; the agent writes each explanation to the path given for it. At project
level one session per project writes one paragraph.

Outputs: output/claude_code/{batches,prompts,out,runs}/ and
output/generations/{function,file}/claude-code/claude_code.jsonl,
output/generations/project/claude-code/{repo}.txt

Run: python claude_code.py prepare
     python claude_code.py run
     python claude_code.py collect
     python claude_code.py project
"""

from __future__ import annotations

import argparse
import json
import subprocess
from concurrent.futures import ThreadPoolExecutor
from pathlib import Path

import pandas as pd

import artifacts as A
import config as C
import project_level
import prompts as P
import store as S

BATCH = 15
TOOLS = "Read,Glob,Grep,Write"
WORK = C.OUTPUT / "claude_code"
SRC = WORK / "source"
NAME = "claude-code"


def items_text(units: list[dict]) -> str:
    return "\n".join(f"{i + 1}. {u['label']}\n   write to: {u['out']}"
                     for i, u in enumerate(units))


def batch_prompt(level: str, folder, units: list[dict]) -> str:
    if level == "function":
        return P.CLAUDE_CODE_FUNCTION.format(folder=folder, cap=C.FUNCTION_CAP,
                                             items=items_text(units))
    return P.CLAUDE_CODE_FILE.format(folder=folder, items=items_text(units))


def source_names(repo) -> dict[str, str]:
    """code -> file name inside the comment-stripped copy of {repo}."""
    folder = SRC / repo
    return {p.read_text(errors="ignore"): p.name for p in folder.iterdir() if p.is_file()} \
        if folder.exists() else {}


def write_sources(files: pd.DataFrame) -> None:
    """One comment-stripped file per program for each project."""
    for repo, g in files.groupby("repo"):
        d = SRC / repo
        if d.exists():
            continue
        d.mkdir(parents=True)
        seen = set()
        for f in g.itertuples():
            name = f.filename
            if name in seen:
                name = f"{Path(f.file_path).parent.name}__{name}"
            seen.add(name)
            (d / name).write_text(str(f.code))


def prepare() -> None:
    for sub in ("batches", "prompts", "out/function", "out/file", "runs"):
        (WORK / sub).mkdir(parents=True, exist_ok=True)
    fns, files = A.load_functions(), A.load_files()
    write_sources(files)
    fmeta = fns.set_index("unit_id")
    gmeta = files.set_index("file_id")
    for level, ids in (("function", A.reference_functions(fns)),
                       ("file", A.reference_files(files))):
        meta = fmeta if level == "function" else gmeta
        by_repo = {}
        for u in ids:
            by_repo.setdefault(meta.at[u, "repo"], []).append(u)
        k = 0
        for repo in sorted(by_repo):
            names = source_names(repo)
            for s in range(0, len(by_repo[repo]), BATCH):
                k += 1
                bid = f"{level}_{k:02d}"
                units = []
                for i, u in enumerate(by_repo[repo][s:s + BATCH]):
                    fname = names.get(str(meta.at[u, "code"]), meta.at[u, "filename"])
                    label = (f"paragraph `{meta.at[u, 'function_name']}` in file "
                             f"`{meta.at[u, 'filename']}`" if level == "function"
                             else f"the program in file `{fname}`")
                    units.append({"unit_id": u, "label": label,
                                  "out": str(WORK / "out" / level / f"{bid}_{i:02d}.txt")})
                spec = {"level": level, "repo": repo, "units": units}
                (WORK / "batches" / f"{bid}.json").write_text(json.dumps(spec, indent=1))
                (WORK / "prompts" / f"{bid}.txt").write_text(
                    batch_prompt(level, SRC / repo, units))


def _session(prompt: str, cwd: Path, add_dir: Path, log: Path) -> None:
    cmd = [C.CLAUDE_CLI, "-p", prompt, "--model", C.CLAUDE_CODE_MODEL,
           "--output-format", "json", "--tools", TOOLS, "--allowedTools", TOOLS,
           "--strict-mcp-config", "--no-session-persistence", "--add-dir", str(add_dir)]
    r = subprocess.run(cmd, cwd=cwd, capture_output=True, text=True, timeout=3600)
    log.parent.mkdir(parents=True, exist_ok=True)
    log.write_text(r.stdout or json.dumps({"stderr": r.stderr}))


def _complete(units) -> bool:
    return all(Path(u["out"]).exists() and Path(u["out"]).read_text().strip() for u in units)


def run() -> None:
    todo = []
    for b in sorted((WORK / "batches").glob("*.json")):
        spec = json.loads(b.read_text())
        if not _complete(spec["units"]):
            todo.append((b.stem, spec))

    def one(item):
        bid, spec = item
        _session((WORK / "prompts" / f"{bid}.txt").read_text(),
                 SRC / spec["repo"], WORK / "out", WORK / "runs" / f"{bid}.json")
        return bid

    print(f"{len(todo)} batches to run")
    with ThreadPoolExecutor(max_workers=6) as pool:
        for bid in pool.map(one, todo):
            print(f"  {bid} done")


def collect() -> None:
    for level in ("function", "file"):
        rows = []
        for b in sorted((WORK / "batches").glob(f"{level}_*.json")):
            for u in json.loads(b.read_text())["units"]:
                p = Path(u["out"])
                if p.exists() and p.read_text().strip():
                    rows.append({"unit_id": u["unit_id"], "level": level, "model": NAME,
                                 "arm": "claude_code", "text": p.read_text().strip()})
        path = S.gen_path(level, NAME, "claude_code")
        path.write_text("".join(json.dumps(r) + "\n" for r in rows))
        print(f"{level}: {len(rows)} explanations")


def project(references) -> None:
    write_sources(A.load_files())
    out_dir = C.OUTPUT / "generations" / "project" / NAME
    out_dir.mkdir(parents=True, exist_ok=True)
    repos = [r for r in project_level.load_references(references)
             if not ((out_dir / f"{r}.txt").exists() and (out_dir / f"{r}.txt").read_text().strip())]

    def one(repo):
        folder = SRC / repo
        prompt = P.CLAUDE_CODE_PROJECT.format(folder=folder, out=out_dir / f"{repo}.txt")
        _session(prompt, folder, out_dir, WORK / "runs_project" / f"{repo}.json")
        return repo

    with ThreadPoolExecutor(max_workers=6) as pool:
        for repo in pool.map(one, repos):
            print(f"  {repo} done")


if __name__ == "__main__":
    ap = argparse.ArgumentParser()
    ap.add_argument("step", choices=["prepare", "run", "collect", "project"])
    ap.add_argument("--references", default=str(C.PROJECT_REFERENCES))
    a = ap.parse_args()
    {"prepare": prepare, "run": run, "collect": collect,
     "project": lambda: project(a.references)}[a.step]()
