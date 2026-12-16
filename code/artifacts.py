"""Dataset loading and the artifacts that fill the prompts.

Function-level artifacts (variables, called paragraphs) and file-level
artifacts (DATA DIVISION, paragraph call relations, called and linked
programs, data files) are columns of data/extracted/*.csv. This module resolves
them into the call graphs the pipeline walks:

  paragraph call graph   unit_id -> unit_ids of the paragraphs it PERFORMs,
                         resolved within the same file
  inter-file call graph  file_id -> file_ids of the programs it CALLs or
                         LINKs to, resolved by PROGRAM-ID or file-name stem
                         within the same project
"""

from __future__ import annotations

import ast
import re
from collections import defaultdict

import pandas as pd

import config as C


# --- data -------------------------------------------------------------------

def load_functions() -> pd.DataFrame:
    return pd.read_csv(C.DATA / "functions.csv")


def load_files() -> pd.DataFrame:
    return pd.read_csv(C.DATA / "files.csv")


def reference_functions(fns: pd.DataFrame) -> list[str]:
    """Paragraphs with a usable developer comment: the evaluated units."""
    return list(fns[fns.in_reference_dataset].unit_id)


def reference_files(files: pd.DataFrame) -> list[str]:
    """Files with a usable developer comment: the evaluated units."""
    return list(files[files.in_reference_dataset].file_id)


def text_or(value, default: str = "(none)") -> str:
    return value if isinstance(value, str) else default


def nonblank_or(value, default: str = "(none)") -> str:
    return value if isinstance(value, str) and value.strip() else default


# --- paragraph call graph ---------------------------------------------------

_SPLIT = re.compile(r"[,\n;]+")


def parse_names(value) -> list[str]:
    """Names from a cell holding a Python list repr ("['A', 'B']") or a plain
    comma-separated list ("A, B")."""
    if isinstance(value, (list, tuple)):
        return [str(v).strip().upper() for v in value if str(v).strip()]
    if not isinstance(value, str) or not value.strip():
        return []
    text = value.strip()
    if text.startswith("[") and text.endswith("]"):
        try:
            parsed = ast.literal_eval(text)
            if isinstance(parsed, (list, tuple)):
                return [str(v).strip().upper() for v in parsed if str(v).strip()]
        except (ValueError, SyntaxError):
            text = text[1:-1]
    return [p.strip().strip("'\"").upper() for p in _SPLIT.split(text) if p.strip(" '\"")]


def names_text(value) -> str:
    names = parse_names(value)
    return ", ".join(names) if names else "(none)"


def short_name(row) -> str:
    """Paragraph name as written in the file (CobolCraft rows carry it apart
    from a program-qualified function name)."""
    p = getattr(row, "paragraph_name", None)
    return p if isinstance(p, str) else row.function_name


def build_call_graph(fns: pd.DataFrame) -> dict[str, list[str]]:
    """unit_id -> sorted unit_ids of its callees within the same file.

    Paragraph names can repeat across nested programs in one file, so a target
    in the caller's own program is preferred.
    """
    by_file: dict[tuple, dict[str, list[str]]] = defaultdict(lambda: defaultdict(list))
    for r in fns.itertuples():
        by_file[(r.repo, r.file_path)][str(short_name(r)).upper()].append(r.unit_id)
    program_of = {r.unit_id: getattr(r, "program_name", None) for r in fns.itertuples()}

    graph: dict[str, list[str]] = {}
    for r in fns.itertuples():
        targets = []
        for name in parse_names(r.called_paragraphs):
            candidates = by_file[(r.repo, r.file_path)].get(name, [])
            if not candidates:
                continue
            same_prog = [c for c in candidates
                         if program_of.get(c) == program_of.get(r.unit_id)]
            pick = (same_prog or candidates)[0]
            if pick != r.unit_id:
                targets.append(pick)
        graph[r.unit_id] = sorted(set(targets))
    return graph


def reachable(graph: dict[str, list[str]], start: str, limit: int = 3) -> list[str]:
    """Paragraphs called directly or transitively by start, up to limit hops."""
    seen, frontier, depth = set(), {start}, 0
    while frontier and depth < limit:
        nxt = set()
        for u in frontier:
            nxt |= set(graph.get(u, []))
        nxt -= seen | {start}
        seen |= nxt
        frontier = nxt
        depth += 1
    return sorted(seen)


def function_closure(fns: pd.DataFrame, files: pd.DataFrame,
                     graph: dict[str, list[str]]) -> set[str]:
    """Paragraphs that need an explanation for the evaluation: the evaluated
    paragraphs, their transitive callees, and every paragraph of an evaluated
    file (the long file path merges them)."""
    ref_files = set(reference_files(files))
    in_ref_files = {r.unit_id for r in fns.itertuples()
                    if f"{r.repo}::{r.file_path}" in ref_files}
    need = set(reference_functions(fns))
    frontier = set(need)
    while frontier:
        nxt = set()
        for u in frontier:
            nxt |= set(graph.get(u, []))
        nxt -= need
        need |= nxt
        frontier = nxt
    return need | in_ref_files


# --- inter-file call graph --------------------------------------------------

# Runtime service routines that are never files in a project.
_SKIP = {"CEEDATM", "CEELOCT", "CEEDAYS", "CEESECS", "CEEQCEN", "DFHRESP",
         "DFHVALUE", "EXIT", "GOBACK"}
_PSPLIT = re.compile(r"[,;\n]+")


def _program_names(v) -> list[str]:
    if not isinstance(v, str) or not v.strip() or v.strip().lower() == "nan":
        return []
    out = []
    for tok in _PSPLIT.split(v):
        tok = tok.strip().strip("'\"").upper()
        tok = re.sub(r"^\w+\(|\)$", "", tok).strip()
        if tok and tok not in _SKIP and re.fullmatch(r"[A-Z0-9][A-Z0-9#$@_-]{1,29}", tok):
            out.append(tok)
    return out


def build_file_graph(files: pd.DataFrame):
    """Return (edges, index).

    edges[file_id] -> callee file_ids (de-duplicated, no self-edges), from the
    called and linked programs; a name resolves only inside the same project,
    PROGRAM-ID taking precedence over the file-name stem.
    index[file_id] -> the file's row.
    """
    rows = list(files.itertuples())
    index = {f.file_id: f for f in rows}
    by_name = defaultdict(dict)
    for f in rows:
        stem = str(f.filename).rsplit(".", 1)[0].upper()
        by_name[f.repo].setdefault(stem, f.file_id)
    for f in rows:
        if isinstance(f.program_id, str) and f.program_id.strip():
            by_name[f.repo][f.program_id.strip().upper()] = f.file_id

    edges = {}
    for f in rows:
        seen, out = set(), []
        for col in ("called_programs", "linked_programs"):
            for nm in _program_names(getattr(f, col, None)):
                tgt = by_name[f.repo].get(nm)
                if tgt and tgt != f.file_id and tgt not in seen:
                    seen.add(tgt)
                    out.append(tgt)
        edges[f.file_id] = out
    return edges, index


def file_closure(edges, roots) -> set[str]:
    """Every file reachable from roots, roots included."""
    seen, stack = set(), list(roots)
    while stack:
        n = stack.pop()
        if n in seen:
            continue
        seen.add(n)
        stack.extend(edges.get(n, []))
    return seen


def bottom_up_waves(edges, units) -> list[list[str]]:
    """Generation order: each wave holds files whose callees are all in earlier
    waves. A cycle is broken by placing the remaining files together."""
    units = sorted(units)
    waves, placed = [], set()
    while len(placed) < len(units):
        w = [u for u in units
             if u not in placed and all(c in placed for c in edges.get(u, []))]
        if not w:
            w = [u for u in units if u not in placed]
        waves.append(w)
        placed.update(w)
    return waves


def file_label(f) -> str:
    """How a called program is named in a caller's prompt."""
    return (f.program_id if isinstance(f.program_id, str) and f.program_id.strip()
            else str(f.filename).rsplit(".", 1)[0])


def file_program_id(f) -> str:
    return (f.program_id if isinstance(f.program_id, str) and f.program_id.strip()
            else f.filename)


def external_references(f) -> str:
    parts = []
    for lab, col in (("called programs", "called_programs"),
                     ("linked programs", "linked_programs"),
                     ("data files", "file_calls")):
        v = getattr(f, col, None)
        if isinstance(v, str) and v.strip() and v.strip().lower() != "nan":
            parts.append(f"{lab}: {v.strip()}")
    return "\n".join(parts) or "(none)"


# --- output quality ---------------------------------------------------------

def degenerate(t: str) -> bool:
    """Output that is not prose: empty, mostly digits, almost no words, or a
    repetition loop."""
    if not t or not t.strip():
        return True
    words = t.split()
    alpha = [w for w in words if re.search(r"[A-Za-z]{3}", w)]
    if (sum(c.isdigit() for c in t) / max(len(t), 1) > 0.25
            or len(alpha) < 5 or len(set(words)) < 5):
        return True
    return len(words) > 200 and len(set(words)) / len(words) < 0.20
