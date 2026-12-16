"""Paired comparison of two arms' judge scores: per criterion and overall (the
mean of the three criteria), paired Wilcoxon signed-rank test and Cliff's d.

Run: python stats.py function --models granite-34b --arm ours --other zero_shot
     python stats.py file --other claude_code     # mean over code-model contexts
     python stats.py project                      # pairwise verdict counts
"""

from __future__ import annotations

import argparse
from collections import Counter

import numpy as np
from scipy.stats import wilcoxon

import config as C
import judge as J
import store as S

CRITERIA = J.DIM + ["overall"]


def wilcoxon_p(a, b) -> float:
    a, b = np.asarray(a, float), np.asarray(b, float)
    if np.allclose(a, b):
        return 1.0
    return float(wilcoxon(a, b, zero_method="wilcox").pvalue)


def cliffs_delta(a, b) -> float:
    a, b = np.asarray(a, float)[:, None], np.asarray(b, float)[None, :]
    return float(((a > b).sum() - (a < b).sum()) / (a.size * b.size))


def cliffs_magnitude(d: float) -> str:
    m = abs(d)
    return ("negligible" if m < 0.147 else "small" if m < 0.33
            else "medium" if m < 0.474 else "large")


def stars(p: float) -> str:
    return "***" if p < .001 else "**" if p < .01 else "*" if p < .05 else "ns"


def scores(level, model_key, arm) -> dict[str, dict[str, float]]:
    """unit_id -> criterion -> score, overall included."""
    if level == "function" and arm == "claude_code":
        model_key = J.CLAUDE_CODE
    if level == "file" and arm == "claude_code":
        # one judgment per code model context, averaged
        per = [S.load_judgments(S.judge_path("file", m, arm)) for m in C.CODE_MODELS]
        units = set().union(*per)
        raw = {u: {k: float(np.mean([p[u][k] for p in per if u in p])) for k in J.DIM}
               for u in units}
    else:
        raw = {u: {k: float(r[k]) for k in J.DIM}
               for u, r in S.load_judgments(S.judge_path(level, model_key, arm)).items()}
    for v in raw.values():
        v["overall"] = float(np.mean([v[k] for k in J.DIM]))
    return raw


def compare(level, model_key, arm, other) -> list[dict]:
    a, b = scores(level, model_key, arm), scores(level, model_key, other)
    units = sorted(set(a) & set(b))
    rows = []
    for k in CRITERIA:
        x = [a[u][k] for u in units]
        y = [b[u][k] for u in units]
        p = wilcoxon_p(x, y) if units else float("nan")
        d = cliffs_delta(x, y) if units else float("nan")
        rows.append({"criterion": k, "n": len(units), other: np.mean(y) if units else None,
                     arm: np.mean(x) if units else None,
                     "difference": (np.mean(x) - np.mean(y)) if units else None,
                     "p": p, "sig": stars(p) if units else "", "cliffs_d": d,
                     "magnitude": cliffs_magnitude(d) if units else ""})
    return rows


def main() -> None:
    ap = argparse.ArgumentParser()
    ap.add_argument("level", choices=["function", "file", "project"])
    ap.add_argument("--models", nargs="*", default=list(C.CODE_MODELS))
    ap.add_argument("--arm", default="ours")
    ap.add_argument("--other", default="zero_shot")
    a = ap.parse_args()
    for m in a.models:
        if a.level == "project":
            v = J.project_verdicts(m)
            for opp in sorted({k[1] for k in v}):
                c = Counter(x for k, x in v.items() if k[1] == opp)
                print(f"{m:18s} vs {opp:12s} ours {c['ours']:2d}  other {c['other']:2d}  "
                      f"tie {c['tie']:2d}")
            continue
        print(f"\n{m}: {a.arm} vs {a.other}")
        for r in compare(a.level, m, a.arm, a.other):
            if r["n"] == 0:
                print("  no paired units")
                break
            print(f"  {r['criterion']:13s} n={r['n']:3d} {a.other} {r[a.other]:.2f} "
                  f"{a.arm} {r[a.arm]:.2f} diff {r['difference']:+.2f} {r['sig']:>3s} "
                  f"d={r['cliffs_d']:+.3f} ({r['magnitude']})")


if __name__ == "__main__":
    main()
