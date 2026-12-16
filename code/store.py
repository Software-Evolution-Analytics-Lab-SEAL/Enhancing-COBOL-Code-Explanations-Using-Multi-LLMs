"""Append-only JSONL outputs under output/, so interrupted runs resume."""

from __future__ import annotations

import json
from pathlib import Path

import config as C


def gen_path(level: str, model_key: str, arm: str) -> Path:
    p = C.OUTPUT / "generations" / level / model_key
    p.mkdir(parents=True, exist_ok=True)
    return p / f"{arm}.jsonl"


def judge_path(level: str, model_key: str, arm: str) -> Path:
    p = C.OUTPUT / "judgments" / level / model_key
    p.mkdir(parents=True, exist_ok=True)
    return p / f"{arm}.jsonl"


def load_done(path: Path) -> dict[str, str]:
    """unit_id -> text of rows already generated (latest wins, errors skipped)."""
    done = {}
    if not Path(path).exists():
        return done
    with open(path) as fh:
        for line in fh:
            try:
                row = json.loads(line)
            except json.JSONDecodeError:
                continue
            if row.get("text") and not row.get("error"):
                done[row["unit_id"]] = row["text"]
    return done


def load_judgments(path: Path) -> dict[str, dict]:
    if not Path(path).exists():
        return {}
    return {r["unit_id"]: r for r in map(json.loads, open(path)) if r.get("parse_ok")}


def append(path: Path, rows: list[dict]) -> None:
    with open(path, "a") as fh:
        for r in rows:
            fh.write(json.dumps(r) + "\n")


def record(unit_id: str, level: str, model_key: str, arm: str, resp, **extra) -> dict:
    return {
        "unit_id": unit_id, "level": level, "model": model_key, "arm": arm,
        "text": resp.text, "prompt_tokens": resp.prompt_tokens,
        "completion_tokens": resp.completion_tokens, "cost_usd": resp.cost_usd,
        "latency_s": resp.latency_s, "retries": resp.retries, "error": resp.error,
        **extra,
    }
