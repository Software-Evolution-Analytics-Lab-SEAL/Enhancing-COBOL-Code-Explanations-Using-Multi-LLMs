"""Chat-completion client for OpenRouter and Ollama, with per-call logging.

Every call appends one row (model, tokens, cost, latency, retries, error) to
output/call_log.jsonl.
"""

from __future__ import annotations

import json
import threading
import time
import urllib.error
import urllib.request
from concurrent.futures import ThreadPoolExecutor
from dataclasses import asdict, dataclass, field
from typing import Any

import config as C

_log_lock = threading.Lock()


@dataclass
class Response:
    text: str
    model: str
    prompt_tokens: int = 0
    completion_tokens: int = 0
    cost_usd: float = 0.0
    latency_s: float = 0.0
    retries: int = 0
    error: str | None = None
    meta: dict[str, Any] = field(default_factory=dict)

    @property
    def ok(self) -> bool:
        return self.error is None and bool(self.text)


def _log(resp: Response) -> None:
    C.CALL_LOG.parent.mkdir(parents=True, exist_ok=True)
    row = asdict(resp)
    row.pop("text", None)
    with _log_lock:
        with C.CALL_LOG.open("a") as fh:
            fh.write(json.dumps(row) + "\n")


def _complete_ollama(prompt, model, system, max_tokens, meta):
    """Local generation through the Ollama API. Cost is zero."""
    from ollama import Client

    name = model.split(":", 1)[1]
    client = Client(host=C.OLLAMA_HOST)
    messages = ([{"role": "system", "content": system}] if system else []) + [
        {"role": "user", "content": prompt}
    ]
    started = time.time()
    last_error = "unknown"
    for attempt in range(C.MAX_RETRIES):
        try:
            r = client.chat(
                model=name,
                messages=messages,
                options={
                    "temperature": C.TEMPERATURE,
                    "seed": C.SEED,
                    "num_ctx": C.OLLAMA_NUM_CTX,
                    "num_predict": max_tokens,
                },
            )
            text = (r.get("message", {}) or {}).get("content") or ""
            resp = Response(
                text=text.strip(),
                model=model,
                prompt_tokens=int(r.get("prompt_eval_count") or 0),
                completion_tokens=int(r.get("eval_count") or 0),
                latency_s=round(time.time() - started, 3),
                retries=attempt,
                meta=meta or {},
            )
            if not resp.text:
                last_error = "empty completion from ollama"
                raise RuntimeError(last_error)
            _log(resp)
            return resp
        except Exception as e:  # noqa: BLE001
            last_error = f"{type(e).__name__}: {e}"[:300]
            time.sleep(min(2 ** attempt, 30))

    resp = Response(text="", model=model, latency_s=round(time.time() - started, 3),
                    retries=C.MAX_RETRIES, error=last_error, meta=meta or {})
    _log(resp)
    return resp


def count_tokens_local(prompt: str, model: str, system: str | None) -> int:
    """Prompt length in the local model's own tokenizer (capped by Ollama at the
    context window)."""
    r = _complete_ollama(prompt, model, system, 1, {"condition": "token_count"})
    return int(r.prompt_tokens or 0)


def complete(
    prompt: str,
    model: str,
    system: str | None = None,
    max_tokens: int = 1024,
    meta: dict[str, Any] | None = None,
    seed: int | None = None,
) -> Response:
    """One chat completion at temperature 0 with a fixed seed, retried on
    transient failures."""
    if C.is_local(model):
        return _complete_ollama(prompt, model, system, max_tokens, meta)

    messages = ([{"role": "system", "content": system}] if system else []) + [
        {"role": "user", "content": prompt}
    ]
    body = {
        "model": model,
        "messages": messages,
        "temperature": C.TEMPERATURE,
        "seed": C.SEED if seed is None else seed,
        "max_tokens": max_tokens,
    }
    # These providers enable reasoning by default and charge it against
    # max_tokens; it is switched off so the budget goes to the answer.
    if "deepseek" in model or "granite-4" in model:
        body["reasoning"] = {"enabled": False}
    payload = json.dumps(body).encode()
    headers = {
        "Authorization": f"Bearer {C.api_key()}",
        "Content-Type": "application/json",
    }

    started = time.time()
    last_error = "unknown"
    for attempt in range(C.MAX_RETRIES):
        try:
            req = urllib.request.Request(C.API_URL, data=payload, headers=headers)
            with urllib.request.urlopen(req, timeout=120) as r:
                data = json.load(r)

            if "error" in data and not data.get("choices"):
                last_error = str(data["error"])[:300]
                raise RuntimeError(last_error)

            choice = data["choices"][0]
            text = (choice.get("message") or {}).get("content") or ""
            usage = data.get("usage") or {}
            pt = int(usage.get("prompt_tokens", 0))
            ct = int(usage.get("completion_tokens", 0))
            resp = Response(
                text=text.strip(),
                model=model,
                prompt_tokens=pt,
                completion_tokens=ct,
                cost_usd=float(usage.get("cost", 0.0)) or C.cost_usd(model, pt, ct),
                latency_s=round(time.time() - started, 3),
                retries=attempt,
                meta=meta or {},
            )
            if not resp.text:
                last_error = f"empty completion (finish={choice.get('finish_reason')})"
                raise RuntimeError(last_error)
            _log(resp)
            return resp

        except urllib.error.HTTPError as e:
            detail = e.read().decode(errors="ignore")[:300]
            last_error = f"HTTP {e.code}: {detail}"
            if e.code not in (408, 409, 429) and e.code < 500:
                break
        except Exception as e:  # noqa: BLE001
            last_error = f"{type(e).__name__}: {e}"[:300]

        time.sleep(min(2 ** attempt, 30))

    resp = Response(text="", model=model, latency_s=round(time.time() - started, 3),
                    retries=C.MAX_RETRIES, error=last_error, meta=meta or {})
    _log(resp)
    return resp


def run_batch(jobs, model: str, system: str | None, max_tokens: int,
              seed: int | None = None) -> dict[str, Response]:
    """jobs: (unit_id, prompt) pairs. Returns unit_id -> Response."""
    results: dict[str, Response] = {}
    if not jobs:
        return results

    def work(job):
        uid, prompt = job
        return uid, complete(prompt, model=model, system=system,
                             max_tokens=max_tokens, seed=seed)

    with ThreadPoolExecutor(max_workers=C.concurrency_for(model)) as pool:
        for uid, resp in pool.map(work, jobs):
            results[uid] = resp
    return results


def embed(texts: list[str], model: str = C.EMBED_MODEL) -> list[list[float]]:
    """Embeddings through OpenRouter, in input order."""
    req = urllib.request.Request(
        C.EMBED_URL,
        data=json.dumps({"model": model, "input": texts}).encode(),
        headers={"Authorization": f"Bearer {C.api_key()}",
                 "Content-Type": "application/json"})
    with urllib.request.urlopen(req, timeout=300) as r:
        out = json.load(r)["data"]
    return [d["embedding"] for d in sorted(out, key=lambda d: d["index"])]
