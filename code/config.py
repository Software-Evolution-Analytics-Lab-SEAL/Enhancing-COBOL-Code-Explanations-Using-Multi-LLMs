"""Models, decoding settings and paths shared by every step."""

from __future__ import annotations

import json
import os
import urllib.request
from pathlib import Path

CODE_DIR = Path(__file__).resolve().parent
ROOT = CODE_DIR.parent
PROMPTS_DIR = ROOT / "prompts"
DATA = ROOT / "data" / "extracted"
PROJECT_REFERENCES = ROOT / "data" / "reference" / "project_level_reference.csv"
OUTPUT = Path(os.environ.get("COBOL_OUTPUT_DIR", ROOT / "output")).resolve()
CALL_LOG = OUTPUT / "call_log.jsonl"
PRICING_CACHE = OUTPUT / "pricing.json"

API_URL = "https://openrouter.ai/api/v1/chat/completions"
EMBED_URL = "https://openrouter.ai/api/v1/embeddings"

# Deterministic decoding everywhere.
TEMPERATURE = 0.0
SEED = 20260809

# Word cap of function-level explanations, in both our approach and the
# zero-shot baseline. File and project level are uncapped.
FUNCTION_CAP = 75

MAX_RETRIES = 5
CONCURRENCY = 16

# --- models -----------------------------------------------------------------

# Code Processing Models. granite-34b is served locally by Ollama; the prefix
# tells the client to use the Ollama API instead of OpenRouter.
CODE_MODELS = {
    "granite-34b": "ollama:granite-code:34b-instruct",       # 8K context
    "llama-3.3-70b": "meta-llama/llama-3.3-70b-instruct",
    "granite-4.2-8b": "ibm-granite/granite-4.2-8b",
    "deepseek-v4-flash": "deepseek/deepseek-v4-flash-0731",
    "gpt-4.1-mini": "openai/gpt-4.1-mini",
}

# Text Processing Model, used for every merge step.
TEXT_MODEL = "openai/gpt-4.1-mini"

# LLM-as-a-judge at every level.
JUDGE_MODEL = "deepseek/deepseek-chat-v3-0324"

# Code embeddings for the few-shot baseline's example retrieval.
EMBED_MODEL = "openai/text-embedding-3-large"

# Claude Code with repository access.
CLAUDE_CODE_MODEL = "claude-haiku-4-5-20251001"
CLAUDE_CLI = os.environ.get("CLAUDE_CLI", "claude")

OLLAMA_HOST = os.environ.get("OLLAMA_HOST", "http://localhost:11434")
# Ollama defaults num_ctx to 4096 whatever the model supports;
# granite-code:34b-instruct supports 8192.
OLLAMA_NUM_CTX = 8192
OLLAMA_CONCURRENCY = 4

# Answer room reserved in granite-34b's window when deciding whether a file's
# short-path prompt fits.
ANSWER_ROOM = 512


def is_local(model: str) -> bool:
    return model.startswith("ollama:")


def concurrency_for(model: str) -> int:
    return OLLAMA_CONCURRENCY if is_local(model) else CONCURRENCY


# --- token budgets ----------------------------------------------------------

WORD_TOKEN_HEADROOM = 3
# Floor for capped calls: reasoning-capable models can spend part of the budget
# before answering. Billing is on tokens produced, so unused headroom is free.
MIN_MAX_TOKENS = 1500


def cap_tokens(cap: int) -> int:
    return max(cap * WORD_TOKEN_HEADROOM + 64, MIN_MAX_TOKENS)


FUNCTION_MERGE_MAX_TOKENS = 600
FILE_MAX_TOKENS = 2048
FILE_ROLE_MAX_TOKENS = 120
FILE_BASELINE_MAX_TOKENS = 1024
PROJECT_MAX_TOKENS = 1200
JUDGE_MAX_TOKENS = 900
JUDGE_PROJECT_MAX_TOKENS = 400


# --- pricing ----------------------------------------------------------------


def _fetch_pricing() -> dict[str, dict[str, float]]:
    with urllib.request.urlopen("https://openrouter.ai/api/v1/models", timeout=60) as r:
        data = json.load(r)["data"]
    return {
        m["id"]: {
            "prompt": float(m["pricing"]["prompt"]),
            "completion": float(m["pricing"]["completion"]),
        }
        for m in data
    }


def pricing(refresh: bool = False) -> dict[str, dict[str, float]]:
    """USD per token from OpenRouter's model list, cached on disk."""
    if PRICING_CACHE.exists() and not refresh:
        return json.loads(PRICING_CACHE.read_text())
    table = _fetch_pricing()
    PRICING_CACHE.parent.mkdir(parents=True, exist_ok=True)
    PRICING_CACHE.write_text(json.dumps(table, indent=2, sort_keys=True))
    return table


def cost_usd(model: str, prompt_tokens: int, completion_tokens: int) -> float:
    p = pricing().get(model)
    if not p:
        return 0.0
    return prompt_tokens * p["prompt"] + completion_tokens * p["completion"]


def api_key() -> str:
    key = os.environ.get("OPENROUTER_API_KEY")
    if not key:
        raise RuntimeError("Set the OPENROUTER_API_KEY environment variable.")
    return key.strip()
