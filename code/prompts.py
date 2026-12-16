"""Prompt templates, loaded verbatim from ../prompts/*.txt."""

from __future__ import annotations

import config as C


def load(name: str) -> str:
    text = (C.PROMPTS_DIR / f"{name}.txt").read_text(encoding="utf-8")
    # Templates carry no trailing newline; tolerate one added by an editor.
    return text[:-1] if text.endswith("\n") else text


# System prompts
CODE_SYSTEM = load("system_code_processing")
TEXT_SYSTEM = load("system_text_processing")
PROJECT_SYSTEM = load("system_project")

# Function level
FUNCTION_CODE = load("function_code_processing")
FUNCTION_TEXT = load("function_text_processing")
FUNCTION_ZERO_SHOT = load("function_zero_shot_baseline")

# File level
FILE_SHORT = load("file_short_code_processing")
FILE_SHORT_NO_CALLS = load("file_short_code_processing_no_calls")
FILE_ROLE = load("file_called_program_role")
FILE_LONG = load("file_long_text_processing")
FILE_ZERO_SHOT = load("file_zero_shot_baseline")

# Project level
PROJECT_TEXT = load("project_text_processing")

# In-context learning baselines
TRANSLATION_RULES_CATALOG = load("translation_rules_catalog")
TRANSLATION_RULES_FUNCTION = load("translation_rules_baseline_function")
TRANSLATION_RULES_FILE = load("translation_rules_baseline_file")
FEW_SHOT_FUNCTION = load("few_shot_baseline_function")
FEW_SHOT_FILE = load("few_shot_baseline_file")
FEW_SHOT_EXAMPLE = load("few_shot_example")

# Claude Code with repository access
CLAUDE_CODE_FUNCTION = load("claude_code_function")
CLAUDE_CODE_FILE = load("claude_code_file")
CLAUDE_CODE_PROJECT = load("claude_code_project")

# Judge
JUDGE_FUNCTION_SYSTEM = load("judge_function_system")
JUDGE_FUNCTION_USER = load("judge_function_user")
JUDGE_FILE_SYSTEM = load("judge_file_system")
JUDGE_FILE_USER = load("judge_file_user")
JUDGE_PROJECT_SYSTEM = load("judge_project_system")
JUDGE_PROJECT_USER = load("judge_project_user")

# Rating scale filled into the function and file judge system prompts.
SCALE = ("0 to 10, where 0 is Very poor and 10 is Very good", "0-10")
