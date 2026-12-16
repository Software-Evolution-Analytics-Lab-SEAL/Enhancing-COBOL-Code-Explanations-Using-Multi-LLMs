# Code

Pipeline that produces and evaluates COBOL explanations at function, file and
project level. All prompts are read from `../prompts/`, inputs from
`../data/extracted/` (the COBOL artifacts extracted from `../data/projects/`), and every output is written
under `../output/` (override with `COBOL_OUTPUT_DIR`). Runs are resumable: each
step appends to JSONL files and skips units already done.

## Setup

```bash
pip install pandas numpy scipy openpyxl ollama
export OPENROUTER_API_KEY=...        # OpenRouter models, judge and embeddings
ollama pull granite-code:34b-instruct # granite-34b runs locally (OLLAMA_HOST)
```

Claude Code runs need the `claude` CLI on the PATH (or `CLAUDE_CLI=/path/to/claude`). `claude_code.py` writes a comment-stripped copy of each project to `output/claude_code/source/` and starts every session there.

Settings (`config.py`): temperature 0, seed 20260809, 75-word function cap,
Ollama `num_ctx` 8192. Code Processing Models: granite-34b (Ollama),
llama-3.3-70b, granite-4.2-8b, deepseek-v4-flash, gpt-4.1-mini (OpenRouter).
Text Processing Model: gpt-4.1-mini. Judge: deepseek-chat-v3-0324. Every model
call is logged with tokens, cost and latency in `output/call_log.jsonl`.

## Modules

| module | role |
|---|---|
| `config.py` | models, decoding settings, token budgets, paths, pricing |
| `llm.py` | OpenRouter and Ollama client, batch runner, embeddings |
| `prompts.py` | loads the templates in `../prompts/` |
| `artifacts.py` | dataset loading, paragraph and inter-file call graphs, prompt artifacts |
| `store.py` | JSONL output helpers |
| `function_level.py` | our approach, function level (step 1 and merge) |
| `file_level.py` | our approach, file level (short and long path, called-program roles) |
| `project_level.py` | our approach, project level |
| `baselines.py` | zero-shot, translation-rules and few-shot baselines |
| `claude_code.py` | Claude Code (Haiku 4.5) with repository access |
| `judge.py` | LLM-as-a-judge at every level |
| `stats.py` | paired Wilcoxon signed-rank test and Cliff's d |

## Steps

Replace `--models` with any subset of the five Code Processing Models.

```bash
# 1. Function level: step 1 and merge for the evaluated paragraphs, their
#    callees and every paragraph of an evaluated file
python function_level.py --models granite-34b llama-3.3-70b granite-4.2-8b deepseek-v4-flash gpt-4.1-mini

# 2. File level, bottom-up over the inter-file call graph
python file_level.py --models granite-34b llama-3.3-70b granite-4.2-8b deepseek-v4-flash gpt-4.1-mini

# 3. Project level: explain every file of each project, then the project
python function_level.py --all --models granite-34b     # paragraph explanations for long files
python file_level.py --projects REPO_1 REPO_2 ...
python project_level.py

# 4. Baselines
python baselines.py --level function --arms zero_shot translation_rules few_shot
python baselines.py --level file --arms zero_shot translation_rules few_shot

# 5. Claude Code with repository access
python claude_code.py prepare && python claude_code.py run && python claude_code.py collect
python claude_code.py project

# 6. Judge
python judge.py function --arms ours zero_shot translation_rules few_shot claude_code
python judge.py file --arms ours zero_shot translation_rules few_shot claude_code
python judge.py project --opponents reference claude_code

# 7. Statistics (ours against another arm)
python stats.py function --arm ours --other zero_shot
python stats.py file --arm ours --other claude_code
python stats.py project
```

Project-level references (README-based descriptions) are read from
`../data/reference/project_level_reference.csv` (columns `project`,
`readme_reference`); `--references` points to another CSV or XLSX.

## Notes

- granite-34b routing at file level: a file whose short-path prompt, measured
  with granite's own tokenizer, plus 512 answer tokens exceeds 8,192 tokens is
  explained by the long path. Measurements are cached in
  `output/generations/file/granite-34b/routing.json`.
- The file judge receives, for each called file, our file-level explanation
  from the same Code Processing Model. Claude Code's file explanations are
  therefore judged once per code model, and `stats.py` uses their mean.
- Overall score = mean of the three criteria. Wilcoxon signed-rank test is
  paired over units scored in both arms (`zero_method="wilcox"`).
