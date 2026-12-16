# Prompts

Every prompt template used for the reported results, one per file, verbatim.
`{placeholders}` are filled by the code in `../code/` (`prompts.py` loads these files).

## System prompts

- `system_code_processing.txt`: system prompt of every Code Processing Model call (our approach and all baselines).
- `system_text_processing.txt`: system prompt of every Text Processing Model call (function merge, long file path, called-program roles).
- `system_project.txt`: system prompt of the project-level call.

## Our approach

- `function_code_processing.txt`: function level, step 1 (Code Processing Model): paragraph code, variables and called paragraph names.
- `function_text_processing.txt`: function level, step 2 (Text Processing Model): merges the paragraph's explanation with those of the paragraphs it calls.
- `file_short_code_processing.txt`: file level, short path (Code Processing Model) for a file that calls other programs of the project, with one role line per called program.
- `file_short_code_processing_no_calls.txt`: file level, short path for a file that calls no other program of the project.
- `file_called_program_role.txt`: condenses a called program's file explanation into the one-sentence role its callers receive (Text Processing Model).
- `file_long_text_processing.txt`: file level, long path (Text Processing Model) for a file that does not fit the Code Processing Model's window, built from its paragraph explanations.
- `project_text_processing.txt`: project level: every file explanation of the project and the calls between its files.

## Baselines

- `function_zero_shot_baseline.txt`: zero-shot baseline, function level (75-word cap).
- `file_zero_shot_baseline.txt`: zero-shot baseline, file level.
- `translation_rules_catalog.txt`: the catalog of 44 COBOL construct descriptions used by the translation-rules baseline.
- `translation_rules_baseline_function.txt`: translation-rules baseline, function level (catalog in front of the zero-shot prompt).
- `translation_rules_baseline_file.txt`: translation-rules baseline, file level.
- `few_shot_baseline_function.txt`: few-shot baseline, function level (two retrieved examples in front of the zero-shot prompt).
- `few_shot_baseline_file.txt`: few-shot baseline, file level.
- `few_shot_example.txt`: format of one retrieved example (code and its developer comment).
- `claude_code_function.txt`: Claude Code with repository access, function level (one session per batch of paragraphs).
- `claude_code_file.txt`: Claude Code with repository access, file level (one session per batch of files).
- `claude_code_project.txt`: Claude Code with repository access, project level (one session per project).

## Judge

- `judge_function_system.txt`: function-level judge instructions (Correctness, Completeness, Clarity, 0-10).
- `judge_function_user.txt`: function-level judge input (paragraph code, called paragraphs' code, variables, developer comment, candidate).
- `judge_file_system.txt`: file-level judge instructions (Correctness, Completeness, Clarity and Conciseness, 0-10).
- `judge_file_user.txt`: file-level judge input (file code, paragraph call relations, external references, variables, called programs' explanations, developer comment, candidate).
- `judge_project_system.txt`: project-level pairwise judge instructions.
- `judge_project_user.txt`: project-level pairwise judge input (two descriptions).
