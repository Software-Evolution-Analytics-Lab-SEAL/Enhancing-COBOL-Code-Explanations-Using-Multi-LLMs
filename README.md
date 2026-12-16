# Enhancing COBOL Code Explanations Using Multi-LLMs

Replication package for the paper *Enhancing COBOL Code Explanations Using Multi-LLMs*.

## Abstract

Common Business Oriented Language (COBOL) is still widely used in business applications, but maintaining COBOL code is increasingly challenging, especially for new developers when documentation is missing. Existing research uses large language models (LLMs) to explain code snippets, but understanding a COBOL function, file, or project often requires information from the code it depends on. We propose a multi-LLM approach that generates explanations for functions, files, and the overall project: a code processing model explains the code, and a text processing model merges these explanations. Our approach adds COBOL-specific contextual information, such as the dependencies between functions and files, to the prompts and builds higher-level explanations from lower-level ones. We evaluate it on 15 open-source COBOL projects with five LLMs as the code processing model and compare it with a zero-shot baseline using the same LLM, two in-context learning baselines, and two code explanation tools, Claude Code and CodingFleet. Our approach achieves a higher explanation quality score than the zero-shot baseline for all five LLMs at the function and file levels, mainly through more complete explanations. The gain is largest for files that exceed the 8K context window of Granite-34B, where the explanation quality score rises from 2.30 to 8.49. With Granite-4.2-8B, DeepSeek-V4-Flash, and GPT-4.1-mini, our approach achieves significantly higher explanation quality scores than Claude Code at both levels and is comparable to or higher than CodingFleet. It also outperforms both in-context learning baselines in 19 of 20 comparisons. At the project level, our explanations are preferred over the README in 51 of 60 comparisons.

## Approach

![Overview of our approach](figures/approach.png)

A *Code Processing Model* explains COBOL code, and a *Text Processing Model* (GPT-4.1-mini) merges explanations. Function-level explanations include the explanations of the paragraphs a function performs; file-level explanations include the roles of the programs a file calls; the project-level explanation is built from the file-level explanations, following the dependency graph between files.

Code Processing Models: Granite-34B (run locally, 8K context window), Llama-3.3-70B, Granite-4.2-8B, DeepSeek-V4-Flash and GPT-4.1-mini. All models are called with temperature 0 and a fixed seed.

## Repository layout

```
data/
  projects/            source code of the 15 studied COBOL projects (one folder per GitHub repository, owner_repository)
  extracted/           COBOL artifacts extracted from the projects: one row per paragraph/section (functions.csv)
                       and per program file (files.csv), with code, variables, called paragraphs, called and
                       linked programs, data files and DATA DIVISION; has_developer_comment marks the 247 paragraphs
                       with a developer comment, in_reference_dataset the 244 evaluated ones
  reference/           reference datasets: 244 functions, 211 files, 12 project READMEs
prompts/               every prompt template used for generation, baselines, tools and the LLM-as-a-Judge
code/                  pipeline that builds the call graphs from data/extracted/, generates the explanations and runs the judge
figures/               approach overview
COBOL basic definition/ short introduction to COBOL program structure
```

## Studied projects

| Repository | Levels |
|---|---|
| [bmcsoftware/vscode-ispw](https://github.com/bmcsoftware/vscode-ispw) | function, file |
| [IBM/example-health-apis](https://github.com/IBM/example-health-apis) | function, file, project |
| [debinix/openjensen](https://github.com/debinix/openjensen) | function, file, project |
| [Martinfx/Cobol](https://github.com/Martinfx/Cobol) | function, file |
| [shamrice/COBOL-RSS-Reader](https://github.com/shamrice/COBOL-RSS-Reader) | function, file, project |
| [shamrice/COBOL-Roguelike](https://github.com/shamrice/COBOL-Roguelike) | function, file, project |
| [shamrice/COBOL-Guest-Book-Webapp](https://github.com/shamrice/COBOL-Guest-Book-Webapp) | function, file, project |
| [ibmdbbdev/Samples](https://github.com/ibmdbbdev/Samples) | file, project |
| [brazilofmux/gnucobol](https://github.com/brazilofmux/gnucobol) | function, file |
| [cicsdev/cics-async-api-credit-card-application-example](https://github.com/cicsdev/cics-async-api-credit-card-application-example) | function, file, project |
| [cicsdev/cics-async-api-redbooks](https://github.com/cicsdev/cics-async-api-redbooks) | function, file, project |
| [walmartlabs/zECS](https://github.com/walmartlabs/zECS) | function, file, project |
| [cicsdev/cics-banking-sample-application-cbsa](https://github.com/cicsdev/cics-banking-sample-application-cbsa) | function, file, project |
| [cicsdev/cics-genapp](https://github.com/cicsdev/cics-genapp) | function, file, project |
| [meyfa/CobolCraft](https://github.com/meyfa/CobolCraft) | function, file, project |

"Levels" lists the reference datasets (function, file, project) that each project contributes to.

## Reproducing the pipeline

```bash
pip install -r requirements.txt
export OPENROUTER_API_KEY=...          # Code Processing Models, Text Processing Model, judge, embeddings
ollama pull granite-code:34b-instruct   # Granite-34B runs locally
cd code
python function_level.py --models granite-34b llama-3.3-70b granite-4.2-8b deepseek-v4-flash gpt-4.1-mini
python file_level.py     --models granite-34b llama-3.3-70b granite-4.2-8b deepseek-v4-flash gpt-4.1-mini
python baselines.py --level function --arms zero_shot translation_rules few_shot
python judge.py function --arms ours zero_shot translation_rules few_shot claude_code
```

`code/README.md` lists every step (project level, baselines, Claude Code, judge, statistics). Outputs go to `output/`. Prompts are read from `prompts/`; `prompts/README.md` maps each template to the step that uses it.

## License

The COBOL projects under `data/projects/` keep the licenses of their original repositories.
