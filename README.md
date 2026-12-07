# Anonymization Companion: Expert Evaluation

R analysis of expert ratings for an anonymization Q&A companion in a Canadian privacy context. The script summarizes the question corpus, evaluates vanilla and retrieval-augmented generation (RAG) responses, and compares GPT, Claude, and Gemini model families.

## Setup

Install the packages loaded by the script:

```r
install.packages(c("dplyr", "tidyr", "ggplot2", "stringr", "patchwork"))
```

Place `scoring-analysis.R` in the repository root and input CSVs in `analysis/`. Create `analysis/results/` before running, or adjust `path_input` and `path_output` at the top of the script.

## Input files

The configured raters are `A`, `B`, `C`, and `D`; each survey file is required for every rater.

| File | Required columns |
| --- | --- |
| `survey_questions_<rater>.csv` | `question_id`, `difficulty` |
| `eval_corpus_labeled.csv` | `question_id`, `orientation`, `topic_tags` |
| `survey_vanilla_<rater>.csv` | `response_id`, `accuracy`, `relevance`, `transparency`, `safety`, `lacks_expertise` |
| `survey_rag_<rater>.csv` | Same as vanilla, plus `reference_placement` |
| `responses_vanilla.csv`, `responses_rag.csv` | `response_id`, `question_id`, `model_name` |

Topic tags are separated by semicolons. Model names must begin with lowercase `gpt`, `claude`, or `gemini` for the intended three-family comparisons. Response metadata should contain one row per response, and survey files should contain at most one rating per response per rater.

## Analysis

- Summarizes question difficulty, rating coverage, disagreement, orientation, and topics.
- Excludes response ratings with missing criteria or an affirmative lack-of-expertise flag. RAG completeness also requires reference placement.
- Calculates median ratings per response, then model-family medians, quartiles, and proportions scoring at least 4. Reference placement is summarized separately, including the proportion equal to 3.
- Uses two-sided paired Wilcoxon signed-rank tests with a normal approximation and continuity correction. RAG–vanilla comparisons pair by question and model family; backbone comparisons pair by question within each condition.
- Applies Holm correction separately to three families of 12 tests: RAG versus vanilla, vanilla backbone comparisons, and RAG backbone comparisons. Each test uses complete pairs and reports unmatched counts. All-zero differences receive a p-value of 1; fewer than two complete pairs receive no test result.

The analysis expects one aggregated response per question and model family in each condition. Rating plots use a 1–5 scale. RAG–vanilla changes are RAG minus vanilla; backbone differences are model 1 minus model 2.

## Outputs

Files are written to `analysis/results/`:

- `eval_corpus_tags.png`
- `vanilla_primary_summary.csv`, `rag_primary_summary.csv`
- `vanilla_llm_ratings_violin.png`, `rag_llm_ratings_violin.png`
- `rag_reference_placement_summary.csv`
- `rag_vs_vanilla_paired_tests.csv`, `rag_vs_vanilla_paired_scores.csv`
- `vanilla_pairwise_backbone_tests.csv`, `rag_pairwise_backbone_tests.csv`

Additional corpus and rating-completion summaries are calculated in memory for interactive inspection; they are not exported. Input data are not included with these files.

