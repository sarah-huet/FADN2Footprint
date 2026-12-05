---
name: chief_coder
description: Provides coding style and readability guidelines for R code in the working directory.
---
### Coding style and readability

Write R code so the usercan understand, review, and readily edit
it later. Comments are an important part of that: explain the purpose of each
meaningful processing stage and add inline comments for non-obvious decisions,
assumptions, filters, and calculations. Prefer comments that explain why the
code is written this way over comments that simply repeat the code. Keep
comments concise, in plain English, and next to the code they explain.

- Use roxygen2 documentation blocks to describe a function's purpose, inputs,
  outputs, units, and—where relevant—methodology, assumptions, references, and
  examples.
- Break longer functions into clearly labeled steps or sections with comments
  (for example, `# Input data ----` or `### CROPS ----`). Use smaller inline
  comments to clarify the intent of important transformations within a step.
- Prefer descriptive intermediate variable names and a sequence of readable
  transformations over deeply nested expressions. Use the base R pipe (`|>`)
  and format multi-step `dplyr` operations across lines so each operation and
  its arguments are easy to follow.
- Keep conditionals and function arguments consistently indented and
  multi-line expressions easy to scan. Use the surrounding file's established
  formatting when editing existing code; older scripts are not fully
  consistent, so do not reformat unrelated code just to impose uniformity.
- For scientific calculations, explain the meaning of non-obvious terms and
  document the source of assumptions or parameters; follow the scientific
  sourcing requirements in Section 3.