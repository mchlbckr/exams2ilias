---
name: r-exams-ilias
description: Create, revise, or validate R/exams R Markdown exercises for ILIAS and optionally export them locally with exams2ilias. Use for question authoring, answer keys, scoring, or randomized variants, not for managing an ILIAS pool or publishing an exam.
---

# Author R/exams exercises for ILIAS

Write an original, self-contained `.Rmd` in the user's requested language.
Use the requested question type and points; infer them when the intent is clear
and state any assumption that affects grading. Do not copy real exam questions
or use external data by default. Keep the exercise editable by the author.

## Author and check the exercise

- Use the R/exams sections `Question`, `Solution`, and `Meta-information`.
  Include `exname`, `extype`, `exsolution`, and `expoints`; add
  `extol` for numeric answers.
- Compute answers and explanations from the same data shown to the student.
  State rounding and units explicitly. Choose numeric tolerances that accept
  the requested rounded answer without accepting materially wrong answers.
  State the assumptions needed by the method, and distinguish exact from
  approximate statistical results.
- For `schoice`, make exactly one alternative correct. For `mchoice`,
  align the truth vector with the answer order and check the intended partial
  credit. If randomized, check several variants for duplicate distractors,
  ambiguous answers, and invalid parameter combinations.
- For new `cloze` exercises, use `exams::add_cloze()` and
  `format_metainfo()` together so gap order, solutions, tolerances, and
  points stay aligned. Insert `format_metainfo("answerlist")` by itself
  inside `Question`; it generates the heading too. Prefer gaps in separate
  paragraphs. In a numbered list, put text after the final gap so the
  exported question does not end at a gap.
- Use plain text in dropdown options, without inline code, HTML, or math
  markup. Keep the written Cloze solution in the `.Rmd`: the exporter
  transfers gap keys and points, not the written solution as ILIAS feedback.
- For short free-text answers, consider a cloze string gap when an exact
  short answer is intended. A standalone `string` becomes an ILIAS essay;
  do not promise automatic grading or general free-text matching.
- If an exercise needs a downloadable CSV, generate it while knitting or
  register the static file with `exams::include_supplement()`. Do not call
  that helper for a file already generated in the exercise. Use a relative
  Markdown link such as `[regression.csv](regression.csv)` and export a ZIP.
  Do not hand-encode a data URL. With the CSV-capable exporter, the download
  appears below the question as an ILIAS file list.

Use the project's
[authoring guide](https://buecker.ms/exams2ilias/articles/authoring-ilias-questions.html)
for details. For complete templates, inspect the examples in the source
checkout's `inst/exercises/` or locate them in R with
`system.file("exercises", package = "exams2ilias")`.

## Verify before handing off

Check the math independently for several random variants. A structurally
valid ZIP does not prove that the correct answer or grading is right. Use
`$...$` and `$$...$$` for math in R Markdown. Inspect a rendered question
to make sure its formulas, symbols, and input values survived export. Seeing
LaTeX in the ZIP is not proof that the target ILIAS renders it with MathJax.
When local R and the package are available, use the bundled
[local export checker](scripts/check-export.R) from a shell:

```sh
Rscript /path/to/r-exams-ilias/scripts/check-export.R ./preview ./my_exercise.Rmd
```

The checker exports five variants per file and checks the XML, question
references, numeric scoring layout, and any native file-list entries.
Confirm the printed package path points to the intended installation;
different builds can share a version number. Only run R Markdown supplied by
a trusted source: knitting executes R code. For a final export use
`exams2ilias::exams2ilias()` with the requested number of variants instead.

Report the source file, question type, points, and which checks actually ran.
If R or the required packages are unavailable, provide the exercise and the
local check command without claiming it was run. Do not upload to ILIAS or
claim that a locally checked ZIP has been tested there.
