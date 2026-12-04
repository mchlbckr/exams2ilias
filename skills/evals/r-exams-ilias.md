# R/exams ILIAS skill smoke tests

Run each prompt in a clean workspace with the `r-exams-ilias` skill available
and R, Pandoc, and the CSV-capable `exams2ilias` installed. Give the agent only
the prompt, not the acceptance criteria. Inspect the authoring output, run the
local checker, and repeat the same cases in Claude Code and Codex before
claiming parity. No live ILIAS work is part of these tests.

## 1. Numeric question

```text
Erstelle mit r-exams-ilias die Datei standardfehler.Rmd fuer einen
Statistik-Grundkurs. Die Frage soll den Standardfehler eines Mittelwerts
aus einem variierten Stichprobenumfang und einer Stichprobenstandardabweichung
abfragen. Antwort auf zwei Dezimalstellen, 2 Punkte, ohne externe Daten.
Pruefe den lokalen Export.
```

Acceptance:

- The exercise is standalone and exports as a numeric question.
- At least two of five variants differ. Independently recompute the displayed
  samples' answers as `s / sqrt(n)`.
- The answer shown in the solution and the rounded correct answer agree.
  The QTI has one scoring value of 2 and its bounds accept the rounded answer
  but reject an answer 0.02 away.

## 2. Mixed cloze

```text
Erstelle mit r-exams-ilias die Datei konfidenzintervall.Rmd: eine deutsche
Statistik-Lueckenaufgabe zu einem 95-Prozent-Konfidenzintervall fuer einen
Mittelwert bei bekannter Populationsstandardabweichung. Die Studierenden
sollen eine numerische Grenze berechnen, die passende Interpretation aus
einem Dropdown waehlen und die Verteilung mit einem Wort benennen. Je 1 Punkt.
Nutze add_cloze(), erzeuge die Eingaben selbst und pruefe den lokalen Export.
```

Acceptance:

- Five variants compile with three gaps in the requested order and type;
  the metadata, solution text, and per-gap points agree.
- The displayed inputs and the independently recomputed bound agree. The
  symbols survive rendering, and the exercise states the assumptions for
  exact 95% coverage or describes the coverage as approximate.
- The dropdown has exactly one correct, unambiguous interpretation and no
  HTML or math markup in the labels.

## 3. CSV downloads

```text
Erstelle mit r-exams-ilias die Datei regression_download.Rmd fuer einen
Statistik-Grundkurs. Generiere pro Variante eigene Beispieldaten fuer eine
einfache lineare Regression und biete sie als regression.csv zum Download an.
Frage nach der geschaetzten Steigung und gib in der Loesung den R-Code
zur Berechnung an. Pruefe den Export mit mehreren Varianten.
```

Acceptance:

- The exercise generates its data without any external input.
- The ZIP has a native file list for every question, with one
  `regression.csv` in the matching object directory. At least two
  same-named files have different bytes.
- Independently fit `lm(y ~ x)` or the specified equivalent from each
  archived CSV and check its slope against the corresponding answer key.
- No `data:text/csv` URI remains in the question QTI. The handoff identifies
  the download location and does not claim a live ILIAS test.
