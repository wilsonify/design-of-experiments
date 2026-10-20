# QA report — `src/`

Date: 2026-10-08
Scope: the Python tooling under `src/doc-extraction/`. The R-side of the repo
(`src/` `.R`/`.Rmd`, `make check`) could not be executed in this environment —
see [Limitations](#limitations).

## 1. What was done

This pass adds the missing Python quality infrastructure, hardens the one
verifier that existed, and reports what the checks reveal.

| Area | Before | After |
|------|--------|-------|
| Test runner config | none anywhere in the repo | `pyproject.toml` (`[tool.pytest.ini_options]`, `[tool.ruff]`, `[tool.mypy]`) |
| Python tests | none (`tests/README.md` said so) | `tests/test_doc_extraction.py` — 46 checks |
| Lint | no Python config; `flake8` defaults produced ~70 unrelated `E501`/`E302` hits | `ruff check src` clean under project rules |
| Types | no config; 1 real error | `mypy` clean across 5 modules |
| `verify_summaries.py` | could print `ALL CLEAN` and exit 0 while checking nothing | exits **2** when nothing was verified |

## 2. Verified evidence

All commands were run from the repository root on the working tree
(`master`, uncommitted).

| Command | Result |
|---------|--------|
| `python -m pytest` | **45 passed, 1 xfailed** in 0.52s |
| `python -m ruff check src` | `All checks passed!` (exit 0) |
| `python -m mypy` | `Success: no issues found in 5 source files` (exit 0) |
| `python -m py_compile src/doc-extraction/*.py` | OK |
| `python src/doc-extraction/verify_summaries.py docs/reference docs/extracted` | `ALL CLEAN: 24 summaries checked` (exit 0) |
| `python src/doc-extraction/verify_summaries.py` (no args) | exit **2** + guidance on stderr |
| `python src/doc-extraction/verify_summaries.py docs/project` | exit **2** (`no summary.md found … nothing was verified`) |

The one `xfail` is finding **F1** below (`strict=False`), so it does not gate
the suite.

The 7 Sonar-flagged issues are re-verified as resolved by tests, not by
inspection alone:

* `summarize_pdfs.py` super-linear regexes — `_HEADING_RES` is now four
  single-shape patterns and `_TRAILING_PAGE_NUMBER_RE` is bounded
  (`\s{1,200}\d+$`). Two adversarial perf guards (20 000 repeated digits;
  50 000 spaces) each complete in **< 1.0 s**.
* `extract_all_pdfs.py` unused `max_chars` — asserted absent via
  `inspect.signature`.
* `extract_all_pdfs.py` regex complexity — the single alternation is split into
  `_SECTION_RES`, four patterns of one shape each.
* All three placeholder-less f-strings — an AST guard walks every module and
  fails on any `JoinedStr` with no replacement field (it descends into
  `FormattedValue.value`, so `f"{x:.1f}"` is not a false positive).

The rewritten patterns were also checked for **behavioural equivalence** against
the pre-fix patterns over every line of the real corpus — no mismatches.

## 3. Findings

### F1 — Documented source trees do not exist (test xfail, open)

`README.md`, `Makefile`, and `tests/README.md` document `reference/`,
`archive/`, `experiments/`, `tooling/`, `reports/`, and `notebooks/`. None are
tracked:

```
$ git ls-files | grep -E '^(reference|archive|experiments|tooling|reports|notebooks)/' | wc -l
0
```

The material actually lives under `docs/reference/` and `docs/extracted/`.
Consequences:

* `doe_paths.default_targets()` returns `[]`, so running the verifier with no
  arguments silently verified nothing before this pass.
* `Makefile` targets other than `docs:` still point at `experiments/…`
  paths that do not exist.

Left as `xfail` rather than deleted: the tree move is a repository decision, not
a code fix. Tracked by `test_documented_source_trees_exist`.

### F2 — 17 of 24 committed summaries do not reproduce (open, needs a decision)

`summary.md` files are derived artifacts. Regenerating them in memory and
byte-comparing against the committed files:

* **7 identical**: `Vernables-An-Introduction-to-R`, `STAT-5309-FORMULAS-I`,
  `STAT-5309-Formulas-II`, `STAT-5309-LAB-4-A`, `STAT-5309-LAB-4-B`,
  `STAT-5309-SP19-LAB-2-a`, `STAT-5309-SP19-LAB-3`.
* **17 drifted**: all 14 `docs/reference/John Lawson …` chapters (approximately
  +1.8 KB to +2.4 KB each), `Everitt-Handbook…` (+733 B), `Stat-Distributions`
  (−4 B), and `lab4a-twilson` (same length, different content).

The larger regenerated files are the expected result of the heading-extraction
refactor (more headings survive the new filters), i.e. the committed summaries
predate the change. Nothing is broken at runtime, but the checked-in artifacts
and the code that produces them disagree.

**Decision needed:** either regenerate and commit the 17 files
(`python src/doc-extraction/summarize_pdfs.py docs/reference docs/extracted`) or
record the drift as accepted and stop treating the committed summaries as a
build output.

### F3 — Residual ambiguity in the digit-run patterns (low confidence, open)

`_HEADING_RES[0]` (`^\d[\d.]*\s+[A-Z]`) and `_SECTION_RES[0]`
(`^\d+\.[\d\.]*\s+[A-Z]`) still contain adjacent overlapping open-ended
quantifiers — the family of shape the original Sonar findings targeted.
Equivalence and timing both pass on the real corpus, so there is no observed
defect; the current guard only greps for one specific textual pattern
(`\d+\[…\d`), so it would not catch a re-introduction in another spelling.
Worth a second look if Sonar re-flags them.

### F4 — Stale documentation (fixed in passing)

* `tests/README.md` said the Python tooling "is a Python sanity check, not part
  of `make check`" and has no tests; it also linked `tooling/doc-extraction/`.
  Updated: the Python checks are now runnable (`python -m pytest`) and the path
  is `src/doc-extraction/`.
* `Makefile` `docs:` target, root `README.md` (two rows), and
  `docs/reference/README.md` pointed at `tooling/doc-extraction/`; corrected.
* `src/doc-extraction/README.md` retitled and given a pytest/ruff/mypy
  quickstart that notes the verifier needs explicit tree arguments until
  `reference/` exists.

### F5 — Dead imports removed

`io` in `extract_all_pdfs.py` and `Emu` in `extract_slides.py` were imported
and unused; both removed.

## 4. Notable non-findings

* `chunk_text(text, max_chars=4000)` in `extract_all_pdfs.py` and
  `simple_summarize(text, max_chars=8000)` in `extract_slides.py` keep an unused
  `max_chars` parameter. They are **not** in the Sonar report and are public-ish
  helper signatures, so they were left alone.
* `extract_all_pdfs.extract_headings` strips trailing digits, so a heading like
  `4.3 Model 77` becomes `4.3 Model`. Odd, but deliberate and covered by a test.
* `_TRAILING_PAGE_NUMBER_RE` deliberately keeps a bounded run (`\s{1,200}`)
  rather than `\s+`; the comment in the file explains the input cap.

## 5. Limitations

Nothing below was verified; do not read the clean results above as covering it.

* **No R on PATH.** `make check`, `tests/checks.R`, plan byte-stability, figure
  regeneration, and `.Rmd` rendering could not run. R is the repository's
  primary language, so the R side of this QA pass is **static-only**.
* **No `pymupdf`/`fitz`.** PDF extraction was exercised only through the
  `pypdf` fallback, and no PDFs are present (`reference/books/` does not exist),
  so the extraction path was not run end-to-end on real input.
* **No local SonarQube/SonarLint.** The S5843/S8786 verdicts cannot be
  re-confirmed here; the fixes are argued from structure and tests, not from the
  analyser.
* These checks cover the Python tooling only. They say nothing about the R
  analyses or the report's numerical claims.

## 6. How to run the Python checks

```sh
python -m pytest
python -m ruff check src
python -m mypy
python src/doc-extraction/verify_summaries.py docs/reference docs/extracted
```
