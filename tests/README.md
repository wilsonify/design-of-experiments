# tests/ — repository checks

```sh
Rscript tests/checks.R      # or: make check
python -m pytest            # the Python tooling checks
```

`checks.R` is plain R, no test framework: the checks are about artifact
reproducibility, not about a package API. Failures print a labelled reason and
the script exits non-zero.

The Python checks in `test_doc_extraction.py` cover `src/doc-extraction/` and
run under pytest; `make check` does not invoke them, so run `python -m pytest`
separately. See [`qa-report.md`](qa-report.md) for the latest QA pass.

| Check | Why it exists |
|-------|---------------|
| Every living `.R`/`.Rmd` in `src/` and `experiments/` parses | Catches parse errors without executing anything. The examples had two (`library(mixexp}`, `library{daewr}`) that shipped unnoticed. |
| `generate_plans.R` twice → identical bytes | A design that changes on re-run is not reproducible. Catches a missing or dropped `set_design_seed()`. |
| `Chapter2.R`–`Chapter4.R` → identical plan bytes | The README claimed the examples and the design unit produce identical artifacts. This makes it true and keeps it true. |
| `desirability.R` regenerates both figures, and the optimum matches the value quoted in the report | The report's headline result used to be a committed PNG with no code in the repo behind it. |
| Missing `results/desirability_optimum.csv` | The optimisation must publish its result as data, not only as an image. |

## What is deliberately not checked

* **Rendering the report.** `make report` needs pandoc and a LaTeX toolchain; CI
  runs it in a separate job so the fast checks stay fast.
* **`archive/`.** Retired coursework is not built or tested — it is a record.
* **The reference-tree summaries.** `src/doc-extraction/verify_summaries.py`
  is a Python sanity check, not part of `make check`; the summaries are derived,
  not authoritative. It needs explicit tree arguments, because the `reference/`
  and `archive/` trees it defaults to do not exist in this checkout (see finding
  F1 in [`qa-report.md`](qa-report.md)).
* **Numerical agreement with the book.** The examples are transcriptions of
  printed code; asserting the book's own ANOVA tables would be a larger
  undertaking and is not attempted here.
