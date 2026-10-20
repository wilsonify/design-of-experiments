# src/doc-extraction — reference-text extraction

Python tooling that turns the reference and archive PDFs into searchable text
and heuristic summaries. It is not part of the R build; treat its output as
derived and disposable except where committed.

It is covered by the repository's Python checks:

```sh
python -m pytest          # tests/test_doc_extraction.py, from the repo root
python -m ruff check src  # lint
python -m mypy src/doc-extraction
```

See [`../../tests/qa-report.md`](../../tests/qa-report.md) for the QA pass and
its open findings.

## Scripts

| Script | What it does | Writes |
|--------|--------------|--------|
| `doe_paths.py` | Resolves the repository root (walk-up to `.git`) and the reference/archive directories | — |
| `extract_all_pdfs.py` | Extracts text from every PDF in `reference/books/` | `reference/<Extracted-Name>/raw.txt` |
| `extract_slides.py` | Extracts text from every PPTX in `reference/slides/` | `reference/slides/<name>/raw.txt` |
| `summarize_pdfs.py` | Regex-heuristic summaries of every `raw.txt` > 10 KB in `reference/` and `archive/course/extracted/` | `<dir>/summary.md` |
| `verify_summaries.py` | Greps the committed summaries for licence-text leaks, bare all-caps headings, ISBN lines | stdout report only |
| `tesseractocrstuff.ipynb` | Scratch notebook, kept for provenance | — |

```sh
python src/doc-extraction/extract_all_pdfs.py
python src/doc-extraction/summarize_pdfs.py
python src/doc-extraction/verify_summaries.py
```

`verify_summaries.py` takes the trees to scan as arguments and exits `2` when
there is nothing to check — a run that inspects no summary is not a pass. Until
the reference tree is moved into place, point it at the extracted text it does
have: `python src/doc-extraction/verify_summaries.py docs/extracted`.

## Notes

* All paths resolve from the repository root via `doe_paths.py`, so the tooling
  can be moved or invoked from any working directory. This replaced scripts that
  resolved `docs/` from their own location — moving them used to silently change
  what they scanned.
* `summary.md` is **generated**, not authored; see
  [`../../reference/README.md`](../../reference/README.md).
* Requires `pymupdf` (or `pypdf`) and, for slides, `python-pptx`.
* Retired: `cleanup.py` (one-shot deletion of files that no longer exist),
  `debug_headings.py` (hardcoded path into a directory that has moved),
  `test_regex2.py` (ad-hoc regex check, superseded by `verify_summaries.py`).
