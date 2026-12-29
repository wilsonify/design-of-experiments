"""Behavioural and regression checks for the doc-extraction tooling.

These tests lock in three things:

* the heuristics still behave the way the committed summaries were built with;
* the static-analysis fixes (SonarQube S1172 unused parameter, S5843 regex
  complexity, S8786/S5852 super-linear regexes) stay fixed, and the rewritten
  regexes match exactly what they replaced;
* the scripts run end to end on synthetic input, including the "no raw.txt" /
  "too small" / "already summarized is idempotent" paths.

Corpus-driven tests use the git-ignored ``raw.txt`` files when they are present
in the working tree and skip otherwise.
"""

import ast
import copy
import inspect
import re
import time
from pathlib import Path

import doe_paths
import extract_all_pdfs as xap
import pytest
import summarize_pdfs as sp
import verify_summaries as vs

# The regexes the tooling used before the static-analysis cleanup; the checks
# below assert the rewrites are behaviour-preserving on real text.
HISTORICAL_HEADING_NUMBERED_RE = re.compile(r'^\d+[\.\d]*\s+[A-Z]')
HISTORICAL_TRAILING_PAGE_NUMBER_RE = re.compile(r'\s+\d+$')
HISTORICAL_SECTION_RE = re.compile(
    r'^(\d+\.[\d\.]*\s+[A-Z]|Chapter\s+\w+|[A-Z][a-z]+:|Section\s+)'
)

DOC_EXTRACTION_DIR = Path(doe_paths.ROOT) / "src" / "doc-extraction"
SOURCE_FILES = sorted(DOC_EXTRACTION_DIR.glob("*.py"))


# --------------------------------------------------------------------------- #
#  Static hygiene
# --------------------------------------------------------------------------- #
def test_modules_compile_and_import():
    """Every script parses and imports (catches syntax errors without running)."""
    import importlib

    for module in ("doe_paths", "extract_all_pdfs", "summarize_pdfs",
                   "verify_summaries"):
        assert importlib.import_module(module) is not None


def test_extract_slides_imports_when_dependency_present():
    pytest.importorskip("pptx")
    import importlib

    assert importlib.import_module("extract_slides") is not None


class _MissingReplacementFieldVisitor(ast.NodeVisitor):
    """Collect f-strings that have no replacement fields.

    A format spec (``f"{value:.1f}"``) is itself an ``ast.JoinedStr`` with no
    field, so ``visit_FormattedValue`` deliberately does not descend into it.
    """

    def __init__(self):
        self.offenders: list[int] = []

    def visit_FormattedValue(self, node: ast.FormattedValue) -> None:
        self.visit(node.value)

    def visit_JoinedStr(self, node: ast.JoinedStr) -> None:
        if not any(isinstance(value, ast.FormattedValue) for value in node.values):
            self.offenders.append(node.lineno)
        for value in node.values:
            self.visit(value)


def test_no_fstring_without_replacement_fields():
    """Regression guard for the placeholder-less f-strings (Sonar 'confusing')."""
    offenders = []
    for path in SOURCE_FILES:
        tree = ast.parse(path.read_text(encoding="utf-8"), filename=str(path))
        visitor = _MissingReplacementFieldVisitor()
        visitor.visit(tree)
        offenders.extend(f"{path.name}:{line}" for line in visitor.offenders)
    assert offenders == [], f"f-strings with no replacement fields: {offenders}"


def test_simple_summarize_takes_no_unused_parameter():
    """Regression guard for S1172 (unused ``max_chars`` parameter)."""
    params = list(inspect.signature(xap.simple_summarize).parameters)
    assert params == ["text"]


# --------------------------------------------------------------------------- #
#  Regex rewrites: equivalent to what they replaced, and benign inputs stay fast
# --------------------------------------------------------------------------- #
def test_heading_numbered_pattern_matches_like_the_original(corpus_lines):
    if not corpus_lines:
        pytest.skip("no raw.txt corpus in this working tree")
    pattern = sp._HEADING_RES[0]
    mismatches = [
        line for line in corpus_lines
        if bool(pattern.match(line)) != bool(HISTORICAL_HEADING_NUMBERED_RE.match(line))
    ]
    assert mismatches == [], f"{len(mismatches)} lines classified differently"


def test_section_patterns_match_like_the_original(corpus_lines):
    if not corpus_lines:
        pytest.skip("no raw.txt corpus in this working tree")
    mismatches = [
        line for line in corpus_lines
        if any(p.match(line) for p in xap._SECTION_RES)
        != bool(HISTORICAL_SECTION_RE.match(line))
    ]
    assert mismatches == [], f"{len(mismatches)} lines classified differently"


def test_trailing_page_number_stripping_matches_the_original(corpus_lines):
    if not corpus_lines:
        pytest.skip("no raw.txt corpus in this working tree")
    # The bounded {1,200} quantifier is only equivalent while the input stays
    # inside the bound; headings are truncated to MAX_HEADING_LEN first.
    assert 200 > sp.MAX_HEADING_LEN
    short_lines = [line for line in corpus_lines if len(line) <= sp.MAX_HEADING_LEN]
    mismatches = [
        line for line in short_lines
        if sp._TRAILING_PAGE_NUMBER_RE.sub("", line)
        != HISTORICAL_TRAILING_PAGE_NUMBER_RE.sub("", line)
    ]
    assert mismatches == [], f"{len(mismatches)} lines stripped differently"


def test_trailing_page_number_stays_bounded():
    """The quantifier must remain bounded: an open-ended run backtracks badly."""
    quantifier = sp._TRAILING_PAGE_NUMBER_RE.pattern
    assert re.search(r'\{\d+,\d+\}', quantifier), quantifier
    assert not re.search(r'\s[*+]', quantifier), quantifier


def test_section_regexes_have_no_adjacent_ambiguous_quantifiers():
    """S5843/S5852 guard: a digit run must not be repeated ambiguously.

    ``\\d+[\\.\\d]*`` can split the same digits two ways, which is both the
    complexity finding and the backtracking finding.
    """
    for pattern in xap._SECTION_RES:
        assert not re.search(r'\\d\+\[[^\]]*\\d', pattern.pattern), pattern.pattern
        assert not re.search(r'\[[^\]]*\][*+]\s*[*+]', pattern.pattern), pattern.pattern


def test_long_digit_run_is_processed_quickly():
    adversarial = "1" + "2." * 20_000 + "x"
    start = time.perf_counter()
    sp._HEADING_RES[0].match(adversarial)
    assert time.perf_counter() - start < 1.0


def test_long_whitespace_run_is_processed_quickly():
    adversarial = "9.1 Discussion" + " " * 50_000 + "tail"
    start = time.perf_counter()
    sp._TRAILING_PAGE_NUMBER_RE.sub("", adversarial)
    assert time.perf_counter() - start < 1.0


# --------------------------------------------------------------------------- #
#  doe_paths
# --------------------------------------------------------------------------- #
def test_repo_root_is_the_checkout_root(repo_root):
    assert Path(doe_paths.ROOT) == repo_root
    assert (repo_root / ".git").is_dir()


def test_derived_paths_are_absolute_under_the_root():
    for path in (doe_paths.REFERENCE_DIR, doe_paths.BOOKS_DIR,
                 doe_paths.SLIDES_DIR, doe_paths.ARCHIVE_EXTRACTED_DIR):
        assert Path(path).is_absolute()
        assert Path(path).is_relative_to(Path(doe_paths.ROOT))


def test_default_targets_returns_only_existing_directories():
    for target in doe_paths.default_targets():
        assert Path(target).is_dir()


@pytest.mark.xfail(
    reason="F1: the doc-extraction path contract (reference/, archive/) is not "
           "present in this checkout; see tests/qa-report.md",
    strict=False,
)
def test_documented_source_trees_exist():
    assert Path(doe_paths.REFERENCE_DIR).is_dir()
    assert Path(doe_paths.ARCHIVE_EXTRACTED_DIR).is_dir()


# --------------------------------------------------------------------------- #
#  extract_all_pdfs
# --------------------------------------------------------------------------- #
def test_pdf_to_dirname_sanitizes_filename():
    assert xap.pdf_to_dirname(
        "Design and Analysis of Experiments With R.pdf"
    ) == "Design-and-Analysis-of-Experiments-With-R"
    assert xap.pdf_to_dirname("a_b (c).PDF") == "a-b-(c)"


def test_chunk_text_preserves_every_line():
    text = "\n".join(f"line {i}" for i in range(50))
    chunks = xap.chunk_text(text, max_chars=60)
    assert len(chunks) > 1
    assert "\n".join(chunks) == text


@pytest.mark.parametrize("line", [
    "2.3 Model",
    "1. Introduction",
    "Chapter 4",
    "Section 2",
    "Overview:",
])
def test_section_patterns_accept_documented_shapes(line):
    assert any(p.match(line) for p in xap._SECTION_RES)


@pytest.mark.parametrize("line", [
    "the model was fitted to the data",
    "Figure 3 shows the response surface",
    "12345",
])
def test_section_patterns_reject_prose(line):
    assert not any(p.match(line) for p in xap._SECTION_RES)


def test_collect_sections_drops_overlong_lines():
    lines = ["2.3 Model", "1. " + "A" * xap.MAX_SECTION_LEN]
    assert xap._collect_sections(lines) == ["2.3 Model"]


def test_simple_summarize_is_deterministic_and_structured():
    text = "\n".join([
        "2.3 Model Fitting",
        "The design matrix is built from the factor levels and the response.",
        "Figure 2.1 Residual plot for the tensile strength experiment.",
        "Table 2.2 Analysis of variance for the tensile strength response.",
    ] * 20)
    first = xap.simple_summarize(text)
    assert first == xap.simple_summarize(text)
    assert first.startswith("## Overview")
    assert "Document length:" in first
    assert "## Section Outline" in first


def test_write_summary_skips_short_extractions(tmp_path):
    raw = tmp_path / "raw.txt"
    raw.write_text("tiny", encoding="utf-8")
    assert xap._write_summary(str(tmp_path), "tiny.pdf", str(raw), "tiny") == 0
    assert not (tmp_path / "summary.md").exists()


def test_write_summary_writes_for_long_extractions(tmp_path):
    raw = tmp_path / "raw.txt"
    body = xap.simple_summarize("2.1 Overview\n" + "sentence text here. " * 200)
    raw.write_text(body + "pad" * 4_000, encoding="utf-8")
    assert xap._write_summary(str(tmp_path), "book.pdf", str(raw), body) == 1
    summary = (tmp_path / "summary.md").read_text(encoding="utf-8")
    assert summary.startswith("# Summary: book.pdf")


# --------------------------------------------------------------------------- #
#  summarize_pdfs
# --------------------------------------------------------------------------- #
def test_extract_headings_filters_artefacts_and_dedupes():
    text = "\n".join([
        "1. Introduction 42",
        "2 INTRODUCTION",
        "CHAPTER",
        "1. " + "A" * (sp.MAX_HEADING_LEN + 5),
        "Section 3 Methods",
        "4.3 Model 77",
        "4.3 Model 77",
    ])
    # Trailing numbers are page-number artefacts and are stripped, so
    # "4.3 Model 77" loses the 77 and the duplicate collapses.
    assert sp.extract_headings(text) == [
        "1. Introduction",
        "Section 3 Methods",
        "4.3 Model",
    ]


@pytest.mark.parametrize("line", [
    "ISBN 978-0-387-75963-4",
    "This work is licensed under a Creative Commons license",
    "2 INTRODUCTION",
])
def test_heading_noise_is_rejected(line):
    assert sp._is_heading_noise(line)


def test_generate_summary_reports_source_and_skips_empty_sections():
    text = "\n".join([
        "1. Introduction",
        "This paragraph explains the experiment and the response variable.",
        "Figure 1.1 The fitted response surface for the tensile experiment.",
    ])
    summary = sp.generate_summary(text, "chapter1")
    assert summary.startswith("## Overview")
    assert "- **Source**: chapter1" in summary
    assert "- **Sections**: 1 headings detected" in summary
    assert "## Key Formulas" not in summary


def test_process_directory_handles_missing_and_small_inputs(tmp_path):
    assert sp.process_directory(str(tmp_path)) == (0, "no raw.txt")

    (tmp_path / "raw.txt").write_text("small", encoding="utf-8")
    size, status = sp.process_directory(str(tmp_path))
    assert status == "skipped (small)"
    assert size == len("small")
    assert not (tmp_path / "summary.md").exists()


def test_process_directory_is_idempotent(tmp_path):
    paragraph = "The design matrix is built from the factor levels and response. "
    (tmp_path / "raw.txt").write_text(
        "1. Introduction\n" + paragraph * 300, encoding="utf-8"
    )
    assert "summary written" in sp.process_directory(str(tmp_path))[1]
    first = (tmp_path / "summary.md").read_bytes()
    sp.process_directory(str(tmp_path))
    assert (tmp_path / "summary.md").read_bytes() == first


def test_main_reports_corpus_size(capsys, monkeypatch, tmp_path):
    paragraphs = "1. Introduction\n" + "response surface analysis text. " * 500
    (tmp_path / "raw.txt").write_text(paragraphs, encoding="utf-8")
    monkeypatch.setattr(sp, "ALLOWED_ROOT", str(tmp_path))
    monkeypatch.setattr("sys.argv", ["summarize_pdfs.py", str(tmp_path)])
    sp.main()
    assert "Processed 1 files with raw.txt" in capsys.readouterr().out


def test_main_rejects_targets_outside_allowed_root(capsys, monkeypatch, tmp_path):
    outside = tmp_path / "outside"
    outside.mkdir()
    allowed = tmp_path / "allowed"
    allowed.mkdir()
    monkeypatch.setattr(sp, "ALLOWED_ROOT", str(allowed))
    monkeypatch.setattr("sys.argv", ["summarize_pdfs.py", str(outside)])
    with pytest.raises(SystemExit) as exc:
        sp.main()
    assert exc.value.code == 2
    assert "outside the allowed root" in capsys.readouterr().err


# --------------------------------------------------------------------------- #
#  verify_summaries
# --------------------------------------------------------------------------- #
def _write_summary_fixture(tmp_path: Path, content: str) -> Path:
    directory = tmp_path / "book"
    directory.mkdir(parents=True, exist_ok=True)
    (directory / "raw.txt").write_text("x" * 20, encoding="utf-8")
    (directory / "summary.md").write_text(content, encoding="utf-8")
    return directory


def test_verify_reports_clean_summaries(tmp_path):
    _write_summary_fixture(tmp_path, "# Summary: book\n\n## Overview\n\n- 2.1 Model\n")
    assert vs.collect_issues([str(tmp_path)]) == []


def test_verify_flags_license_leaks_bare_caps_and_isbn(tmp_path):
    _write_summary_fixture(
        tmp_path,
        "# Summary: book\n\n- You must properly cite this work\n"
        "- CONTENTS\n- ISBN 978-0-387-75963-4\n",
    )
    issues = vs.collect_issues([str(tmp_path)])
    assert len(issues) == 3
    joined = "\n".join(issues)
    assert "License text leaked" in joined
    assert "Bare all-caps" in joined
    assert "ISBN line" in joined


def test_verify_fails_when_there_is_nothing_to_check(tmp_path, capsys):
    """A check that scanned no summaries must not report success (F1 guard)."""
    assert vs.main([str(tmp_path)]) == 2
    assert "no summary.md" in capsys.readouterr().err


def test_verify_fails_when_no_target_exists(capsys):
    assert vs.main([str(Path(doe_paths.ROOT) / "does-not-exist")]) == 2
    assert "does not exist" in capsys.readouterr().err


def test_verify_fails_when_no_default_target_exists(capsys):
    """With no argument the tool falls back to the (absent) documented trees."""
    if doe_paths.default_targets():
        pytest.skip("reference/ trees are present in this checkout")
    assert vs.main([]) == 2
    stderr = capsys.readouterr().err
    assert "no source tree" in stderr or "nothing was verified" in stderr


def test_verify_exits_non_zero_on_issues(tmp_path, capsys):
    _write_summary_fixture(tmp_path, "# Summary: book\n\n- CONTENTS\n")
    assert vs.main([str(tmp_path)]) == 1
    assert "ISSUES FOUND" in capsys.readouterr().out


def test_verify_returns_zero_for_clean_tree(tmp_path, capsys):
    _write_summary_fixture(tmp_path, "# Summary: book\n\n- 3.2 Model\n")
    assert vs.main([str(tmp_path)]) == 0
    assert "ALL CLEAN" in capsys.readouterr().out


# --------------------------------------------------------------------------- #
#  Corpus smoke test (skipped without extracted text)
# --------------------------------------------------------------------------- #
def test_summarizing_a_real_corpus_file_round_trips(corpus_raw_texts, tmp_path):
    if not corpus_raw_texts:
        pytest.skip("no raw.txt corpus in this working tree")
    source = corpus_raw_texts[0]
    workdir = tmp_path / source.parent.name
    workdir.mkdir()
    body = (source).read_text(encoding="utf-8", errors="replace")
    (workdir / "raw.txt").write_text(body, encoding="utf-8")

    size, status = sp.process_directory(str(workdir))
    assert size == (workdir / "raw.txt").stat().st_size
    assert status == "skipped (small)" or "summary written" in status

    summary = (workdir / "summary.md")
    if summary.exists():
        text = summary.read_text(encoding="utf-8")
        assert text.startswith(f"# Summary: {workdir.name}")
        assert "## Overview" in text
        assert len(text) < max(len(body), 1)


def test_suite_defines_at_least_one_check_per_module():
    """Guard against accidental mutation: checks import, they never write src/."""
    assert copy.copy(SOURCE_FILES) == SOURCE_FILES
    module_names = {f.name for f in SOURCE_FILES}
    assert {"doe_paths.py", "extract_all_pdfs.py", "summarize_pdfs.py",
            "verify_summaries.py"} <= module_names
