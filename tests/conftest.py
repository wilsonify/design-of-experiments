"""Shared pytest fixtures for the repository's Python checks.

The doc-extraction scripts are plain scripts, not an importable package, so the
tests put their directory on ``sys.path`` (the scripts themselves do the same)
and import them by module name.
"""

import os
import sys
from pathlib import Path

import pytest

REPO_ROOT = Path(__file__).resolve().parent.parent
DOC_EXTRACTION_DIR = REPO_ROOT / "src" / "doc-extraction"

if str(DOC_EXTRACTION_DIR) not in sys.path:
    sys.path.insert(0, str(DOC_EXTRACTION_DIR))


@pytest.fixture(scope="session")
def repo_root() -> Path:
    """Absolute path of the checkout root."""
    return REPO_ROOT


@pytest.fixture(scope="session")
def corpus_raw_texts() -> list[Path]:
    """Every ``raw.txt`` in the working tree, for corpus-driven checks.

    The extracted text is git-ignored, so a fresh clone has none: tests that
    need real corpus lines skip instead of failing.
    """
    found = []
    for root, dirs, files in os.walk(REPO_ROOT):
        dirs[:] = [d for d in dirs if d not in {".git", ".freebuff", "__pycache__"}]
        if "raw.txt" in files:
            found.append(Path(root) / "raw.txt")
    return sorted(found)


@pytest.fixture(scope="session")
def corpus_lines(corpus_raw_texts: list[Path]) -> list[str]:
    """Every non-empty line of every corpus file, stripped."""
    lines: list[str] = []
    for path in corpus_raw_texts:
        text = path.read_text(encoding="utf-8", errors="replace")
        lines.extend(line.strip() for line in text.splitlines() if line.strip())
    return lines
