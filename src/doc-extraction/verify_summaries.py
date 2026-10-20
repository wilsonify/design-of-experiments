#!/usr/bin/env python3
"""Verify summaries are clean of license text and single-word all-caps headings.

Usage:
    python verify_summaries.py            # scan reference/ and archive/course/extracted/
    python verify_summaries.py <dir> ...  # scan the given trees instead

Exit codes: 0 clean, 1 issues found, 2 the check could not run (no target tree,
no summary.md to inspect). A check that inspected nothing is not a pass.
"""
import os
import re
import sys

if hasattr(sys.stdout, "reconfigure"):
    sys.stdout.reconfigure(encoding='utf-8', errors='replace')

# Resolve the reference/archive trees from the repository root so the tooling
# is portable and does not depend on the caller's working directory.
sys.path.insert(0, os.path.dirname(os.path.abspath(__file__)))
from doe_paths import default_targets  # noqa: E402

SUMMARY_FILENAME = "summary.md"
RAW_FILENAME = "raw.txt"

_LICENSE_LEAK_RE = re.compile(
    r'You must properly|You may not|commercial purposes|build upon',
    re.IGNORECASE,
)
# Lines like "- CONTENTS" or "- CHAPTER" in the Section Outline
_BARE_CAPS_RE = re.compile(r'^- [A-Z]{4,}$', re.MULTILINE)
_ISBN_LINE_RE = re.compile(r'^- ISBN', re.MULTILINE | re.IGNORECASE)


def _find_summaries(targets):
    """Yield (directory name, summary path) for every summary under *targets*."""
    for target in targets:
        for root, dirs, files in os.walk(target):
            if SUMMARY_FILENAME in files:
                yield os.path.basename(root), os.path.join(root, SUMMARY_FILENAME)


def collect_issues(targets) -> list[str]:
    """Return one message per summary that leaks text it should have filtered."""
    issues = []
    for dirname, summary_path in _find_summaries(targets):
        with open(summary_path, "r", encoding="utf-8", errors="replace") as f:
            content = f.read()

        # Check 1: No CC license condition lines
        license_leaks = _LICENSE_LEAK_RE.findall(content)
        if license_leaks:
            issues.append(f"{dirname}: License text leaked: {license_leaks}")

        # Check 2: No CONTAINS/CONTENTS/CHAPTER as bare all-caps in Section Outline
        bare_caps = _BARE_CAPS_RE.findall(content)
        if bare_caps:
            issues.append(f"{dirname}: Bare all-caps headings in outline: {bare_caps}")

        # Check 3: No ISBN lines in section outline
        isbn = _ISBN_LINE_RE.findall(content)
        if isbn:
            issues.append(f"{dirname}: ISBN line in outline: {isbn}")

    return issues


def print_summary_sizes(targets) -> None:
    """Print each summary's size and its ratio to the raw text it condenses."""
    print("\n=== Summary sizes ===")
    for target in targets:
        for root, dirs, files in os.walk(target):
            if SUMMARY_FILENAME not in files:
                continue
            path = os.path.join(root, SUMMARY_FILENAME)
            size = os.path.getsize(path)
            raw_path = os.path.join(root, RAW_FILENAME)
            raw_size = os.path.getsize(raw_path) if os.path.exists(raw_path) else 0
            ratio = size / raw_size * 100 if raw_size > 0 else 0
            print(f"  {os.path.basename(root):55s} raw={raw_size:>10,}  "
                  f"sum={size:>6,}  ratio={ratio:.1f}%")


def main(argv=None) -> int:
    """Run the checks; returns the process exit code."""
    targets = list(argv) if argv else default_targets()

    missing = [t for t in targets if not os.path.isdir(t)]
    if missing:
        print("ERROR: target directory does not exist: " + ", ".join(missing),
              file=sys.stderr)
        return 2
    if not targets:
        print("ERROR: no source tree to scan (expected reference/ and "
              "archive/course/extracted/); pass one explicitly, e.g. "
              "python verify_summaries.py docs/extracted",
              file=sys.stderr)
        return 2

    summaries = list(_find_summaries(targets))
    if not summaries:
        print("ERROR: no summary.md found under "
              + ", ".join(targets) + " — nothing was verified",
              file=sys.stderr)
        return 2

    issues = collect_issues(targets)
    if issues:
        print("ISSUES FOUND:")
        for issue in issues:
            print(f"  - {issue}")
    else:
        print(f"ALL CLEAN: {len(summaries)} summaries checked — no license leaks, "
              "no bare all-caps headings, no ISBN lines.")

    print_summary_sizes(targets)
    return 1 if issues else 0


if __name__ == "__main__":
    sys.exit(main(sys.argv[1:]))
