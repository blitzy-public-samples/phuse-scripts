"""Full-precision qualification of WPCT-F.07.02 against SAS: ``python -m wpct qualify``.

This module is the strict checker of Agent Action Plan 0.6: it runs the production WPCT-F.07.02
driver once, in memory, and only then opens the SAS reference evidence, admits that evidence
(AAP 0.5.6-0.5.8), compares every in-scope quantity keyed, in both directions and bit for bit
(AAP 0.6.1-0.6.3), and issues exactly one verdict from the failure table of AAP 0.6.4. It also
renders the ``## WPCT-F.07.02 qualification`` report section (AAP 0.4.5, 0.7.3).

It is the shared component of AAP 0.8.4. ``reference/sas_capture/oda_driver.py`` (capture
acceptance and staging), ``tests/test_qualify.py``, the step-6 triage and the close-out call its
public functions, so none of them re-implements a check: the HEX16 decoder and its verified table,
ULP distance, ``COVERAGE_MAP``, ``REFERENCE_TABLES``, manifest, index and column-catalog
validation, the native seam :func:`_read_native`, the descriptor-walk reader, the git blob and
ancestry checks, the CSV checks, capture acceptance, redaction and consistent substitution, the
historical bridge, the triage recomputations and the triage writer.

Boundary (AAP 0.4.2, 0.8.3)
---------------------------
* SAS stays on the reference side. No production module imports this one, and this module never
  imports saspy or the ODA driver, opens no network connection, submits no SAS and starts no
  process but ``git``. :func:`run_python` runs the production entry point before any reference
  file is opened.
* Every file under ``--references`` and ``--external-evidence`` is opened read-only through
  :func:`read_contained`, hashed from the bytes then parsed, and never opened again after its
  check. Parsers that need a path receive private copies of verified bytes. Nothing is ever
  written into either store.
* No output carries a record key or a subject value of ``css_anadata`` or ``glm_input``: reasons
  about such cells name the quantity, the stratum, the field and the number of cells.
* ``RESIDUE_THRESHOLD_ULPS`` is fixed at 4 by the request. It is not a tolerance and is never read
  from a file; the tolerance result comes from ``compare.load_tolerances`` and
  ``compare.compare_program`` and never changes the verdict, nor the verdict it.

Documented departures from the single-source rules of AAP 0.4.3
--------------------------------------------------------------------
* The SAS-side intermediates are defined here in :data:`REFERENCE_TABLES`, not in
  ``wpct.schemas``: they are SAS capture shapes, not Python export shapes, and ``schemas.py``
  changes only for a step-6 root cause.
* The git blob SHA-256 and ancestry checks are implemented here: ``wpct.provenance`` has neither
  and may not change. Its :func:`~wpct.provenance.head_commit` still supplies the revision.
* Manifests, evidence indexes, HEX16 files, logs and the column catalog are read here, and
  ``.sas7bdat`` files only through :func:`_read_native`: ``wpct.xpt_reader`` covers XPT only.

Spec IDs: S02-MOD-01 (PROC SUMMARY statistics), S02-MOD-02 (PROC GLM ParameterEstimates),
S02-TRN-03 (analysis records) and S02-TRN-05 (merged p-values) are the SAS steps whose captured
values are compared. The module is POSIX only.
"""

from __future__ import annotations

import argparse
import contextlib
import csv
import dataclasses
import difflib
import errno
import hashlib
import io
import json
import logging
import math
import os
import re
import shutil
import stat
import subprocess
import sys
import tempfile
from collections import Counter
from collections.abc import Iterable, Iterator, Mapping, Sequence
from dataclasses import dataclass, field
from fractions import Fraction
from pathlib import Path
from types import MappingProxyType
from typing import Any, Literal, NamedTuple

import numpy as np
import pandas as pd

from wpct import compare, provenance, report, sas_reference, schemas, summary
from wpct.errors import AnalysisHalted, InputDataError, OutputPathError
from wpct.paths import (
    RepoPaths,
    check_write_destination,
    open_fixed_destination,
    vet_fixed_destination,
)
from wpct.programs import ProgramResult, wpct_f_07_02, wpct_f_07_07
from wpct.sas_semantics import is_char_missing, sas_sort

__all__ = [
    "BLOCKED",
    "COVERAGE_MAP",
    "DECODER_LABELS",
    "EVIDENCE_INDEX_COLUMNS",
    "EVIDENCE_RECORD_KEYS",
    "EXACT_PASS",
    "EXIT_BLOCKED",
    "EXIT_FAIL",
    "EXIT_PASS",
    "EXTERNAL_COLUMNS_COLUMNS",
    "FAIL_LOGIC",
    "FAIL_NUMERIC",
    "FINITE_PATTERNS",
    "LAUNCHER_MACROS",
    "LOADER_CSV_NAMES",
    "PROGRAM",
    "QUANTITY_CLASSES",
    "REASON_KINDS",
    "REDACTION_TOKENS",
    "REFERENCE_TABLES",
    "REQUIRED_EVIDENCE",
    "RESIDUE_PASS",
    "RESIDUE_THRESHOLD_ULPS",
    "STAGES",
    "STRATA",
    "TRIAGE_FINDINGS_COLUMNS",
    "Admission",
    "AdmittedEvidence",
    "BridgeResult",
    "Cardinality",
    "ColumnSpec",
    "CoverageEntry",
    "Criterion",
    "DecoderTable",
    "DifferingCell",
    "EvidenceBinding",
    "HexTable",
    "NativeColumn",
    "NativeTable",
    "PythonOutcome",
    "PythonRunFailure",
    "QualificationResult",
    "QuantityResult",
    "Reason",
    "ReferenceTable",
    "RunRecord",
    "Totals",
    "TriageFinding",
    "WarningClasses",
    "admit_references",
    "baseline_agreement",
    "blob_sha256",
    "build_decoder_table",
    "check_csv_bytes",
    "check_staged_diff",
    "classify",
    "classify_warnings",
    "completion_status",
    "compute_bridge",
    "consistent_substitution",
    "control_accepted",
    "control_agreement",
    "create_exclusive",
    "differing_cells",
    "error_lines",
    "float_bits",
    "glm_input_consistency",
    "is_ancestor",
    "is_tracked",
    "launcher_settings_diff",
    "list_contained",
    "listing_agreement",
    "main",
    "ordered_key",
    "parse_hex16",
    "parse_hex16_file",
    "pinned_cardinality",
    "program_records",
    "program_region",
    "read_contained",
    "read_run_record",
    "recompute_6a",
    "redact",
    "row_count_warnings",
    "run_python",
    "run_qualification",
    "scan_glm_tables",
    "scan_log_checkpoints",
    "show_head_report",
    "tolerance_result",
    "ulp_distance",
    "unified_diff",
    "validate_manifest",
    "validate_references",
    "validate_run_record",
    "verify_tracked_at_head",
    "walk_6b",
    "working_sha256",
    "write_qualification_report",
    "write_triage_outputs",
]

_LOG = logging.getLogger(__name__)

# --- Program, verdicts, exit codes and reasons ----------------------------------------------------

#: The one program this checker qualifies.
PROGRAM = schemas.PROGRAM_07_02

#: The project-approved residue bound, fixed by the request. It is not a tolerance: it is never
#: read from a file and it is printed beside every verdict.
RESIDUE_THRESHOLD_ULPS = 4

EXACT_PASS = "EXACT PASS"
RESIDUE_PASS = "RESIDUE PASS"
FAIL_LOGIC = "FAIL (logic)"
FAIL_NUMERIC = "FAIL (numeric)"
BLOCKED = "BLOCKED"

EXIT_PASS = 0
EXIT_FAIL = 1
EXIT_BLOCKED = 2

#: Kinds of a :class:`Reason` line: ``blocked`` for failure-table rows 0-5, ``logic`` for rows 6-9a,
#: ``numeric`` for row 10 and ``warning`` for a finding that changes no verdict.
REASON_KINDS = ("blocked", "logic", "numeric", "warning")

#: Failure-table rows in evaluation order (AAP 0.6.4); the first row a finding matches decides.
_ROW_ORDER = ("0", "1", "2", "3", "4", "5", "6", "7", "8", "9", "9a", "10", "11", "12", "13")
_ROW_VERDICTS: Mapping[str, tuple[str, int, str]] = MappingProxyType(
    {
        **{row: (BLOCKED, EXIT_BLOCKED, "blocked") for row in ("0", "1", "2", "3", "4", "5")},
        **{row: (FAIL_LOGIC, EXIT_FAIL, "logic") for row in ("6", "7", "8", "9", "9a")},
        "10": (FAIL_NUMERIC, EXIT_FAIL, "numeric"),
        "11": (RESIDUE_PASS, EXIT_PASS, "warning"),
        "12": (RESIDUE_PASS, EXIT_PASS, "warning"),
        "13": (EXACT_PASS, EXIT_PASS, "warning"),
    }
)
_ADMISSION_ROWS = frozenset({"0", "1", "2", "3", "4", "5"})


@dataclass(frozen=True)
class Reason:
    """One finding of a qualification run, printed as ``reason: <kind>: <text>``.

    ``row`` is the failure-table row the finding matches (``"5"``, ``"9a"``), or ``None`` for a
    warning, which changes no verdict. ``text`` never holds a field value or a record key of
    ``css_anadata`` or ``glm_input``.
    """

    kind: str
    text: str
    row: str | None = None

    def __post_init__(self) -> None:
        if self.kind not in REASON_KINDS:
            raise ValueError(f"Reason.kind must be one of {REASON_KINDS}, got {self.kind!r}")
        if self.row is not None and self.row not in _ROW_ORDER:
            raise ValueError(f"Reason.row must be a failure-table row, got {self.row!r}")
        if not isinstance(self.text, str) or not self.text:
            raise TypeError("Reason.text must be a non-empty string")


def _reason(row: str, text: str) -> Reason:
    """The reason of failure-table row ``row``, its kind taken from the row."""
    return Reason(_ROW_VERDICTS[row][2], text, row)


def _warning(text: str) -> Reason:
    return Reason("warning", text, None)


def _rows_of(reasons: Iterable[Reason]) -> set[str]:
    return {reason.row for reason in reasons if reason.row is not None}


# --- Strata and the pinned cardinality ------------------------------------------------------------

_LOG_MAP = sas_reference.LOG_CHECKPOINT_MAP[PROGRAM]


def _number_text(value: float) -> str:
    """An integral float as integer text (``815``), any other float in shortest form."""
    number = float(value)
    if math.isfinite(number) and number.is_integer():
        return str(int(number))
    return repr(number)


#: The two strata of the program, in SAS loop order, taken from the pinned ``CSS_NEXTTIMEPT``
#: checkpoints of the shipped log map [whitepapers/WPCT/outputs_sas/WPCT-F.07.02.log:803,1219].
STRATA: tuple[tuple[str, float], ...] = tuple(
    (spec.PARAMCD, float(spec.ATPTN))
    for spec in _LOG_MAP
    if spec.SAS_DATASET == "CSS_NEXTTIMEPT" and spec.PARAMCD is not None and spec.ATPTN is not None
)


def _stratum_label(paramcd: str, atptn: float) -> str:
    """``DIABP/815``: the stratum as the index, the findings and the reasons name it."""
    return f"{paramcd}/{_number_text(atptn)}"


_STRATUM_LABELS = tuple(_stratum_label(paramcd, atptn) for paramcd, atptn in STRATA)

#: Which pinned log checkpoints (name, occurrence) give each table's rows per stratum: the analysis
#: set, the per-stratum GLM and SUMMARY input, the merged statistics and the ParameterEstimates.
_PINNED_CHECKPOINTS: Mapping[str, tuple[tuple[str, int], ...]] = MappingProxyType(
    {
        "css_anadata": (("CSS_ANADATA", 1),),
        "glm_input": (("CSS_NEXTTIMEPT", 1), ("CSS_NEXTTIMEPT", 2)),
        "css_stats": (("CSS_STATS", 2), ("CSS_STATS", 4)),
        "parameter_estimates": (("CSS_PVALUES", 1), ("CSS_PVALUES", 3)),
    }
)


@dataclass(frozen=True)
class Cardinality:
    """Row counts read from the shipped 2016 log, never from a manifest (AAP 0.2.2).

    ``per_stratum`` maps a pinned name (``glm_input``, ``css_stats``, ``parameter_estimates``) to
    its rows per stratum label; ``css_anadata`` is the analysis-set total.
    """

    css_anadata: int
    per_stratum: Mapping[str, Mapping[str, int]] = field(hash=False)

    def total(self, name: str) -> int:
        """The total rows of ``name`` over both strata, or the analysis-set rows."""
        if name == "css_anadata":
            return self.css_anadata
        return sum(self.per_stratum[name].values())


_CARDINALITY_CACHE: dict[Path, Cardinality] = {}


def pinned_cardinality(paths: RepoPaths | None = None) -> Cardinality:
    """Parse the shipped WPCT-F.07.02 log at its pinned lines and return the row counts.

    The counts come from ``sas_reference.parse_log_checkpoints`` of
    ``whitepapers/WPCT/outputs_sas/WPCT-F.07.02.log``: CSS_ANADATA#1 (3,548), CSS_NEXTTIMEPT#1 and
    #2 (1,774 each), CSS_STATS#2 and #4 (30 each) and CSS_PVALUES#1 and #3 (5 each).

    Raises:
        InputDataError: The log cannot be read, or a pinned line does not name its dataset.
    """
    paths = RepoPaths.checkout() if paths is None else paths
    log_path = paths.log_file(PROGRAM)
    cached = _CARDINALITY_CACHE.get(log_path)
    if cached is not None:
        return cached
    checkpoints = sas_reference.parse_log_checkpoints(log_path, _LOG_MAP)
    counts: dict[tuple[str, int], sas_reference.SasCheckpoint] = {
        (point.spec.SAS_DATASET, point.spec.OCCURRENCE): point for point in checkpoints
    }
    per_stratum: dict[str, dict[str, int]] = {}
    css_anadata = 0
    for name, entries in _PINNED_CHECKPOINTS.items():
        for entry in entries:
            point = counts.get(entry)
            if point is None or not point.ok or point.NOBS is None:
                raise InputDataError(
                    f"{PROGRAM}: the pinned log checkpoint {entry[0]}#{entry[1]} cannot be read "
                    "from the shipped log"
                )
            if name == "css_anadata":
                css_anadata = point.NOBS
                continue
            label = _stratum_label(point.spec.PARAMCD, float(point.spec.ATPTN))
            per_stratum.setdefault(name, {})[label] = point.NOBS
    cardinality = Cardinality(
        css_anadata=css_anadata,
        per_stratum=MappingProxyType(
            {name: MappingProxyType(rows) for name, rows in per_stratum.items()}
        ),
    )
    _CARDINALITY_CACHE[log_path] = cardinality
    return cardinality


# --- Result records -------------------------------------------------------------------------------


@dataclass(frozen=True)
class PythonRunFailure:
    """The production run did not return its datasets (failure-table row 6).

    ``kind`` is ``"halted"`` for ``AnalysisHalted`` and ``"error"`` for any other exception;
    ``message`` is redacted (:func:`redact`). It is a result record, not an exception.
    """

    kind: Literal["halted", "error"]
    message: str

    def __post_init__(self) -> None:
        if self.kind not in ("halted", "error"):
            raise ValueError(
                f"PythonRunFailure.kind must be 'halted' or 'error', got {self.kind!r}"
            )


#: The in-memory Python side of a qualification: the three WPCT-F.07.02 frames keyed by export
#: name, or the failure of the run.
PythonOutcome = Mapping[str, pd.DataFrame] | PythonRunFailure

#: The production frames the comparison reads, keyed as ``ProgramResult.datasets`` keys them.
_PYTHON_TABLES = ("css_anadata", "css_stats", "parameter_estimates")


@dataclass(frozen=True)
class QuantityResult:
    """The exactness statistics of one coverage-map entry (AAP 0.6.2).

    ``bit_identical`` over ``finite_matched`` is the share of matched finite numeric cells whose
    patterns are equal. ``max_ulp``, ``max_abs`` and ``max_rel`` are ``None`` when undefined, and
    always for the discrete entries #1, #3, #4 and #13, which report counts only.
    ``first_key_value`` and ``first_differing_value`` are ``(key text, decoded SAS value, HEX16)``
    at the first key in key order and at the first differing key, for aggregate entries only.
    """

    quantity_id: str
    report_id: str
    evaluated: bool
    not_evaluated_reason: str | None
    expected: int
    matched: int = 0
    differing: int = 0
    bit_identical: int = 0
    finite_matched: int = 0
    max_ulp: int | None = None
    max_abs: float | None = None
    max_rel: float | None = None
    matched_missing: int = 0
    first_key_value: tuple[str, str, str | None] | None = None
    first_differing_value: tuple[str, str, str | None] | None = None


@dataclass(frozen=True)
class Totals:
    """The sums over the 14 quantities; ``max_ulp`` is the maximum over all of them."""

    expected: int
    matched: int
    differing: int
    matched_missing: int
    max_ulp: int | None


@dataclass(frozen=True)
class Criterion:
    """One success criterion of AAP 0.7.1.

    ``status`` is ``"met"``, ``"not met"`` or ``"not recorded"``; ``source`` is ``"computed"``
    (derived from the admitted evidence) or ``"recorded"`` (taken from the validated run record).
    """

    name: str
    status: str
    source: str
    detail: str


@dataclass(frozen=True)
class BridgeResult:
    """The historical bridge to the 2016 log counts and listing cells (AAP 0.6.6).

    ``status`` is ``"match"`` only at 15 of 15 log counts and 46 of 46 listing cells;
    ``mismatches`` holds ``log:<SAS_DATASET>#<OCCURRENCE>`` and
    ``lst:<PARAMCD>/<ATPTN>/<parameter>/<FIELD>`` identifiers, which carry no subject identifier.
    """

    status: str
    log_counts_matched: int
    listing_cells_matched: int
    mismatches: tuple[str, ...]

    def as_manifest(self) -> dict[str, Any]:
        """The manifest ``bridge`` object of this result."""
        return {
            "status": self.status,
            "log_counts_matched": self.log_counts_matched,
            "listing_cells_matched": self.listing_cells_matched,
            "mismatches": list(self.mismatches),
        }


@dataclass(frozen=True)
class TriageFinding:
    """One ``triage_findings.csv`` row: a distinct (quantity, stratum, stage, outcome) (AAP 0.6.5).

    ``detail`` and ``cause`` are sanitized: no record key and no subject value.
    """

    quantity_id: str
    paramcd: str
    atptn: str
    stage: int
    outcome: str
    cause: str
    revision: str
    fix_commit: str
    attempts: int
    ulp_max: int | None
    cells: int
    detail: str

    def as_row(self) -> dict[str, str]:
        """The CSV row of this finding, keyed by :data:`TRIAGE_FINDINGS_COLUMNS`."""
        return {
            "quantity_id": self.quantity_id,
            "paramcd": self.paramcd,
            "atptn": self.atptn,
            "stage": str(self.stage),
            "outcome": self.outcome,
            "cause": self.cause,
            "revision": self.revision,
            "fix_commit": self.fix_commit,
            "attempts": str(self.attempts),
            "ulp_max": "" if self.ulp_max is None else str(self.ulp_max),
            "cells": str(self.cells),
            "detail": self.detail,
        }


@dataclass(frozen=True)
class DifferingCell:
    """One numeric cell whose SAS and Python patterns differ, as triage receives it.

    ``key`` maps the entry's key columns to their values for an aggregate entry; it is ``None``
    for a subject-level cell (entry #2), whose key is never exposed.
    """

    quantity_id: str
    field: str
    stratum: str
    key: Mapping[str, object] | None
    sas_pattern: int
    python_pattern: int
    ulp: int


@dataclass(frozen=True)
class WarningClasses:
    """The WARNING lines of a capture, sorted into the classes of AAP 0.5.6.

    ``expected`` holds the format read-back warnings and the program warnings the control shows
    at the same position; ``rejecting`` the row-count warnings; ``unexpected`` every other
    warning, which is listed but does not reject on its own.
    """

    expected: tuple[str, ...]
    unexpected: tuple[str, ...]
    rejecting: tuple[str, ...]


@dataclass(frozen=True)
class SubjectEvidence:
    """What the report may say about the external ``css_anadata``: role, digest and counts only."""

    role: str
    sha256: str
    rows: int
    strata_rows: tuple[tuple[str, int], ...]
    status: str


@dataclass(frozen=True)
class QualificationResult:
    """The outcome of one qualification: one verdict and everything the outputs render.

    ``row`` is the failure-table row that decided the verdict. ``references_label`` is the
    ``--references`` path as given, or ``"none admitted"``. ``release`` is
    ``(sysvlong, sas_stat_release)`` when the manifest was valid. ``tolerance_result`` is the
    07.02 PASS, FAIL and NOT COMPARED counts, when the caller supplies them; it never changes the
    verdict. ``loader_csvs`` holds the verified bytes of the two loader CSVs of admitted references.
    ``run_record_problem`` says why the run record holds a subject value of the admitted store;
    ``--report`` then exits 2 without writing.
    """

    verdict: str
    exit_code: int
    row: str
    reasons: tuple[Reason, ...]
    quantities: tuple[QuantityResult, ...]
    totals: Totals
    release: tuple[str, str] | None
    bridge: BridgeResult | None
    references_label: str
    tolerance_result: Mapping[str, int] | None
    criteria: tuple[Criterion, ...]
    manifest_sha256: str | None = None
    committed_files: tuple[tuple[str, str], ...] = ()
    external_files: tuple[tuple[str, str], ...] = ()
    subject_evidence: SubjectEvidence | None = None
    warnings_expected: tuple[str, ...] = ()
    warnings_unexpected: tuple[str, ...] = ()
    findings: tuple[TriageFinding, ...] = ()
    capture_revision: str | None = None
    python_failure: PythonRunFailure | None = None
    run_record_problem: str | None = None
    loader_csvs: Mapping[str, bytes] | None = field(
        default=None, repr=False, compare=False, hash=False
    )

    @property
    def admitted(self) -> bool:
        """Whether the references were admitted: no reason of failure-table rows 0-5."""
        return not (_rows_of(self.reasons) & _ADMISSION_ROWS)


# --- Coverage map (AAP 0.2.2) ---------------------------------------------------------------------

_SPEC_ANADATA = schemas.export_spec(PROGRAM, "css_anadata")
_SPEC_STATS = schemas.export_spec(PROGRAM, "css_stats")
_SPEC_PE = schemas.export_spec(PROGRAM, "parameter_estimates")

_PROGRAM_SAS = f"whitepapers/WPCT/{PROGRAM}.sas"
_SUMMARY_PRODUCER = (
    f"PROC SUMMARY [{_PROGRAM_SAS}:258-263], statistics at 261-262, captured after the merge at "
    "302-305"
)
_SUMMARY_PYTHON = (
    "summary.proc_summary [python/wpct/wpct/summary.py:133-205]: each BY group's sorted "
    "non-missing CHG values to _group_statistics [python/wpct/wpct/summary.py:94-111]"
)
_ANADATA_PYTHON = (
    "selection.subset_param_timepoints, abbreviate_treatment, keep_variables, flag_filter, "
    "exclude_visit [python/wpct/wpct/programs/wpct_f_07_02.py:421-433]"
)


@dataclass(frozen=True)
class CoverageEntry:
    """One of the 14 WPCT-F.07.02 NOT COMPARED quantities and how it is closed (AAP 0.2.2).

    ``report_id`` equals the Quantity text of the report's Not compared row character for
    character; ``quantity_id`` is the ASCII slug ``triage_findings.csv`` uses. ``fields`` are the
    Python columns compared and ``sas_fields`` their SAS counterparts. ``table`` is the Python
    frame, ``key`` its matching key. ``discrete`` entries report counts only; ``subject`` entries
    have their SAS values only in the external store.
    """

    number: int
    quantity_id: str
    report_id: str
    table: str
    fields: tuple[str, ...]
    sas_fields: tuple[str, ...]
    key: tuple[str, ...]
    discrete: bool
    subject: bool
    sas_producer: str
    sas_source: str
    strata_rows: str
    python_producer: str


def _coverage_map() -> tuple[CoverageEntry, ...]:
    """Build the 14 entries from the export specs, so the report IDs follow ``wpct.schemas``.

    The Quantity texts use the wording ``compare.not_compared_rows`` gives the missing-export rows
    [python/wpct/reports/equivalence_report.md:387-400].
    """
    anadata, stats, pe = _SPEC_ANADATA, _SPEC_STATS, _SPEC_PE
    anadata_source = "external css_anadata HEX16 with its native pair"
    stats_source = "committed css_stats HEX16"
    entries = [
        CoverageEntry(
            1,
            "css_anadata.categorical",
            f"{anadata.name}: record-level set and categorical fields "
            f"({' '.join(anadata.categorical)})",
            "css_anadata",
            anadata.categorical,
            anadata.categorical,
            anadata.key,
            True,
            True,
            f"DATA css_anadata [{_PROGRAM_SAS}:162-168], from advs_sub [{_PROGRAM_SAS}:90-103]",
            anadata_source,
            "3,548 records; 1,774 per PARAMCD/ATPTN stratum",
            _ANADATA_PYTHON,
        ),
        CoverageEntry(
            2,
            "css_anadata.numeric",
            f"{anadata.name}: record-level numeric values ({' '.join(anadata.record_numeric)})",
            "css_anadata",
            anadata.record_numeric,
            anadata.record_numeric,
            anadata.key,
            False,
            True,
            f"DATA css_anadata [{_PROGRAM_SAS}:162-168], from advs_sub [{_PROGRAM_SAS}:90-103]",
            anadata_source,
            "3,548 × 2 cells",
            f"{_ANADATA_PYTHON}; values from xpt_reader.read_xpt",
        ),
        CoverageEntry(
            3,
            "css_anadata.counts",
            f"{anadata.name}: per-stratum record counts ({' × '.join(anadata.count_strata)})",
            "css_anadata",
            ("_FREQ_",),
            ("_FREQ_",),
            anadata.count_strata,
            True,
            False,
            f"BY groups of PROC SUMMARY [{_PROGRAM_SAS}:258-263]",
            "committed summary_sums._FREQ_; also counted from the external css_anadata",
            "60 strata",
            "per-stratum counts of the in-memory css_anadata",
        ),
    ]
    for number, statistic in enumerate((*stats.count_fields, *stats.summary_fields), start=4):
        python = _SUMMARY_PYTHON
        if statistic in ("median", "q1", "q3"):
            python += "; sas_quantile_def5 [python/wpct/wpct/summary.py:49]"
        entries.append(
            CoverageEntry(
                number,
                f"css_stats.{statistic}",
                f"{stats.name}: PROC SUMMARY statistic {statistic}",
                "css_stats",
                (statistic,),
                (statistic,),
                stats.key,
                statistic in stats.count_fields,
                False,
                _SUMMARY_PRODUCER,
                stats_source,
                "60 rows, 60 cells",
                python,
            )
        )
    for p_field in stats.p_value_fields:
        entries.append(
            CoverageEntry(
                len(entries) + 1,
                f"css_stats.{p_field}",
                f"{stats.name}: merged {p_field} at full precision",
                "css_stats",
                (p_field,),
                (p_field,),
                stats.key,
                False,
                False,
                f"DATA &css_pval_ds [{_PROGRAM_SAS}:289-296], sort at 298-300, merge at 302-305",
                stats_source,
                "60 cells, 4 non-missing (AVISITN 99 × TRTPN 54, 81 × 2 strata)",
                "_merge_pvalues [python/wpct/wpct/programs/wpct_f_07_02.py:311]",
            )
        )
    entries.append(
        CoverageEntry(
            len(entries) + 1,
            "css_stats.rows",
            f"{stats.name}: statistics rows and categorical fields ({' '.join(stats.categorical)})",
            "css_stats",
            stats.categorical,
            stats.categorical,
            stats.key,
            True,
            False,
            f"BY statement [{_PROGRAM_SAS}:259]",
            stats_source,
            "60 rows, 120 categorical cells",
            "summary.proc_summary",
        )
    )
    glm_fields = (*pe.glm_fields, *pe.p_value_fields)
    entries.append(
        CoverageEntry(
            len(entries) + 1,
            "parameter_estimates.values",
            f"{pe.name}: full-precision GLM values ({' '.join(glm_fields)})",
            "parameter_estimates",
            glm_fields,
            schemas.SAS_PARAMETER_ESTIMATE_COLUMNS[1:],
            pe.key,
            False,
            False,
            f"PROC GLM [{_PROGRAM_SAS}:276-280], ODS OUTPUT at 274",
            "committed parameter_estimates HEX16",
            "5 rows per stratum, 10 rows; 40 value cells",
            "model.glm_solution [python/wpct/wpct/model.py:113]",
        )
    )
    if [entry.number for entry in entries] != list(range(1, 15)):
        raise ValueError(
            "COVERAGE_MAP must hold exactly the 14 WPCT-F.07.02 entries, numbered 1-14"
        )
    return tuple(entries)


#: The 14 WPCT-F.07.02 NOT COMPARED quantities, numbered as in the RUNBOOK (AAP 0.2.2).
COVERAGE_MAP: tuple[CoverageEntry, ...] = _coverage_map()
_ENTRY_BY_ID: Mapping[str, CoverageEntry] = MappingProxyType(
    {entry.quantity_id: entry for entry in COVERAGE_MAP}
)


# --- SAS-side tables, evidence bindings and file schemas (AAP 0.2.6, 0.5.4, 0.5.8) ----------------

_NUMERIC_CODES = (schemas.NUM, schemas.INT, schemas.NULLABLE_INT)


@dataclass(frozen=True)
class ColumnSpec:
    """One SAS column: its name and SAS type, ``"num"`` or ``"char"``."""

    name: str
    type: str

    def __post_init__(self) -> None:
        if self.type not in ("num", "char"):
            raise ValueError(f"ColumnSpec.type must be 'num' or 'char', got {self.type!r}")


@dataclass(frozen=True)
class ReferenceTable:
    """The shape of one captured SAS table (AAP 0.5.4).

    ``key`` is the file key, the key columns the HEX16 file leads with; the ParameterEstimates
    tables (``parameter_key``) are matched on ``PARAMCD ATPTN EFFECT LEVEL``, with ``EFFECT`` and
    ``LEVEL`` split from ``Parameter``. Rows come from the shipped log through ``pinned`` (a
    :data:`_PINNED_CHECKPOINTS` name) or from the planning value ``rows_per_stratum``; a table
    without ``stratum_columns`` holds ``total_rows`` rows. ``extra_numeric`` tables (``XPX``,
    ``InvXPX``) add one numeric column per design column and the response, as many as their rows
    per stratum. The ODS shapes are planning values from the SAS documentation, verified at
    acceptance (AAP 0.2.5); the ``glm_nobs`` columns are those observed on a SAS session.
    """

    name: str
    key: tuple[str, ...]
    columns: tuple[ColumnSpec, ...]
    stratum_columns: tuple[str, ...]
    rows_per_stratum: int | None
    total_rows: int | None
    committed: bool
    pinned: str | None = None
    extra_numeric: bool = False
    parameter_key: bool = False

    def column_type(self, name: str) -> str | None:
        """The SAS type of column ``name`` (matched ignoring case), or ``None`` when unknown."""
        for column in self.columns:
            if column.name.upper() == name.upper():
                return column.type
        return None

    def expected_rows(self, cardinality: Cardinality, stratum: str | None = None) -> int:
        """Rows expected in one file of this table: one stratum's for ``glm_input``, else all."""
        if self.pinned is not None:
            if self.name == "glm_input":
                if stratum is None:
                    raise ValueError("glm_input rows are counted per stratum")
                return cardinality.per_stratum["glm_input"][stratum]
            return cardinality.total(self.pinned)
        if self.total_rows is not None:
            return self.total_rows
        return int(self.rows_per_stratum or 0) * len(STRATA)

    def rows_in_stratum(self, cardinality: Cardinality, stratum: str) -> int:
        """Rows expected in ``stratum`` of a table carrying stratum columns."""
        if self.pinned == "css_anadata":
            return cardinality.per_stratum["glm_input"][stratum]
        if self.pinned is not None:
            return cardinality.per_stratum[self.pinned][stratum]
        return int(self.rows_per_stratum or 0)


def _columns(names: str, numeric: str) -> tuple[ColumnSpec, ...]:
    """Column specs from a blank-separated list; the names in ``numeric`` are ``num``."""
    numeric_names = set(numeric.split())
    return tuple(
        ColumnSpec(name, "num" if name in numeric_names else "char") for name in names.split()
    )


def _spec_columns(spec: schemas.ExportSpec, extra: str = "", extra_numeric: str = "") -> tuple:
    """The SAS columns of an export spec, every Python numeric code stored as a SAS ``num``."""
    columns = tuple(
        ColumnSpec(name, "num" if spec.column_types[name] in _NUMERIC_CODES else "char")
        for name in spec.columns
    )
    return columns + _columns(extra, extra_numeric)


_PE_SAS_COLUMNS = "PARAMCD ATPTN Dependent Parameter Estimate Biased StdErr tValue Probt"
_PE_SAS_NUMERIC = "ATPTN Estimate Biased StdErr tValue Probt"
_STRATUM = ("PARAMCD", "ATPTN")


def _reference_tables() -> Mapping[str, ReferenceTable]:
    tables = (
        ReferenceTable(
            "css_stats",
            _SPEC_STATS.key,
            _spec_columns(_SPEC_STATS),
            _STRATUM,
            None,
            None,
            True,
            pinned="css_stats",
        ),
        ReferenceTable(
            "parameter_estimates",
            ("PARAMCD", "ATPTN", "Parameter"),
            _columns(_PE_SAS_COLUMNS, _PE_SAS_NUMERIC),
            _STRATUM,
            None,
            None,
            True,
            pinned="parameter_estimates",
            parameter_key=True,
        ),
        ReferenceTable(
            "summary_sums",
            ("PARAMCD", "ATPTN", "AVISITN", "TRTPN"),
            _columns(
                "PARAMCD ATPTN AVISITN TRTPN AVISIT trtp_short _TYPE_ _FREQ_ sum css uss",
                "ATPTN AVISITN TRTPN _TYPE_ _FREQ_ sum css uss",
            ),
            _STRATUM,
            None,
            None,
            True,
            pinned="css_stats",
        ),
        ReferenceTable(
            "glm_overallanova",
            ("PARAMCD", "ATPTN", "Source"),
            _columns(
                "PARAMCD ATPTN Dependent Source DF SS MS FValue ProbF",
                "ATPTN DF SS MS FValue ProbF",
            ),
            _STRATUM,
            3,
            None,
            True,
        ),
        ReferenceTable(
            "glm_fitstatistics",
            ("PARAMCD", "ATPTN"),
            _columns(
                "PARAMCD ATPTN Dependent RSquare CV RootMSE DepMean",
                "ATPTN RSquare CV RootMSE DepMean",
            ),
            _STRATUM,
            1,
            None,
            True,
        ),
        ReferenceTable(
            "glm_modelanova",
            ("PARAMCD", "ATPTN", "HypothesisType", "Source"),
            _columns(
                "PARAMCD ATPTN Dependent HypothesisType Source DF SS MS FValue ProbF",
                "ATPTN HypothesisType DF SS MS FValue ProbF",
            ),
            _STRATUM,
            4,
            None,
            True,
        ),
        ReferenceTable(
            "glm_classlevels",
            ("PARAMCD", "ATPTN", "Class"),
            _columns("PARAMCD ATPTN Class Levels Values", "ATPTN Levels"),
            _STRATUM,
            1,
            None,
            True,
        ),
        ReferenceTable(
            "glm_nobs",
            ("PARAMCD", "ATPTN", "Label"),
            # The NObs columns from Label to DependentVariables are the table PROC GLM writes as
            # observed on SAS 9.4M9 (9.04.01M9P060525) with SAS/STAT 15.4; the planning values
            # from the procedure documentation lacked all but Label and N.
            _columns(
                "PARAMCD ATPTN Label N NObsUsed NObsRead SumFreqsUsed SumFreqsRead Label1 nvalue1 "
                "DependentVariables WPCT_WHERE WPCT_CLASS WPCT_MODEL",
                "ATPTN N NObsUsed NObsRead SumFreqsUsed SumFreqsRead nvalue1",
            ),
            _STRATUM,
            2,
            None,
            True,
        ),
        ReferenceTable(
            "glm_replica_estimates",
            ("PARAMCD", "ATPTN", "Parameter"),
            _columns(_PE_SAS_COLUMNS, _PE_SAS_NUMERIC),
            _STRATUM,
            None,
            None,
            True,
            pinned="parameter_estimates",
            parameter_key=True,
        ),
        ReferenceTable(
            "glm_xpx",
            ("PARAMCD", "ATPTN", "Parameter"),
            _columns("PARAMCD ATPTN Parameter", "ATPTN"),
            _STRATUM,
            6,
            None,
            True,
            extra_numeric=True,
        ),
        ReferenceTable(
            "glm_invxpx",
            ("PARAMCD", "ATPTN", "Parameter"),
            _columns("PARAMCD ATPTN Parameter", "ATPTN"),
            _STRATUM,
            6,
            None,
            True,
            extra_numeric=True,
        ),
        ReferenceTable(
            "decoder_check", ("LABEL",), _columns("LABEL VALUE", "VALUE"), (), None, 33, True
        ),
        ReferenceTable(
            "css_anadata",
            _SPEC_ANADATA.key,
            _spec_columns(_SPEC_ANADATA),
            (),
            None,
            None,
            False,
            pinned="css_anadata",
        ),
        ReferenceTable(
            "glm_input",
            _SPEC_ANADATA.key,
            _spec_columns(_SPEC_ANADATA, "_WPCT_SEQ", "_WPCT_SEQ"),
            (),
            None,
            None,
            False,
            pinned="glm_input",
        ),
    )
    return MappingProxyType({table.name: table for table in tables})


#: Every captured SAS table, keyed by name; ``glm_input`` stands for each per-stratum table
#: ``glm_input_<PARAMCD>_<ATPTN>``.
REFERENCE_TABLES: Mapping[str, ReferenceTable] = _reference_tables()

#: The 12 aggregate tables committed in native, CSV and HEX16 form.
_COMMITTED_TABLES = (
    "css_stats",
    "parameter_estimates",
    "summary_sums",
    "glm_overallanova",
    "glm_fitstatistics",
    "glm_modelanova",
    "glm_classlevels",
    "glm_nobs",
    "glm_replica_estimates",
    "glm_xpx",
    "glm_invxpx",
    "decoder_check",
)
_TABLE_FORMATS = ("sas7bdat", "csv", "hex16")
_FORMATS = ("sas7bdat", "csv", "hex16", "text", "json")
_RUNS = ("final", "control", "baseline")


def _glm_input_table(paramcd: str, atptn: float) -> str:
    """``glm_input_DIABP_815``: the per-stratum GLM and SUMMARY input table name."""
    return f"glm_input_{paramcd}_{_number_text(atptn)}"


class EvidenceBinding(NamedTuple):
    """One required evidence-index binding (AAP 0.2.6).

    ``condition`` is ``"always"``, ``"evidence"`` (required, both together, when the manifest
    has an ``evidence`` entry) or ``"baseline"`` (all or none: required when any baseline row is
    bound or the validated run record's gate decided ``capture``). A committed ``text`` binding
    also needs its raw copy at ``<external>/raw/<basename>``.
    """

    run: str
    role: str
    table: str
    format: str
    stratum: str
    committed: bool
    condition: str

    @property
    def identity(self) -> tuple[str, str, str, str, str]:
        """The uniqueness key of an index row: ``(run, role, table, format, stratum)``."""
        return (self.run, self.role, self.table, self.format, self.stratum)


def _required_evidence() -> tuple[EvidenceBinding, ...]:
    bindings: list[EvidenceBinding] = []
    for table in _COMMITTED_TABLES:
        for file_format in _TABLE_FORMATS:
            bindings.append(EvidenceBinding("final", table, table, file_format, "", True, "always"))
    for file_format in _TABLE_FORMATS:
        bindings.append(
            EvidenceBinding("final", "css_anadata", "css_anadata", file_format, "", False, "always")
        )
    for (paramcd, atptn), label in zip(STRATA, _STRATUM_LABELS, strict=True):
        for file_format in ("sas7bdat", "hex16"):
            bindings.append(
                EvidenceBinding(
                    "final",
                    "glm_input",
                    _glm_input_table(paramcd, atptn),
                    file_format,
                    label,
                    False,
                    "always",
                )
            )
    for role in (
        "session_log",
        "program_log",
        "program_listing",
        "hex16_log",
        "staged_diff",
        "launcher_settings_diff",
        "launcher_instrumentation_diff",
    ):
        bindings.append(EvidenceBinding("final", role, "", "text", "", True, "always"))
    bindings.append(EvidenceBinding("final", "launcher_uploaded", "", "text", "", False, "always"))
    bindings.append(EvidenceBinding("final", "external_columns", "", "csv", "", True, "always"))
    bindings.append(EvidenceBinding("final", "triage_findings", "", "csv", "", True, "evidence"))
    bindings.append(
        EvidenceBinding("final", "recomputation_evidence", "", "json", "", True, "evidence")
    )
    for role in ("control_session_log", "control_program_log", "control_listing"):
        bindings.append(EvidenceBinding("control", role, "", "text", "", True, "always"))
    bindings.append(
        EvidenceBinding("control", "control_staged_diff", "", "text", "", True, "always")
    )
    for role in ("baseline_session_log", "baseline_program_log", "baseline_listing"):
        bindings.append(EvidenceBinding("baseline", role, "", "text", "", True, "baseline"))
    for table in ("css_stats", "parameter_estimates"):
        bindings.append(EvidenceBinding("baseline", table, table, "hex16", "", True, "baseline"))
    bindings.append(
        EvidenceBinding("baseline", "css_anadata", "css_anadata", "hex16", "", False, "baseline")
    )
    return tuple(bindings)


#: Every evidence-index binding of AAP 0.2.6. Files are selected through these bindings, never by
#: file name; only :data:`LOADER_CSV_NAMES` are fixed.
REQUIRED_EVIDENCE: tuple[EvidenceBinding, ...] = _required_evidence()
_BINDING_BY_IDENTITY: Mapping[tuple[str, str, str, str, str], EvidenceBinding] = MappingProxyType(
    {binding.identity: binding for binding in REQUIRED_EVIDENCE}
)

#: The two names ``reproduce --sas-exports`` opens at the top level of the golden folder.
LOADER_CSV_NAMES = (f"{PROGRAM}_css_stats.csv", f"{PROGRAM}_parameter_estimates.csv")
_LOADER_TABLES = ("css_stats", "parameter_estimates")

EVIDENCE_INDEX_COLUMNS = (
    "role",
    "run",
    "attempt_id",
    "table",
    "format",
    "stratum",
    "path",
    "bytes",
    "sha256",
    "raw_sha256",
    "rows",
    "committed",
    "subject_scan",
)
_INDEX_KEYS = ("role", "run", "table", "format", "stratum")
EXTERNAL_COLUMNS_COLUMNS = ("role", "run", "table", "stratum", "column", "type", "length")
TRIAGE_FINDINGS_COLUMNS = (
    "quantity_id",
    "paramcd",
    "atptn",
    "stage",
    "outcome",
    "cause",
    "revision",
    "fix_commit",
    "attempts",
    "ulp_max",
    "cells",
    "detail",
)
_OUTCOMES = ("logic", "residue", "numeric", "gap", "none")

#: The keys of one ``recomputation_evidence.json`` record, held once. ``key`` maps the entry's key
#: columns to their values; ``stage`` is an int 1-7, required for ``walk_6b``;
#: ``recomputed_from_sas_values_bit_identical`` must be true for ``recompute_6a``.
EVIDENCE_RECORD_KEYS = (
    "quantity_id",
    "field",
    "key",
    "method",
    "stage",
    "ulp_distance",
    "stage_inputs_bit_identical",
    "recomputed_from_sas_values_bit_identical",
)
_METHODS = ("recompute_6a", "walk_6b")

#: The seven stages of the 6b walk (AAP 0.6.5).
STAGES: Mapping[int, str] = MappingProxyType(
    {
        1: "input selection and record order",
        2: "derived variables",
        3: "group membership and strata",
        4: "PROC SUMMARY sums and statistics",
        5: "GLM input data, design matrix, CLASS level order and aliasing",
        6: "parameter estimates, SE and t",
        7: "merged p-values",
    }
)

#: The quantity classes of the fix cap (AAP 0.6.5), by compared Python field: at most three fix
#: attempts per class. The minimum and maximum are order statistics and fall with the quantiles;
#: every count, code, label and flag is a discrete field.
QUANTITY_CLASSES: Mapping[str, str] = MappingProxyType(
    {
        "mean": "mean",
        "std": "standard deviation",
        "median": "quantiles",
        "q1": "quantiles",
        "q3": "quantiles",
        "datamin": "quantiles",
        "datamax": "quantiles",
        "ESTIMATE": "GLM estimates/SE/t",
        "STDERR": "GLM estimates/SE/t",
        "TVALUE": "GLM estimates/SE/t",
        "PROBT": "p-values",
        "pval": "merged p-values",
        **dict.fromkeys(
            (
                *_SPEC_ANADATA.categorical,
                "_FREQ_",
                *_SPEC_STATS.count_fields,
                *_SPEC_STATS.categorical,
                "Parameter",
                "ALIASED",
            ),
            "discrete fields",
        ),
    }
)

#: The stage whose arithmetic produces each numeric field: the last stage the 6b walk checks.
_FIELD_STAGE: Mapping[str, int] = MappingProxyType(
    {
        "BASE": 2,
        "CHG": 2,
        **dict.fromkeys(schemas.STATISTICS, 4),
        "ESTIMATE": 6,
        "STDERR": 6,
        "TVALUE": 6,
        "PROBT": 6,
        "pval": 7,
    }
)

#: The last stage the 6b walk checks for a differing count, code, label or flag, by quantity: the
#: stage that derives it (record fields at 2, BY-group counts and BY labels at 3, SUMMARY's N at
#: 4, the GLM labels and aliasing at 5). A numeric field that differs in missingness or
#: finiteness uses its own stage from :data:`_FIELD_STAGE`.
_LOGIC_STAGE: Mapping[str, int] = MappingProxyType(
    {
        "css_anadata.categorical": 2,
        "css_anadata.counts": 3,
        "css_stats.rows": 3,
        "css_stats.n": 4,
        "parameter_estimates.values": 5,
    }
)

#: The 15 repository macros the launcher preflights [WPCT-F.07.02_capture.sas:610-614]; the
#: manifest's ``inputs.macros`` maps each name to the SHA-256 of
#: ``whitepapers/utilities/<name>.sas``.
LAUNCHER_MACROS = (
    "util_access_test_data",
    "util_delete_dsets",
    "assert_depend",
    "assert_continue",
    "assert_dset_exist",
    "assert_var_exist",
    "assert_macro_exist",
    "util_resolve_sasautos",
    "util_labels_from_var",
    "util_count_unique_values",
    "util_get_var_min_max",
    "util_value_format",
    "util_boxplot_block_ranges",
    "util_proc_template",
    "util_axis_order",
)
_MACRO_INPUTS: Mapping[str, str] = MappingProxyType(
    {
        name: path
        for name in LAUNCHER_MACROS
        for path in provenance.READ_ONLY_INPUTS
        if path == f"whitepapers/utilities/{name}.sas"
    }
)
_PROGRAM_INPUT = next(path for path in provenance.READ_ONLY_INPUTS if path == _PROGRAM_SAS)
_LAUNCHER_RELATIVE = "python/wpct/reference/sas_capture/WPCT-F.07.02_capture.sas"
_RUNBOOK_RELATIVE = "python/wpct/reference/sas_capture/RUNBOOK.md"
_REPORT_RELATIVE = "python/wpct/reports/equivalence_report.md"
if len(_MACRO_INPUTS) != len(LAUNCHER_MACROS):
    raise ValueError("every launcher macro must be a read-only input of wpct.provenance")


# --- Contained reads, private copies and exclusive writes (AAP 0.4.3, 0.6.4) ---------------------

_DIRECTORY_FLAGS = os.O_RDONLY | os.O_DIRECTORY | os.O_NOFOLLOW | os.O_CLOEXEC
_READ_FLAGS = os.O_RDONLY | os.O_NOFOLLOW | os.O_NONBLOCK | os.O_CLOEXEC
_CREATE_FLAGS = os.O_WRONLY | os.O_CREAT | os.O_EXCL | os.O_NOFOLLOW | os.O_CLOEXEC
_READ_CHUNK = 1 << 20


def _relative_parts(relative: str | os.PathLike[str]) -> tuple[str, ...]:
    """The components of a contained relative path; ``..``, ``.``, empty and absolute refused."""
    text = os.fspath(relative)
    if not isinstance(text, str) or not text or "\0" in text:
        raise InputDataError("a contained path must be a non-empty text path")
    if text.startswith("/"):
        raise InputDataError("a contained path must be relative")
    parts = tuple(text.split("/"))
    if any(part in ("", ".", "..") for part in parts):
        raise InputDataError("a contained path may not hold an empty, '.' or '..' component")
    return parts


def _absolute_parts(root: str | os.PathLike[str]) -> tuple[str, ...]:
    """The components of ``root`` made absolute with ``os.path.abspath``; links are not resolved."""
    text = os.path.abspath(os.fspath(root))
    return tuple(part for part in text.split("/") if part)


def _open_directories(parts: Sequence[str], shown: str) -> int:
    """Open ``/`` then each of ``parts`` below the previous descriptor, never following a link.

    A missing component raises ``FileNotFoundError``; a link, or a component that is not a
    directory, raises ``InputDataError``. The returned descriptor belongs to the caller.
    """
    descriptor = os.open("/", os.O_RDONLY | os.O_DIRECTORY | os.O_CLOEXEC)
    try:
        for part in parts:
            if part in (".", ".."):
                raise InputDataError(f"{shown}: the path steps through '{part}'")
            try:
                child = os.open(part, _DIRECTORY_FLAGS, dir_fd=descriptor)
            except FileNotFoundError:
                raise FileNotFoundError(errno.ENOENT, "not found", shown) from None
            except OSError as exc:
                if exc.errno in (errno.ELOOP, errno.ENOTDIR, errno.EMLINK):
                    raise InputDataError(
                        f"{shown}: a component of the path is a link or not a directory"
                    ) from exc
                raise
            os.close(descriptor)
            descriptor = child
    except BaseException:
        os.close(descriptor)
        raise
    return descriptor


def read_contained(root: str | os.PathLike[str], relative: str | os.PathLike[str]) -> bytes:
    """Read the regular file ``relative`` below ``root`` through a no-follow descriptor walk.

    ``root`` is made absolute without resolving links; ``/`` and then every component of ``root``
    and ``relative`` is opened relative to the previous descriptor with ``O_NOFOLLOW``, so the path
    that was checked is the file that is read. The file must be a regular file with one hard link.

    Raises:
        FileNotFoundError: The file or a directory on its way does not exist.
        InputDataError: A component is a link or not a directory, the relative path holds an
            empty, ``.`` or ``..`` component or is absolute, or the file is a link, a special
            file or a file with more than one hard link. The message names ``relative`` only.
        OSError: Any other failure to open or read.
    """
    parts = _relative_parts(relative)
    shown = "/".join(parts)
    directory = _open_directories((*_absolute_parts(root), *parts[:-1]), shown)
    try:
        try:
            descriptor = os.open(parts[-1], _READ_FLAGS, dir_fd=directory)
        except FileNotFoundError:
            raise FileNotFoundError(errno.ENOENT, "not found", shown) from None
        except OSError as exc:
            if exc.errno in (errno.ELOOP, errno.EMLINK, errno.ENXIO, errno.EISDIR):
                raise InputDataError(f"{shown}: is a link or not a regular file") from exc
            raise
    finally:
        os.close(directory)
    try:
        info = os.fstat(descriptor)
        if not stat.S_ISREG(info.st_mode):
            raise InputDataError(f"{shown}: is not a regular file")
        if info.st_nlink != 1:
            raise InputDataError(f"{shown}: is a file with {info.st_nlink} hard links")
        os.set_blocking(descriptor, True)
        chunks = []
        while True:
            chunk = os.read(descriptor, _READ_CHUNK)
            if not chunk:
                break
            chunks.append(chunk)
        return b"".join(chunks)
    finally:
        os.close(descriptor)


def list_contained(root: str | os.PathLike[str]) -> tuple[str, ...]:
    """Every file below the directory ``root``, as sorted relative POSIX paths.

    The walk opens each directory without following a link. A link or any entry that is neither
    a regular file nor a directory raises ``InputDataError``; a missing ``root`` raises
    ``FileNotFoundError``.
    """
    found: list[str] = []
    top = _open_directories(_absolute_parts(root), "the directory itself")

    def walk(descriptor: int, prefix: str) -> None:
        for name in sorted(os.listdir(descriptor)):
            relative = f"{prefix}{name}"
            info = os.stat(name, dir_fd=descriptor, follow_symlinks=False)
            if stat.S_ISDIR(info.st_mode):
                child = os.open(name, _DIRECTORY_FLAGS, dir_fd=descriptor)
                try:
                    walk(child, f"{relative}/")
                finally:
                    os.close(child)
            elif stat.S_ISREG(info.st_mode):
                found.append(relative)
            else:
                raise InputDataError(f"{relative}: is a link or a special file")

    try:
        walk(top, "")
    finally:
        os.close(top)
    return tuple(found)


def _is_directory(path: str | os.PathLike[str]) -> bool:
    """Whether ``path`` opens as a directory through the no-follow walk."""
    try:
        descriptor = _open_directories(_absolute_parts(path), "the directory")
    except (FileNotFoundError, InputDataError, OSError):
        return False
    os.close(descriptor)
    return True


def create_exclusive(path: str | os.PathLike[str], data: bytes) -> None:
    """Create the file ``path`` holding ``data``; an existing name is refused, never replaced.

    The parent is opened one component at a time from ``/`` with ``O_DIRECTORY|O_NOFOLLOW``,
    refusing ``..`` and links, and the file is created there with
    ``O_WRONLY|O_CREAT|O_EXCL|O_NOFOLLOW``, mode 0644.

    Raises:
        OutputPathError: The path steps through ``..`` or a link, its parent is missing or not a
            directory, or the file already exists.
        OSError: Any other failure to create or write.
    """
    text = os.fspath(path)
    absolute = text if os.path.isabs(text) else os.path.join(os.getcwd(), text)
    components = [part for part in absolute.split("/") if part]
    if not components or any(part in (".", "..") for part in components):
        raise OutputPathError(path, os.path.abspath(text), "the path steps through '.' or '..'")
    try:
        parent = _open_directories(components[:-1], "the destination's directory")
    except (FileNotFoundError, InputDataError) as exc:
        raise OutputPathError(
            path, os.path.abspath(text), f"the parent directory cannot be opened safely: {exc}"
        ) from exc
    try:
        try:
            descriptor = os.open(components[-1], _CREATE_FLAGS, 0o644, dir_fd=parent)
        except FileExistsError as exc:
            raise OutputPathError(
                path, os.path.abspath(text), "the file exists and is never replaced"
            ) from exc
        except OSError as exc:
            if exc.errno in (errno.ELOOP, errno.EMLINK):
                raise OutputPathError(path, os.path.abspath(text), "the name is a link") from exc
            raise
    finally:
        os.close(parent)
    with os.fdopen(descriptor, "wb") as handle:
        handle.write(data)


class _PrivateCopies:
    """One private directory (mode 0700) of verified bytes for parsers that take a path.

    Each copy is created exclusively with mode 0600 below an ``area`` subdirectory, keeping its
    relative path. ``_private_copies`` removes the directory when its context ends.
    """

    def __init__(self) -> None:
        self.root = Path(tempfile.mkdtemp(prefix="wpct-qualify-"))

    def write(self, area: str, relative: str, data: bytes) -> Path:
        target = self.root.joinpath(area, *_relative_parts(relative))
        target.parent.mkdir(mode=0o700, parents=True, exist_ok=True)
        descriptor = os.open(target, _CREATE_FLAGS, 0o600)
        with os.fdopen(descriptor, "wb") as handle:
            handle.write(data)
        return target

    def close(self) -> None:
        shutil.rmtree(self.root, ignore_errors=True)


@contextlib.contextmanager
def _private_copies() -> Iterator[_PrivateCopies]:
    copies = _PrivateCopies()
    try:
        yield copies
    finally:
        copies.close()


def _sha256(data: bytes) -> str:
    return hashlib.sha256(data).hexdigest()


# --- Git: tracked files, blob digests and ancestry (AAP 0.4.3) -----------------------------------

_GIT_TIMEOUT_SECONDS = 10
_REVISION = re.compile(r"[0-9A-Za-z_][0-9A-Za-z_./^~-]*")
_OBJECT_ID = re.compile(r"[0-9a-f]{40}|[0-9a-f]{64}")


def _repo_root(repo_root: str | os.PathLike[str] | None) -> Path:
    return RepoPaths.checkout().repo_root if repo_root is None else Path(repo_root)


def _git(
    args: Sequence[str], repo_root: str | os.PathLike[str] | None
) -> subprocess.CompletedProcess | None:
    """Run one read-only git command as an argument list with a 10 s timeout; None on failure."""
    git = shutil.which("git")
    if git is None:
        return None
    root = str(_repo_root(repo_root).absolute())
    try:
        return subprocess.run(
            [git, "-C", root, *args],
            cwd=root,
            stdin=subprocess.DEVNULL,
            capture_output=True,
            check=False,
            timeout=_GIT_TIMEOUT_SECONDS,
        )
    except (OSError, subprocess.SubprocessError):
        return None


def _git_path(path: str | os.PathLike[str]) -> str:
    """A repository-relative path as git names it; ``..``, absolute and empty paths refused."""
    return "/".join(_relative_parts(Path(path).as_posix()))


def is_tracked(
    path: str | os.PathLike[str], repo_root: str | os.PathLike[str] | None = None
) -> bool:
    """Whether the repository-relative ``path`` is tracked (``git ls-files --error-unmatch``)."""
    completed = _git(["ls-files", "--error-unmatch", "--", _git_path(path)], repo_root)
    return completed is not None and completed.returncode == 0


def _blob_bytes(
    revision: str, path: str | os.PathLike[str], repo_root: str | os.PathLike[str] | None
) -> bytes | None:
    if not isinstance(revision, str) or not _REVISION.fullmatch(revision):
        return None
    completed = _git(["cat-file", "blob", f"{revision}:{_git_path(path)}"], repo_root)
    if completed is None or completed.returncode != 0:
        return None
    return completed.stdout


def blob_sha256(
    revision: str, path: str | os.PathLike[str], repo_root: str | os.PathLike[str] | None = None
) -> str | None:
    """The SHA-256 of ``git cat-file blob <revision>:<path>``, or None when git cannot show it."""
    blob = _blob_bytes(revision, path, repo_root)
    return None if blob is None else _sha256(blob)


def working_sha256(
    path: str | os.PathLike[str], repo_root: str | os.PathLike[str] | None = None
) -> str | None:
    """The SHA-256 of the working-tree file ``path``, read through :func:`read_contained`."""
    try:
        return _sha256(read_contained(_repo_root(repo_root), _git_path(path)))
    except (InputDataError, OSError):
        return None


def verify_tracked_at_head(
    paths: Iterable[str | os.PathLike[str]], repo_root: str | os.PathLike[str] | None = None
) -> tuple[Reason, ...]:
    """Bind each repository-relative file to ``HEAD`` (AAP 0.4.3).

    A file passes when it is tracked and the SHA-256 of its working-tree bytes equals that of
    ``git cat-file blob HEAD:<path>``. Every other file gives a reason: untracked, unreadable or
    modified. A clean status or the existence of a commit is never taken as this proof.
    """
    reasons = []
    for path in paths:
        shown = _git_path(path)
        if not is_tracked(shown, repo_root):
            reasons.append(_reason("5", f"{shown} is not tracked by git"))
            continue
        working = working_sha256(shown, repo_root)
        committed = blob_sha256("HEAD", shown, repo_root)
        if working is None:
            reasons.append(_reason("5", f"{shown} cannot be read from the working tree"))
        elif committed is None:
            reasons.append(_reason("5", f"{shown} has no blob at HEAD"))
        elif working != committed:
            reasons.append(_reason("5", f"{shown} differs from its blob at HEAD"))
    return tuple(reasons)


def is_ancestor(
    ancestor: str, descendant: str, repo_root: str | os.PathLike[str] | None = None
) -> bool:
    """Whether ``git merge-base --is-ancestor <ancestor> <descendant>`` succeeds."""
    if not all(isinstance(rev, str) and _REVISION.fullmatch(rev) for rev in (ancestor, descendant)):
        return False
    completed = _git(["merge-base", "--is-ancestor", ancestor, descendant], repo_root)
    return completed is not None and completed.returncode == 0


def show_head_report(repo_root: str | os.PathLike[str] | None = None) -> bytes | None:
    """``git show HEAD:python/wpct/reports/equivalence_report.md``, or None when unavailable."""
    return _blob_bytes("HEAD", _REPORT_RELATIVE, repo_root)


# --- HEX16 decoding, the decoder table and ULP distance (AAP 0.5.7, 0.6.2) -----------------------

_HEX16 = re.compile(r"[0-9a-f]{16}")
_SIGN_BIT = 1 << 63
_MAGNITUDE = _SIGN_BIT - 1
_EXPONENT_MASK = 0x7FF
_MANTISSA_MASK = (1 << 52) - 1
#: The suffix of the HEX16 counterpart of a numeric key column, which leads the file as text.
_HEX_KEY_SUFFIX = "_hex16"

#: The 33 labels of ``decoder_check``: five finite values and the 28 SAS missing codes.
_MISSING_CODES = (".", "._", *(f".{letter}" for letter in "ABCDEFGHIJKLMNOPQRSTUVWXYZ"))
DECODER_LABELS = ("1", "-1", "0", "-0", "0.1", *_MISSING_CODES)

#: IEEE-754 binary64 patterns of the five finite decoder values. They are facts of the format and
#: also prove the most-significant-first byte order of the HEX16 writer.
FINITE_PATTERNS: Mapping[str, int] = MappingProxyType(
    {
        "1": 0x3FF0000000000000,
        "-1": 0xBFF0000000000000,
        "0": 0x0000000000000000,
        "-0": 0x8000000000000000,
        "0.1": 0x3FB999999999999A,
    }
)
_FINITE = "finite"


def parse_hex16(text: str) -> int:
    """Decode one HEX16 cell: exactly 16 lowercase hex digits, most significant byte first.

    The writer reads each value's stored bytes with ``put(x, RB8.)`` (and ``PEEKCLONG`` where
    the session allows it), never through ``HEX16.``, which prints a marker for a missing value.

    Raises:
        ValueError: ``"not 16 hex digits"``; the cell is never echoed.
    """
    if not isinstance(text, str) or not _HEX16.fullmatch(text):
        raise ValueError("not 16 hex digits")
    return int(text, 16)


def float_bits(value: object) -> int:
    """The binary64 pattern of ``value`` as an unsigned integer (``np.float64(v).view(uint64)``)."""
    return int(np.float64(value).view(np.uint64))


def _bits_float(pattern: int) -> float:
    return float(np.uint64(pattern).view(np.float64))


def ordered_key(pattern: int) -> int:
    """The ordered integer of a pattern: itself when the sign bit is 0, else minus its magnitude.

    Both zeros map to 0, so a difference in the sign of zero alone is a distance of 0.
    """
    return pattern if pattern >> 63 == 0 else -(pattern & _MAGNITUDE)


def ulp_distance(a: int, b: int) -> int:
    """The ULP distance of two binary64 patterns, ``|ordered_key(a) - ordered_key(b)|``.

    It is always computed from the two patterns, never read from an evidence record.
    """
    return abs(ordered_key(a) - ordered_key(b))


def _non_finite(pattern: int) -> bool:
    return (pattern >> 52) & _EXPONENT_MASK == _EXPONENT_MASK


@dataclass(frozen=True)
class DecoderTable:
    """The verified decoder table: each of the 28 SAS missing codes' stored pattern (AAP 0.5.7)."""

    missing: Mapping[int, str] = field(hash=False)


def classify(pattern: int, table: DecoderTable) -> str | None:
    """``"finite"``, the SAS missing code of a verified pattern, or ``None`` when unverified.

    A non-finite pattern outside the table, a NaN or an infinity SAS never stores, cannot be
    decoded and is refused under failure-table row 5.
    """
    if not _non_finite(pattern):
        return _FINITE
    return table.missing.get(pattern)


def build_decoder_table(
    hex_rows: Mapping[str, int], native: NativeTable | None
) -> tuple[DecoderTable | None, tuple[str, ...]]:
    """Verify ``decoder_check`` and return the decoder table, or ``None`` with every problem.

    ``hex_rows`` maps each label to the pattern of its ``VALUE`` in the HEX16 file. The five
    finite values must carry their IEEE-754 patterns, the 28 missing codes 28 distinct NaN
    patterns (exponent all ones, mantissa non-zero), and the native file must give the five finite
    values bit for bit and, read with ``user_missing=True``, name the same 28 codes. Markers only
    corroborate the codes; the table is built from the stored patterns and never adjusted.
    """
    problems: list[str] = []
    labels = set(hex_rows)
    if labels != set(DECODER_LABELS):
        problems.append(
            f"decoder check failed: the HEX16 file holds {len(labels & set(DECODER_LABELS))} of "
            f"the {len(DECODER_LABELS)} labels and {len(labels - set(DECODER_LABELS))} others"
        )
    for label, expected in FINITE_PATTERNS.items():
        if label in hex_rows and hex_rows[label] != expected:
            problems.append(f"decoder check failed: the value labelled {label} has another pattern")
    missing = {label: hex_rows[label] for label in _MISSING_CODES if label in hex_rows}
    not_nan = [
        label
        for label, pattern in missing.items()
        if not _non_finite(pattern) or pattern & _MANTISSA_MASK == 0
    ]
    if not_nan:
        problems.append(f"decoder check failed: {len(not_nan)} missing codes are not NaN patterns")
    if len(set(missing.values())) != len(missing):
        problems.append("decoder check failed: the missing codes do not give distinct patterns")
    if native is None:
        problems.append("decoder check failed: the native decoder_check table is unavailable")
    else:
        problems.extend(_native_decoder_problems(native))
    if problems:
        return None, tuple(problems)
    return DecoderTable(MappingProxyType({pattern: code for code, pattern in missing.items()})), ()


def _native_decoder_problems(native: NativeTable) -> list[str]:
    label_column = _find_column(native.frame.columns, "LABEL")
    value_column = _find_column(native.frame.columns, "VALUE")
    if label_column is None or value_column is None or value_column not in native.markers:
        return ["decoder check failed: the native table lacks its LABEL or numeric VALUE column"]
    problems = []
    labels = [_trim(value) for value in native.frame[label_column]]
    values = native.frame[value_column].to_numpy(dtype="float64")
    markers = native.markers[value_column]
    seen: dict[str, int] = {}
    for position, label in enumerate(labels):
        seen[label] = position
    if set(seen) != set(DECODER_LABELS) or len(labels) != len(DECODER_LABELS):
        problems.append(
            "decoder check failed: the native table does not hold the 33 labels once each"
        )
        return problems
    wrong_finite = [
        label
        for label in FINITE_PATTERNS
        if markers[seen[label]] is not None
        or float_bits(values[seen[label]]) != FINITE_PATTERNS[label]
    ]
    if wrong_finite:
        problems.append(
            f"decoder check failed: pyreadstat does not recover {len(wrong_finite)} finite values "
            "bit for bit"
        )
    wrong_codes = [label for label in _MISSING_CODES if markers[seen[label]] != label]
    if wrong_codes:
        problems.append(
            f"decoder check failed: pyreadstat markers name {len(wrong_codes)} missing codes "
            "otherwise"
        )
    return problems


# --- CSV files: parsing and the digit and ASCII checks (AAP 0.4.4) -------------------------------

#: A number as the CSVs write it; its mantissa digits are counted.
_CSV_NUMBER = re.compile(r"^[+-]?(?P<mantissa>\d+\.?\d*|\.\d+)(?:[Ee][+-]?\d+)?$")
_CSV_MISSING = re.compile(r"^\.[A-Za-z_]?$")
#: ``BEST16.`` writes at most 16 characters, so at most 16 significant digits.
_MAX_SIGNIFICANT_DIGITS = 16


def _parse_csv(data: bytes) -> tuple[list[str], list[list[str]]]:
    """Header and records of an ASCII CSV, every record as wide as the header.

    Raises:
        ValueError: The bytes are not ASCII, the CSV does not parse, it has no header, a header
            name is empty or repeated ignoring case, or a record has another width. Messages
            give positions, never values.
    """
    try:
        text = data.decode("ascii")
    except UnicodeDecodeError:
        raise ValueError("holds a byte outside ASCII") from None
    reader = csv.reader(io.StringIO(text, newline=""), strict=True)
    try:
        rows = [row for row in reader if row]
    except csv.Error as exc:
        raise ValueError(f"does not parse as CSV at line {reader.line_num}") from exc
    if not rows:
        raise ValueError("has no header row")
    header = [name.strip() for name in rows[0]]
    if any(not name for name in header):
        raise ValueError("has a header column without a name")
    if len({name.upper() for name in header}) != len(header):
        raise ValueError("has two header columns with the same name ignoring case")
    records = rows[1:]
    for number, record in enumerate(records, start=1):
        if len(record) != len(header):
            raise ValueError(
                f"data row {number} has {len(record)} fields, the header {len(header)}"
            )
    return header, records


def _csv_text(header: Sequence[str], rows: Iterable[Sequence[str]]) -> bytes:
    """An ASCII CSV with one header row, comma separators and LF line ends."""
    buffer = io.StringIO()
    writer = csv.writer(buffer, lineterminator="\n")
    writer.writerow(header)
    writer.writerows(rows)
    return buffer.getvalue().encode("ascii")


def check_csv_bytes(data: bytes, numeric_columns: Iterable[str] = ()) -> tuple[str, ...]:
    """Check one committed CSV: ASCII only, and every numeric cell at most 16 significant digits.

    ``numeric_columns`` names the numeric columns, matched ignoring case. Missing values (``.``,
    ``._``, ``.A``-``.Z`` and empty) are not counted. Digits are counted in the mantissa, ignoring
    the sign, leading zeros and the exponent. Each problem names the column and the number of
    cells, never a value; an empty result means the file passes.
    """
    problems = []
    outside = sum(1 for byte in data if byte >= 0x80)
    if outside:
        problems.append(f"{outside} bytes lie outside ASCII")
        return tuple(problems)
    try:
        header, records = _parse_csv(data)
    except ValueError as exc:
        return (str(exc),)
    wanted = {name.upper() for name in numeric_columns}
    for position, name in enumerate(header):
        if name.upper() not in wanted:
            continue
        too_long = invalid = 0
        for record in records:
            token = record[position].strip()
            if not token or _CSV_MISSING.match(token):
                continue
            match = _CSV_NUMBER.match(token)
            if match is None:
                invalid += 1
            elif len(re.sub(r"\D", "", match["mantissa"]).lstrip("0")) > _MAX_SIGNIFICANT_DIGITS:
                too_long += 1
        if too_long:
            problems.append(f"column {name}: {too_long} cells have more than 16 significant digits")
        if invalid:
            problems.append(f"column {name}: {invalid} cells are not numbers")
    return tuple(problems)


@dataclass(frozen=True)
class HexTable:
    """One parsed HEX16 file: key columns as text, then 16-digit patterns (AAP 0.5.7).

    ``keys`` holds each row's key text in file order; ``patterns`` maps each HEX16 column, numeric
    key counterparts ``<KEY>_hex16`` included, to its patterns in the same order.
    """

    header: tuple[str, ...]
    key_columns: tuple[str, ...]
    keys: tuple[tuple[str, ...], ...]
    patterns: Mapping[str, tuple[int, ...]] = field(hash=False)

    def pattern_column(self, name: str) -> tuple[int, ...] | None:
        """The patterns of column ``name`` (matched ignoring case), or ``None``."""
        found = _find_column(self.patterns, name)
        return None if found is None else self.patterns[found]

    @property
    def rows(self) -> int:
        return len(self.keys)


def parse_hex16_file(
    data: bytes, key_columns: Sequence[str]
) -> tuple[HexTable | None, tuple[str, ...]]:
    """Parse a HEX16 file whose leading text columns are ``key_columns`` (matched ignoring case).

    Every other column must hold exactly 16 lowercase hex digits in every row, and each key must
    occur once. Problems name the column or count, never a value.
    """
    try:
        header, records = _parse_csv(data)
    except ValueError as exc:
        return None, (f"HEX16 file {exc}",)
    leading = [name.upper() for name in header[: len(key_columns)]]
    if leading != [name.upper() for name in key_columns]:
        return None, ("HEX16 file does not lead with its key columns",)
    problems = []
    width = len(key_columns)
    patterns: dict[str, list[int]] = {name: [] for name in header[width:]}
    bad: Counter[str] = Counter()
    for record in records:
        for name, cell in zip(header[width:], record[width:], strict=True):
            try:
                patterns[name].append(parse_hex16(cell))
            except ValueError:
                bad[name] += 1
                patterns[name].append(0)
    for name, count in bad.items():
        problems.append(f"HEX16 column {name}: {count} values are not 16 hex digits")
    keys = tuple(tuple(cell.rstrip(" ") for cell in record[:width]) for record in records)
    duplicated = sum(count - 1 for count in Counter(keys).values() if count > 1)
    if duplicated:
        problems.append(f"HEX16 file: {duplicated} keys are duplicated")
    table = HexTable(
        tuple(header),
        tuple(header[:width]),
        keys,
        MappingProxyType({name: tuple(values) for name, values in patterns.items()}),
    )
    return (None if problems else table), tuple(problems)


def _find_column(columns: Iterable[str], name: str) -> str | None:
    """The column of ``columns`` equal to ``name`` ignoring case, or ``None``."""
    wanted = name.upper()
    for column in columns:
        if str(column).upper() == wanted:
            return str(column)
    return None


def _trim(value: object) -> str:
    """A character value as SAS compares it: trailing blanks removed, missing as ``''``."""
    if value is None or (isinstance(value, float) and math.isnan(value)):
        return ""
    if is_char_missing(value):
        return ""
    return str(value).rstrip(" ")


# --- The native seam (AAP 0.6.3) -----------------------------------------------------------------


@dataclass(frozen=True)
class NativeColumn:
    """One column of a native ``.sas7bdat`` file: name, SAS type and storage width in bytes."""

    name: str
    type: str
    length: int


@dataclass(frozen=True, eq=False)
class NativeTable:
    """A native file as :func:`_read_native` returns it.

    ``frame`` holds numeric columns as float64, every missing value NaN, and character columns
    as strings. ``markers`` maps each numeric column to one entry per row: ``None`` for a value,
    else the SAS missing code pyreadstat names (``.``, ``._``, ``.A``-``.Z``). A marker only
    corroborates a decoded code; it never supplies bits.
    """

    frame: pd.DataFrame
    markers: Mapping[str, tuple[str | None, ...]]
    columns: tuple[NativeColumn, ...]


def _read_native(path: str | os.PathLike[str]) -> NativeTable:
    """Read one ``.sas7bdat`` with ``pyreadstat.read_sas7bdat(user_missing=True)``.

    This is the only reader of native files and the only seam tests replace: callers always look
    it up as the module global at call time. Dates stay SAS numbers.
    """
    import pyreadstat

    frame, metadata = pyreadstat.read_sas7bdat(
        os.fspath(path), user_missing=True, disable_datetime_conversion=True
    )
    kinds = dict(getattr(metadata, "readstat_variable_types", {}) or {})
    widths = dict(getattr(metadata, "variable_storage_width", {}) or {})
    columns = []
    data: dict[str, object] = {}
    markers: dict[str, tuple[str | None, ...]] = {}
    for name in frame.columns:
        kind = "char" if kinds.get(name) == "string" else "num"
        columns.append(NativeColumn(str(name), kind, int(widths.get(name, 0))))
        values = frame[name].to_numpy(dtype=object)
        if kind == "char":
            data[name] = [_trim(value) for value in values]
            continue
        numbers = np.empty(len(values), dtype="float64")
        column_markers: list[str | None] = []
        for position, value in enumerate(values):
            if isinstance(value, str):
                numbers[position] = math.nan
                column_markers.append(f".{value}")
            elif value is None or (isinstance(value, float) and math.isnan(value)):
                numbers[position] = math.nan
                column_markers.append(".")
            else:
                numbers[position] = float(value)
                column_markers.append(None)
        data[name] = numbers
        markers[str(name)] = tuple(column_markers)
    return NativeTable(pd.DataFrame(data), MappingProxyType(markers), tuple(columns))


# --- Redaction and consistent substitution (AAP 0.5.8) -------------------------------------------

#: The redaction tokens, in the order the rule names them.
REDACTION_TOKENS = ("<SODA_USER>", "<ODA_HOME>", "<WORK_ROOT>", "<HOME>")
_TOKEN_PATTERN = re.compile("|".join(re.escape(token) for token in REDACTION_TOKENS))


def redact(
    text: str,
    *,
    user: str | None,
    oda_home: str | None = None,
    work_root: str | None = None,
    home: str | None = None,
) -> str:
    """Apply the one redaction rule: each value given becomes its token.

    The ``SODA_USER`` value becomes ``<SODA_USER>``, the session's home ``<ODA_HOME>``, the local
    work root ``<WORK_ROOT>`` and the local home ``<HOME>``. Longer values are replaced first, so
    a work root below the home keeps its own token. Empty and missing values are skipped.
    """
    pairs = [
        (value, token)
        for value, token in zip((user, oda_home, work_root, home), REDACTION_TOKENS, strict=True)
        if value
    ]
    for value, token in sorted(pairs, key=lambda pair: len(pair[0]), reverse=True):
        text = text.replace(value, token)
    return text


def _environment_redact(text: str) -> str:
    """Redact the ``SODA_USER`` value and the local home from a message of this run."""
    return redact(text, user=os.environ.get("SODA_USER"), home=os.path.expanduser("~"))


def consistent_substitution(committed: str, raw: str) -> bool:
    """Whether ``raw`` equals ``committed`` with each token replaced by one string throughout.

    Each token stands for one non-empty single-line string, used at every occurrence of that
    token; no secret value or digest is needed.
    """
    pieces: list[str] = []
    groups: dict[str, str] = {}
    position = 0
    for match in _TOKEN_PATTERN.finditer(committed):
        pieces.append(re.escape(committed[position : match.start()]))
        token = match.group()
        if token in groups:
            pieces.append(f"(?P={groups[token]})")
        else:
            groups[token] = f"t{len(groups)}"
            pieces.append(f"(?P<{groups[token]}>[^\\n]+?)")
        position = match.end()
    pieces.append(re.escape(committed[position:]))
    return re.fullmatch("".join(pieces), raw, flags=re.DOTALL) is not None


# --- Unified diffs: staged copies, launcher settings and instrumentation (AAP 0.5.3, 0.5.8) ------

_HUNK_HEADER = re.compile(r"^@@ -(\d+)(?:,(\d+))? \+(\d+)(?:,(\d+))? @@")


@dataclass(frozen=True)
class _Hunk:
    old_start: int
    old_count: int
    removed: tuple[str, ...]
    added: tuple[str, ...]


def unified_diff(old: str, new: str, old_name: str, new_name: str) -> str:
    """The zero-context unified diff of two texts, every line ending in LF.

    The driver writes the staged, settings and instrumentation diffs with this function and the
    checks recompute them with it, so the committed bytes and the recomputation can agree byte for
    byte.
    """
    lines = difflib.unified_diff(
        old.splitlines(keepends=True),
        new.splitlines(keepends=True),
        fromfile=old_name,
        tofile=new_name,
        n=0,
    )
    return "".join(line if line.endswith("\n") else f"{line}\n" for line in lines)


def launcher_settings_diff(committed: bytes, uploaded: bytes) -> bytes:
    """The diff from the committed launcher to its settings-filled upload (Latin-1 text)."""
    name = _LAUNCHER_RELATIVE
    return unified_diff(
        committed.decode("latin-1"), uploaded.decode("latin-1"), f"a/{name}", f"b/{name}"
    ).encode("latin-1")


def _hunks(diff: str) -> tuple[list[_Hunk], list[str]]:
    """The hunks of a zero-context unified diff, and the problems found parsing it."""
    hunks: list[_Hunk] = []
    problems: list[str] = []
    current: dict[str, Any] | None = None
    for line in diff.split("\n"):
        if line.startswith(("--- ", "+++ ")) and current is None:
            continue
        header = _HUNK_HEADER.match(line)
        if header:
            if current is not None:
                hunks.append(_Hunk(**current))
            old_count = 1 if header[2] is None else int(header[2])
            current = {
                "old_start": int(header[1]),
                "old_count": old_count,
                "removed": (),
                "added": (),
            }
            continue
        if current is None:
            if line:
                problems.append("the diff holds a line outside any hunk")
            continue
        if line.startswith("-"):
            current["removed"] = (*current["removed"], line[1:])
        elif line.startswith("+"):
            current["added"] = (*current["added"], line[1:])
        elif line.startswith("\\") or not line:
            continue
        else:
            problems.append("the diff holds a context line; staged diffs carry none")
    if current is not None:
        hunks.append(_Hunk(**current))
    for hunk in hunks:
        if len(hunk.removed) != hunk.old_count:
            problems.append(f"the hunk at line {hunk.old_start} removes another number of lines")
    return hunks, problems


_LINE_85 = re.compile(r"^%util_access_test_data\(advs, local=\S+/repo/data/adam/cdisc/\) ;$")
_LINE_126 = {
    "control": re.compile(r"^%let outputs_folder = \S+/control/pdf;$"),
    "instrumented": re.compile(r"^%let outputs_folder = \S+/work/pdf;$"),
}
_ANCHOR_TEXT = {85: "%util_access_test_data(advs, local=)", 126: "%let outputs_folder = ;"}
#: The anchors after which the instrumented staged copy inserts statements: (e) the second OUTPUT
#: of PROC SUMMARY, (f) the extra ODS OUTPUT tables, (c) and (d) the capture appends.
_INSERT_ANCHORS = (262, 274, 280, 308)
_RESERVED_NAME = re.compile(r"^(?:work\._wpct_[\w&.]*|wpctcap\.[\w&.]+)$", re.IGNORECASE)
_FORBIDDEN_STATEMENT = re.compile(
    r"^(?:proc|%let|%global|%local|%include|%sysexec|options|libname|filename|x|systask|"
    r"call\s+(?:symput|symputx|execute|system))\b",
    re.IGNORECASE,
)


def _statement_problems(statement: str) -> list[str]:
    """Why one inserted statement does more than write reserved names, or ``[]``."""
    text = statement.strip()
    if not text:
        return []
    if _FORBIDDEN_STATEMENT.match(text):
        return ["an inserted statement is a step, a setting or a macro assignment"]
    macro = re.match(r"^%(\w+)", text)
    if macro and not macro[1].lower().startswith("wpct_"):
        return ["an inserted statement calls a macro that is not a %wpct_ macro"]
    targets: list[str] = []
    data_statement = re.match(r"^data\s+(.+)$", text, re.IGNORECASE)
    if data_statement:
        targets.extend(re.sub(r"\([^)]*\)", " ", data_statement[1]).split())
    if re.match(r"^ods\s+output\b", text, re.IGNORECASE):
        targets.extend(re.findall(r"\w+\s*=\s*([\w&.]+)", text))
    if re.match(r"^output\b", text, re.IGNORECASE):
        targets.extend(re.findall(r"\bout\s*=\s*([\w&.]+)", text, re.IGNORECASE))
    targets.extend(re.findall(r"\bbase\s*=\s*([\w&.]+)", text, re.IGNORECASE))
    if any(not _RESERVED_NAME.match(target) for target in targets):
        return ["an inserted statement writes a name outside work._wpct_* and wpctcap.*"]
    return []


def check_staged_diff(diff: str, mode: str) -> tuple[str, ...]:
    """Check that a staged copy only observes the program (AAP 0.5.3).

    The diff runs from the original program, trailing carriage returns removed, to the staged
    copy. ``mode="control"``: exactly lines 85 and 126 are replaced, in the forms the launcher
    writes. ``mode="instrumented"``: those two plus one insertion after each of lines 262, 274,
    280 and 308, every inserted statement writing only ``work._wpct_*`` or ``wpctcap.*`` names or
    calling a ``%wpct_*`` macro. Anything else is a problem; an empty result passes.
    """
    if mode not in ("control", "instrumented"):
        raise ValueError(f"mode must be 'control' or 'instrumented', got {mode!r}")
    hunks, problems = _hunks(diff)
    replaced = {hunk.old_start: hunk for hunk in hunks if hunk.old_count}
    inserted = {hunk.old_start: hunk for hunk in hunks if not hunk.old_count}
    expected_inserts = _INSERT_ANCHORS if mode == "instrumented" else ()
    if sorted(replaced) != [85, 126] or any(hunk.old_count != 1 for hunk in replaced.values()):
        problems.append("the staged copy does not replace exactly lines 85 and 126")
    if sorted(inserted) != sorted(expected_inserts) or len(hunks) != 2 + len(expected_inserts):
        problems.append(
            f"the staged copy inserts at {len(inserted)} anchors, not at the "
            f"{len(expected_inserts)} the {mode} copy has"
        )
    for line_number, pattern in ((85, _LINE_85), (126, _LINE_126[mode])):
        hunk = replaced.get(line_number)
        if hunk is None:
            continue
        old = hunk.removed[0].strip() if hunk.removed else ""
        new = hunk.added[0].strip() if len(hunk.added) == 1 else ""
        if not old.startswith(_ANCHOR_TEXT[line_number]) or not pattern.match(new):
            problems.append(f"line {line_number} is not replaced in the {mode} form")
    for hunk in inserted.values():
        if not hunk.added:
            problems.append(f"the insertion after line {hunk.old_start} is empty")
        for line in hunk.added:
            for statement in line.split(";"):
                for problem in _statement_problems(statement):
                    if problem not in problems:
                        problems.append(problem)
    return tuple(problems)


_SETTINGS_START = "USER SETTINGS: the only block to edit"
_SETTINGS_END = "end of USER SETTINGS"
_SETTING_LINE = re.compile(r"^%let (wpct_\w+)\s*=\s*(.*?)\s*;")


def _settings_problems(
    committed: bytes, uploaded: bytes, raw_diff: bytes, numfmt: str
) -> list[str]:
    """Check the settings-filled launcher against the committed one (AAP 0.5.8)."""
    problems = []
    recomputed = launcher_settings_diff(committed, uploaded)
    if recomputed != raw_diff:
        problems.append("the recomputed launcher settings diff differs from the raw settings diff")
    lines = committed.decode("latin-1").split("\n")
    start = next((n for n, line in enumerate(lines, 1) if _SETTINGS_START in line), None)
    end = next((n for n, line in enumerate(lines, 1) if _SETTINGS_END in line), None)
    if start is None or end is None:
        return [*problems, "the committed launcher has no settings block"]
    hunks, parse_problems = _hunks(recomputed.decode("latin-1"))
    problems.extend(parse_problems)
    for hunk in hunks:
        last = hunk.old_start + max(hunk.old_count, 1) - 1
        if hunk.old_start < start or last > end:
            problems.append("a launcher settings hunk lies outside the settings block")
            continue
        for line in hunk.added:
            setting = _SETTING_LINE.match(line.strip())
            if setting is None or setting[1] not in ("wpct_repo", "wpct_workdir", "wpct_numfmt"):
                problems.append(
                    "the settings copy changes a line other than wpct_repo, "
                    "wpct_workdir and wpct_numfmt"
                )
            elif setting[1] == "wpct_numfmt" and setting[2] != numfmt:
                problems.append("the settings copy's wpct_numfmt differs from the manifest's")
            elif setting[1] != "wpct_numfmt" and not setting[2].startswith(("/", "<")):
                problems.append(f"the settings copy's {setting[1]} is not an absolute path")
    return problems


def _runbook_hunks(runbook: str) -> str:
    """The diff hunks of RUNBOOK section 11, joined in order: every fenced ``diff`` block."""
    section = re.search(r"^### 11\..*?(?=^### |\Z)", runbook, flags=re.MULTILINE | re.DOTALL)
    if section is None:
        return ""
    blocks = re.findall(r"^```diff\n(.*?)^```", section.group(), flags=re.MULTILINE | re.DOTALL)
    return _hunk_text("".join(blocks))


def _hunk_text(diff: str) -> str:
    """A diff reduced to its hunk headers and changed lines, file headers dropped."""
    kept = [
        line
        for line in diff.split("\n")
        if line.startswith(("@@", "+", "-")) and not line.startswith(("--- ", "+++ "))
    ]
    return "\n".join(kept)


# --- The manifest (AAP 0.5.8) ---------------------------------------------------------------------

_SHA256 = re.compile(r"[0-9a-f]{64}")
_UTC_TIME = re.compile(r"\d{4}-\d{2}-\d{2}T\d{2}:\d{2}:\d{2}(?:\.\d+)?Z")
_ATTEMPT_ID = re.compile(r"[A-Za-z0-9][A-Za-z0-9_-]{0,63}")
_MANIFEST_KEYS = (
    "schema_version",
    "program",
    "run",
    "sas",
    "python",
    "inputs",
    "commands",
    "log",
    "files",
    "bridge",
)
_RUN_KEYS = ("run_id", "attempt", "started_utc", "finished_utc", "git_sha_tested")
_SAS_KEYS = ("sysvlong", "sas_stat_release", "encoding", "host", "options")
_SAS_OPTION_KEYS = (
    "wpct_numfmt",
    "wpct_encoding",
    "ENCODING",
    "LOCALE",
    "java_version",
    "saspy_version",
    "iom_host_configured",
)
_LOG_KEYS = ("path", "sha256", "syscc", "error_count", "warnings")
_COMMITTED_FILE_KEYS = ("path", "bytes", "sha256", "rows", "format", "keys", "columns", "committed")
_EXTERNAL_FILE_KEYS = ("committed", "bytes", "sha256", "rows")
_BRIDGE_KEYS = ("status", "log_counts_matched", "listing_cells_matched", "mismatches")
_LOG_COUNTS = len(_LOG_MAP)
_LISTING_CELLS = 46


class _Schema:
    """Collects the problems of one JSON document checked against a fixed schema."""

    def __init__(self) -> None:
        self.problems: list[str] = []

    def object(
        self, value: object, where: str, keys: Sequence[str], optional: Sequence[str] = ()
    ) -> bool:
        if not isinstance(value, dict):
            self.problems.append(f"{where} is not an object")
            return False
        missing = [key for key in keys if key not in value]
        unknown = sorted(str(key) for key in value if key not in keys and key not in optional)
        if missing:
            self.problems.append(f"{where} lacks {', '.join(missing)}")
        if unknown:
            self.problems.append(f"{where} has unknown keys {', '.join(unknown)}")
        return not missing and not unknown

    def text(self, value: object, where: str, pattern: re.Pattern[str] | None = None) -> bool:
        if not isinstance(value, str) or (pattern is not None and not pattern.fullmatch(value)):
            self.problems.append(f"{where} is not a {'valid ' if pattern else ''}string")
            return False
        return True

    def integer(self, value: object, where: str, minimum: int | None = 0) -> bool:
        if (
            isinstance(value, bool)
            or not isinstance(value, int)
            or (minimum is not None and value < minimum)
        ):
            self.problems.append(f"{where} is not an integer of at least {minimum}")
            return False
        return True

    def strings(self, value: object, where: str) -> bool:
        if not isinstance(value, list) or not all(isinstance(item, str) for item in value):
            self.problems.append(f"{where} is not a list of strings")
            return False
        return True


def _reject_duplicates(pairs: list[tuple[str, Any]]) -> dict[str, Any]:
    keys = [key for key, _ in pairs]
    if len(set(keys)) != len(keys):
        raise ValueError("repeats a key")
    return dict(pairs)


def _load_json(data: bytes) -> Any:
    """Parse UTF-8 JSON, refusing repeated keys and non-finite numbers."""

    def refuse(constant: str) -> float:
        raise ValueError(f"holds the non-finite number {constant}")

    return json.loads(
        data.decode("utf-8"), object_pairs_hook=_reject_duplicates, parse_constant=refuse
    )


def validate_manifest(manifest: object) -> tuple[Reason, ...]:
    """Check ``manifest.json`` against schema version 1 (failure-table row 2).

    Every key, type and enumeration of AAP 0.5.8 is checked; an unknown key, a wrong type, a
    missing required key, ``schema_version`` other than 1 or a missing or malformed ``bridge``
    each give a reason. Committed ``files`` entries have exactly ``path bytes sha256 rows format
    keys columns committed``; external ones exactly ``committed bytes sha256 rows``.
    """
    schema = _Schema()
    if not schema.object(manifest, "the manifest", _MANIFEST_KEYS, ("evidence",)):
        return tuple(_reason("2", f"manifest.json: {problem}") for problem in schema.problems)
    if manifest["schema_version"] != 1 or isinstance(manifest["schema_version"], bool):
        schema.problems.append("schema_version is not 1")
    if manifest["program"] != PROGRAM:
        schema.problems.append(f"program is not {PROGRAM}")
    run = manifest["run"]
    if schema.object(run, "run", _RUN_KEYS):
        schema.text(run["attempt"], "run.attempt", _ATTEMPT_ID)
        schema.text(run["git_sha_tested"], "run.git_sha_tested", _OBJECT_ID)
        for key in ("started_utc", "finished_utc"):
            schema.text(run[key], f"run.{key}", _UTC_TIME)
        if run["run_id"] != f"{PROGRAM}-{run['started_utc']}":
            schema.problems.append("run.run_id is not the program and run.started_utc")
    sas = manifest["sas"]
    if schema.object(sas, "sas", _SAS_KEYS):
        for key in ("sysvlong", "sas_stat_release", "encoding", "host"):
            schema.text(sas[key], f"sas.{key}")
        if schema.object(sas["options"], "sas.options", _SAS_OPTION_KEYS):
            for key in _SAS_OPTION_KEYS:
                schema.text(sas["options"][key], f"sas.options.{key}")
    python = manifest["python"]
    if schema.object(python, "python", ("version", "dependencies")):
        schema.text(python["version"], "python.version")
        dependencies = python["dependencies"]
        if not isinstance(dependencies, dict) or not all(
            isinstance(name, str) and isinstance(version, str)
            for name, version in dependencies.items()
        ):
            schema.problems.append("python.dependencies is not an object of strings")
    inputs = manifest["inputs"]
    if schema.object(
        inputs, "inputs", ("advs_xpt_sha256", "program_sha256", "launcher_sha256", "macros")
    ):
        for key in ("advs_xpt_sha256", "program_sha256", "launcher_sha256"):
            schema.text(inputs[key], f"inputs.{key}", _SHA256)
        macros = inputs["macros"]
        if schema.object(macros, "inputs.macros", LAUNCHER_MACROS):
            for name in LAUNCHER_MACROS:
                schema.text(macros[name], f"inputs.macros.{name}", _SHA256)
    schema.strings(manifest["commands"], "commands")
    log = manifest["log"]
    if schema.object(log, "log", _LOG_KEYS):
        schema.text(log["path"], "log.path")
        schema.text(log["sha256"], "log.sha256", _SHA256)
        schema.integer(log["syscc"], "log.syscc", None)
        schema.integer(log["error_count"], "log.error_count")
        schema.strings(log["warnings"], "log.warnings")
    files = manifest["files"]
    if not isinstance(files, list):
        schema.problems.append("files is not a list")
    else:
        for number, entry in enumerate(files, start=1):
            _check_file_entry(schema, entry, f"files[{number}]")
    if "evidence" in manifest and schema.object(
        manifest["evidence"], "evidence", ("path", "sha256")
    ):
        schema.text(manifest["evidence"]["path"], "evidence.path")
        schema.text(manifest["evidence"]["sha256"], "evidence.sha256", _SHA256)
    bridge = manifest["bridge"]
    if schema.object(bridge, "bridge", _BRIDGE_KEYS):
        if bridge["status"] not in ("match", "mismatch"):
            schema.problems.append("bridge.status is neither match nor mismatch")
        counted = schema.integer(bridge["log_counts_matched"], "bridge.log_counts_matched")
        counted &= schema.integer(bridge["listing_cells_matched"], "bridge.listing_cells_matched")
        schema.strings(bridge["mismatches"], "bridge.mismatches")
        if counted:
            complete = (
                bridge["log_counts_matched"] == _LOG_COUNTS
                and bridge["listing_cells_matched"] == _LISTING_CELLS
                and not bridge["mismatches"]
            )
            if (bridge["status"] == "match") != complete:
                schema.problems.append("bridge.status disagrees with its matched counts")
    return tuple(_reason("2", f"manifest.json: {problem}") for problem in schema.problems)


def _check_file_entry(schema: _Schema, entry: object, where: str) -> None:
    if not isinstance(entry, dict) or "committed" not in entry:
        schema.problems.append(f"{where} is not a file entry")
        return
    if entry["committed"] is True:
        if not schema.object(entry, where, _COMMITTED_FILE_KEYS):
            return
        if schema.text(entry["path"], f"{where}.path"):
            try:
                _relative_parts(entry["path"])
            except InputDataError:
                schema.problems.append(f"{where}.path is not a contained relative path")
        if entry["format"] not in _TABLE_FORMATS:
            schema.problems.append(f"{where}.format is not sas7bdat, csv or hex16")
        schema.strings(entry["keys"], f"{where}.keys")
        columns = entry["columns"]
        if not isinstance(columns, list):
            schema.problems.append(f"{where}.columns is not a list")
        else:
            for position, column in enumerate(columns, start=1):
                label = f"{where}.columns[{position}]"
                if schema.object(column, label, ("name", "type", "length")):
                    schema.text(column["name"], f"{label}.name")
                    if column["type"] not in ("num", "char"):
                        schema.problems.append(f"{label}.type is neither num nor char")
                    schema.integer(column["length"], f"{label}.length", 1)
    elif entry["committed"] is False:
        if not schema.object(entry, where, _EXTERNAL_FILE_KEYS):
            return
    else:
        schema.problems.append(f"{where}.committed is not a boolean")
        return
    schema.integer(entry["bytes"], f"{where}.bytes")
    schema.text(entry["sha256"], f"{where}.sha256", _SHA256)
    schema.integer(entry["rows"], f"{where}.rows")


# --- Decoded SAS tables: HEX16 bits with their native pair (AAP 0.5.7, 0.6.3) --------------------


@dataclass(frozen=True)
class _IndexRow:
    """One validated ``evidence_index.csv`` row."""

    role: str
    run: str
    attempt_id: str
    table: str
    format: str
    stratum: str
    path: str
    bytes: int
    sha256: str
    raw_sha256: str
    rows: int | None
    committed: bool

    @property
    def identity(self) -> tuple[str, str, str, str, str]:
        return (self.run, self.role, self.table, self.format, self.stratum)


@dataclass(frozen=True, eq=False)
class _SasTable:
    """One captured table: HEX16 patterns for numerics, native text for character values.

    ``keys`` holds each row's normalized file key in HEX16 order: character key text with
    trailing blanks removed, numeric keys as the pattern of their ``<KEY>_hex16`` column.
    ``num`` and ``char`` map upper-cased column names to one value per row in the same order.
    """

    name: str
    spec: ReferenceTable
    stratum: str
    keys: tuple[tuple[Any, ...], ...]
    num: Mapping[str, tuple[int, ...]]
    char: Mapping[str, tuple[str, ...]]
    native_order: tuple[int, ...]
    names: Mapping[str, str]

    @property
    def rows(self) -> int:
        return len(self.keys)

    def index(self) -> dict[tuple[Any, ...], int]:
        return {key: position for position, key in enumerate(self.keys)}

    def has(self, column: str) -> bool:
        return column.upper() in self.num or column.upper() in self.char

    def patterns(self, column: str) -> tuple[int, ...]:
        return self.num[column.upper()]

    def texts(self, column: str) -> tuple[str, ...]:
        return self.char[column.upper()]

    def frame(self) -> pd.DataFrame:
        """The table decoded to a frame in native row order: missing numerics are NaN."""
        data: dict[str, object] = {}
        for upper, original in self.names.items():
            if upper in self.num:
                values = [
                    _bits_float(p) if not _non_finite(p) else math.nan for p in self.num[upper]
                ]
                data[original] = np.array(values, dtype="float64")
            elif upper in self.char:
                data[original] = list(self.char[upper])
        frame = pd.DataFrame(data)
        return frame.iloc[list(self.native_order)].reset_index(drop=True)


def _numeric_key_column(name: str) -> str:
    return f"{name}{_HEX_KEY_SUFFIX}"


def _build_sas_table(
    name: str,
    spec: ReferenceTable,
    stratum: str,
    hex_table: HexTable,
    native: NativeTable | None,
    decoder: DecoderTable | None,
    reasons: list[Reason],
) -> _SasTable | None:
    """Pair one HEX16 file with its native file and cross-check them cell by cell (row 5).

    Key sets must be equal in both directions, each key once on each side; a finite native value
    must carry the HEX16 bits; a missing cell's marker must name the code the decoder gives; every
    native numeric column must have a HEX16 counterpart under its own name or as ``<KEY>_hex16``.
    """
    label = f"{name}{f' ({stratum})' if stratum else ''}"
    before = len(reasons)
    key_types = [spec.column_type(column) or "char" for column in spec.key]
    hex_columns = {column.upper(): column for column in hex_table.patterns}
    num: dict[str, tuple[int, ...]] = {}
    for upper, original in hex_columns.items():
        target = upper
        if upper.endswith(_HEX_KEY_SUFFIX.upper()):
            base = upper[: -len(_HEX_KEY_SUFFIX)]
            if base in {key.upper() for key in spec.key}:
                target = base
        num[target] = hex_table.patterns[original]
    keys: list[tuple[Any, ...]] = []
    bad_numeric_keys = 0
    for row, key_text in enumerate(hex_table.keys):
        normalized: list[Any] = []
        for column, kind, text in zip(spec.key, key_types, key_text, strict=True):
            if kind == "char":
                normalized.append(text)
                continue
            pattern_column = num.get(column.upper())
            if pattern_column is None:
                normalized.append(None)
                bad_numeric_keys += 1
                continue
            pattern = pattern_column[row]
            value = _bits_float(pattern)
            if (
                _non_finite(pattern)
                or not value.is_integer()
                or not re.fullmatch(r"-?\d+", text)
                or int(text) != int(value)
            ):
                bad_numeric_keys += 1
            normalized.append(pattern)
        keys.append(tuple(normalized))
    if bad_numeric_keys:
        reasons.append(
            _reason(
                "5",
                f"{label}: {bad_numeric_keys} numeric key cells lack an integer-valued HEX16 "
                "counterpart equal to their key text",
            )
        )
    for key in [
        key.upper() for key, kind in zip(spec.key, key_types, strict=True) if kind == "num"
    ]:
        if _numeric_key_column(key).upper() not in hex_columns:
            reasons.append(_reason("5", f"{label}: numeric key {key} has no {key}_hex16 column"))
    if decoder is not None:
        unverified = sum(
            1
            for patterns in num.values()
            for pattern in patterns
            if classify(pattern, decoder) is None
        )
        if unverified:
            reasons.append(
                _reason("5", f"{label}: {unverified} cells hold an unverified missing pattern")
            )
    if native is None:
        reasons.append(_reason("5", f"{label}: the native file is unavailable"))
        return None
    names = {column.name.upper(): column.name for column in native.columns}
    native_numeric = {column.name.upper() for column in native.columns if column.type == "num"}
    missing_counterparts = sorted(native_numeric - set(num))
    if missing_counterparts:
        reasons.append(
            _reason(
                "5",
                f"{label}: {len(missing_counterparts)} numeric columns have no HEX16 counterpart",
            )
        )
    extra_hex = sorted(set(num) - native_numeric)
    if extra_hex:
        reasons.append(
            _reason("5", f"{label}: {len(extra_hex)} HEX16 columns have no numeric native column")
        )
    native_keys = []
    frame = native.frame
    for position in range(len(frame)):
        normalized = []
        for column, kind in zip(spec.key, key_types, strict=True):
            found = _find_column(frame.columns, column)
            if found is None:
                normalized.append(None)
                continue
            value = frame[found].iloc[position]
            if kind == "char":
                normalized.append(_trim(value))
            else:
                markers = native.markers.get(found)
                missing = markers is not None and markers[position] is not None
                normalized.append(None if missing else float_bits(value))
        native_keys.append(tuple(normalized))
    hex_index = {key: position for position, key in enumerate(keys)}
    native_index: dict[tuple[Any, ...], int] = {}
    duplicated = 0
    for position, key in enumerate(native_keys):
        if key in native_index:
            duplicated += 1
        native_index[key] = position
    if duplicated or len(hex_index) != len(keys):
        reasons.append(_reason("5", f"{label}: a key is duplicated in the reference file"))
    only_hex = len(set(hex_index) - set(native_index))
    only_native = len(set(native_index) - set(hex_index))
    if only_hex or only_native:
        reasons.append(
            _reason(
                "5",
                f"{label}: the HEX16 and native key sets differ ({only_hex} keys only in HEX16, "
                f"{only_native} only in the native file)",
            )
        )
    if len(reasons) > before:
        return None
    aligned = [native_index[key] for key in keys]
    disagreements = 0
    for upper, patterns in num.items():
        native_name = names.get(upper)
        if native_name is None or native_name not in native.markers:
            continue
        values = frame[native_name].to_numpy(dtype="float64")
        markers = native.markers[native_name]
        for row, pattern in enumerate(patterns):
            position = aligned[row]
            marker = markers[position]
            if marker is None:
                if _non_finite(pattern) or float_bits(values[position]) != pattern:
                    disagreements += 1
            elif decoder is None or classify(pattern, decoder) != marker:
                disagreements += 1
    if disagreements:
        reasons.append(
            _reason(
                "5", f"{label}: the HEX16 and sas7bdat values disagree on {disagreements} cells"
            )
        )
        return None
    for column in native.columns:
        if column.type == "num" and column.length < 8:
            reasons.append(
                _warning(
                    f"{label}: column {column.name} is stored in {column.length} bytes and is "
                    "compared as its 8-byte in-memory pattern"
                )
            )
    char = {
        upper: tuple(_trim(frame[original].iloc[aligned[row]]) for row in range(len(keys)))
        for upper, original in names.items()
        if upper not in native_numeric
    }
    return _SasTable(
        name=name,
        spec=spec,
        stratum=stratum,
        keys=tuple(keys),
        num=MappingProxyType(num),
        char=MappingProxyType(char),
        native_order=tuple(sorted(range(len(keys)), key=lambda row: aligned[row])),
        names=MappingProxyType(names),
    )


# --- Admission of the reference evidence (AAP 0.5.6-0.5.8, 0.6.4 rows 1-5) -----------------------


@dataclass(frozen=True, eq=False)
class AdmittedEvidence:
    """The verified evidence a comparison and the triage read; built only by admission.

    ``tables`` maps ``(run, table)`` to a decoded table (HEX16 bits with its native pair);
    ``hex_tables`` maps ``(run, table)`` to every parsed HEX16 file, baseline ones included;
    ``texts`` maps ``(run, role)`` to each committed redacted text; ``aliasing`` maps a stratum
    label to the established SAS aliasing of each ``(EFFECT, LEVEL)``; ``glm_specs`` maps a
    stratum label to the recorded ``where``, ``class`` and ``model`` texts.
    """

    references_dir: Path
    external_dir: Path | None
    manifest: Mapping[str, Any]
    cardinality: Cardinality
    decoder: DecoderTable | None
    tables: Mapping[tuple[str, str], _SasTable]
    hex_tables: Mapping[tuple[str, str], HexTable]
    texts: Mapping[tuple[str, str], str]
    loader_csvs: Mapping[str, bytes]
    findings: tuple[TriageFinding, ...]
    evidence_bytes: bytes | None
    aliasing: Mapping[str, Mapping[tuple[str, str], bool]]
    glm_specs: Mapping[str, Mapping[str, str]]
    subject_values: frozenset[str]
    attempts: Mapping[str, str]

    def table(self, name: str, run: str = "final") -> _SasTable | None:
        return self.tables.get((run, name))


@dataclass(frozen=True, eq=False)
class Admission:
    """What admitting one references folder established.

    ``reasons`` lists every admission finding (rows 1-5) and warnings. ``evidence`` is ``None``
    when the folder could not be read far enough to decode its tables; comparisons run only when
    :attr:`admitted` is true.
    """

    reasons: tuple[Reason, ...]
    evidence: AdmittedEvidence | None
    manifest_valid: bool
    release: tuple[str, str] | None
    manifest_sha256: str | None
    bridge: BridgeResult | None
    committed_files: tuple[tuple[str, str], ...]
    external_files: tuple[tuple[str, str], ...]
    warnings: WarningClasses | None
    subject_evidence: SubjectEvidence | None
    capture_revision: str | None

    @property
    def admitted(self) -> bool:
        return not (_rows_of(self.reasons) & _ADMISSION_ROWS)


def _text_lines(text: str) -> list[str]:
    """Lines as ``sas_reference`` numbers them: split on LF, CR and trailing blanks dropped."""
    lines = text.split("\n")
    if lines and lines[-1] == "":
        lines.pop()
    return [line.rstrip("\r").rstrip(" ") for line in lines]


class _Admitter:
    """One admission run over a references folder and, in full scope, its external store."""

    def __init__(
        self,
        references_dir: str | os.PathLike[str],
        external_dir: str | os.PathLike[str] | None,
        *,
        scope: str,
        evidence_path: str | os.PathLike[str] | None,
        run_record: RunRecord | None,
        paths: RepoPaths,
    ) -> None:
        if scope not in ("committed", "full"):
            raise ValueError(f"scope must be 'committed' or 'full', got {scope!r}")
        self.root = Path(references_dir)
        self.external = None if external_dir is None else Path(external_dir)
        self.scope = scope
        self.evidence_path = None if evidence_path is None else Path(evidence_path)
        self.run_record = run_record
        self.paths = paths
        self.reasons: list[Reason] = []
        self.manifest: dict[str, Any] = {}
        self.manifest_sha: str | None = None
        self.committed_bytes: dict[str, bytes] = {}
        self.bound: dict[tuple[str, str, str, str, str], bytes] = {}
        self.index_rows: dict[tuple[str, str, str, str, str], _IndexRow] = {}
        self.natives: dict[tuple[str, str], NativeTable | None] = {}
        self.catalog: dict[tuple[str, str, str, str], list[NativeColumn]] = {}
        self.hex_cache: dict[tuple[str, str, str, str, str], HexTable | None] = {}
        self.cardinality: Cardinality | None = None
        self.index_path = ""
        self.attempts: dict[str, str] = {}
        self.evidence_bytes: bytes | None = None
        self.decoder: DecoderTable | None = None
        self.tables: dict[tuple[str, str], _SasTable] = {}
        self.hex_tables: dict[tuple[str, str], HexTable] = {}
        self.native_tables: dict[tuple[str, str], NativeTable] = {}
        self.texts: dict[tuple[str, str], str] = {}
        self.bridge: BridgeResult | None = None
        self.warnings: WarningClasses | None = None
        self.aliasing: dict[str, dict[tuple[str, str], bool]] = {}
        self.glm_specs: dict[str, dict[str, str]] = {}
        self.findings: tuple[TriageFinding, ...] = ()
        self.subject_values: frozenset[str] = frozenset()
        self.copies = _PrivateCopies()

    def add(self, row: str, text: str) -> None:
        self.reasons.append(_reason(row, text))

    # --- reading ------------------------------------------------------------------------------

    def _native(self, area: str, relative: str, data: bytes) -> NativeTable | None:
        cache = (area, relative)
        if cache not in self.natives:
            try:
                self.natives[cache] = _read_native(self.copies.write(area, relative, data))
            except Exception:  # noqa: BLE001 - any reader failure leaves the file unreadable
                self.natives[cache] = None
        return self.natives[cache]

    def _rows(self, area: str, relative: str, file_format: str, data: bytes) -> int | None:
        if file_format == "sas7bdat":
            native = self._native(area, relative, data)
            return None if native is None else len(native.frame)
        try:
            return len(_parse_csv(data)[1])
        except ValueError:
            return None

    def _read(self, root: Path, relative: str) -> tuple[bytes | None, str | None]:
        try:
            return read_contained(root, relative), None
        except FileNotFoundError:
            return None, "is missing"
        except (InputDataError, OSError):
            return None, "is not a contained regular file with one hard link"

    # --- the stages ------------------------------------------------------------------------------

    def run(self) -> Admission:
        try:
            self._admit()
        finally:
            self.copies.close()
        return self._result()

    def _admit(self) -> None:
        if not self._manifest():
            return
        try:
            self.cardinality = pinned_cardinality(self.paths)
        except InputDataError as exc:
            self.add("5", f"the pinned cardinality cannot be read from the shipped log: {exc}")
            return
        self._committed_files()
        self._evidence_file()
        if not self._index():
            return
        self._external()
        self._catalog()
        self._tables()
        self._subject_values()
        if self.scope == "full":
            self._bindings()
            self._acceptance()
            self._bridge()
            self._aliasing()
            self._findings()

    def _manifest(self) -> bool:
        if not os.path.lexists(self.root):
            self.add("1", "the --references directory does not exist")
            return False
        if not _is_directory(self.root):
            self.add("1", "the --references path is not a directory reached without links")
            return False
        data, problem = self._read(self.root, "manifest.json")
        if data is None:
            self.add(
                "1",
                "the --references directory has no manifest.json"
                if problem == "is missing"
                else f"manifest.json {problem}",
            )
            return False
        try:
            manifest = _load_json(data)
        except (UnicodeDecodeError, ValueError, RecursionError):
            self.add("2", "manifest.json is not valid JSON")
            return False
        problems = validate_manifest(manifest)
        if problems:
            self.reasons.extend(problems)
            return False
        self.manifest = manifest
        self.manifest_sha = _sha256(data)
        return True

    def _committed_files(self) -> None:
        seen: set[str] = set()
        for entry in self.manifest["files"]:
            if not entry["committed"]:
                continue
            path = entry["path"]
            if path in seen:
                self.add("3", f"{path} is listed twice in the manifest")
                continue
            seen.add(path)
            data, problem = self._read(self.root, path)
            if data is None:
                self.add("3", f"the listed committed file {path} {problem}")
                continue
            if len(data) != entry["bytes"] or _sha256(data) != entry["sha256"]:
                self.add("3", f"{path}: its SHA-256 or size differs from the manifest")
                continue
            rows = self._rows("golden", path, entry["format"], data)
            if rows is None:
                self.add("3", f"{path}: its rows cannot be counted as {entry['format']}")
                continue
            if rows != entry["rows"]:
                self.add("3", f"{path}: its row count differs from the manifest")
                continue
            self.committed_bytes[path] = data

    def _evidence_file(self) -> None:
        entry = self.manifest.get("evidence")
        if self.evidence_path is not None:
            target = self.evidence_path
        else:
            target = self.root / (entry["path"] if entry else "recomputation_evidence.json")
        absolute = Path(os.path.abspath(target))
        data, problem = self._read(absolute.parent, absolute.name)
        if entry is None:
            if data is not None:
                self.reasons.append(
                    _warning(
                        "an evidence file is present but the manifest has no evidence entry, so "
                        "nothing authenticates it and it is ignored"
                    )
                )
            return
        if data is None:
            self.add("3", f"the evidence file the manifest's evidence entry names {problem}")
        elif _sha256(data) != entry["sha256"]:
            self.add("3", "the manifest's evidence entry does not match the evidence file opened")
        else:
            self.evidence_bytes = data

    def _index(self) -> bool:
        entries = [
            entry
            for entry in self.manifest["files"]
            if entry["committed"]
            and entry["format"] == "csv"
            and entry["keys"] == list(_INDEX_KEYS)
        ]
        if len(entries) != 1:
            self.add("5", f"the manifest binds {len(entries)} evidence indexes, not one")
            return False
        self.index_path = entries[0]["path"]
        data = self.committed_bytes.get(self.index_path)
        if data is None:
            return False
        rows = self._parse_index(data)
        if rows is None:
            return False
        counts = Counter(row.identity for row in rows)
        duplicated = sum(1 for count in counts.values() if count > 1)
        if duplicated:
            self.add("5", f"{duplicated} evidence-index bindings are duplicated")
        unknown = [row for row in rows if row.identity not in _BINDING_BY_IDENTITY]
        if unknown:
            self.add("5", f"{len(unknown)} evidence-index rows bind no known evidence role")
        for row in rows:
            binding = _BINDING_BY_IDENTITY.get(row.identity)
            if binding is not None and binding.committed != row.committed:
                self.add("5", f"the {row.run} {row.role} {row.format} binding has the wrong store")
            if counts[row.identity] == 1 and binding is not None:
                self.index_rows[row.identity] = row
        evidence_required = "evidence" in self.manifest
        baseline_required = any(row.run == "baseline" for row in rows) or (
            self.run_record is not None and self.run_record.gate_decision == "capture"
        )
        missing = [
            binding
            for binding in REQUIRED_EVIDENCE
            if counts[binding.identity] == 0
            and (
                binding.condition == "always"
                or (binding.condition == "evidence" and evidence_required)
                or (binding.condition == "baseline" and baseline_required)
            )
        ]
        if missing:
            names = ", ".join(sorted({f"{b.run} {b.role} {b.format}" for b in missing})[:12])
            self.add("5", f"{len(missing)} required evidence files are not bound: {names}")
        attempts: dict[str, set[str]] = {}
        for row in rows:
            attempts.setdefault(row.run, set()).add(row.attempt_id)
        self.attempts = {run: next(iter(ids)) for run, ids in attempts.items() if len(ids) == 1}
        for run, ids in attempts.items():
            if len(ids) != 1:
                self.add("5", f"the {run} run's index rows name {len(ids)} attempts, not one")
        if self.attempts.get("final") != self.manifest["run"]["attempt"]:
            self.add("5", "the final run's attempt in the index is not the manifest's run.attempt")
        self._committed_rows(rows)
        return True

    def _parse_index(self, data: bytes) -> list[_IndexRow] | None:
        try:
            header, records = _parse_csv(data)
        except ValueError as exc:
            self.add("5", f"the evidence index {exc}")
            return None
        if tuple(header) != EVIDENCE_INDEX_COLUMNS:
            self.add("5", "the evidence index does not have the evidence-index columns")
            return None
        rows = []
        bad = 0
        for record in records:
            value = dict(zip(header, record, strict=True))
            try:
                rows.append(_index_row(value))
            except ValueError:
                bad += 1
        if bad:
            self.add("5", f"{bad} evidence-index rows are malformed")
        return rows

    def _committed_rows(self, rows: list[_IndexRow]) -> None:
        manifest_paths = {
            entry["path"]: entry for entry in self.manifest["files"] if entry["committed"]
        }
        indexed: set[str] = set()
        for row in rows:
            if not row.committed:
                continue
            indexed.add(row.path)
            data = self.committed_bytes.get(row.path)
            if data is None and row.path not in manifest_paths:
                data, problem = self._read(self.root, row.path)
                if data is None:
                    self.add("5", f"the indexed committed file {row.path} {problem}")
                    continue
            if data is None:
                continue
            if not self._row_matches(row, data, "golden"):
                continue
            if row.format in _TABLE_FORMATS:
                entry = manifest_paths.get(row.path)
                if entry is None or entry["sha256"] != row.sha256 or entry["format"] != row.format:
                    self.add(
                        "5", f"the index binds {row.path}, which the manifest does not list so"
                    )
                    continue
            if row.identity in self.index_rows:
                self.bound[row.identity] = data
        unlisted_manifest = set(manifest_paths) - indexed - {self.index_path}
        if unlisted_manifest:
            self.add(
                "5", f"the manifest lists {len(unlisted_manifest)} files the index does not bind"
            )
        try:
            present = set(list_contained(self.root))
        except (FileNotFoundError, InputDataError, OSError):
            self.add("5", "the golden folder holds a link or a special file")
            return
        unlisted = present - indexed - {"manifest.json", self.index_path}
        if unlisted:
            self.add("5", f"{len(unlisted)} files in the golden folder are not listed in the index")
        for table, name in zip(_LOADER_TABLES, LOADER_CSV_NAMES, strict=True):
            row = self.index_rows.get(("final", table, table, "csv", ""))
            if row is not None and row.path != name:
                self.add(
                    "5", f"the final {table} CSV is not the loader file {name} at the top level"
                )

    def _row_matches(self, row: _IndexRow, data: bytes, area: str) -> bool:
        if len(data) != row.bytes or _sha256(data) != row.sha256:
            self.add(
                "5", f"the {row.run} {row.role} {row.format} file does not match its index row"
            )
            return False
        if row.format in _TABLE_FORMATS:
            rows = self._rows(area, row.path, row.format, data)
            if rows is None or rows != row.rows:
                self.add(
                    "5",
                    f"the {row.run} {row.role} {row.format} file's rows differ from its index row",
                )
                return False
        return True

    def _external(self) -> None:
        if self.scope != "full":
            return
        if self.external is None:
            self.add(
                "5",
                "no external evidence store was supplied (--external-evidence or "
                "$WPCT_EXTERNAL_EVIDENCE), so the subject-level evidence cannot be admitted",
            )
            return
        if not _is_directory(self.external):
            self.add("5", "the external evidence store is not a directory reached without links")
            self.external = None
            return
        # External entries carry no path (K17), so they pair with index rows as a multiset of
        # (bytes, sha256, rows): byte-identical files, such as a baseline HEX16 equal to the final
        # one, are two entries matched by two rows.
        external_entries: Counter[tuple[int, str, int]] = Counter(
            (entry["bytes"], entry["sha256"], entry["rows"])
            for entry in self.manifest["files"]
            if not entry["committed"]
        )
        matched: Counter[tuple[int, str, int]] = Counter()
        for row in self.index_rows.values():
            if row.committed:
                if row.format == "text":
                    self._raw_copy(row)
                continue
            data, problem = self._read(self.external, row.path)
            if data is None:
                self.add("5", f"the external {row.run} {row.role} {row.format} file {problem}")
                continue
            if not self._row_matches(row, data, "external"):
                continue
            if row.format in _TABLE_FORMATS:
                identity = (row.bytes, row.sha256, int(row.rows or 0))
                if matched[identity] >= external_entries[identity]:
                    self.add(
                        "5",
                        f"the external {row.run} {row.role} {row.format} file matches no "
                        "remaining external manifest entry",
                    )
                    continue
                matched[identity] += 1
            self.bound[row.identity] = data
        unmatched = sum((external_entries - matched).values())
        if unmatched:
            self.add("5", f"the manifest lists {unmatched} external files the index does not bind")

    def _raw_copy(self, row: _IndexRow) -> None:
        committed = self.bound.get(row.identity)
        if committed is None:
            return
        if not _SHA256.fullmatch(row.raw_sha256):
            self.add("5", f"the {row.run} {row.role} index row has no raw_sha256")
            return
        data, problem = self._read(self.external, f"raw/{Path(row.path).name}")
        if data is None:
            self.add("5", f"the raw copy of the {row.run} {row.role} {problem}")
            return
        if _sha256(data) != row.raw_sha256:
            self.add("5", f"the raw copy of the {row.run} {row.role} does not match its raw_sha256")
            return
        if not consistent_substitution(committed.decode("latin-1"), data.decode("latin-1")):
            self.add(
                "5",
                f"the raw copy of the {row.run} {row.role} is not the committed text with each "
                "redaction token replaced consistently",
            )
            return
        self.bound[("raw", *row.identity[1:])] = data

    def _catalog(self) -> None:
        data = self.bound.get(("final", "external_columns", "", "csv", ""))
        if data is None:
            return
        try:
            header, records = _parse_csv(data)
        except ValueError as exc:
            self.add("5", f"external_columns.csv {exc}")
            return
        if tuple(header) != EXTERNAL_COLUMNS_COLUMNS:
            self.add("5", "external_columns.csv does not have the column-catalog columns")
            return
        bad = 0
        for record in records:
            value = dict(zip(header, record, strict=True))
            if value["type"] not in ("num", "char") or not value["length"].isdigit():
                bad += 1
                continue
            key = (value["role"], value["run"], value["table"], value["stratum"])
            self.catalog.setdefault(key, []).append(
                NativeColumn(value["column"], value["type"], int(value["length"]))
            )
        if bad:
            self.add("5", f"external_columns.csv has {bad} malformed rows")

    def _table_files(self) -> list[tuple[str, str, str, str]]:
        """The (run, role, table, stratum) of every bound HEX16 table this scope admits."""
        wanted = []
        for binding in REQUIRED_EVIDENCE:
            if binding.format != "hex16":
                continue
            if not binding.committed and self.scope != "full":
                continue
            if binding.identity in self.index_rows:
                wanted.append((binding.run, binding.role, binding.table, binding.stratum))
        return wanted

    def _tables(self) -> None:
        decoder_hex = self._hex("final", "decoder_check", "decoder_check", "")
        decoder_native = self._native_of("final", "decoder_check", "decoder_check", "")
        if decoder_hex is not None:
            rows = {
                key[0]: value
                for key, value in zip(
                    decoder_hex.keys, decoder_hex.pattern_column("VALUE") or (), strict=False
                )
            }
            self.decoder, problems = build_decoder_table(rows, decoder_native)
            for problem in problems:
                self.add("5", problem)
        for run, role, table, stratum in self._table_files():
            hex_table = self._hex(run, role, table, stratum)
            self._csv_check(run, role, table, stratum)
            if hex_table is None:
                continue
            self.hex_tables[(run, table)] = hex_table
            if run == "baseline":
                continue
            native = self._native_of(run, role, table, stratum)
            if native is not None:
                self.native_tables[(run, table)] = native
            spec = REFERENCE_TABLES["glm_input" if role == "glm_input" else role]
            built = _build_sas_table(
                table, spec, stratum, hex_table, native, self.decoder, self.reasons
            )
            if built is not None:
                self.tables[(run, table)] = built

    def _hex(self, run: str, role: str, table: str, stratum: str) -> HexTable | None:
        identity = (run, role, table, "hex16", stratum)
        if identity in self.hex_cache:
            return self.hex_cache[identity]
        data = self.bound.get(identity)
        parsed = None
        if data is not None:
            spec = REFERENCE_TABLES["glm_input" if role == "glm_input" else role]
            parsed, problems = parse_hex16_file(data, spec.key)
            for problem in problems:
                self.add("5", f"{run} {table}: {problem}")
        self.hex_cache[identity] = parsed
        return parsed

    def _csv_check(self, run: str, role: str, table: str, stratum: str) -> None:
        data = self.bound.get((run, role, table, "csv", stratum))
        if data is None:
            return
        spec = REFERENCE_TABLES["glm_input" if role == "glm_input" else role]
        try:
            header = _parse_csv(data)[0]
        except ValueError as exc:
            self.add("5", f"{run} {table} CSV {exc}")
            return
        numeric = [
            name
            for name in header
            if spec.column_type(name) == "num"
            or (spec.extra_numeric and spec.column_type(name) is None)
        ]
        for problem in check_csv_bytes(data, numeric):
            self.add("5", f"{run} {table} CSV: {problem}")

    def _native_of(self, run: str, role: str, table: str, stratum: str) -> NativeTable | None:
        identity = (run, role, table, "sas7bdat", stratum)
        data = self.bound.get(identity)
        row = self.index_rows.get(identity)
        if data is None or row is None:
            return None
        area = "golden" if row.committed else "external"
        native = self._native(area, row.path, data)
        if native is None:
            self.add("5", f"{run} {table}: the native file cannot be read")
            return None
        if row.committed:
            entry = next(
                (e for e in self.manifest["files"] if e["committed"] and e["path"] == row.path),
                None,
            )
            expected = (
                [NativeColumn(c["name"], c["type"], c["length"]) for c in entry["columns"]]
                if entry is not None
                else []
            )
        else:
            expected = self.catalog.get((role, run, table, stratum), [])
        if list(native.columns) != expected:
            source = "manifest columns" if row.committed else "external column catalog"
            self.add(
                "5",
                f"{run} {table}: the native column names, types or storage widths differ from "
                f"the {source}",
            )
        return native

    def _bindings(self) -> None:
        """Bind the inputs, the launcher and its settings copy to the capture revision (row 5)."""
        manifest = self.manifest
        inputs = manifest["inputs"]
        repo = self.paths.repo_root

        def digest(relative: str) -> str | None:
            try:
                return _sha256(read_contained(repo, relative))
            except (InputDataError, OSError):
                return None

        advs = self.paths.input_xpt(PROGRAM).relative_to(repo).as_posix()
        if digest(advs) != inputs["advs_xpt_sha256"]:
            self.add("5", f"inputs.advs_xpt_sha256 differs from the repository's {advs}")
        if digest(_PROGRAM_INPUT) != inputs["program_sha256"]:
            self.add("5", f"inputs.program_sha256 differs from the repository's {_PROGRAM_INPUT}")
        differing = [
            name for name, path in _MACRO_INPUTS.items() if digest(path) != inputs["macros"][name]
        ]
        if differing:
            self.add("5", f"inputs.macros differs from the repository for {len(differing)} macros")
        tested = manifest["run"]["git_sha_tested"]
        launcher = _blob_bytes(tested, _LAUNCHER_RELATIVE, repo)
        if launcher is None:
            self.add("5", "the launcher has no blob at run.git_sha_tested")
        elif _sha256(launcher) != inputs["launcher_sha256"]:
            self.add("5", "inputs.launcher_sha256 is not the launcher's blob at run.git_sha_tested")
        if not is_ancestor(tested, "HEAD", repo):
            self.add("5", "run.git_sha_tested is not an ancestor of HEAD")
        uploaded = self.bound.get(("final", "launcher_uploaded", "", "text", ""))
        raw_settings = self.bound.get(("raw", "launcher_settings_diff", "", "text", ""))
        if launcher is not None and uploaded is not None and raw_settings is not None:
            numfmt = manifest["sas"]["options"]["wpct_numfmt"]
            for problem in _settings_problems(launcher, uploaded, raw_settings, numfmt):
                self.add("5", problem)
        if any(row.run == "baseline" for row in self.index_rows.values()):
            raw_instrumentation = self.bound.get(
                ("raw", "launcher_instrumentation_diff", "", "text", "")
            )
            runbook = _blob_bytes(tested, _RUNBOOK_RELATIVE, repo)
            if raw_instrumentation is None or runbook is None:
                self.add(
                    "5", "the launcher instrumentation diff or RUNBOOK section 11 is unavailable"
                )
            elif _hunk_text(raw_instrumentation.decode("latin-1")) != _runbook_hunks(
                runbook.decode("latin-1")
            ):
                self.add(
                    "5",
                    "the launcher instrumentation diff differs from the RUNBOOK section 11 hunks",
                )

    def _text(self, run: str, role: str) -> str | None:
        data = self.bound.get((run, role, "", "text", ""))
        return None if data is None else data.decode("latin-1")

    def _acceptance(self) -> None:
        """Recompute every capture-acceptance condition from the bound artefacts (row 4)."""
        manifest = self.manifest
        for identity, data in self.bound.items():
            if identity[0] != "raw" and identity[3] == "text":
                self.texts[(identity[0], identity[1])] = data.decode("latin-1")
        session = self._text("final", "session_log")
        program = self._text("final", "program_log")
        hex16 = self._text("final", "hex16_log")
        listing = self._text("final", "program_listing")
        if session is None or program is None or hex16 is None or listing is None:
            self.add("4", "the final session, program or HEX16 log or the listing is missing")
            return
        for problem in completion_status(session):
            self.add("4", problem)
        log = manifest["log"]
        session_row = self.index_rows.get(("final", "session_log", "", "text", ""))
        if (
            session_row is None
            or log["path"] != session_row.path
            or log["sha256"] != session_row.sha256
        ):
            self.add("4", "the manifest's log entry does not name the bound session log")
        if log["syscc"] != 0:
            self.add("4", "the manifest's log.syscc is not 0")
        errors = sum(len(error_lines(text)) for text in (session, program, hex16))
        if log["error_count"] != 0:
            self.add("4", "the manifest's log.error_count is not 0 (a partial capture)")
        if errors:
            self.add(
                "4", f"{errors} lines beginning ERROR stand in the session, program or HEX16 log"
            )
        elif log["error_count"] != errors:
            self.add("4", "the manifest's log.error_count differs from the logs")
        for name, text in (("session", session), ("program", program), ("HEX16", hex16)):
            lines = row_count_warnings(text)
            if lines:
                self.add("4", f"the {name} log holds {len(lines)} launcher row-count warnings")
        for problem in check_staged_diff(self._text("final", "staged_diff") or "", "instrumented"):
            self.add("4", f"final staged copy: {problem}")
        self._control_acceptance(program, listing)
        self._baseline_acceptance()
        self._shapes()
        self._glm_input_consistency()
        control_program = self._text("control", "control_program_log")
        self.warnings = classify_warnings(
            session_log=session,
            program_log=program,
            hex16_log=hex16,
            control_program_log=control_program,
            capture_attempt=self.attempts.get("final", ""),
            control_attempt=self.attempts.get("control", ""),
        )
        if self.warnings.rejecting:
            self.add("4", f"{len(self.warnings.rejecting)} warnings reject the capture")
        for text in self.warnings.unexpected:
            self.reasons.append(
                _warning(f"unexpected capture warning: {_shown_log_text(text, self)}")
            )
        if list(self.warnings.expected) != list(log["warnings"]):
            self.add(
                "4", "the manifest's log.warnings differs from the expected warnings in the logs"
            )

    def _control_acceptance(self, program: str, listing: str) -> None:
        control_session = self._text("control", "control_session_log")
        control_program = self._text("control", "control_program_log")
        control_listing = self._text("control", "control_listing")
        control_diff = self._text("control", "control_staged_diff")
        if None in (control_session, control_program, control_listing, control_diff):
            self.add("4", "the control logs, listing or staged diff are missing")
            return
        for problem in check_staged_diff(control_diff, "control"):
            self.add("4", f"control staged copy: {problem}")
        for problem in control_accepted(
            control_session, control_program, control_listing, paths=self.paths
        ):
            self.add("4", f"control: {problem}")
        for problem in control_agreement(
            program,
            control_program,
            capture_attempt=self.attempts.get("final", ""),
            control_attempt=self.attempts.get("control", ""),
        ):
            self.add("4", f"control agreement: {problem}")
        for problem in listing_agreement(listing, control_listing):
            self.add("4", f"control agreement: {problem}")

    def _baseline_acceptance(self) -> None:
        if not any(row.run == "baseline" for row in self.index_rows.values()):
            return
        session = self._text("baseline", "baseline_session_log")
        program = self._text("baseline", "baseline_program_log")
        if session is None or program is None:
            self.add("4", "the baseline session or program log is missing")
            return
        for problem in completion_status(session):
            self.add("4", f"baseline: {problem}")
        errors = len(error_lines(session)) + len(error_lines(program))
        if errors:
            self.add("4", f"baseline: {errors} lines beginning ERROR stand in its logs")
        capture = {
            name: self.hex_tables.get(("final", name))
            for name in ("css_stats", "parameter_estimates", "css_anadata")
        }
        baseline = {name: self.hex_tables.get(("baseline", name)) for name in capture}
        # A file that was not admitted already stands as a row-5 reason; the agreement it would
        # take part in cannot be verified, which is row 5 too, not a rejected capture (row 4).
        available = [name for name in capture if capture[name] and baseline[name]]
        unavailable = [name for name in capture if name not in available]
        if unavailable:
            self.add(
                "5",
                "baseline agreement cannot be checked: the capture or baseline HEX16 file of "
                f"{', '.join(unavailable)} was not admitted",
            )
        for problem in baseline_agreement(
            {name: capture[name] for name in available},
            {name: baseline[name] for name in available},
        ):
            self.add("4", f"baseline agreement: {problem}")

    def _shapes(self) -> None:
        """Each table's columns, types, rows and rows per stratum (AAP 0.5.6 Shapes, Row counts)."""
        for (run, name), table in self.tables.items():
            native = self.native_tables.get((run, name))
            if native is None:
                continue
            spec = table.spec
            fixed = {column.name.upper(): column.type for column in spec.columns}
            present = {column.name.upper(): column.type for column in native.columns}
            if spec.extra_numeric:
                extra = {key: kind for key, kind in present.items() if key not in fixed}
                shape_ok = (
                    set(fixed) <= set(present)
                    and all(kind == "num" for kind in extra.values())
                    and len(extra) == spec.rows_per_stratum
                )
            else:
                shape_ok = set(present) == set(fixed)
            if not shape_ok or any(present.get(key, kind) != kind for key, kind in fixed.items()):
                self.add("4", f"{name}: its columns or types differ from the reference table shape")
            hex_rows = self.hex_tables[(run, name)].rows
            expected = spec.expected_rows(self.cardinality, table.stratum or None)
            if table.rows != expected or hex_rows != expected or len(native.frame) != expected:
                self.add("4", f"{name}: native and HEX16 rows differ from the {expected} expected")
                continue
            if spec.stratum_columns or name == "css_anadata":
                counts = Counter(_row_stratum(table, row) for row in range(table.rows))
                expected_strata = {
                    label: spec.rows_in_stratum(self.cardinality, label)
                    for label in _STRATUM_LABELS
                }
                if dict(counts) != expected_strata:
                    self.add("4", f"{name}: its rows per stratum differ from the pinned strata")
        compared = [
            self.tables.get(("final", name))
            for name in ("css_anadata", "css_stats", "summary_sums", "parameter_estimates")
        ]
        if not self.tables:
            self.add("5", "empty comparison: no captured table was admitted")
        elif not any(table is not None and table.rows for table in compared):
            self.add("5", "empty comparison: the compared SAS tables hold no rows")

    def _glm_input_consistency(self) -> None:
        nobs = self.tables.get(("final", "glm_nobs"))
        classlevels = self.tables.get(("final", "glm_classlevels"))
        inputs = {
            label: self.tables.get(("final", _glm_input_table(paramcd, atptn)))
            for (paramcd, atptn), label in zip(STRATA, _STRATUM_LABELS, strict=True)
        }
        if nobs is None or classlevels is None or any(table is None for table in inputs.values()):
            self.add(
                "5",
                "GLM input consistency cannot be checked: glm_nobs, glm_classlevels or a glm_input "
                "table was not admitted",
            )
            return
        frames = {label: table.frame() for label, table in inputs.items() if table is not None}
        for problem in glm_input_consistency(frames, nobs.frame(), classlevels.frame()):
            self.add("4", problem)
        for label in _STRATUM_LABELS:
            texts: dict[str, set[str]] = {"where": set(), "class": set(), "model": set()}
            for row in range(nobs.rows):
                if _row_stratum(nobs, row) != label:
                    continue
                for key, column in (
                    ("where", "WPCT_WHERE"),
                    ("class", "WPCT_CLASS"),
                    ("model", "WPCT_MODEL"),
                ):
                    if nobs.has(column):
                        texts[key].add(nobs.texts(column)[row])
            if all(len(values) == 1 for values in texts.values()):
                self.glm_specs[label] = {key: next(iter(values)) for key, values in texts.items()}
            else:
                self.add(
                    "4",
                    f"glm_nobs ({label}): the recorded WHERE, CLASS and MODEL texts are not one "
                    "each",
                )

    def _bridge(self) -> None:
        program = self.texts.get(("final", "program_log"))
        listing = self.texts.get(("final", "program_listing"))
        if program is None or listing is None:
            return
        self.bridge, problems = compute_bridge(program, listing, paths=self.paths)
        for problem in problems:
            self.add("5", f"historical bridge: {problem}")
        if self.bridge is not None and self.bridge.as_manifest() != self.manifest["bridge"]:
            self.add(
                "5",
                "the manifest's bridge differs from the bridge recomputed from the bound log and "
                "listing",
            )

    def _aliasing(self) -> None:
        estimates = self.tables.get(("final", "parameter_estimates"))
        replica = self.tables.get(("final", "glm_replica_estimates"))
        inverse = self.tables.get(("final", "glm_invxpx"))
        for label in _STRATUM_LABELS:
            established = None
            if estimates is not None and replica is not None and inverse is not None:
                established = _established_aliasing(label, estimates, replica, inverse)
            if established is None:
                self.add(
                    "5",
                    f"aliasing unestablished for {label}: the replica fit does not reproduce the "
                    "captured ParameterEstimates by key and bits, or glm_invxpx cannot be read "
                    "(missing evidence: glm_replica_estimates, glm_invxpx)",
                )
            else:
                self.aliasing[label] = established

    def _findings(self) -> None:
        if "evidence" not in self.manifest:
            return
        data = self.bound.get(("final", "triage_findings", "", "csv", ""))
        if data is None:
            return
        findings, problems = _parse_findings(data)
        for problem in problems:
            self.add("5", f"triage_findings.csv: {problem}")
        self.findings = findings

    # --- the result ---------------------------------------------------------------------------

    def _subject_values(self) -> None:
        values: set[str] = set()
        for (run, name), table in self.tables.items():
            if name != "css_anadata" and not name.startswith("glm_input_"):
                continue
            for column in ("STUDYID", "USUBJID"):
                if table.has(column):
                    values.update(value for value in table.texts(column) if value)
        self.subject_values = frozenset(values)

    def _result(self) -> Admission:
        manifest = self.manifest
        valid = bool(manifest)
        anadata = self.tables.get(("final", "css_anadata"))
        evidence = None
        if valid and self.cardinality is not None:
            loader = {
                name: self.bound[("final", table, table, "csv", "")]
                for table, name in zip(_LOADER_TABLES, LOADER_CSV_NAMES, strict=True)
                if ("final", table, table, "csv", "") in self.bound
            }
            evidence = AdmittedEvidence(
                references_dir=self.root,
                external_dir=self.external,
                manifest=manifest,
                cardinality=self.cardinality,
                decoder=self.decoder,
                tables=MappingProxyType(dict(self.tables)),
                hex_tables=MappingProxyType(dict(self.hex_tables)),
                texts=MappingProxyType(dict(self.texts)),
                loader_csvs=MappingProxyType(loader),
                findings=self.findings,
                evidence_bytes=self.evidence_bytes,
                aliasing=MappingProxyType(
                    {k: MappingProxyType(v) for k, v in self.aliasing.items()}
                ),
                glm_specs=MappingProxyType(
                    {k: MappingProxyType(v) for k, v in self.glm_specs.items()}
                ),
                subject_values=self.subject_values,
                attempts=MappingProxyType(dict(self.attempts)),
            )
        committed_files = tuple(
            sorted((row.path, row.sha256) for row in self.index_rows.values() if row.committed)
        )
        external_files = tuple(
            sorted(
                (
                    " ".join(part for part in (row.run, row.role, row.format, row.stratum) if part),
                    row.sha256,
                )
                for row in self.index_rows.values()
                if not row.committed
            )
        )
        subject = None
        hex_row = self.index_rows.get(("final", "css_anadata", "css_anadata", "hex16", ""))
        if hex_row is not None:
            strata: tuple[tuple[str, int], ...] = ()
            if anadata is not None:
                counts = Counter(_row_stratum(anadata, row) for row in range(anadata.rows))
                strata = tuple((label, counts.get(label, 0)) for label in _STRATUM_LABELS)
            subject = SubjectEvidence(
                role="final css_anadata hex16 (external)",
                sha256=hex_row.sha256,
                rows=int(hex_row.rows or 0),
                strata_rows=strata,
                status="admitted" if anadata is not None else "not admitted",
            )
        return Admission(
            reasons=tuple(self.reasons),
            evidence=evidence,
            manifest_valid=valid,
            release=(manifest["sas"]["sysvlong"], manifest["sas"]["sas_stat_release"])
            if valid
            else None,
            manifest_sha256=self.manifest_sha,
            bridge=self.bridge,
            committed_files=committed_files,
            external_files=external_files,
            warnings=self.warnings,
            subject_evidence=subject,
            capture_revision=manifest["run"]["git_sha_tested"] if valid else None,
        )


def _index_row(value: Mapping[str, str]) -> _IndexRow:
    """Validate one evidence-index CSV row; ``ValueError`` names no value."""
    if value["run"] not in _RUNS or value["format"] not in _FORMATS:
        raise ValueError("unknown run or format")
    if value["stratum"] not in ("", *_STRATUM_LABELS):
        raise ValueError("unknown stratum")
    if value["committed"] not in ("true", "false") or value["subject_scan"] != "pass":
        raise ValueError("committed is not true or false, or the subject scan did not pass")
    if not _ATTEMPT_ID.fullmatch(value["attempt_id"]) or not _SHA256.fullmatch(value["sha256"]):
        raise ValueError("malformed attempt identifier or digest")
    if value["raw_sha256"] and not _SHA256.fullmatch(value["raw_sha256"]):
        raise ValueError("malformed raw digest")
    if not value["bytes"].isdigit() or (value["rows"] and not value["rows"].isdigit()):
        raise ValueError("malformed size or row count")
    committed = value["committed"] == "true"
    path = value["path"]
    if committed:
        try:
            _relative_parts(path)
        except InputDataError:
            raise ValueError("a committed path must be a contained relative path") from None
    elif not path or "/" in path or path in (".", ".."):
        raise ValueError("an external path must be a bare file name")
    if value["format"] in _TABLE_FORMATS and not value["rows"]:
        raise ValueError("a table row needs its row count")
    return _IndexRow(
        role=value["role"],
        run=value["run"],
        attempt_id=value["attempt_id"],
        table=value["table"],
        format=value["format"],
        stratum=value["stratum"],
        path=path,
        bytes=int(value["bytes"]),
        sha256=value["sha256"],
        raw_sha256=value["raw_sha256"],
        rows=int(value["rows"]) if value["rows"] else None,
        committed=committed,
    )


def _row_stratum(table: _SasTable, row: int) -> str:
    """The stratum label of one row of a table carrying ``PARAMCD`` and ``ATPTN``."""
    if not table.has("PARAMCD") or not table.has("ATPTN"):
        return ""
    pattern = table.patterns("ATPTN")[row]
    if _non_finite(pattern):
        return ""
    return _stratum_label(table.texts("PARAMCD")[row], _bits_float(pattern))


def _shown_log_text(text: str, admitter: _Admitter) -> str:
    """A log line for a report or a reason: its text when it holds no subject value."""
    if any(value and value in text for value in admitter.subject_values):
        return "(text not shown: it holds a subject value)"
    return text


# --- Capture acceptance (AAP 0.5.6): the functions the driver applies and admission recomputes ---

_CAPTURE_SUCCESS = re.compile(r"^NOTE: \(WPCT CAPTURE\) Capture finished with SYSCC=(\d+):")
_CAPTURE_FAILURE = re.compile(r"^ERROR: \(WPCT CAPTURE\) Capture failed with SYSCC=")
_ROW_COUNT_WARNING = re.compile(
    r"^WARNING: \(WPCT CAPTURE\) (?:.* has -?\d+ rows, but the shipped SAS log reports"
    r"|.* reads back with -?\d+ data rows, but)"
)
_READBACK_WARNING = re.compile(
    r"^WARNING: \(WPCT CAPTURE\) (?:WPCT_NUMFMT pre-flight: "
    r"|\S+ \S+: +\d+ +CSV values read back as (?:another number|other text))"
)
#: The first source line of an included file as ``%include ... / source2`` echoes it.
_INCLUDED_ECHO = re.compile(r"^\d+ +\+")
_LAUNCHER_RECORD = re.compile(r"^(?:NOTE|WARNING|ERROR): \((?:WPCT CAPTURE|WPCT ODA)\)")
_STEP_END = re.compile(r"^NOTE: .*used \(Total process time\):$")
_MPRINT = re.compile(r"^MPRINT\(([^)]*)\): +(.*)$")
_RESERVED_NOTE = re.compile(r"\b(?:WORK\._WPCT_\w*|WPCTCAP\.\w+)", re.IGNORECASE)
_CONTROL_FINISHED = "NOTE: (WPCT ODA) Control finished with SYSCC=0."
_CONTROL_HALTED = re.compile(r"^ERROR: \(WPCT ODA\) Control halted")
_ATTEMPT_MASK = "<ATTEMPT>"
#: A page-header date-time stamp, in either of two forms. The first is the traditional
#: ``HH:MM Weekday, Month D, YYYY``. The second, ``Weekday, Month DD, YYYY HH:MM:SS AM`` with the
#: day right-aligned in two characters, is the page header observed on SAS 9.4M9
#: (9.04.01M9P060525) on SAS OnDemand.
_DATE_TIME = re.compile(
    r"\b\d{1,2}:\d{2} (?:Monday|Tuesday|Wednesday|Thursday|Friday|Saturday|Sunday), "
    r"(?:January|February|March|April|May|June|July|August|September|October|November|December) "
    r"\d{1,2}, \d{4}\b"
    r"|\b(?:Monday|Tuesday|Wednesday|Thursday|Friday|Saturday|Sunday), "
    r"(?:January|February|March|April|May|June|July|August|September|October|November|December)"
    r" +\d{1,2}, \d{4} \d{2}:\d{2}:\d{2} [AP]M\b"
)


def completion_status(session_log: str) -> tuple[str, ...]:
    """Check the launcher's completion record in a session log (AAP 0.5.6 Completion).

    The log must hold exactly one launcher status record, in the success form ``NOTE: (WPCT
    CAPTURE) Capture finished with SYSCC=0:``, and no ``ERROR: (WPCT CAPTURE) Capture failed with
    SYSCC=`` record anywhere. The record alone never shows the program ran without ERRORs; the logs
    are scanned for those separately (:func:`error_lines`).
    """
    lines = _text_lines(session_log)
    successes = [match for match in map(_CAPTURE_SUCCESS.match, lines) if match]
    failures = sum(1 for line in lines if _CAPTURE_FAILURE.match(line))
    problems = []
    if failures:
        problems.append(f"the session log holds {failures} 'Capture failed' records")
    if len(successes) + failures != 1:
        problems.append(
            f"the session log holds {len(successes) + failures} launcher status records, not one"
        )
    if not successes:
        problems.append("the session log lacks 'Capture finished with SYSCC=0'")
    elif any(match[1] != "0" for match in successes):
        problems.append("the launcher's completion record does not read SYSCC=0")
    return tuple(problems)


def error_lines(text: str) -> tuple[int, ...]:
    """The 1-based numbers of the lines beginning ``ERROR``.

    No legacy exception applies: ERRORs from the original program's lines 76 and 82 count like
    any other, and are reported as the unmet condition.
    """
    return tuple(
        number for number, line in enumerate(_text_lines(text), 1) if line.startswith("ERROR")
    )


def row_count_warnings(text: str) -> tuple[int, ...]:
    """The 1-based lines of the launcher's row-count warnings [WPCT-F.07.02_capture.sas:288,370]."""
    return tuple(
        number for number, line in enumerate(_text_lines(text), 1) if _ROW_COUNT_WARNING.match(line)
    )


def program_region(lines: Sequence[str]) -> tuple[int, int] | None:
    """The program region of a capture or control program log, as 0-based ``(start, end)``.

    It runs from the first echoed line of the included copy (``<n> +<source>``, the
    ``%include ... / source2`` echo) to the first launcher record after it (``(WPCT CAPTURE)``
    or ``(WPCT ODA)``), which opens ``%wpct_finish`` or the control epilogue; ``end`` is
    exclusive. ``None`` when no included line is echoed.
    """
    start = next((number for number, line in enumerate(lines) if _INCLUDED_ECHO.match(line)), None)
    if start is None:
        return None
    end = next(
        (number for number in range(start, len(lines)) if _LAUNCHER_RECORD.match(lines[number])),
        len(lines),
    )
    return start, end


def _step_targets(code: Sequence[str]) -> list[str]:
    """The data sets a step's generated code writes: DATA targets, ``out=``, ``base=`` and ODS."""
    targets: list[str] = []
    for statement in " ".join(code).split(";"):
        text = statement.strip()
        data_statement = re.match(r"^data\s+(.+)$", text, re.IGNORECASE)
        if data_statement:
            names = re.sub(r"\([^)]*\)", " ", data_statement[1]).split()
            targets.extend(name for name in names if name.lower() != "_null_")
        if re.match(r"^ods\s+output\b", text, re.IGNORECASE):
            targets.extend(re.findall(r"\w+\s*=\s*([\w&.]+)", text))
        targets.extend(re.findall(r"\b(?:out|base)\s*=\s*([\w&.]+)", text, re.IGNORECASE))
    return targets


def _instrumentation_step(code: Sequence[str], macros: Sequence[str]) -> bool:
    """Whether a step's generated code names only reserved objects (AAP 0.5.6 exclusion (a))."""
    if not code:
        return False
    if macros and all(name.split(".")[-1].upper().startswith("WPCT_") for name in macros):
        return True
    targets = _step_targets(code)
    return bool(targets) and all(_RESERVED_NAME.match(target) for target in targets)


def _mask_attempts(text: str, attempts: Iterable[str]) -> str:
    """Replace each run's attempt folder, and its ``/work`` or ``/control`` folder, by one token."""
    for attempt in attempts:
        if not attempt:
            continue
        escaped = re.escape(attempt)
        text = re.sub(
            rf"(?:<ODA_HOME>/[^/\s\"']+|<WORK_ROOT>)/{escaped}(?:/(?:work|control)(?=[/\s\"']|$))?",
            _ATTEMPT_MASK,
            text,
        )
    return text


def _region_records(lines: Sequence[str], region: tuple[int, int]) -> list[tuple[int, str]]:
    """The program records of a region with their 0-based line numbers (AAP 0.5.6).

    Records are the NOTE lines holding a decimal number and every WARNING line. Excluded, and
    only these: the records of a step whose generated code names only reserved objects, NOTE lines
    naming ``WORK._WPCT_*`` or ``WPCTCAP.*`` inside a program step, and the process-time notes.
    """
    start, end = region
    records: list[tuple[int, str]] = []
    step: list[tuple[int, str]] = []
    code: list[str] = []
    macros: list[str] = []

    def close_step() -> None:
        if not _instrumentation_step(code, macros):
            records.extend(step)
        step.clear()
        code.clear()
        macros.clear()

    for number in range(start, end):
        line = lines[number]
        mprint = _MPRINT.match(line)
        if mprint:
            macros.append(mprint[1])
            code.append(mprint[2])
            continue
        if _STEP_END.match(line):
            close_step()
            continue
        if line.startswith("WARNING") or (line.startswith("NOTE") and re.search(r"\d", line)):
            if line.startswith("NOTE") and _RESERVED_NOTE.search(line):
                continue
            step.append((number, line))
    close_step()
    return sorted(records)


def program_records(
    lines: Sequence[str], region: tuple[int, int], *, attempts: Iterable[str] = ()
) -> tuple[str, ...]:
    """The program records of ``region``, attempt folders masked with one token (AAP 0.5.6)."""
    attempt_ids = tuple(attempts)
    return tuple(_mask_attempts(text, attempt_ids) for _, text in _region_records(lines, region))


def control_agreement(
    capture_log: str, control_log: str, *, capture_attempt: str, control_attempt: str
) -> tuple[str, ...]:
    """Compare the program records of the capture and control program logs (AAP 0.5.6).

    The two sequences must have equal length and be equal element by element, each run's attempt
    folder masked with the same token; a reduced intersection is never compared.
    """
    capture_lines = _text_lines(capture_log)
    control_lines = _text_lines(control_log)
    capture_region = program_region(capture_lines)
    control_region = program_region(control_lines)
    if capture_region is None or control_region is None:
        return ("a program log has no echoed included copy, so no program region",)
    attempts = (capture_attempt, control_attempt)
    capture = program_records(capture_lines, capture_region, attempts=attempts)
    control = program_records(control_lines, control_region, attempts=attempts)
    if len(capture) != len(control):
        return (f"the capture has {len(capture)} program records and the control {len(control)}",)
    differing = [position for position, (a, b) in enumerate(zip(capture, control), 1) if a != b]
    if differing:
        return (
            (
                f"{len(differing)} program records differ from the control's, the first at record "
                f"{differing[0]}"
            ),
        )
    return ()


def _page_header_lines(lines: Sequence[str]) -> set[int]:
    """Listing lines that carry the page header: the date-time stamp, the page number line."""
    headers = {number for number, line in enumerate(lines) if _DATE_TIME.search(line)}
    for number in list(headers):
        if (
            number > 0
            and _DATE_TIME.fullmatch(lines[number].strip())
            and re.search(r"\s{2,}\d+$", lines[number - 1])
        ):
            headers.add(number - 1)
    return headers


def listing_agreement(capture_listing: str, control_listing: str) -> tuple[str, ...]:
    """Compare two listings line for line once page header lines are removed (AAP 0.5.6).

    This covers every printed cell, every ``B`` flag and the difference between a blank and ``.``.
    """
    bodies = []
    for text in (capture_listing, control_listing):
        lines = _text_lines(text)
        headers = _page_header_lines(lines)
        bodies.append([line for number, line in enumerate(lines) if number not in headers])
    capture, control = bodies
    if capture == control:
        return ()
    first = next(
        (n for n, (a, b) in enumerate(zip(capture, control), 1) if a != b),
        min(len(capture), len(control)) + 1,
    )
    return (f"the listings differ from body line {first} on",)


def control_accepted(
    session_log: str, program_log: str, listing: str, *, paths: RepoPaths | None = None
) -> tuple[str, ...]:
    """Check one control run (AAP 0.5.6 Control acceptance).

    The session log's last ``(WPCT ODA)`` record is ``Control finished with SYSCC=0.`` and no
    ``Control halted`` record stands anywhere; neither log has a line beginning ``ERROR``; the
    listing holds both ParameterEstimates tables; the bridge scanner finds all 15 checkpoints in the
    program log.
    """
    problems = []
    session_lines = _text_lines(session_log)
    oda_records = [
        line for line in session_lines if line.startswith(("NOTE: (WPCT ODA)", "ERROR: (WPCT ODA)"))
    ]
    if not oda_records or oda_records[-1] != _CONTROL_FINISHED:
        problems.append(
            "the control session log does not end with 'Control finished with SYSCC=0.'"
        )
    if any(_CONTROL_HALTED.match(line) for line in session_lines):
        problems.append("the control session log holds a 'Control halted' record")
    errors = len(error_lines(session_log)) + len(error_lines(program_log))
    if errors:
        problems.append(f"{errors} lines beginning ERROR stand in the control logs")
    if len(scan_glm_tables(_text_lines(listing))) != len(sas_reference.GLM_TABLE_MAP[PROGRAM]):
        problems.append("the control listing does not hold both ParameterEstimates tables")
    lines = _text_lines(program_log)
    region = program_region(lines)
    found = 0
    if region is not None:
        scanned = scan_log_checkpoints(lines, region)
        try:
            ordinals = _checkpoint_ordinals(paths)
        except (InputDataError, OSError, ValueError) as exc:
            return (*problems, f"the bridge scanner's self-check failed: {exc}")
        found = sum(
            1
            for spec, ordinal in ordinals
            if ordinal < len(scanned.get((spec.kind, spec.SAS_DATASET), ()))
        )
    if found != len(_LOG_MAP):
        problems.append(f"the bridge scanner finds {found} of the {len(_LOG_MAP)} checkpoints")
    return tuple(problems)


def baseline_agreement(
    capture: Mapping[str, HexTable | None], baseline: Mapping[str, HexTable | None]
) -> tuple[str, ...]:
    """Compare the capture's HEX16 tables with the bound baseline's (AAP 0.5.6).

    For each table the key sets must be equal in both directions, then every cell's bits; rows
    are paired by key, never by file order.
    """
    problems = []
    for name in sorted(set(capture) | set(baseline)):
        mine, theirs = capture.get(name), baseline.get(name)
        if mine is None or theirs is None:
            problems.append(f"{name}: the capture or baseline HEX16 file is unavailable")
            continue
        if {column.upper() for column in mine.patterns} != {
            column.upper() for column in theirs.patterns
        }:
            problems.append(f"{name}: the capture and baseline HEX16 columns differ")
            continue
        mine_index = {key: row for row, key in enumerate(mine.keys)}
        theirs_index = {key: row for row, key in enumerate(theirs.keys)}
        if set(mine_index) != set(theirs_index):
            problems.append(
                f"{name}: {len(set(mine_index) - set(theirs_index))} keys only in the capture, "
                f"{len(set(theirs_index) - set(mine_index))} only in the baseline"
            )
            continue
        differing = 0
        for column, patterns in mine.patterns.items():
            other = theirs.pattern_column(column) or ()
            differing += sum(
                1 for key, row in mine_index.items() if patterns[row] != other[theirs_index[key]]
            )
        if differing:
            problems.append(f"{name}: {differing} cells differ from the baseline's bits")
    return tuple(problems)


def classify_warnings(
    *,
    session_log: str,
    program_log: str,
    hex16_log: str = "",
    control_program_log: str | None = None,
    capture_attempt: str = "",
    control_attempt: str = "",
) -> WarningClasses:
    """Sort a capture's WARNING lines into expected, unexpected and rejecting (AAP 0.5.6).

    Expected: the launcher's format read-back warnings [WPCT-F.07.02_capture.sas:395,398,643], and
    each program-region warning the control program log shows at the same record position.
    Rejecting: the row-count warnings [WPCT-F.07.02_capture.sas:288,370]. Every other warning is
    unexpected and is listed without rejecting. Texts have attempt folders masked.
    """
    attempts = (capture_attempt, control_attempt)
    expected: list[str] = []
    unexpected: list[str] = []
    rejecting: list[str] = []
    program_lines = _text_lines(program_log)
    region = program_region(program_lines)
    matched_positions: set[int] = set()
    if region is not None and control_program_log is not None:
        control_lines = _text_lines(control_program_log)
        control_region = program_region(control_lines)
        if control_region is not None:
            mine = _region_records(program_lines, region)
            theirs = program_records(control_lines, control_region, attempts=attempts)
            for position, (number, text) in enumerate(mine):
                masked = _mask_attempts(text, attempts)
                if (
                    text.startswith("WARNING")
                    and position < len(theirs)
                    and theirs[position] == masked
                ):
                    matched_positions.add(number)
    for name, text in (("session", session_log), ("program", program_log), ("hex16", hex16_log)):
        for number, line in enumerate(_text_lines(text)):
            if not line.startswith("WARNING"):
                continue
            masked = _mask_attempts(line, attempts)
            if _ROW_COUNT_WARNING.match(line):
                rejecting.append(masked)
            elif _READBACK_WARNING.match(line) or (
                name == "program" and number in matched_positions
            ):
                expected.append(masked)
            else:
                unexpected.append(masked)
    return WarningClasses(tuple(expected), tuple(unexpected), tuple(rejecting))


_WHERE_TEXT = re.compile(
    r"^\(?\s*([A-Za-z_]\w*)\s*(?:=|eq)\s*([-+]?(?:\d+\.?\d*|\.\d+))\s*\)?$", re.IGNORECASE
)
_MODEL_TEXT = re.compile(r"^\s*([A-Za-z_]\w*)\s*=\s*([^/]*?)\s*(?:/.*)?$")
_CLASS_TEXT = re.compile(r"^\s*([A-Za-z_]\w*)\b")


def _parse_glm_texts(
    where: str, class_text: str, model: str
) -> tuple[tuple[str, float], str, tuple[str, ...]] | None:
    """``((variable, value), class variable, (response, *terms))`` of the recorded texts or None."""
    where_match = _WHERE_TEXT.match(where.strip())
    model_match = _MODEL_TEXT.match(model.strip())
    class_match = _CLASS_TEXT.match(class_text.strip())
    if where_match is None or model_match is None or class_match is None:
        return None
    terms = tuple(model_match[2].split())
    if not terms:
        return None
    return (where_match[1], float(where_match[2])), class_match[1], (model_match[1], *terms)


def _column(frame: pd.DataFrame, name: str) -> pd.Series | None:
    found = _find_column(frame.columns, name)
    return None if found is None else frame[found]


def glm_input_consistency(
    glm_input: Mapping[str, pd.DataFrame], glm_nobs: pd.DataFrame, glm_classlevels: pd.DataFrame
) -> tuple[str, ...]:
    """Check each stratum's GLM input against its NObs and ClassLevels (AAP 0.5.6).

    ``glm_input`` maps a stratum label to its decoded table; ``glm_nobs`` and ``glm_classlevels``
    are decoded, missing numerics NaN. NObs Read must equal the rows satisfying the recorded WHERE
    text (only ``<name> = <number>`` or ``eq``, optionally parenthesized, is evaluated), NObs Used
    those among them with the response and every MODEL term non-missing, and ClassLevels must list
    exactly the CLASS levels of the used rows. Python's NOBS plays no part.
    """
    problems = []
    for label, frame in glm_input.items():
        paramcd, atptn = label.split("/")
        nobs = _stratum_rows(glm_nobs, paramcd, atptn)
        levels = _stratum_rows(glm_classlevels, paramcd, atptn)
        texts: dict[str, set[str]] = {}
        for key, column in (
            ("where", "WPCT_WHERE"),
            ("class", "WPCT_CLASS"),
            ("model", "WPCT_MODEL"),
        ):
            values = _column(nobs, column)
            texts[key] = set() if values is None else {_trim(value) for value in values}
        if any(len(values) != 1 for values in texts.values()):
            problems.append(f"{label}: glm_nobs does not record one WHERE, CLASS and MODEL text")
            continue
        parsed = _parse_glm_texts(*(next(iter(texts[key])) for key in ("where", "class", "model")))
        if parsed is None:
            problems.append(f"{label}: WHERE text not evaluable")
            continue
        (where_variable, where_value), class_variable, model_variables = parsed
        selector = _column(frame, where_variable)
        if selector is None or any(_column(frame, name) is None for name in model_variables):
            problems.append(f"{label}: glm_input lacks a WHERE or MODEL variable")
            continue
        read = selector.to_numpy(dtype="float64") == where_value
        used = read.copy()
        for name in model_variables:
            used &= ~np.isnan(_column(frame, name).to_numpy(dtype="float64"))
        counts = {}
        labels = _column(nobs, "Label")
        values = _column(nobs, "N")
        if labels is None or values is None:
            problems.append(f"{label}: glm_nobs lacks its Label or N column")
            continue
        for text, number in zip(labels, values, strict=True):
            for kind in ("read", "used"):
                if kind in str(text).lower():
                    counts[kind] = number
        if counts.get("read") != int(read.sum()):
            problems.append(
                f"{label}: NObs Read differs from the glm_input rows the WHERE text selects"
            )
        if counts.get("used") != int(used.sum()):
            problems.append(f"{label}: NObs Used differs from the complete cases of glm_input")
        class_values = _column(frame, class_variable)
        classes = _column(levels, "Class")
        class_rows = (
            levels[[_trim(value).upper() == class_variable.upper() for value in classes]]
            if classes is not None
            else levels.iloc[0:0]
        )
        if class_values is None or len(class_rows) != 1 or _column(class_rows, "Values") is None:
            problems.append(
                f"{label}: glm_classlevels does not hold one row for the CLASS variable"
            )
            continue
        used_levels = {float(value) for value in class_values.to_numpy(dtype="float64")[used]}
        listed = str(_column(class_rows, "Values").iloc[0]).split()
        try:
            listed_levels = {float(value) for value in listed}
        except ValueError:
            listed_levels = set()
        if listed_levels != used_levels or len(listed) != len(used_levels):
            problems.append(
                f"{label}: ClassLevels does not list exactly the CLASS levels of the used rows"
            )
    return tuple(problems)


def _stratum_rows(frame: pd.DataFrame, paramcd: str, atptn: str) -> pd.DataFrame:
    """The rows of a decoded table belonging to one stratum."""
    codes = _column(frame, "PARAMCD")
    points = _column(frame, "ATPTN")
    if codes is None or points is None:
        return frame.iloc[0:0]
    mask = [
        _trim(code) == paramcd and not math.isnan(point) and _number_text(point) == atptn
        for code, point in zip(codes, points.to_numpy(dtype="float64"), strict=True)
    ]
    return frame[mask]


# --- The historical bridge (AAP 0.6.6) ------------------------------------------------------------

_DATASET_NOTE = re.compile(
    r"^NOTE: The data set WORK\.(?P<name>[A-Za-z_][A-Za-z0-9_]*) has (?P<nobs>\d+) "
    r"observations and (?P<nvars>\d+) variables\.$"
)
_TABLE_NOTE = re.compile(
    r"^NOTE: Table WORK\.(?P<name>[A-Za-z_][A-Za-z0-9_]*) created, with (?P<nobs>\d+) rows "
    r"and (?P<nvars>\d+) columns\.$"
)
_KIND_PATTERNS = (
    (sas_reference.KIND_DATASET, _DATASET_NOTE),
    (sas_reference.KIND_TABLE, _TABLE_NOTE),
)
_PE_HEADER = re.compile(r"^Parameter\s+Estimate\s+Error\s+t Value\s+Pr > \|t\|$")
_PE_ROW = re.compile(r"^(?P<param>\S+(?: +\S+)??) +(?P<est>-?\d*\.\d+)(?: (?P<b>B))?(?P<rest>.*)$")
_LISTING_FIELDS = ("ESTIMATE", "STDERR", "TVALUE", "PROBT")
_PVAL_SLOT = "PVAL"


def scan_log_checkpoints(
    lines: Sequence[str], region: tuple[int, int] | None = None
) -> Mapping[tuple[str, str], tuple[int, ...]]:
    """The 1-based lines of every dataset and table NOTE among the program records of ``region``.

    The result maps ``(kind, WORK dataset)`` to its lines in log order, so a checkpoint is found by
    its ordinal among the program records of that kind and dataset. ``region`` defaults to the
    whole log, as for the 2016 log; instrumentation records are excluded as :func:`program_records`
    excludes them.
    """
    region = (0, len(lines)) if region is None else region
    found: dict[tuple[str, str], list[int]] = {}
    for number, text in _region_records(lines, region):
        for kind, pattern in _KIND_PATTERNS:
            match = pattern.match(text)
            if match:
                found.setdefault((kind, match["name"].upper()), []).append(number + 1)
    return MappingProxyType({key: tuple(numbers) for key, numbers in found.items()})


def scan_glm_tables(lines: Sequence[str]) -> tuple[tuple[int, int], ...]:
    """The ``(header line, last row line)`` of each ParameterEstimates table, 1-based, in order.

    A table starts at its column header; one blank line follows; its rows end at the first line
    that is not a parameter row, as ``sas_reference.parse_glm_listing`` reads them.
    """
    tables = []
    number = 0
    while number < len(lines):
        if not _PE_HEADER.match(lines[number]):
            number += 1
            continue
        last = number + 1
        cursor = number + 1
        if cursor < len(lines) and lines[cursor] == "":
            cursor += 1
        while cursor < len(lines) and _PE_ROW.match(lines[cursor]):
            last = cursor + 1
            cursor += 1
        tables.append((number + 1, last))
        number = cursor
    return tuple(tables)


_ORDINALS_CACHE: dict[Path, tuple[tuple[sas_reference.LogCheckpointSpec, int], ...]] = {}


def _reference_lines(paths: RepoPaths, path: Path) -> list[str]:
    relative = path.relative_to(paths.repo_root).as_posix()
    return _text_lines(read_contained(paths.repo_root, relative).decode("latin-1"))


def _checkpoint_ordinals(
    paths: RepoPaths | None,
) -> tuple[tuple[sas_reference.LogCheckpointSpec, int], ...]:
    """Each pinned checkpoint with its 0-based ordinal, from scanning the 2016 log (self-check).

    Raises:
        ValueError: The scanner does not reproduce a pinned line of ``LOG_CHECKPOINT_MAP``.
    """
    paths = RepoPaths.checkout() if paths is None else paths
    log_path = paths.log_file(PROGRAM)
    if log_path in _ORDINALS_CACHE:
        return _ORDINALS_CACHE[log_path]
    scanned = scan_log_checkpoints(_reference_lines(paths, log_path))
    ordinals = []
    for spec in _LOG_MAP:
        numbers = scanned.get((spec.kind, spec.SAS_DATASET), ())
        if spec.line not in numbers:
            raise ValueError(f"the scanner does not reproduce the pinned log line {spec.line}")
        ordinals.append((spec, numbers.index(spec.line)))
    result = tuple(ordinals)
    _ORDINALS_CACHE[log_path] = result
    return result


def compute_bridge(
    program_log: str, listing: str, *, paths: RepoPaths | None = None
) -> tuple[BridgeResult | None, tuple[str, ...]]:
    """The bridge of a capture's program log and listing to the 2016 references (AAP 0.6.6).

    The scanner's self-check runs first: on the 2016 log it must reproduce the 15 pinned lines,
    and on the 2016 listing the two pinned tables. A checkpoint matches when its line is a NOTE
    naming its dataset and every number it prints equals the 2016 value; a listing cell matches
    when its displayed token equals the 2016 token, ``<.0001`` and blank versus ``.`` included.
    ``B`` flags are not bridge cells. Returns ``None`` with the problem when the self-check fails.
    """
    paths = RepoPaths.checkout() if paths is None else paths
    table_map = sas_reference.GLM_TABLE_MAP[PROGRAM]
    try:
        ordinals = _checkpoint_ordinals(paths)
        reference_tables = scan_glm_tables(_reference_lines(paths, paths.listing_file(PROGRAM)))
        if reference_tables != tuple(spec.lines for spec in table_map):
            raise ValueError("the scanner does not reproduce the pinned listing tables")
        old_points = sas_reference.parse_log_checkpoints(paths.log_file(PROGRAM), _LOG_MAP)
        old_tables = sas_reference.parse_glm_listing(paths.listing_file(PROGRAM), table_map)
    except (InputDataError, OSError, ValueError) as exc:
        return None, (f"the scanner's self-check failed: {exc}",)
    mismatches: list[str] = []
    lines = _text_lines(program_log)
    region = program_region(lines)
    scanned = scan_log_checkpoints(lines, region) if region is not None else MappingProxyType({})
    with _private_copies() as copies:
        new_specs = []
        for spec, ordinal in ordinals:
            numbers = scanned.get((spec.kind, spec.SAS_DATASET), ())
            new_specs.append(
                dataclasses.replace(spec, line=numbers[ordinal]) if ordinal < len(numbers) else None
            )
        present = [spec for spec in new_specs if spec is not None]
        log_copy = copies.write("bridge", "program.log", program_log.encode("latin-1"))
        parsed = iter(sas_reference.parse_log_checkpoints(log_copy, present) if present else ())
        matched_logs = 0
        for spec, old in zip(new_specs, old_points, strict=True):
            new = next(parsed) if spec is not None else None
            same = (
                new is not None
                and new.ok
                and new.NOBS == old.NOBS
                and (not old.spec.has_nvars or new.NVARS == old.NVARS)
            )
            if same:
                matched_logs += 1
            else:
                mismatches.append(f"log:{old.spec.SAS_DATASET}#{old.spec.OCCURRENCE}")
        found = scan_glm_tables(_text_lines(listing))
        specs = [
            dataclasses.replace(spec, lines=found[position])
            for position, spec in enumerate(table_map)
            if position < len(found)
        ]
        listing_copy = copies.write("bridge", "listing.lst", listing.encode("latin-1"))
        new_tables = sas_reference.parse_glm_listing(listing_copy, specs) if specs else ()
    matched_cells = 0
    for position, spec in enumerate(table_map):
        old_rows = {(row.EFFECT, row.LEVEL): row for row in old_tables[position].rows}
        new_rows: dict[tuple[str, str], sas_reference.ListingRow | None] = {}
        if position < len(new_tables):
            for row in new_tables[position].rows:
                key = (row.EFFECT, row.LEVEL)
                new_rows[key] = None if key in new_rows else row
        stratum = f"{spec.PARAMCD}/{_number_text(spec.ATPTN)}"
        for effect, level in spec.parameters:
            old = old_rows.get((effect, level))
            new = new_rows.get((effect, level))
            label = (
                old.PARAMETER
                if old is not None
                else " ".join(part for part in (effect, level) if part)
            )
            slots = [(field_name, field_name) for field_name in _LISTING_FIELDS]
            if effect == "TRTPN":
                slots.append((_PVAL_SLOT, "PROBT"))
            for slot, field_name in slots:
                if (
                    old is not None
                    and new is not None
                    and getattr(old, field_name) == getattr(new, field_name)
                ):
                    matched_cells += 1
                else:
                    mismatches.append(f"lst:{stratum}/{label}/{slot}")
    complete = matched_logs == _LOG_COUNTS and matched_cells == _LISTING_CELLS
    return (
        BridgeResult(
            "match" if complete else "mismatch", matched_logs, matched_cells, tuple(mismatches)
        ),
        (),
    )


# --- Established SAS aliasing (AAP 0.6.1) ---------------------------------------------------------


def _parameter_rows(table: _SasTable, label: str) -> dict[tuple[str, str], int] | None:
    """Each ``(EFFECT, LEVEL)`` of one stratum's ParameterEstimates-shaped rows, or None."""
    rows: dict[tuple[str, str], int] = {}
    if not table.has("Parameter"):
        return None
    for row in range(table.rows):
        if _row_stratum(table, row) != label:
            continue
        try:
            key = sas_reference.split_parameter(table.texts("Parameter")[row])
        except ValueError:
            return None
        if key in rows:
            return None
        rows[key] = row
    return rows


def _alnum(text: str) -> str:
    return re.sub(r"[^A-Z0-9]", "", text.upper())


def _established_aliasing(
    label: str, estimates: _SasTable, replica: _SasTable, inverse: _SasTable
) -> dict[tuple[str, str], bool] | None:
    """The SAS aliasing of one stratum, or None when the evidence cannot establish it.

    It is established only when the replica fit's estimates equal the captured ParameterEstimates
    by key and bits; a parameter is then aliased exactly when its InvXPX row and column are all
    zero bits. A zero estimate, missing SE, t and p, a singularity note or row order are never
    evidence of aliasing.
    """
    captured = _parameter_rows(estimates, label)
    replicated = _parameter_rows(replica, label)
    if not captured or replicated is None or set(captured) != set(replicated):
        return None
    for column, patterns in estimates.num.items():
        other = replica.num.get(column)
        if other is None or any(
            patterns[captured[key]] != other[replicated[key]] for key in captured
        ):
            return None
    inverse_rows = [row for row in inverse.native_order if _row_stratum(inverse, row) == label]
    fixed = {column.name.upper() for column in inverse.spec.columns}
    matrix_columns = [
        upper for upper in inverse.names if upper in inverse.num and upper not in fixed
    ]
    if len(matrix_columns) != len(inverse_rows) or not inverse.has("Parameter"):
        return None
    labels = [inverse.texts("Parameter")[row] for row in inverse_rows]
    by_name = {_alnum(inverse.names[upper]): upper for upper in matrix_columns}
    if all(_alnum(text) in by_name for text in labels) and len(by_name) == len(matrix_columns):
        column_of = {
            row: by_name[_alnum(text)] for row, text in zip(inverse_rows, labels, strict=True)
        }
    else:
        column_of = dict(zip(inverse_rows, matrix_columns, strict=True))
    parameter_rows: dict[tuple[str, str], int] = {}
    for row, text in zip(inverse_rows, labels, strict=True):
        try:
            key = sas_reference.split_parameter(text)
        except ValueError:
            continue
        if key in captured:
            parameter_rows[key] = row
    if set(parameter_rows) != set(captured):
        return None
    parameter_columns = [column_of[row] for row in parameter_rows.values()]
    aliased = {}
    for key, row in parameter_rows.items():
        own = column_of[row]
        in_row = all(inverse.num[column][row] == 0 for column in parameter_columns)
        in_column = all(inverse.num[own][other] == 0 for other in parameter_rows.values())
        aliased[key] = in_row and in_column
    return aliased


# --- Triage findings as committed (AAP 0.6.5) -----------------------------------------------------


def _parse_findings(data: bytes) -> tuple[tuple[TriageFinding, ...], tuple[str, ...]]:
    """Parse ``triage_findings.csv``; every malformed row is a problem naming its position."""
    try:
        header, records = _parse_csv(data)
    except ValueError as exc:
        return (), (str(exc),)
    if tuple(header) != TRIAGE_FINDINGS_COLUMNS:
        return (), ("it does not have the triage-findings columns",)
    strata = {(paramcd, _number_text(atptn)) for paramcd, atptn in STRATA}
    findings = []
    problems = []
    for number, record in enumerate(records, start=1):
        value = dict(zip(header, record, strict=True))
        valid = (
            value["quantity_id"] in _ENTRY_BY_ID
            and (value["paramcd"], value["atptn"]) in strata
            and value["stage"].isdigit()
            and int(value["stage"]) in STAGES
            and value["outcome"] in _OUTCOMES
            and value["attempts"].isdigit()
            and (not value["ulp_max"] or value["ulp_max"].isdigit())
            and value["cells"].isdigit()
            and _OBJECT_ID.fullmatch(value["revision"]) is not None
        )
        if not valid:
            problems.append(f"data row {number} is malformed")
            continue
        findings.append(
            TriageFinding(
                quantity_id=value["quantity_id"],
                paramcd=value["paramcd"],
                atptn=value["atptn"],
                stage=int(value["stage"]),
                outcome=value["outcome"],
                cause=value["cause"],
                revision=value["revision"],
                fix_commit=value["fix_commit"],
                attempts=int(value["attempts"]),
                ulp_max=int(value["ulp_max"]) if value["ulp_max"] else None,
                cells=int(value["cells"]),
                detail=value["detail"],
            )
        )
    identities = Counter((f.quantity_id, f.paramcd, f.atptn, f.stage, f.outcome) for f in findings)
    if any(count > 1 for count in identities.values()):
        problems.append("a (quantity, stratum, stage, outcome) occurs in more than one row")
    return tuple(findings), tuple(problems)


def admit_references(
    references_dir: str | os.PathLike[str],
    *,
    external_evidence: str | os.PathLike[str] | None = None,
    scope: str = "full",
    evidence: str | os.PathLike[str] | None = None,
    run_record: RunRecord | None = None,
    paths: RepoPaths | None = None,
) -> Admission:
    """Admit a references folder and, in full scope, its external store (AAP 0.5.8, 0.6.4).

    ``scope="committed"`` checks the manifest, the index, committed hashes and row counts, keys,
    HEX16 coverage, the native cross-check of committed pairs and the decoder. ``scope="full"``
    adds the external files and their raw copies, the git bindings, the acceptance recomputation,
    the bridge recomputation and the established aliasing. Every file is read through
    :func:`read_contained` and nothing is written into either store.
    """
    return _Admitter(
        references_dir,
        external_evidence,
        scope=scope,
        evidence_path=evidence,
        run_record=run_record,
        paths=RepoPaths.checkout() if paths is None else paths,
    ).run()


def validate_references(
    references_dir: str | os.PathLike[str],
    *,
    scope: str,
    external_evidence: str | os.PathLike[str] | None = None,
    paths: RepoPaths | None = None,
) -> tuple[Reason, ...]:
    """The admission reasons of a references folder, without a verdict (AAP 0.6.4).

    The committed-reference test calls ``scope="committed"``; :func:`run_qualification` always
    applies ``scope="full"``. An empty result means the folder passes the chosen scope.
    """
    admission = admit_references(
        references_dir, external_evidence=external_evidence, scope=scope, paths=paths
    )
    return tuple(reason for reason in admission.reasons if reason.row is not None)


# --- The keyed, bidirectional, bit-level comparison (AAP 0.6.1-0.6.3) ----------------------------

_MISSING_DOT = "."
#: Outcomes of one compared cell.
_SAME, _MATCHED_MISSING, _DIFFERS, _CODE_DIFFERS, _MISSINGNESS, _NON_FINITE, _UNVERIFIED = (
    "same",
    "matched missing",
    "differs",
    "missing code differs",
    "missingness differs",
    "non-finite against finite",
    "unverified",
)
_OUTCOME_ROWS = {
    _CODE_DIFFERS: "8",
    _MISSINGNESS: "8",
    _NON_FINITE: "9",
    _UNVERIFIED: "5",
}
_PARAMETER_KEY = ("PARAMCD", "ATPTN", "EFFECT", "LEVEL")


@dataclass(frozen=True)
class _Cell:
    """One differing finite numeric cell, kept in memory only."""

    entry: CoverageEntry
    field: str
    stratum: str
    key: tuple[Any, ...]
    key_values: Mapping[str, object] | None
    sas_pattern: int
    python_pattern: int

    @property
    def ulp(self) -> int:
        return ulp_distance(self.sas_pattern, self.python_pattern)


def _python_key_value(value: object, kind: str) -> tuple[bool, Any]:
    """A Python key cell normalized as SAS keys are: ``(valid, value)``."""
    if kind == "char":
        return True, _trim(value)
    try:
        number = float(value)
    except (TypeError, ValueError):
        return False, None
    if not math.isfinite(number) or not number.is_integer():
        return False, None
    return True, float_bits(number)


def _python_kind(spec: schemas.ExportSpec, column: str) -> str:
    return "num" if spec.column_types.get(column) in _NUMERIC_CODES else "char"


def _key_sort(key: tuple[Any, ...]) -> tuple[Any, ...]:
    return tuple(
        (1, _bits_float(part)) if isinstance(part, int) else (0, str(part)) for part in key
    )


def _key_text(columns: Sequence[str], key: tuple[Any, ...]) -> str:
    parts = []
    for column, part in zip(columns, key, strict=True):
        shown = _number_text(_bits_float(part)) if isinstance(part, int) else str(part)
        parts.append(f"{column}={shown}")
    return " ".join(parts)


def _key_values(columns: Sequence[str], key: tuple[Any, ...]) -> dict[str, object]:
    return {
        column: (_bits_float(part) if isinstance(part, int) else part)
        for column, part in zip(columns, key, strict=True)
    }


def _key_stratum(columns: Sequence[str], key: tuple[Any, ...]) -> str:
    position = {column.upper(): number for number, column in enumerate(columns)}
    if "PARAMCD" not in position or "ATPTN" not in position:
        return ""
    paramcd, atptn = key[position["PARAMCD"]], key[position["ATPTN"]]
    if not isinstance(atptn, int):
        return ""
    return _stratum_label(str(paramcd), _bits_float(atptn))


def _sas_value_text(pattern: int, decoder: DecoderTable | None) -> str:
    state = classify(pattern, decoder) if decoder is not None else None
    if state == _FINITE:
        return repr(_bits_float(pattern))
    return state if state is not None else "unverified"


def _compare_numeric(python_value: object, pattern: int, decoder: DecoderTable) -> str:
    """Compare one Python float64 with one decoded SAS pattern: missingness first, then bits."""
    state = classify(pattern, decoder)
    if state is None:
        return _UNVERIFIED
    try:
        number = float(python_value)
    except (TypeError, ValueError):
        number = math.nan
    if math.isnan(number):
        if state == _FINITE:
            return _MISSINGNESS
        return _MATCHED_MISSING if state == _MISSING_DOT else _CODE_DIFFERS
    if math.isinf(number):
        return _NON_FINITE if state == _FINITE else _MISSINGNESS
    if state != _FINITE:
        return _MISSINGNESS
    return _SAME if float_bits(number) == pattern else _DIFFERS


class _Stats:
    """The exactness statistics of one quantity as its cells are compared."""

    def __init__(self, entry: CoverageEntry, expected: int) -> None:
        self.entry = entry
        self.expected = expected
        self.matched = self.differing = self.bit_identical = self.finite = self.missing = 0
        self.max_ulp: int | None = None
        self.max_abs: float | None = None
        self.max_rel: float | None = None
        self.first: tuple[str, str, str | None] | None = None
        self.first_key: tuple[Any, ...] | None = None
        self.first_differing: tuple[str, str, str | None] | None = None
        self.first_differing_key: tuple[Any, ...] | None = None

    def offer_first(
        self, key: tuple[Any, ...], value: tuple[str, str, str | None], differs: bool
    ) -> None:
        order = _key_sort(key)
        if self.first_key is None or order < _key_sort(self.first_key):
            self.first_key, self.first = key, value
        if differs and (
            self.first_differing_key is None or order < _key_sort(self.first_differing_key)
        ):
            self.first_differing_key, self.first_differing = key, value

    def numeric(self, outcome: str, python_value: object, pattern: int) -> None:
        self.matched += 1
        if outcome == _MATCHED_MISSING:
            self.missing += 1
            return
        if outcome not in (_SAME, _DIFFERS):
            self.differing += 1
            return
        self.finite += 1
        sas_value = _bits_float(pattern)
        number = float(python_value)
        distance = ulp_distance(float_bits(number), pattern)
        difference = abs(number - sas_value)
        self.max_ulp = max(self.max_ulp or 0, distance)
        self.max_abs = max(self.max_abs or 0.0, difference)
        if sas_value != 0:
            self.max_rel = max(self.max_rel or 0.0, difference / abs(sas_value))
        if outcome == _SAME:
            self.bit_identical += 1
        else:
            self.differing += 1

    def discrete(self, same: bool) -> None:
        self.matched += 1
        if not same:
            self.differing += 1

    def result(self) -> QuantityResult:
        discrete = self.entry.discrete
        aggregate = not self.entry.subject
        return QuantityResult(
            quantity_id=self.entry.quantity_id,
            report_id=self.entry.report_id,
            evaluated=True,
            not_evaluated_reason=None,
            expected=self.expected,
            matched=self.matched,
            differing=self.differing,
            bit_identical=0 if discrete else self.bit_identical,
            finite_matched=0 if discrete else self.finite,
            max_ulp=None if discrete else self.max_ulp,
            max_abs=None if discrete else self.max_abs,
            max_rel=None if discrete else self.max_rel,
            matched_missing=self.missing,
            first_key_value=self.first if aggregate else None,
            first_differing_value=self.first_differing if aggregate else None,
        )


@dataclass(frozen=True)
class _LogicCell:
    """One cell that differs in a count, code, flag, missingness or finiteness (rows 8, 9).

    It has no ULP distance; the 6b walk names its divergence stage. Kept in memory only.
    """

    entry: CoverageEntry
    field: str
    stratum: str
    key: tuple[Any, ...]


@dataclass(frozen=True, eq=False)
class _ComparisonOutcome:
    quantities: tuple[QuantityResult, ...]
    reasons: tuple[Reason, ...]
    cells: tuple[_Cell, ...]
    paired: int
    logic_cells: tuple[_LogicCell, ...] = ()


class _Comparator:
    """Compare the in-memory Python frames with the admitted SAS tables."""

    def __init__(self, evidence: AdmittedEvidence, frames: Mapping[str, pd.DataFrame]) -> None:
        self.evidence = evidence
        self.frames = frames
        self.decoder = evidence.decoder
        self.card = evidence.cardinality
        self.counts: Counter[tuple[str, str, str, str, str, str]] = Counter()
        self.reasons: list[Reason] = []
        self.cells: list[_Cell] = []
        self.logic_cells: list[_LogicCell] = []
        self.columns: dict[tuple[str, str], np.ndarray] = {}

    def note(
        self,
        row: str,
        entry: CoverageEntry | None,
        stratum: str,
        field_name: str,
        what: str,
        noun: str = "cell",
        key: tuple[Any, ...] | None = None,
    ) -> None:
        """Count one finding; reasons name the quantity, stratum, field and count, never a key.

        A row-8 or row-9 cell given with its ``key`` is also kept for the 6b walk.
        """
        self.counts[(row, entry.report_id if entry else "", stratum, field_name, what, noun)] += 1
        if entry is not None and key is not None and row in ("8", "9"):
            self.logic_cells.append(_LogicCell(entry, field_name, stratum, key))

    def column(self, table: str, name: str) -> np.ndarray:
        cached = self.columns.get((table, name))
        if cached is None:
            cached = self.frames[table][name].to_numpy(dtype=object)
            self.columns[(table, name)] = cached
        return cached

    def run(self) -> _ComparisonOutcome:
        python_rows = self._python_keys()
        sas_rows = self._sas_keys()
        stats: list[_Stats] = []
        for entry in COVERAGE_MAP:
            stats.append(self._entry(entry, python_rows, sas_rows))
        self._parameter_checks(python_rows, sas_rows)
        self._freq_cross_check()
        for (row, report_id, stratum, field_name, what, noun), count in sorted(self.counts.items()):
            where = ": ".join(part for part in (report_id, stratum, field_name) if part)
            self.reasons.append(
                _reason(row, f"{where}: {count} {noun}{'' if count == 1 else 's'}: {what}")
            )
        quantities = tuple(item.result() for item in stats)
        paired = sum(quantity.matched for quantity in quantities)
        if paired == 0:
            self.reasons.append(_reason("5", "empty comparison: no cell could be paired by key"))
        return _ComparisonOutcome(
            quantities, tuple(self.reasons), tuple(self.cells), paired, tuple(self.logic_cells)
        )

    # --- keys -------------------------------------------------------------------------------

    def _python_keys(self) -> dict[str, dict[tuple[Any, ...], int]]:
        """Each Python table's normalized key per row; rows 7 coverage problems are counted."""
        keyed: dict[str, dict[tuple[Any, ...], int]] = {}
        for name in _PYTHON_TABLES:
            spec = schemas.export_spec(PROGRAM, name)
            frame = self.frames.get(name)
            if not isinstance(frame, pd.DataFrame):
                self.reasons.append(_reason("7", f"the Python output lacks the {name} table"))
                keyed[name] = {}
                continue
            needed = list(spec.key)
            for entry in COVERAGE_MAP:
                if entry.table == name and entry.quantity_id != "css_anadata.counts":
                    needed.extend(entry.fields)
            absent = sorted({column for column in needed if column not in frame.columns})
            if absent:
                self.reasons.append(
                    _reason("7", f"the Python {name} lacks the compared columns {' '.join(absent)}")
                )
                keyed[name] = {}
                continue
            rows: dict[tuple[Any, ...], int] = {}
            invalid = duplicated = 0
            columns = [frame[column].to_numpy(dtype=object) for column in spec.key]
            kinds = [_python_kind(spec, column) for column in spec.key]
            for position in range(len(frame)):
                parts = []
                valid = True
                for values, kind in zip(columns, kinds, strict=True):
                    ok, part = _python_key_value(values[position], kind)
                    valid &= ok
                    parts.append(part)
                if not valid:
                    invalid += 1
                    continue
                key = tuple(parts)
                if key in rows:
                    duplicated += 1
                rows[key] = position
            if invalid:
                self.reasons.append(
                    _reason(
                        "7",
                        f"the Python {name} has {invalid} numeric keys that are not integer-valued",
                    )
                )
            if duplicated:
                self.reasons.append(
                    _reason("7", f"the Python {name} has {duplicated} duplicated keys")
                )
            self._python_cardinality(name, frame, rows, spec)
            keyed[name] = rows
        return keyed

    def _python_cardinality(
        self,
        name: str,
        frame: pd.DataFrame,
        rows: Mapping[tuple[Any, ...], int],
        spec: schemas.ExportSpec,
    ) -> None:
        expected_total = self.card.total(name)
        if len(frame) != expected_total:
            self.reasons.append(
                _reason(
                    "7",
                    f"the Python {name} has {len(frame)} rows, the pinned cardinality "
                    f"{expected_total}",
                )
            )
        pinned = "glm_input" if name == "css_anadata" else name
        counts = Counter(_key_stratum(spec.key, key) for key in rows)
        for label in _STRATUM_LABELS:
            expected = self.card.per_stratum[pinned][label]
            if counts.get(label, 0) != expected:
                self.reasons.append(
                    _reason(
                        "7",
                        f"the Python {name} has {counts.get(label, 0)} rows in {label}, the "
                        f"pinned {expected}",
                    )
                )

    def _sas_keys(self) -> dict[str, tuple[_SasTable | None, dict[tuple[Any, ...], int]]]:
        sas: dict[str, tuple[_SasTable | None, dict[tuple[Any, ...], int]]] = {}
        for name in ("css_anadata", "css_stats", "summary_sums"):
            table = self.evidence.table(name)
            sas[name] = (table, table.index() if table is not None else {})
        estimates = self.evidence.table("parameter_estimates")
        keyed: dict[tuple[Any, ...], int] = {}
        if estimates is not None:
            for row, key in enumerate(estimates.keys):
                effect, level = sas_reference.split_parameter(key[2])
                keyed[(key[0], key[1], effect, level)] = row
        sas["parameter_estimates"] = (estimates, keyed)
        return sas

    def _pairs(
        self, entry: CoverageEntry, python_rows, sas_rows
    ) -> tuple[list[tuple[tuple[Any, ...], int, int]], _SasTable | None]:
        """The keys present on both sides, with SAS-only and Python-only keys counted (row 7)."""
        sas_name = "summary_sums" if entry.quantity_id == "css_anadata.counts" else entry.table
        table, sas_index = sas_rows[sas_name]
        if entry.quantity_id == "css_anadata.counts":
            python_index = self._python_strata()
        else:
            python_index = python_rows.get(entry.table, {})
        if table is None:
            return [], None
        if entry.number in (1, 3, 4, 14):
            spec_key = entry.key if entry.table != "parameter_estimates" else _PARAMETER_KEY
            for key in set(sas_index) - set(python_index):
                self.note(
                    "7",
                    None,
                    _key_stratum(spec_key, key),
                    entry.table,
                    "missing key (SAS only)",
                    "key",
                )
            for key in set(python_index) - set(sas_index):
                self.note(
                    "7",
                    None,
                    _key_stratum(spec_key, key),
                    entry.table,
                    "extra key (Python only)",
                    "key",
                )
        common = sorted(set(sas_index) & set(python_index), key=_key_sort)
        return [(key, python_index[key], sas_index[key]) for key in common], table

    def _python_strata(self) -> dict[tuple[Any, ...], int]:
        """Python per-stratum record counts of ``css_anadata``, keyed like ``summary_sums``."""
        frame = self.frames.get("css_anadata")
        counts: Counter[tuple[Any, ...]] = Counter()
        if not isinstance(frame, pd.DataFrame):
            return {}
        columns = [frame[column].to_numpy(dtype=object) for column in _SPEC_ANADATA.count_strata]
        kinds = [_python_kind(_SPEC_ANADATA, column) for column in _SPEC_ANADATA.count_strata]
        for position in range(len(frame)):
            parts = []
            for values, kind in zip(columns, kinds, strict=True):
                ok, part = _python_key_value(values[position], kind)
                parts.append(part if ok else None)
            counts[tuple(parts)] += 1
        return dict(counts)

    # --- entries ------------------------------------------------------------------------------

    def _entry(self, entry: CoverageEntry, python_rows, sas_rows) -> _Stats:
        if entry.quantity_id == "css_anadata.counts":
            expected_rows = self.card.total("css_stats")
        elif entry.table == "css_anadata":
            expected_rows = self.card.css_anadata
        else:
            expected_rows = self.card.total(entry.table)
        stats = _Stats(entry, expected_rows * len(entry.fields))
        pairs, table = self._pairs(entry, python_rows, sas_rows)
        if table is None or self.decoder is None:
            return stats
        key_columns = _PARAMETER_KEY if entry.table == "parameter_estimates" else entry.key
        for key, python_row, sas_row in pairs:
            stratum = _key_stratum(key_columns, key)
            for python_field, sas_field in zip(entry.fields, entry.sas_fields, strict=True):
                if entry.quantity_id == "css_anadata.counts":
                    # The Python side of a count pair is the stratum's record count itself.
                    self._count_cell(stats, entry, table, key, python_row, sas_row, stratum)
                    continue
                kind = table.spec.column_type(sas_field) or "char"
                python_value = self.column(entry.table, python_field)[python_row]
                if kind == "char":
                    same = _trim(python_value) == table.texts(sas_field)[sas_row]
                    stats.discrete(same)
                    if not same:
                        self.note(
                            "8", entry, stratum, python_field, "a code or label differs", key=key
                        )
                    stats.offer_first(
                        key,
                        (_key_text(key_columns, key), table.texts(sas_field)[sas_row], None),
                        not same,
                    )
                    continue
                pattern = table.patterns(sas_field)[sas_row]
                outcome = _compare_numeric(python_value, pattern, self.decoder)
                value = (
                    _key_text(key_columns, key),
                    _sas_value_text(pattern, self.decoder),
                    f"{pattern:016x}",
                )
                if entry.discrete:
                    same = outcome in (_SAME, _MATCHED_MISSING)
                    stats.discrete(same)
                    if outcome == _MATCHED_MISSING:
                        stats.missing += 1
                    if not same:
                        self.note(
                            _OUTCOME_ROWS.get(outcome, "8"),
                            entry,
                            stratum,
                            python_field,
                            outcome if outcome in _OUTCOME_ROWS else "a count or code differs",
                            key=key,
                        )
                    stats.offer_first(key, value, not same)
                    continue
                stats.numeric(outcome, python_value, pattern)
                stats.offer_first(key, value, outcome not in (_SAME, _MATCHED_MISSING))
                if outcome == _DIFFERS:
                    self.cells.append(
                        _Cell(
                            entry=entry,
                            field=python_field,
                            stratum=stratum,
                            key=key,
                            key_values=None if entry.subject else _key_values(key_columns, key),
                            sas_pattern=pattern,
                            python_pattern=float_bits(float(python_value)),
                        )
                    )
                elif outcome in _OUTCOME_ROWS:
                    self.note(
                        _OUTCOME_ROWS[outcome], entry, stratum, python_field, outcome, key=key
                    )
        return stats

    def _count_cell(
        self,
        stats: _Stats,
        entry: CoverageEntry,
        table: _SasTable,
        key: tuple[Any, ...],
        python_count: int,
        sas_row: int,
        stratum: str,
    ) -> None:
        pattern = table.patterns("_FREQ_")[sas_row]
        state = classify(pattern, self.decoder) if self.decoder else None
        value = (
            _key_text(entry.key, key),
            _sas_value_text(pattern, self.decoder),
            f"{pattern:016x}",
        )
        same = state == _FINITE and _bits_float(pattern) == float(python_count)
        stats.discrete(same)
        if not same:
            self.note("8", entry, stratum, "_FREQ_", "a per-stratum record count differs", key=key)
        stats.offer_first(key, value, not same)

    def _freq_cross_check(self) -> None:
        """``summary_sums._FREQ_`` must equal the external ``css_anadata`` counts (row 5)."""
        sums = self.evidence.table("summary_sums")
        anadata = self.evidence.table("css_anadata")
        if sums is None or anadata is None:
            return
        positions = [
            anadata.spec.key.index(column) if column in anadata.spec.key else None
            for column in _SPEC_ANADATA.count_strata
        ]
        counts: Counter[tuple[Any, ...]] = Counter()
        for row in range(anadata.rows):
            parts = []
            for column, position in zip(_SPEC_ANADATA.count_strata, positions, strict=True):
                parts.append(
                    anadata.keys[row][position]
                    if position is not None
                    else anadata.patterns(column)[row]
                )
            counts[tuple(parts)] += 1
        freq = sums.patterns("_FREQ_")
        differing = sum(
            1
            for row, key in enumerate(sums.keys)
            if _non_finite(freq[row]) or _bits_float(freq[row]) != counts.get(key, 0)
        )
        if differing or set(counts) != set(sums.keys):
            self.reasons.append(
                _reason(
                    "5",
                    "summary_sums._FREQ_ differs from the per-stratum counts of the external "
                    "css_anadata",
                )
            )

    def _parameter_checks(self, python_rows, sas_rows) -> None:
        """Raw ``Parameter`` text and ``ALIASED`` against the established SAS aliasing (row 8)."""
        entry = _ENTRY_BY_ID["parameter_estimates.values"]
        table, sas_index = sas_rows["parameter_estimates"]
        frame = self.frames.get("parameter_estimates")
        if table is None or not isinstance(frame, pd.DataFrame):
            return
        python_index = python_rows.get("parameter_estimates", {})
        for key in sorted(set(sas_index) & set(python_index), key=_key_sort):
            stratum = _key_stratum(_PARAMETER_KEY, key)
            python_row, sas_row = python_index[key], sas_index[key]
            if (
                "PARAMETER" in frame.columns
                and _trim(frame["PARAMETER"].iloc[python_row]) != table.texts("Parameter")[sas_row]
            ):
                self.note(
                    "8", entry, stratum, "Parameter", "the raw Parameter text differs", key=key
                )
            aliasing = self.evidence.aliasing.get(stratum)
            if aliasing is None or "ALIASED" not in frame.columns:
                continue
            sas_aliased = aliasing.get((key[2], key[3]))
            if sas_aliased is not None and bool(frame["ALIASED"].iloc[python_row]) != sas_aliased:
                self.note(
                    "8",
                    entry,
                    stratum,
                    "ALIASED",
                    "ALIASED differs from the established SAS aliasing",
                    key=key,
                )


# --- Stage inputs and the 6a recomputations (AAP 0.6.5) -------------------------------------------


class _StageInputs:
    """Recompute, from the SAS intermediates and the Python frames, whether a stage's inputs agree.

    Each check returns ``True`` (bit-identical inputs), ``False`` (they differ) or ``None`` (the
    admitted evidence cannot establish it). The Python side follows the program's default
    ``Config``; the SAS side follows the WHERE, CLASS and MODEL texts the capture recorded.
    """

    def __init__(self, evidence: AdmittedEvidence, frames: Mapping[str, pd.DataFrame]) -> None:
        self.evidence = evidence
        self.frames = frames
        self.config = wpct_f_07_02.Config()
        self.decoder = evidence.decoder
        self._cache: dict[tuple[Any, ...], Any] = {}

    # --- per-stratum data ----------------------------------------------------------------------

    def _python_stratum(self, label: str) -> pd.DataFrame | None:
        frame = self.frames.get("css_anadata")
        if not isinstance(frame, pd.DataFrame):
            return None
        paramcd, atptn = label.split("/")
        mask = [
            _trim(code) == paramcd and _number_text(float(point)) == atptn
            for code, point in zip(frame["PARAMCD"], frame["ATPTN"], strict=True)
        ]
        return frame[mask]

    def _python_keys(self, frame: pd.DataFrame) -> list[tuple[Any, ...]]:
        keys = []
        for position in range(len(frame)):
            parts = []
            for column in _SPEC_ANADATA.key:
                ok, part = _python_key_value(
                    frame[column].iloc[position], _python_kind(_SPEC_ANADATA, column)
                )
                parts.append(part if ok else None)
            keys.append(tuple(parts))
        return keys

    def _sas_stratum_rows(self, table: _SasTable | None, label: str) -> list[int]:
        if table is None:
            return []
        return [row for row in table.native_order if _row_stratum(table, row) == label]

    def _glm_input(self, label: str) -> _SasTable | None:
        paramcd, atptn = label.split("/")
        return self.evidence.table(_glm_input_table(paramcd, float(atptn)))

    def _numeric_same(self, python_value: object, pattern: int) -> bool:
        return self.decoder is not None and _compare_numeric(
            python_value, pattern, self.decoder
        ) in (
            _SAME,
            _MATCHED_MISSING,
        )

    # --- stages ----------------------------------------------------------------------------------

    def stage1(self, label: str) -> bool | None:
        """Input selection and record order: key sets per stratum and the SAS record order."""
        anadata = self.evidence.table("css_anadata")
        glm_input = self._glm_input(label)
        python = self._python_stratum(label)
        if anadata is None or glm_input is None or python is None or not glm_input.has("_WPCT_SEQ"):
            return None
        sas_keys = {anadata.keys[row] for row in self._sas_stratum_rows(anadata, label)}
        python_sorted = sas_sort(python.reset_index(drop=True), ["AVISITN", "TRTPN"])
        python_order = self._python_keys(python_sorted)
        if sas_keys != set(python_order):
            return False
        sequence = glm_input.patterns("_WPCT_SEQ")
        sas_order = [
            glm_input.keys[row]
            for row in sorted(range(glm_input.rows), key=lambda row: _bits_float(sequence[row]))
        ]
        return sas_order == python_order

    def stage2(self, label: str) -> bool | None:
        """Derived variables: every categorical field and BASE and CHG of the stratum."""
        anadata = self.evidence.table("css_anadata")
        python = self._python_stratum(label)
        if anadata is None or python is None:
            return None
        rows = {anadata.keys[row]: row for row in self._sas_stratum_rows(anadata, label)}
        python_keys = self._python_keys(python)
        if set(rows) != set(python_keys):
            return False
        for position, key in enumerate(python_keys):
            row = rows[key]
            for column in (*_SPEC_ANADATA.categorical, *_SPEC_ANADATA.record_numeric):
                value = python[column].iloc[position]
                if anadata.spec.column_type(column) == "char":
                    if _trim(value) != anadata.texts(column)[row]:
                        return False
                elif not self._numeric_same(value, anadata.patterns(column)[row]):
                    return False
        return True

    def _python_groups(self, label: str) -> dict[tuple[int, int], list[float]] | None:
        python = self._python_stratum(label)
        if python is None:
            return None
        groups: dict[tuple[int, int], list[float]] = {}
        for avisitn, trtpn, change in zip(
            python["AVISITN"], python["TRTPN"], python[self.config.c_var], strict=True
        ):
            groups.setdefault((float_bits(float(avisitn)), float_bits(float(trtpn))), []).append(
                float(change)
            )
        return groups

    def _sas_groups(self, label: str) -> dict[tuple[int, int], list[int]] | None:
        glm_input = self._glm_input(label)
        if glm_input is None or self.decoder is None:
            return None
        groups: dict[tuple[int, int], list[int]] = {}
        for row in range(glm_input.rows):
            key = (glm_input.patterns("AVISITN")[row], glm_input.patterns("TRTPN")[row])
            groups.setdefault(key, []).append(glm_input.patterns("CHG")[row])
        return groups

    def stage3(self, label: str) -> bool | None:
        """Group membership and strata: ``_FREQ_`` per BY group and the GLM input's key set."""
        sums = self.evidence.table("summary_sums")
        python_groups = self._python_groups(label)
        glm_input = self._glm_input(label)
        python = self._python_stratum(label)
        if sums is None or python_groups is None or glm_input is None or python is None:
            return None
        sas_counts = {}
        for row in self._sas_stratum_rows(sums, label):
            key = sums.keys[row]
            sas_counts[(key[2], key[3])] = _bits_float(sums.patterns("_FREQ_")[row])
        python_counts = {key: float(len(values)) for key, values in python_groups.items()}
        if sas_counts != python_counts:
            return False
        return set(glm_input.keys) == set(self._python_keys(python))

    def operands(self, label: str, group: tuple[int, int]) -> tuple[list[int], list[int]] | None:
        """The SUMMARY operands of one BY group: SAS and Python non-missing CHG patterns, sorted."""
        sas_groups = self._sas_groups(label)
        python_groups = self._python_groups(label)
        if sas_groups is None or python_groups is None or self.decoder is None:
            return None
        sas = sorted(
            (p for p in sas_groups.get(group, []) if classify(p, self.decoder) == _FINITE),
            key=_bits_float,
        )
        python = sorted(
            float_bits(value) for value in python_groups.get(group, []) if not math.isnan(value)
        )
        return sas, sorted(python, key=_bits_float)

    def stage4(self, label: str, group: tuple[int, int] | None = None) -> bool | None:
        """PROC SUMMARY operands: equal multisets of bit patterns (input equality only)."""
        sas_groups = self._sas_groups(label)
        python_groups = self._python_groups(label)
        if sas_groups is None or python_groups is None:
            return None
        groups = [group] if group is not None else sorted(set(sas_groups) | set(python_groups))
        for key in groups:
            pair = self.operands(label, key)
            if pair is None:
                return None
            if Counter(pair[0]) != Counter(pair[1]):
                return False
        return True

    def _sas_model_rows(self, label: str) -> dict[tuple[Any, ...], tuple[int, ...]] | None:
        specs = self.evidence.glm_specs.get(label)
        glm_input = self._glm_input(label)
        if specs is None or glm_input is None or self.decoder is None:
            return None
        parsed = _parse_glm_texts(specs["where"], specs["class"], specs["model"])
        if parsed is None:
            return None
        (where_variable, where_value), _class, variables = parsed
        if not glm_input.has(where_variable) or not all(glm_input.has(name) for name in variables):
            return None
        rows = {}
        for row in range(glm_input.rows):
            selector = glm_input.patterns(where_variable)[row]
            if _non_finite(selector) or _bits_float(selector) != where_value:
                continue
            values = tuple(glm_input.patterns(name)[row] for name in variables)
            if all(classify(value, self.decoder) == _FINITE for value in values):
                rows[glm_input.keys[row]] = values
        return rows

    def _python_model_rows(self, label: str) -> dict[tuple[Any, ...], tuple[int, ...]] | None:
        python = self._python_stratum(label)
        if python is None:
            return None
        config = self.config
        variables = (config.c_var, config.b_var, config.tn_var)
        selected = python[python["AVISITN"].to_numpy(dtype="float64") == float(config.e_visn)]
        rows = {}
        for key, position in zip(self._python_keys(selected), range(len(selected)), strict=True):
            values = [float(selected[name].iloc[position]) for name in variables]
            if all(not math.isnan(value) for value in values):
                rows[key] = tuple(float_bits(value) for value in values)
        return rows

    def stage5(self, label: str) -> bool | None:
        """GLM input rows and complete cases, CLASS level order and the established aliasing."""
        sas_rows = self._sas_model_rows(label)
        python_rows = self._python_model_rows(label)
        estimates = self.evidence.table("parameter_estimates")
        aliasing = self.evidence.aliasing.get(label)
        frame = self.frames.get("parameter_estimates")
        if (
            sas_rows is None
            or python_rows is None
            or estimates is None
            or aliasing is None
            or not isinstance(frame, pd.DataFrame)
        ):
            return None
        if sas_rows != python_rows:
            return False
        sas_order = [
            sas_reference.split_parameter(estimates.texts("Parameter")[row])
            for row in self._sas_stratum_rows(estimates, label)
        ]
        paramcd, atptn = label.split("/")
        mask = [
            _trim(code) == paramcd and _number_text(float(point)) == atptn
            for code, point in zip(frame["PARAMCD"], frame["ATPTN"], strict=True)
        ]
        python_frame = frame[mask]
        python_order = [
            (_trim(effect), _trim(level))
            for effect, level in zip(python_frame["EFFECT"], python_frame["LEVEL"], strict=True)
        ]
        if sas_order != python_order:
            return False
        python_aliased = {
            (_trim(effect), _trim(level)): bool(flag)
            for effect, level, flag in zip(
                python_frame["EFFECT"], python_frame["LEVEL"], python_frame["ALIASED"], strict=True
            )
        }
        return python_aliased == dict(aliasing)

    def stage7(self, label: str, trtpn: int) -> bool | None:
        """Merged p-value inputs: the TRTPN row's Probt against Python's PROBT, bit for bit."""
        estimates = self.evidence.table("parameter_estimates")
        frame = self.frames.get("parameter_estimates")
        if estimates is None or not isinstance(frame, pd.DataFrame) or self.decoder is None:
            return None
        level = _number_text(_bits_float(trtpn))
        paramcd, atptn = label.split("/")
        sas_rows = [
            row
            for row in self._sas_stratum_rows(estimates, label)
            if sas_reference.split_parameter(estimates.texts("Parameter")[row]) == ("TRTPN", level)
        ]
        python_rows = [
            position
            for position in range(len(frame))
            if _trim(frame["PARAMCD"].iloc[position]) == paramcd
            and _number_text(float(frame["ATPTN"].iloc[position])) == atptn
            and _trim(frame["EFFECT"].iloc[position]) == "TRTPN"
            and _trim(frame["LEVEL"].iloc[position]) == level
        ]
        if len(sas_rows) != 1 or len(python_rows) != 1:
            return None
        return self._numeric_same(
            frame["PROBT"].iloc[python_rows[0]], estimates.patterns("Probt")[sas_rows[0]]
        )

    def merge_relation(self, label: str) -> tuple[bool, bool] | None:
        """Whether ``pval`` equals the TRTPN row's p-value at the endpoint, on SAS and on Python."""
        stats = self.evidence.table("css_stats")
        estimates = self.evidence.table("parameter_estimates")
        python_stats = self.frames.get("css_stats")
        python_pe = self.frames.get("parameter_estimates")
        specs = self.evidence.glm_specs.get(label)
        if (
            None in (stats, estimates, specs)
            or not isinstance(python_stats, pd.DataFrame)
            or not isinstance(python_pe, pd.DataFrame)
        ):
            return None
        parsed = _parse_glm_texts(specs["where"], specs["class"], specs["model"])
        if parsed is None:
            return None
        endpoint = float_bits(parsed[0][1])
        sas_ok = True
        stat_rows = {stats.keys[row]: row for row in self._sas_stratum_rows(stats, label)}
        for row in self._sas_stratum_rows(estimates, label):
            effect, level = sas_reference.split_parameter(estimates.texts("Parameter")[row])
            if effect != "TRTPN":
                continue
            key = (
                estimates.keys[row][0],
                estimates.keys[row][1],
                endpoint,
                float_bits(float(level)),
            )
            target = stat_rows.get(key)
            if target is None or stats.patterns("pval")[target] != estimates.patterns("Probt")[row]:
                sas_ok = False
        paramcd, atptn = label.split("/")
        python_ok = True
        e_visn = float(self.config.e_visn)
        for position in range(len(python_pe)):
            if (
                _trim(python_pe["PARAMCD"].iloc[position]) != paramcd
                or _number_text(float(python_pe["ATPTN"].iloc[position])) != atptn
            ):
                continue
            if _trim(python_pe["EFFECT"].iloc[position]) != "TRTPN":
                continue
            level = float(_trim(python_pe["LEVEL"].iloc[position]))
            matches = python_stats[
                (python_stats["PARAMCD"].map(_trim) == paramcd).to_numpy(dtype=bool)
                & (python_stats["ATPTN"].to_numpy(dtype="float64") == float(atptn))
                & (python_stats["AVISITN"].to_numpy(dtype="float64") == e_visn)
                & (python_stats["TRTPN"].to_numpy(dtype="float64") == level)
            ]
            probt = float(python_pe["PROBT"].iloc[position])
            if len(matches) != 1:
                python_ok = False
                continue
            pval = float(matches["pval"].iloc[0])
            if not (
                (math.isnan(pval) and math.isnan(probt)) or float_bits(pval) == float_bits(probt)
            ):
                python_ok = False
        return sas_ok, python_ok

    def identical(self, stage: int, cell: _Cell) -> bool | None:
        """Whether the inputs of ``stage`` are bit-identical for the cell's stratum or group."""
        key = cell.key
        label = cell.stratum
        if stage == 1:
            return self.stage1(label)
        if stage == 2:
            return self.stage2(label)
        if stage == 3:
            return self.stage3(label)
        if stage == 4:
            if cell.entry.table != "css_stats":
                return self.stage4(label)
            return self.stage4(label, (key[2], key[3]))
        if stage in (5, 6):
            return self.stage5(label)
        if stage == 7:
            if cell.entry.table != "css_stats":
                return None
            return self.stage7(label, key[3])
        return None

    # --- 6a recomputations ------------------------------------------------------------------------

    def _sas_number(self, table: str, column: str, key: tuple[Any, ...]) -> float | None:
        sas = self.evidence.table(table)
        if sas is None or not sas.has(column):
            return None
        row = sas.index().get(key)
        if row is None:
            return None
        pattern = sas.patterns(column)[row]
        return None if _non_finite(pattern) else _bits_float(pattern)

    def recompute(self, cell: _Cell) -> bool | None:
        """Whether the 6a recomputation from SAS's own values reproduces SAS's bits."""
        field_name, key = cell.field, cell.key
        result: float | None = None
        if cell.entry.table == "css_stats":
            n = self._sas_number("css_stats", "n", key)
            if field_name == "mean":
                total = self._sas_number("summary_sums", "sum", key)
                result = None if total is None or not n else total / n
            elif field_name == "std":
                css = self._sas_number("summary_sums", "css", key)
                result = None if css is None or n is None or n < 2 else math.sqrt(css / (n - 1))
            elif field_name in ("median", "q1", "q3", "datamin", "datamax"):
                pair = self.operands(cell.stratum, (key[2], key[3]))
                if pair is None or not pair[0]:
                    return None
                values = np.array([_bits_float(p) for p in pair[0]], dtype="float64")
                if field_name == "datamin":
                    result = float(values[0])
                elif field_name == "datamax":
                    result = float(values[-1])
                else:
                    probability = {
                        "median": Fraction(1, 2),
                        "q1": Fraction(1, 4),
                        "q3": Fraction(3, 4),
                    }[field_name]
                    result = summary.sas_quantile_def5(values, probability)
            elif field_name == "pval":
                level = _number_text(_bits_float(key[3]))
                estimates = self.evidence.table("parameter_estimates")
                if estimates is None:
                    return None
                for row in self._sas_stratum_rows(estimates, cell.stratum):
                    if sas_reference.split_parameter(estimates.texts("Parameter")[row]) == (
                        "TRTPN",
                        level,
                    ):
                        return estimates.patterns("Probt")[row] == cell.sas_pattern
                return None
        elif cell.entry.table == "parameter_estimates":
            result = self._recompute_glm(cell)
        if result is None:
            return None
        return float_bits(result) == cell.sas_pattern

    def error_df(self, label: str) -> float | None:
        anova = self.evidence.table("glm_overallanova")
        if anova is None:
            return None
        for row in self._sas_stratum_rows(anova, label):
            if anova.texts("Source")[row].upper() == "ERROR":
                pattern = anova.patterns("DF")[row]
                return None if _non_finite(pattern) else _bits_float(pattern)
        return None

    def _recompute_glm(self, cell: _Cell) -> float | None:
        estimates = self.evidence.table("parameter_estimates")
        if estimates is None:
            return None
        rows = {
            sas_reference.split_parameter(estimates.texts("Parameter")[row]): row
            for row in self._sas_stratum_rows(estimates, cell.stratum)
        }
        target = (cell.key[2], cell.key[3])
        if target not in rows:
            return None
        if cell.field == "PROBT":
            t_pattern = estimates.patterns("tValue")[rows[target]]
            dfe = self.error_df(cell.stratum)
            if _non_finite(t_pattern) or dfe is None:
                return None
            from scipy import stats as distributions

            return float(2 * distributions.t.sf(abs(_bits_float(t_pattern)), dfe))
        fit = self.refit(cell.stratum)
        if fit is None or target not in fit:
            return None
        return fit[target][{"ESTIMATE": 0, "STDERR": 1, "TVALUE": 2}[cell.field]]

    def refit(self, label: str) -> dict[tuple[str, str], tuple[float, float, float]] | None:
        """A float64 refit of the SAS GLM input with SAS's CLASS order and established aliasing."""
        if ("refit", label) in self._cache:
            return self._cache[("refit", label)]
        result = self._refit(label)
        self._cache[("refit", label)] = result
        return result

    def _refit(self, label: str) -> dict[tuple[str, str], tuple[float, float, float]] | None:
        rows = self._sas_model_rows(label)
        aliasing = self.evidence.aliasing.get(label)
        estimates = self.evidence.table("parameter_estimates")
        specs = self.evidence.glm_specs.get(label)
        glm_input = self._glm_input(label)
        if (
            rows is None
            or aliasing is None
            or estimates is None
            or specs is None
            or glm_input is None
        ):
            return None
        parsed = _parse_glm_texts(specs["where"], specs["class"], specs["model"])
        if parsed is None:
            return None
        _where, class_variable, variables = parsed
        order = [
            sas_reference.split_parameter(estimates.texts("Parameter")[row])
            for row in self._sas_stratum_rows(estimates, label)
        ]
        sequence = glm_input.patterns("_WPCT_SEQ") if glm_input.has("_WPCT_SEQ") else None
        keys = (
            sorted(rows, key=lambda key: _bits_float(sequence[glm_input.index()[key]]))
            if sequence
            else sorted(rows, key=_key_sort)
        )
        data = {
            name: np.array([_bits_float(rows[key][position]) for key in keys])
            for position, name in enumerate(variables)
        }
        response = data[variables[0]]
        columns = []
        retained = []
        for effect, level in order:
            if aliasing.get((effect, level)):
                continue
            if effect == "INTERCEPT":
                values = np.ones(len(keys))
            elif level and effect.upper() == class_variable.upper():
                values = (
                    data[next(name for name in variables if name.upper() == effect.upper())]
                    == float(level)
                ).astype("float64")
            else:
                name = next(
                    (name for name in variables[1:] if name.upper() == effect.upper()), None
                )
                if name is None:
                    return None
                values = data[name]
            columns.append(values)
            retained.append((effect, level))
        if not columns:
            return None
        import statsmodels.api as sm

        fit = sm.OLS(response, np.column_stack(columns)).fit()
        params = np.asarray(fit.params, dtype="float64")
        errors = np.asarray(fit.bse, dtype="float64")
        tvalues = np.asarray(fit.tvalues, dtype="float64")
        return {
            key: (float(params[i]), float(errors[i]), float(tvalues[i]))
            for i, key in enumerate(retained)
        }


# --- Evidence records, row 9a and the verdict (AAP 0.6.4) -----------------------------------------


def _cell_identity(quantity_id: str, field_name: str, key: tuple[Any, ...]) -> tuple[Any, ...]:
    return (quantity_id, field_name, key)


def _record_key(entry: CoverageEntry, value: object) -> tuple[Any, ...] | None:
    """The normalized cell key of a record's ``key`` object, or None when it is malformed."""
    columns = _PARAMETER_KEY if entry.table == "parameter_estimates" else entry.key
    if not isinstance(value, dict) or set(value) != set(columns):
        return None
    spec = schemas.export_spec(PROGRAM, entry.table)
    parts = []
    for column in columns:
        item = value[column]
        if _python_kind(spec, column) == "char":
            if not isinstance(item, str):
                return None
            parts.append(item.rstrip(" "))
        else:
            if isinstance(item, bool) or not isinstance(item, (int, float)):
                return None
            parts.append(float_bits(float(item)))
    return tuple(parts)


def _record_problem(record: object) -> str | None:
    """Why a record breaks the evidence-record schema, or None."""
    if not isinstance(record, dict) or set(record) != set(EVIDENCE_RECORD_KEYS):
        return "it does not have exactly the evidence-record keys"
    entry = (
        _ENTRY_BY_ID.get(record["quantity_id"]) if isinstance(record["quantity_id"], str) else None
    )
    if entry is None:
        return "it names no coverage-map quantity"
    if entry.subject:
        return "a subject-level cell can have no valid record"
    if record["field"] not in entry.fields:
        return "its field is not a field of its quantity"
    if record["method"] not in _METHODS:
        return "its method is neither recompute_6a nor walk_6b"
    stage = record["stage"]
    if stage is not None and (
        isinstance(stage, bool) or not isinstance(stage, int) or stage not in STAGES
    ):
        return "its stage is not an integer from 1 to 7"
    if record["method"] == "walk_6b" and stage is None:
        return "a walk_6b record names no stage"
    distance = record["ulp_distance"]
    if isinstance(distance, bool) or not isinstance(distance, int) or distance < 0:
        return "its ulp_distance is not a non-negative integer"
    for flag in ("stage_inputs_bit_identical", "recomputed_from_sas_values_bit_identical"):
        if not isinstance(record[flag], bool):
            return f"its {flag} is not a boolean"
    if (
        record["method"] == "recompute_6a"
        and not record["recomputed_from_sas_values_bit_identical"]
    ):
        return "a recompute_6a record must state recomputed_from_sas_values_bit_identical true"
    if _record_key(entry, record["key"]) is None:
        return "its key is not the quantity's own aggregate key"
    return None


def _evaluate_records(
    evidence: AdmittedEvidence, cells: Sequence[_Cell], inputs: _StageInputs
) -> tuple[set[tuple[Any, ...]], dict[tuple[Any, ...], str], list[Reason]]:
    """Validate the evidence records against the differing cells.

    Returns the identities of the cells whose record makes them accepted residue, the rule each
    other cell's record fails, and the warning reasons.
    """
    reasons: list[Reason] = []
    accepted: set[tuple[Any, ...]] = set()
    failed: dict[tuple[Any, ...], str] = {}
    if evidence.evidence_bytes is None:
        return accepted, failed, reasons
    try:
        records = _load_json(evidence.evidence_bytes)
    except (UnicodeDecodeError, ValueError, RecursionError):
        records = None
    if not isinstance(records, list):
        reasons.append(
            _warning("recomputation_evidence.json is not a JSON list, so no record is used")
        )
        return accepted, failed, reasons
    by_cell = {_cell_identity(cell.entry.quantity_id, cell.field, cell.key): cell for cell in cells}
    claimed: dict[tuple[Any, ...], list[dict[str, Any]]] = {}
    malformed: Counter[str] = Counter()
    for record in records:
        problem = _record_problem(record)
        if problem is not None:
            malformed[problem] += 1
            continue
        entry = _ENTRY_BY_ID[record["quantity_id"]]
        identity = _cell_identity(
            entry.quantity_id, record["field"], _record_key(entry, record["key"])
        )
        claimed.setdefault(identity, []).append(record)
    for problem, count in sorted(malformed.items()):
        reasons.append(_warning(f"{count} evidence records are invalid: {problem}"))
    ignored = sum(len(items) for identity, items in claimed.items() if identity not in by_cell)
    if ignored:
        reasons.append(
            _warning(f"{ignored} evidence records name cells that do not differ and are ignored")
        )
    for identity, items in claimed.items():
        cell = by_cell.get(identity)
        if cell is None:
            continue
        if len(items) > 1:
            failed[identity] = "two records name the same cell, so both are invalid"
            continue
        record = items[0]
        quantity_stage = _FIELD_STAGE[cell.field]
        stage = quantity_stage if record["stage"] is None else record["stage"]
        if record["ulp_distance"] != cell.ulp:
            failed[identity] = (
                "its ulp_distance differs from the distance computed from the patterns"
            )
            continue
        if stage > quantity_stage:
            failed[identity] = "it names a stage after the one that produces the quantity"
            continue
        if record["method"] == "recompute_6a" and inputs.recompute(cell) is not True:
            failed[identity] = "the 6a recomputation from SAS's own values does not reproduce SAS"
            continue
        identical = inputs.identical(stage, cell)
        if identical is None:
            failed[identity] = "the stage inputs cannot be verified from the admitted evidence"
            continue
        if identical != record["stage_inputs_bit_identical"]:
            failed[identity] = "its stage-input claim disagrees with the admitted intermediates"
            continue
        if not identical:
            failed[identity] = "the stage inputs differ, so the difference is not residue"
            continue
        accepted.add(identity)
    return accepted, failed, reasons


def _verified_logic(
    evidence: AdmittedEvidence,
    cells: Sequence[_Cell],
    inputs: _StageInputs,
    revision: str,
) -> tuple[dict[tuple[str, str], int], list[Reason]]:
    """The verified logic findings, by (quantity, stratum) to their stage, and the unverified ones.

    A ``logic`` row counts only when its revision is the one under test, its quantity and stratum
    differ now, and this module reproduces the stage-input difference itself; a stage-6 claim is
    never verifiable, because stage 6's inputs are stage 5's.
    """
    differing = {(cell.entry.quantity_id, cell.stratum) for cell in cells}
    verified: dict[tuple[str, str], int] = {}
    reasons: list[Reason] = []
    for finding in evidence.findings:
        if finding.outcome != "logic":
            continue
        label = f"{finding.paramcd}/{finding.atptn}"
        scope = (finding.quantity_id, label)
        gap = None
        if finding.revision != revision:
            gap = "it was recorded at another revision than the one under test"
        elif scope not in differing:
            gap = "its quantity and stratum have no differing cell now"
        elif finding.stage == 6:
            gap = "a stage-6 logic claim cannot be verified, since stage 6's inputs are stage 5's"
        else:
            result: bool | None
            if finding.stage == 4:
                result = inputs.stage4(label)
            elif finding.stage == 7:
                relation = inputs.merge_relation(label)
                result = None if relation is None else relation[0] == relation[1]
            else:
                result = getattr(inputs, f"stage{finding.stage}")(label)
            if result is None:
                gap = "the admitted intermediates cannot establish the stage inputs"
            elif result:
                gap = "the stage inputs are bit-identical, so no logic cause is reproduced"
        if gap is None:
            verified[scope] = finding.stage
        else:
            reasons.append(
                _reason(
                    "10",
                    f"{_ENTRY_BY_ID[finding.quantity_id].report_id}: {label}: the stage-"
                    f"{finding.stage} logic finding is not verified: {gap}",
                )
            )
    return verified, reasons


def _classify_cells(
    evidence: AdmittedEvidence, cells: Sequence[_Cell], frames: Mapping[str, pd.DataFrame]
) -> tuple[list[Reason], int]:
    """Rows 9a and 10 for every differing finite numeric cell; return the accepted-residue count."""
    inputs = _StageInputs(evidence, frames)
    revision = provenance.head_commit()
    verified, reasons = _verified_logic(evidence, cells, inputs, revision)
    accepted, failed, warnings = _evaluate_records(evidence, cells, inputs)
    reasons.extend(warnings)
    counts: Counter[tuple[str, str, str, str, str]] = Counter()
    residue = 0
    for cell in cells:
        identity = _cell_identity(cell.entry.quantity_id, cell.field, cell.key)
        scope = (cell.entry.quantity_id, cell.stratum)
        if scope in verified:
            stage = verified[scope]
            counts[
                (
                    "9a",
                    cell.entry.report_id,
                    cell.stratum,
                    cell.field,
                    f"differ with a verified stage-{stage} logic cause ({STAGES[stage]})",
                )
            ] += 1
        elif identity in accepted and cell.ulp <= RESIDUE_THRESHOLD_ULPS:
            residue += 1
        elif cell.ulp > RESIDUE_THRESHOLD_ULPS:
            counts[
                (
                    "10",
                    cell.entry.report_id,
                    cell.stratum,
                    cell.field,
                    f"differ by more than {RESIDUE_THRESHOLD_ULPS} ULPs",
                )
            ] += 1
        elif identity in failed:
            counts[
                (
                    "10",
                    cell.entry.report_id,
                    cell.stratum,
                    cell.field,
                    f"differ and their evidence record is invalid: {failed[identity]}",
                )
            ] += 1
        else:
            counts[
                (
                    "10",
                    cell.entry.report_id,
                    cell.stratum,
                    cell.field,
                    "differ with no valid evidence record",
                )
            ] += 1
    for (row, report_id, stratum, field_name, what), count in sorted(counts.items()):
        noun = "cell" if count == 1 else "cells"
        reasons.append(_reason(row, f"{report_id}: {stratum}: {field_name}: {count} {noun} {what}"))
    return reasons, residue


def _decide(
    reasons: Sequence[Reason], differing_cells: int, residue: int, bridge: BridgeResult | None
) -> str:
    """The failure-table row that decides: the first a reason matches, else rows 11 to 13."""
    rows = _rows_of(reasons)
    for row in _ROW_ORDER[:12]:
        if row in rows:
            return row
    if differing_cells and residue == differing_cells:
        return "11"
    if bridge is not None and bridge.status == "mismatch":
        return "12"
    return "13"


def _normalize_outcome(
    python_tables: PythonOutcome | AnalysisHalted,
) -> tuple[Mapping[str, pd.DataFrame] | None, PythonRunFailure | None]:
    if isinstance(python_tables, AnalysisHalted):
        return None, PythonRunFailure("halted", _environment_redact(str(python_tables)))
    if isinstance(python_tables, PythonRunFailure):
        return None, python_tables
    if isinstance(python_tables, Mapping):
        return python_tables, None
    raise TypeError(
        "python_tables must be a mapping of the three frames, a PythonRunFailure or an "
        f"AnalysisHalted, got {type(python_tables).__name__}"
    )


def _not_evaluated(reason: str, cardinality: Cardinality | None) -> tuple[QuantityResult, ...]:
    results = []
    for entry in COVERAGE_MAP:
        expected = 0
        if cardinality is not None:
            if entry.quantity_id == "css_anadata.counts":
                rows = cardinality.total("css_stats")
            elif entry.table == "css_anadata":
                rows = cardinality.css_anadata
            else:
                rows = cardinality.total(entry.table)
            expected = rows * len(entry.fields)
        results.append(QuantityResult(entry.quantity_id, entry.report_id, False, reason, expected))
    return tuple(results)


def _totals(quantities: Sequence[QuantityResult]) -> Totals:
    ulps = [quantity.max_ulp for quantity in quantities if quantity.max_ulp is not None]
    return Totals(
        expected=sum(quantity.expected for quantity in quantities),
        matched=sum(quantity.matched for quantity in quantities),
        differing=sum(quantity.differing for quantity in quantities),
        matched_missing=sum(quantity.matched_missing for quantity in quantities),
        max_ulp=max(ulps) if ulps else None,
    )


def _pinned_or_none(paths: RepoPaths) -> Cardinality | None:
    try:
        return pinned_cardinality(paths)
    except InputDataError:
        return None


def _blocked_by_record(run_record: RunRecord) -> str | None:
    if run_record.gate_decision == "blocked":
        return f"the run record's gate decided blocked: {run_record.gate_reason}"
    if run_record.closeout_decision == "blocked":
        reason = run_record.closeout_reason or "no reason recorded"
        return f"the run record's close-out decided blocked: {reason}"
    return None


def run_qualification(
    references_dir: str | os.PathLike[str],
    python_tables: PythonOutcome | AnalysisHalted,
    evidence: str | os.PathLike[str] | None,
    *,
    external_evidence: str | os.PathLike[str] | None = None,
    run_record: RunRecord | None = None,
    paths: RepoPaths | None = None,
) -> QualificationResult:
    """Qualify the Python WPCT-F.07.02 outcome against the references (AAP 0.6.4).

    ``python_tables`` is the in-memory production outcome (:func:`run_python`). ``evidence`` is
    the ``recomputation_evidence.json`` to read, or ``None`` for
    ``DIR/recomputation_evidence.json``.
    ``run_record`` is passed in report mode only: a gate or close-out decision ``blocked`` decides
    row 0, and ``--references`` is then never opened.

    Admission rows 0-5 are evaluated first and every admission reason is reported; row 6 always;
    when admission passes every comparison of rows 7-13 runs and every reason is reported, and
    when it fails the comparisons are not run and each quantity says why. The first row a reason
    matches decides; additions to the request's rows can only lower a verdict.
    """
    paths = RepoPaths.checkout() if paths is None else paths
    frames, failure = _normalize_outcome(python_tables)
    reasons: list[Reason] = []
    if failure is not None:
        reasons.append(
            _reason(
                "6",
                f"the Python run {'halted' if failure.kind == 'halted' else 'raised an error'}: "
                f"{failure.message}",
            )
        )
    if run_record is not None:
        blocked = _blocked_by_record(run_record)
        if blocked is not None:
            reasons.insert(0, _reason("0", blocked))
            quantities = _not_evaluated(
                "the run record decided BLOCKED; no reference was opened", _pinned_or_none(paths)
            )
            return _result(reasons, quantities, None, "none admitted", 0, 0, run_record, failure)
    admission = admit_references(
        references_dir,
        external_evidence=external_evidence,
        scope="full",
        evidence=evidence,
        run_record=run_record,
        paths=paths,
    )
    reasons[0:0] = admission.reasons
    record_problem = None
    if run_record is not None and admission.evidence is not None:
        try:
            validate_run_record(
                dict(run_record.data),
                secrets=_secret_values(),
                subject_values=admission.evidence.subject_values,
            )
        except ValueError as exc:
            record_problem = str(exc)
    cardinality = (
        admission.evidence.cardinality if admission.evidence is not None else _pinned_or_none(paths)
    )
    if not admission.admitted or admission.evidence is None:
        quantities = _not_evaluated("the references were not admitted", cardinality)
        result = _result(reasons, quantities, admission, "none admitted", 0, 0, run_record, failure)
    elif frames is None:
        quantities = _not_evaluated("the Python run produced no datasets", cardinality)
        result = _result(
            reasons, quantities, admission, str(references_dir), 0, 0, run_record, failure
        )
    else:
        outcome = _Comparator(admission.evidence, frames).run()
        reasons.extend(outcome.reasons)
        cell_reasons, residue = _classify_cells(admission.evidence, outcome.cells, frames)
        reasons.extend(cell_reasons)
        result = _result(
            reasons,
            outcome.quantities,
            admission,
            str(references_dir),
            len(outcome.cells),
            residue,
            run_record,
            failure,
        )
    return dataclasses.replace(result, run_record_problem=record_problem)


def _result(
    reasons: list[Reason],
    quantities: tuple[QuantityResult, ...],
    admission: Admission | None,
    references_label: str,
    differing_cells: int,
    residue: int,
    run_record: RunRecord | None,
    failure: PythonRunFailure | None,
) -> QualificationResult:
    bridge = admission.bridge if admission is not None else None
    row = _decide(reasons, differing_cells, residue, bridge)
    verdict, exit_code, _kind = _ROW_VERDICTS[row]
    evidence = admission.evidence if admission is not None else None
    result = QualificationResult(
        verdict=verdict,
        exit_code=exit_code,
        row=row,
        reasons=tuple(reasons),
        quantities=quantities,
        totals=_totals(quantities),
        release=admission.release if admission is not None else None,
        bridge=bridge,
        references_label=references_label if row not in _ADMISSION_ROWS else "none admitted",
        tolerance_result=None,
        criteria=(),
        manifest_sha256=admission.manifest_sha256 if admission is not None else None,
        committed_files=admission.committed_files if admission is not None else (),
        external_files=admission.external_files if admission is not None else (),
        subject_evidence=admission.subject_evidence if admission is not None else None,
        warnings_expected=admission.warnings.expected
        if admission is not None and admission.warnings
        else (),
        warnings_unexpected=admission.warnings.unexpected
        if admission is not None and admission.warnings
        else (),
        findings=evidence.findings if evidence is not None else (),
        capture_revision=admission.capture_revision if admission is not None else None,
        python_failure=failure,
        loader_csvs=evidence.loader_csvs if evidence is not None and admission.admitted else None,
    )
    return dataclasses.replace(result, criteria=_criteria(result, run_record, admission))


# --- Success criteria (AAP 0.7.1) -----------------------------------------------------------------

_MET, _NOT_MET, _NOT_RECORDED = "met", "not met", "not recorded"
_COMPUTED, _RECORDED = "computed", "recorded"
_EXPORT_CASE = "tests/test_sas_exports.py::test_d01_02_05_to_09_sas_export_equivalence["


def _nodes(run_record: RunRecord | None) -> list[tuple[str, str]]:
    if run_record is None:
        return []
    return [
        (node["node_id"], node["outcome"])
        for command in run_record.closeout_commands
        for node in command["nodes"]
    ]


def _recorded(run_record: RunRecord | None, name: str, test: Any) -> Criterion:
    if run_record is None or run_record.closeout is None:
        return Criterion(
            name, _NOT_RECORDED, _RECORDED, "no close-out is recorded in the run record"
        )
    met, detail = test()
    return Criterion(name, _MET if met else _NOT_MET, _RECORDED, detail)


def _criteria(
    result: QualificationResult, run_record: RunRecord | None, admission: Admission | None
) -> tuple[Criterion, ...]:
    """Derive each criterion of AAP 0.7.1, computed from the evidence or recorded in the record."""
    criteria = []
    if run_record is None:
        criteria.append(
            Criterion(
                "Step-0 probe result with the SAS release",
                _NOT_RECORDED,
                _RECORDED,
                "no run record was supplied",
            )
        )
    else:
        probe = run_record.probe
        met = probe["status"] == "ok" and bool(probe["sysvlong"])
        detail = (
            f"probe ok: SAS {probe['sysvlong']}; SAS/STAT "
            f"{probe['sas_stat_release'] or 'not recorded'}"
            if met
            else f"probe {probe['status']}: {probe['error'] or 'no error recorded'}"
        )
        criteria.append(
            Criterion(
                "Step-0 probe result with the SAS release",
                _MET if met else _NOT_MET,
                _RECORDED,
                detail,
            )
        )
    evaluated = sum(1 for quantity in result.quantities if quantity.evaluated)
    criteria.append(
        Criterion(
            "The 14-entry coverage map, each entry with a SAS value and a per-quantity result or "
            "the reason it is BLOCKED",
            _MET,
            _COMPUTED,
            f"{evaluated} of {len(COVERAGE_MAP)} entries evaluated"
            + ("" if evaluated == len(COVERAGE_MAP) else "; every other entry names its reason"),
        )
    )
    admitted = admission is not None and admission.admitted
    acceptance_reasons = [reason.text for reason in result.reasons if reason.row in _ADMISSION_ROWS]
    criteria.append(
        Criterion(
            "An accepted capture: SYSCC=0, the pinned rows, the control run agreeing",
            _MET if admitted else _NOT_MET,
            _COMPUTED,
            "recomputed from the bound artefacts on admission"
            if admitted
            else "not established: "
            + (acceptance_reasons[0] if acceptance_reasons else "no references admitted"),
        )
    )
    compared = admitted and result.python_failure is None
    differing_scopes = {
        (quantity.quantity_id)
        for quantity in result.quantities
        if quantity.evaluated and quantity.differing
    }
    explained = {finding.quantity_id for finding in result.findings}
    unexplained = differing_scopes - explained
    exact_met = compared and not unexplained
    criteria.append(
        Criterion(
            "The exactness table, each differing quantity with its divergence stage and evidence",
            _MET if exact_met else _NOT_MET,
            _COMPUTED,
            (
                "no quantity differs"
                if not differing_scopes
                else f"{len(differing_scopes)} of {len(COVERAGE_MAP)} quantities differ, "
                f"{len(unexplained)} without a triage finding naming its divergence stage"
            )
            if compared
            else "no comparison ran",
        )
    )
    bridge = result.bridge
    criteria.append(
        Criterion(
            "The bridge result for the 15 log counts and 46 listing cells",
            _MET if bridge is not None and admitted else _NOT_MET,
            _COMPUTED,
            f"{bridge.status}: {bridge.log_counts_matched} of 15 log counts, "
            f"{bridge.listing_cells_matched} of 46 listing cells"
            if bridge is not None
            else "unavailable",
        )
    )
    criteria.append(_verdict_criterion(result))

    def suite() -> tuple[bool, str]:
        nodes = _nodes(run_record)
        exports_02 = [
            outcome
            for node, outcome in nodes
            if node.startswith(f"{_EXPORT_CASE}{schemas.PROGRAM_07_02}_")
        ]
        exports_07 = [
            outcome
            for node, outcome in nodes
            if node.startswith(f"{_EXPORT_CASE}{schemas.PROGRAM_07_07}_")
        ]
        commands = run_record.closeout_commands
        failing = sum(1 for command in commands if command["exit_code"] != 0)
        passed_02 = exports_02.count("passed")
        skipped_07 = exports_07.count("skipped")
        met = (
            bool(commands)
            and not failing
            and passed_02 >= 3
            and len(exports_07) > 0
            and skipped_07 == len(exports_07)
        )
        return (
            met,
            (
                f"{len(commands)} close-out commands recorded, {failing} with a non-zero exit; "
                f"07.02 export cases passed: {passed_02} of 3; 07.07 export cases skipped: "
                f"{skipped_07} of {len(exports_07)}"
            ),
        )

    criteria.append(
        _recorded(
            run_record,
            "The existing suite passes; the three 07.02 export cases pass against the committed "
            "references; the 07.07 cases keep their skips",
            suite,
        )
    )

    def contract() -> tuple[bool, str]:
        nodes = _nodes(run_record)
        contract_nodes = [outcome for node, outcome in nodes if "test_sas_capture_contract" in node]
        integrity = [
            outcome
            for node, outcome in nodes
            if "test_s02_trn_01_read_only_input_unchanged" in node
        ]
        met = (
            bool(contract_nodes)
            and all(o == "passed" for o in contract_nodes)
            and integrity.count("passed") == 36 == len(integrity)
        )
        return (
            met,
            (
                f"contract cases passed: {contract_nodes.count('passed')}; source-integrity "
                f"checks passed: {integrity.count('passed')} of 36"
            ),
        )

    criteria.append(
        _recorded(
            run_record,
            "The launcher contract test and the 36 source-integrity checks pass",
            contract,
        )
    )

    def synthetic() -> tuple[bool, str]:
        nodes = [
            outcome
            for node, outcome in _nodes(run_record)
            if node.startswith("tests/test_qualify.py")
        ]
        failed = [outcome for outcome in nodes if outcome not in ("passed", "skipped")]
        return (
            bool(nodes) and not failed,
            (
                f"{nodes.count('passed')} synthetic checker cases passed (synthetic data proves "
                "the checker only)"
            ),
        )

    criteria.append(
        _recorded(
            run_record, "The synthetic cases prove the verdict and exit-code rules", synthetic
        )
    )

    def committed_reference() -> tuple[bool, str]:
        nodes = [
            outcome
            for node, outcome in _nodes(run_record)
            if node.startswith("tests/test_qualify.py") and "committed_reference" in node
        ]
        if not nodes:
            return False, "the committed-reference test is not recorded"
        return all(
            outcome == "passed" for outcome in nodes
        ), f"committed-reference test: {', '.join(nodes)}"

    criteria.append(
        _recorded(
            run_record,
            "The committed-reference test checks the manifest's hashes, row counts and keys",
            committed_reference,
        )
    )
    if run_record is None:
        criteria.append(
            Criterion(
                "No drift before changes", _NOT_RECORDED, _RECORDED, "no run record was supplied"
            )
        )
    else:
        drift_ok = bool(run_record.baseline) and all(
            item["exit_code"] == 0 for item in run_record.baseline
        )
        detail = (
            "; ".join(line for item in run_record.baseline for line in item["summary"])
            or "no drift command recorded"
        )
        criteria.append(
            Criterion("No drift before changes", _MET if drift_ok else _NOT_MET, _RECORDED, detail)
        )
    return tuple(criteria)


def _verdict_criterion(result: QualificationResult) -> Criterion:
    met = result.tolerance_result is not None
    detail = f"{result.verdict}, exit {result.exit_code}; tolerance result " + (
        ", ".join(f"{status} {count}" for status, count in result.tolerance_result.items())
        if met
        else "unavailable"
    )
    return Criterion(
        "One verdict, with the tolerance result beside it, and qualify exiting to match",
        _MET if met else _NOT_MET,
        _COMPUTED,
        detail,
    )


def _with_tolerance(
    result: QualificationResult, counts: Mapping[str, int] | None
) -> QualificationResult:
    """Attach the tolerance result, which never changes the verdict, and refresh its criterion."""
    updated = dataclasses.replace(
        result, tolerance_result=None if counts is None else MappingProxyType(dict(counts))
    )
    criteria = tuple(
        _verdict_criterion(updated) if criterion.name.startswith("One verdict") else criterion
        for criterion in updated.criteria
    )
    return dataclasses.replace(updated, criteria=criteria)


# --- The Python run and the tolerance result (AAP 0.4.2, 0.4.5) -----------------------------------


def run_python(paths: RepoPaths | None = None) -> tuple[PythonOutcome, ProgramResult | None]:
    """Run the production WPCT-F.07.02 driver once, in memory, with its default settings.

    Returns the three frames (``css_anadata``, ``css_stats``, ``parameter_estimates``) and the
    ``ProgramResult`` the report reuses. ``AnalysisHalted`` gives a ``halted`` failure with
    ``ProgramResult.from_halt``; any other exception an ``error`` failure, redacted, and no
    result. Nothing is exported: ``export.write_program_outputs`` is never called.
    """
    paths = RepoPaths.checkout() if paths is None else paths
    try:
        result = wpct_f_07_02.run(wpct_f_07_02.Config(), paths)
    except AnalysisHalted as halt:
        return PythonRunFailure("halted", _environment_redact(str(halt))), ProgramResult.from_halt(
            halt
        )
    except Exception as exc:  # noqa: BLE001 - every other failure of the run is failure-table row 6
        return PythonRunFailure("error", _environment_redact(f"{type(exc).__name__}: {exc}")), None
    frames = {name: result.datasets[name] for name in _PYTHON_TABLES if name in result.datasets}
    return MappingProxyType(frames), result


def _load_exports(
    loader_csvs: Mapping[str, bytes] | None, paths: RepoPaths
) -> dict[str, pd.DataFrame | None]:
    """The SAS exports for the existing sections: private copies of verified loader CSVs, or the
    default export directory when no reference was admitted."""
    if not loader_csvs:
        return sas_reference.load_sas_exports(paths.sas_exports_dir)
    with _private_copies() as copies:
        for name, data in loader_csvs.items():
            copies.write("loader", name, data)
        return sas_reference.load_sas_exports(copies.root / "loader")


def tolerance_result(
    program_result: ProgramResult | None,
    loader_csvs: Mapping[str, bytes] | None,
    paths: RepoPaths | None = None,
) -> Mapping[str, int] | None:
    """The 07.02 PASS, FAIL and NOT COMPARED counts under ``tolerances.json`` (AAP 0.4.5).

    It is computed by ``compare.compare_program`` exactly as ``reproduce`` computes it, with the
    admitted loader CSVs as the SAS exports; ``None`` when the run produced no result or an input
    cannot be read. It never changes the verdict.
    """
    paths = RepoPaths.checkout() if paths is None else paths
    if program_result is None:
        return None
    try:
        tolerances = compare.load_tolerances(paths.tolerances_file)
        listing = sas_reference.parse_glm_listing(
            paths.listing_file(PROGRAM), sas_reference.GLM_TABLE_MAP[PROGRAM]
        )
        log = sas_reference.parse_log_checkpoints(paths.log_file(PROGRAM), _LOG_MAP)
        exports = _load_exports(loader_csvs, paths)
    except (InputDataError, OSError, ValueError):
        return None
    groups = compare.compare_program(program_result, listing, log, exports, tolerances)
    return MappingProxyType(compare.count_statuses(groups))


# --- Triage: 6a recomputations, the 6b walk and the triage writer (AAP 0.6.5) ---------------------

_GAP_TABLES: Mapping[int, str] = MappingProxyType(
    {
        1: (
            "css_anadata (external) and glm_input._WPCT_SEQ, from the capture of WORK.CSS_ANADATA "
            "and data wpctcap.glm_input_<PARAMCD>_<ATPTN>; set css_nexttimept; _WPCT_SEQ = _n_; "
            "run;"
        ),
        2: "css_anadata (external), from the capture of WORK.CSS_ANADATA",
        3: (
            "summary_sums._FREQ_ and glm_input, from output out=work._wpct_sums sum=sum css=css "
            "uss=uss;"
        ),
        4: "glm_input and summary_sums, from output out=work._wpct_sums sum=sum css=css uss=uss;",
        5: (
            "glm_invxpx and glm_xpx, from ods output XPX= InvXPX= with xpx inverse on the replica "
            "MODEL statement, and glm_nobs and glm_classlevels"
        ),
        6: (
            "glm_overallanova and parameter_estimates, from ods output overallanova= "
            "parameterestimates="
        ),
        7: "css_stats.pval and parameter_estimates.Probt",
    }
)


def _python_frames(
    python: PythonOutcome | Mapping[str, pd.DataFrame],
) -> Mapping[str, pd.DataFrame]:
    if isinstance(python, PythonRunFailure) or not isinstance(python, Mapping):
        raise TypeError("triage needs the in-memory Python frames, not a failed run")
    return python


def _public_cell(cell: _Cell) -> DifferingCell:
    return DifferingCell(
        quantity_id=cell.entry.quantity_id,
        field=cell.field,
        stratum=cell.stratum,
        key=None if cell.key_values is None else MappingProxyType(dict(cell.key_values)),
        sas_pattern=cell.sas_pattern,
        python_pattern=cell.python_pattern,
        ulp=cell.ulp,
    )


def _json_key(values: Mapping[str, object]) -> dict[str, object]:
    out: dict[str, object] = {}
    for column, value in values.items():
        if isinstance(value, float) and value.is_integer():
            out[column] = int(value)
        else:
            out[column] = value
    return out


def _findings_from(
    groups: Mapping[tuple[str, str, int, str], list[tuple[str, int | None]]], revision: str
) -> tuple[TriageFinding, ...]:
    findings = []
    for (quantity_id, stratum, stage, outcome), items in sorted(groups.items()):
        paramcd, atptn = stratum.split("/") if "/" in stratum else ("", "")
        causes = sorted({cause for cause, _ in items})
        ulps = [ulp for _, ulp in items if ulp is not None]
        noun = "cell" if len(items) == 1 else "cells"
        findings.append(
            TriageFinding(
                quantity_id=quantity_id,
                paramcd=paramcd,
                atptn=atptn,
                stage=stage,
                outcome=outcome,
                cause="; ".join(causes),
                revision=revision,
                fix_commit="",
                attempts=0,
                ulp_max=max(ulps) if ulps else None,
                cells=len(items),
                detail=f"{len(items)} {noun}; stage {stage}: {STAGES[stage]}",
            )
        )
    return tuple(findings)


def _comparison(
    admitted: AdmittedEvidence, frames: Mapping[str, pd.DataFrame]
) -> _ComparisonOutcome:
    return _Comparator(admitted, frames).run()


def differing_cells(
    admitted: AdmittedEvidence, python: PythonOutcome | Mapping[str, pd.DataFrame]
) -> tuple[DifferingCell, ...]:
    """Every finite numeric cell whose SAS and Python patterns differ, as triage receives it."""
    return tuple(_public_cell(cell) for cell in _comparison(admitted, _python_frames(python)).cells)


def _arithmetic(cell: _Cell) -> str:
    return "residue" if cell.ulp <= RESIDUE_THRESHOLD_ULPS else "numeric"


def _locate_6a(inputs: _StageInputs, cell: _Cell) -> tuple[int, str, str] | None:
    """``(stage, outcome, cause)`` when the 6a recomputation locates the cell's cause, else None.

    6a locates it when the recomputation from SAS's own values reproduces SAS bit for bit and the
    admitted intermediates establish whether the inputs of the producing stage agree.
    """
    if cell.entry.subject or cell.key_values is None:
        return None
    stage = _FIELD_STAGE[cell.field]
    if inputs.recompute(cell) is not True:
        return None
    identical = inputs.identical(stage, cell)
    if identical is None:
        return None
    if identical is False:
        return stage, "logic", f"the stage-{stage} inputs differ"
    return (
        stage,
        _arithmetic(cell),
        (
            f"arithmetic at stage {stage} on bit-identical inputs; the 6a recomputation from "
            "SAS's own values reproduces SAS"
        ),
    )


def _walk_cell(inputs: _StageInputs, cell: _Cell | _LogicCell, last: int) -> tuple[int, str, str]:
    """``(stage, outcome, cause)`` of the 6b walk of one cell over stages 1 to ``last``.

    The first stage whose inputs differ is the divergence point (logic); a stage the evidence
    cannot establish is a gap naming the table and statement that would; when every stage agrees,
    a numeric difference is arithmetic at the last stage and any other difference is one the walk
    found no stage for.
    """
    for stage in range(1, last + 1):
        if stage == 6:
            # Stage 6's inputs are stage 5's, which the walk has just checked.
            continue
        identical = inputs.identical(stage, cell)
        if identical is None:
            return (
                stage,
                "gap",
                f"the admitted evidence cannot establish stage {stage}: {_GAP_TABLES[stage]}",
            )
        if identical is False:
            return stage, "logic", f"the stage-{stage} inputs differ"
    if isinstance(cell, _Cell):
        return (
            last,
            _arithmetic(cell),
            f"every stage agrees on its inputs; arithmetic at stage {last}",
        )
    return last, "none", "the walk found no divergence stage: every stage agrees on its inputs"


def recompute_6a(
    admitted: AdmittedEvidence, python: PythonOutcome | Mapping[str, pd.DataFrame]
) -> tuple[list[dict[str, Any]], tuple[TriageFinding, ...]]:
    """The step-6 evidence records of every differing aggregate numeric cell, and 6a's findings.

    Nothing is written. Each value is first recomputed in float64 from SAS's own numbers (mean as
    SUM / N, standard deviation as sqrt(CSS / (N - 1)), quantiles by
    ``summary.sas_quantile_def5`` on the SAS operands, the GLM estimate, SE and t by a refit with
    SAS's CLASS order and established aliasing, the p-value as ``2 * t.sf(|t|, DFE)``, the merged
    p-value as the TRTPN row's Probt) and compared bit for bit with SAS. Where that reproduces SAS
    the record's method is ``recompute_6a`` and the finding is 6a's; elsewhere the record carries
    the stage the 6b walk names (method ``walk_6b``) and :func:`walk_6b` gives the finding. A cell
    whose stage is a gap gets no record, and neither does a subject-level cell: its key may not be
    committed, so no valid record can exist for it.
    """
    frames = _python_frames(python)
    inputs = _StageInputs(admitted, frames)
    revision = provenance.head_commit()
    records: list[dict[str, Any]] = []
    groups: dict[tuple[str, str, int, str], list[tuple[str, int | None]]] = {}
    for cell in _comparison(admitted, frames).cells:
        if cell.entry.subject or cell.key_values is None:
            continue
        located = _locate_6a(inputs, cell)
        if located is not None:
            stage, outcome, cause = located
            method = "recompute_6a"
            groups.setdefault((cell.entry.quantity_id, cell.stratum, stage, outcome), []).append(
                (cause, cell.ulp)
            )
        else:
            stage, outcome, cause = _walk_cell(inputs, cell, _FIELD_STAGE[cell.field])
            method = "walk_6b"
            if outcome == "gap":
                continue
        records.append(
            {
                "quantity_id": cell.entry.quantity_id,
                "field": cell.field,
                "key": _json_key(cell.key_values),
                "method": method,
                "stage": stage,
                "ulp_distance": cell.ulp,
                "stage_inputs_bit_identical": outcome != "logic",
                "recomputed_from_sas_values_bit_identical": method == "recompute_6a",
            }
        )
    records.sort(key=lambda record: json.dumps(record, sort_keys=True))
    return records, _findings_from(groups, revision)


def walk_6b(
    admitted: AdmittedEvidence,
    python: PythonOutcome | Mapping[str, pd.DataFrame],
    differing: Iterable[DifferingCell] | None = None,
) -> tuple[TriageFinding, ...]:
    """Walk the seven stages for each difference 6a does not locate and name its first divergence.

    The stages run in order up to the one that produces the quantity; the first whose inputs
    differ is the divergence point and its cause is logic. When every stage agrees, a numeric
    difference is arithmetic at the last stage checked (residue at most 4 ULPs, numeric above)
    and a count, code, flag or missingness difference ends with the statement that the walk found
    no stage (outcome ``none``). A stage the admitted evidence cannot establish is a gap naming
    the table and the SAS statement that would produce it. By default the walk covers every
    numeric cell :func:`recompute_6a` does not locate and every discrete difference; ``differing``
    restricts it to those numeric cells.
    """
    frames = _python_frames(python)
    inputs = _StageInputs(admitted, frames)
    revision = provenance.head_commit()
    outcome_of_comparison = _comparison(admitted, frames)
    cells: list[_Cell | _LogicCell]
    if differing is None:
        cells = [cell for cell in outcome_of_comparison.cells if _locate_6a(inputs, cell) is None]
        cells.extend(outcome_of_comparison.logic_cells)
    else:
        wanted = {
            (cell.quantity_id, cell.field, cell.stratum, cell.sas_pattern, cell.python_pattern)
            for cell in differing
        }
        cells = [
            cell
            for cell in outcome_of_comparison.cells
            if (
                cell.entry.quantity_id,
                cell.field,
                cell.stratum,
                cell.sas_pattern,
                cell.python_pattern,
            )
            in wanted
        ]
    groups: dict[tuple[str, str, int, str], list[tuple[str, int | None]]] = {}
    for cell in cells:
        if isinstance(cell, _Cell):
            last, ulp = _FIELD_STAGE[cell.field], cell.ulp
        else:
            numeric = not cell.entry.discrete and cell.field in _FIELD_STAGE
            last = _FIELD_STAGE[cell.field] if numeric else _LOGIC_STAGE[cell.entry.quantity_id]
            ulp = None
        stage, outcome, cause = _walk_cell(inputs, cell, last)
        groups.setdefault((cell.entry.quantity_id, cell.stratum, stage, outcome), []).append(
            (cause, ulp)
        )
    return _findings_from(groups, revision)


def write_triage_outputs(
    directory: str | os.PathLike[str],
    records: Sequence[Mapping[str, Any]],
    findings: Sequence[TriageFinding],
) -> tuple[Path, Path]:
    """Create ``recomputation_evidence.json`` and ``triage_findings.csv`` in ``directory``.

    Both are created exclusively (:func:`create_exclusive`), so an existing file is refused. A
    directory inside the checkout is refused: triage writes into ``<attempt>/triage/``. The JSON is
    a deterministic list with sorted keys, ASCII, and a trailing newline; the CSV is ASCII.

    Raises:
        OutputPathError: The directory lies inside the checkout, or a file already exists or
            cannot be created safely.
    """
    target = Path(os.path.abspath(directory))
    checkout = RepoPaths.checkout().repo_root.resolve()
    try:
        resolved = target.resolve()
    except (OSError, RuntimeError) as exc:
        raise OutputPathError(
            target, target, f"the triage directory cannot be resolved: {exc}"
        ) from exc
    if resolved == checkout or resolved.is_relative_to(checkout):
        raise OutputPathError(
            target, resolved, "triage outputs are never written inside the checkout"
        )
    for record in records:
        problem = _record_problem(dict(record))
        if problem is not None:
            raise ValueError(f"an evidence record is invalid: {problem}")
    ordered = sorted(
        (dict(record) for record in records), key=lambda record: json.dumps(record, sort_keys=True)
    )
    evidence = (json.dumps(ordered, sort_keys=True, ensure_ascii=True, indent=2) + "\n").encode(
        "ascii"
    )
    rows = [
        [finding.as_row()[column] for column in TRIAGE_FINDINGS_COLUMNS] for finding in findings
    ]
    table = _csv_text(TRIAGE_FINDINGS_COLUMNS, rows)
    evidence_path = target / "recomputation_evidence.json"
    findings_path = target / "triage_findings.csv"
    create_exclusive(evidence_path, evidence)
    create_exclusive(findings_path, table)
    return evidence_path, findings_path


# --- The run record (AAP 0.5.1, 0.8.3) ------------------------------------------------------------

_RUN_RECORD_KEYS = (
    "schema_version",
    "build_sha",
    "build_base",
    "baseline",
    "probe",
    "preconditions",
    "authorization",
    "supplied_folder",
    "gate",
    "attempts",
    "closeout",
)
_PROBE_KEYS = (
    "status",
    "error",
    "sysvlong",
    "sysencoding",
    "sas_stat_release",
    "syshostname",
    "java_version",
    "saspy_version",
)
_GATE_DECISIONS = ("stop", "blocked", "supplied", "capture")
_MAX_RECORD_STRING = 4096


@dataclass(frozen=True, eq=False)
class RunRecord:
    """A validated run record: sanitized execution input, not authenticated capture evidence.

    It may force BLOCKED (failure-table row 0), supply the recorded criteria and the tested
    revision; it never establishes acceptance, raises a verdict or replaces a computed status.
    """

    data: Mapping[str, Any] = field(hash=False)

    @property
    def gate_decision(self) -> str:
        return self.data["gate"]["decision"]

    @property
    def gate_reason(self) -> str:
        return self.data["gate"]["reason"]

    @property
    def closeout(self) -> Mapping[str, Any] | None:
        return self.data["closeout"]

    @property
    def closeout_decision(self) -> str | None:
        return None if self.closeout is None else self.closeout["decision"]

    @property
    def closeout_reason(self) -> str | None:
        return None if self.closeout is None else self.closeout["reason"]

    @property
    def tested_sha(self) -> str | None:
        return None if self.closeout is None else self.closeout["tested_sha"]

    @property
    def closeout_commands(self) -> tuple[Mapping[str, Any], ...]:
        return () if self.closeout is None else tuple(self.closeout["commands"])

    @property
    def probe(self) -> Mapping[str, Any]:
        return self.data["probe"]

    @property
    def baseline(self) -> tuple[Mapping[str, Any], ...]:
        return tuple(self.data["baseline"])

    @property
    def attempts(self) -> tuple[Mapping[str, Any], ...]:
        return tuple(self.data["attempts"])


def _check_command(schema: _Schema, value: object, where: str, *, nodes: bool) -> None:
    keys = ("argv", "exit_code", "summary", "nodes") if nodes else ("argv", "exit_code", "summary")
    if not schema.object(value, where, keys):
        return
    schema.strings(value["argv"], f"{where}.argv")
    schema.integer(value["exit_code"], f"{where}.exit_code", None)
    schema.strings(value["summary"], f"{where}.summary")
    if nodes:
        if not isinstance(value["nodes"], list):
            schema.problems.append(f"{where}.nodes is not a list")
            return
        for position, node in enumerate(value["nodes"], start=1):
            if schema.object(node, f"{where}.nodes[{position}]", ("node_id", "outcome")):
                schema.text(node["node_id"], f"{where}.nodes[{position}].node_id")
                schema.text(node["outcome"], f"{where}.nodes[{position}].outcome")


def _check_list(
    schema: _Schema, value: object, where: str, keys: Sequence[str], checker: Any
) -> None:
    if not isinstance(value, list):
        schema.problems.append(f"{where} is not a list")
        return
    for position, item in enumerate(value, start=1):
        label = f"{where}[{position}]"
        if schema.object(item, label, keys):
            checker(item, label)


def _strings_in(value: object) -> Iterator[str]:
    if isinstance(value, str):
        yield value
    elif isinstance(value, dict):
        for key, item in value.items():
            yield str(key)
            yield from _strings_in(item)
    elif isinstance(value, list):
        for item in value:
            yield from _strings_in(item)


def validate_run_record(
    obj: object, *, secrets: Iterable[str] = (), subject_values: Iterable[str] = ()
) -> RunRecord:
    """Validate a parsed run record against schema version 1 (AAP 0.5.1, 0.8.3).

    Unknown keys and wrong types are refused, every string is at most 4,096 characters, and no
    string may hold a secret value (``secrets``, the ``SODA_USER`` and ``SODA_PASSWORD`` values) or
    a ``STUDYID`` or ``USUBJID`` value of the admitted external store (``subject_values``).

    Raises:
        ValueError: The record is invalid; the message names the field, never a value.
    """
    schema = _Schema()
    if not schema.object(obj, "the run record", _RUN_RECORD_KEYS):
        raise ValueError(f"invalid run record: {'; '.join(schema.problems)}")
    if obj["schema_version"] != 1 or isinstance(obj["schema_version"], bool):
        schema.problems.append("schema_version is not 1")
    schema.text(obj["build_sha"], "build_sha", _OBJECT_ID)

    def boolean(value: object, where: str) -> None:
        if not isinstance(value, bool):
            schema.problems.append(f"{where} is not a boolean")

    def build_base(item: Mapping[str, Any], label: str) -> None:
        schema.text(item["path"], f"{label}.path")
        boolean(item["present"], f"{label}.present")

    def precondition(item: Mapping[str, Any], label: str) -> None:
        schema.text(item["name"], f"{label}.name")
        schema.text(item["detail"], f"{label}.detail")
        boolean(item["met"], f"{label}.met")

    def attempt(item: Mapping[str, Any], label: str) -> None:
        schema.text(item["id"], f"{label}.id", _ATTEMPT_ID)
        schema.text(item["role"], f"{label}.role")
        schema.integer(item["exit_code"], f"{label}.exit_code", None)
        schema.strings(item["reasons"], f"{label}.reasons")

    _check_list(schema, obj["build_base"], "build_base", ("path", "present"), build_base)
    _check_list(
        schema,
        obj["baseline"],
        "baseline",
        ("argv", "exit_code", "summary"),
        lambda item, label: _check_command(schema, item, label, nodes=False),
    )
    probe = obj["probe"]
    if schema.object(probe, "probe", _PROBE_KEYS):
        if probe["status"] not in ("ok", "failed"):
            schema.problems.append("probe.status is neither ok nor failed")
        for key in _PROBE_KEYS[1:]:
            if probe[key] is not None:
                schema.text(probe[key], f"probe.{key}")
    _check_list(
        schema, obj["preconditions"], "preconditions", ("name", "met", "detail"), precondition
    )
    if obj["authorization"] != "request":
        schema.problems.append("authorization is not request")
    folder = obj["supplied_folder"]
    if schema.object(folder, "supplied_folder", ("present", "verified", "reasons")):
        for key in ("present", "verified"):
            boolean(folder[key], f"supplied_folder.{key}")
        schema.strings(folder["reasons"], "supplied_folder.reasons")
    gate = obj["gate"]
    if schema.object(gate, "gate", ("decision", "reason")):
        if gate["decision"] not in _GATE_DECISIONS:
            schema.problems.append("gate.decision is not stop, blocked, supplied or capture")
        schema.text(gate["reason"], "gate.reason")
    _check_list(
        schema, obj["attempts"], "attempts", ("id", "role", "exit_code", "reasons"), attempt
    )
    closeout = obj["closeout"]
    if closeout is not None and schema.object(
        closeout, "closeout", ("decision", "reason", "tested_sha", "commands")
    ):
        if closeout["decision"] not in ("blocked", None):
            schema.problems.append("closeout.decision is neither blocked nor null")
        if closeout["reason"] is not None:
            schema.text(closeout["reason"], "closeout.reason")
        if closeout["tested_sha"] is not None:
            schema.text(closeout["tested_sha"], "closeout.tested_sha", _OBJECT_ID)
        if not isinstance(closeout["commands"], list):
            schema.problems.append("closeout.commands is not a list")
        else:
            for position, command in enumerate(closeout["commands"], start=1):
                _check_command(schema, command, f"closeout.commands[{position}]", nodes=True)
    if schema.problems:
        raise ValueError(f"invalid run record: {'; '.join(schema.problems)}")
    strings = list(_strings_in(obj))
    if any(len(text) > _MAX_RECORD_STRING for text in strings):
        raise ValueError(
            f"invalid run record: a string is longer than {_MAX_RECORD_STRING} characters"
        )
    forbidden = [value for value in (*secrets, *subject_values) if value and len(value) >= 4]
    if any(value in text for text in strings for value in forbidden):
        raise ValueError("invalid run record: a string holds a secret or a subject value")
    return RunRecord(MappingProxyType(json.loads(json.dumps(obj))))


def _secret_values() -> tuple[str, ...]:
    return tuple(
        value for value in (os.environ.get("SODA_USER"), os.environ.get("SODA_PASSWORD")) if value
    )


def read_run_record(path: str | os.PathLike[str], *, paths: RepoPaths | None = None) -> RunRecord:
    """Read and validate the run record at ``path``, which must lie outside the checkout.

    It is read through :func:`read_contained` and checked for the ``SODA_USER`` and
    ``SODA_PASSWORD`` values the environment holds.

    Raises:
        ValueError: The path lies inside the checkout, the file cannot be read, or the record is
            not valid JSON or fails :func:`validate_run_record`.
    """
    paths = RepoPaths.checkout() if paths is None else paths
    absolute = Path(os.path.abspath(path))
    try:
        if absolute.resolve().is_relative_to(paths.repo_root.resolve()):
            raise ValueError("the run record must lie outside the checkout")
        data = read_contained(absolute.parent, absolute.name)
        obj = _load_json(data)
    except (FileNotFoundError, InputDataError, OSError, UnicodeDecodeError, RecursionError) as exc:
        raise ValueError(f"the run record cannot be read: {type(exc).__name__}") from exc
    return validate_run_record(obj, secrets=_secret_values())


# --- The qualification report section (AAP 0.4.5, 0.7.3) ----------------------------------------

_SECTION_TITLE = f"## {PROGRAM} qualification"
_MD_CONTROL = re.compile(r"[\x00-\x1f\x7f-\x9f]")
_MD_ACTIVE = re.compile(r"@+|[\\`*_\[\]~|&$<>#]|:(?=//)|(?<=www)\.", re.IGNORECASE)
_CODE_UNSAFE = re.compile(r"[`\\|\x00-\x1f\x7f-\x9f]")


def _md(text: object) -> str:
    """Literal Markdown: one line, control characters as ``<XX>``, active characters escaped."""
    flat = " ".join(str(text).splitlines())
    visible = _MD_CONTROL.sub(lambda match: f"<{ord(match.group()):02X}>", flat)
    return _MD_ACTIVE.sub(
        lambda match: f"`{match.group()}`" if match.group()[0] == "@" else "\\" + match.group(),
        visible,
    )


def _code(text: object) -> str:
    value = " ".join(str(text).splitlines())
    if not value or _CODE_UNSAFE.search(value):
        return _md(value)
    return f"`{value}`"


def _md_table(header: Sequence[str], rows: Iterable[Sequence[str]]) -> list[str]:
    lines = ["| " + " | ".join(header) + " |", "|" + "|".join("---" for _ in header) + "|"]
    lines.extend("| " + " | ".join(row) + " |" for row in rows)
    return lines


def _statistic(value: object) -> str:
    """An exactness statistic as text: ``-`` when undefined, floats in shortest round-trip form."""
    if value is None:
        return "-"
    if isinstance(value, float):
        return repr(value)
    return str(value)


def _release_label(release: tuple[str, str] | None) -> str:
    return "" if release is None else f" [SAS {release[0]}; SAS/STAT {release[1]}]"


def _counts_text(counts: Mapping[str, int] | None) -> str:
    if counts is None:
        return "unavailable"
    return ", ".join(f"{status} {count}" for status, count in counts.items())


def _quantity_line(quantity: QuantityResult) -> str:
    if not quantity.evaluated:
        return f"{quantity.report_id} not evaluated: {quantity.not_evaluated_reason}"
    return (
        f"{quantity.report_id} expected={quantity.expected} matched={quantity.matched} "
        f"differing={quantity.differing} bit_identical_share={quantity.bit_identical}/"
        f"{quantity.finite_matched} max_ulp={_statistic(quantity.max_ulp)} "
        f"max_abs={_statistic(quantity.max_abs)} max_rel={_statistic(quantity.max_rel)} "
        f"matched_missing={quantity.matched_missing}"
    )


def _sas_value_cell(
    entry: CoverageEntry, quantity: QuantityResult, result: QualificationResult
) -> str:
    if entry.subject:
        subject = result.subject_evidence
        if subject is None:
            return _md(quantity.not_evaluated_reason or "the external store was not admitted")
        strata = ", ".join(f"{label}: {rows}" for label, rows in subject.strata_rows)
        return _md(
            f"{subject.role}, SHA-256 {subject.sha256}, {subject.rows} rows ({strata}); "
            f"{subject.status}"
        )
    if quantity.first_key_value is None:
        return _md(quantity.not_evaluated_reason or "no SAS value")
    parts = []
    for label, value in (
        ("first key", quantity.first_key_value),
        ("first differing", quantity.first_differing_value),
    ):
        if value is None:
            continue
        key, text, hex_digits = value
        parts.append(f"{label} {key}: {text}" + (f" (HEX16 {hex_digits})" if hex_digits else ""))
    return _md("; ".join(parts))


def _result_cell(quantity: QuantityResult, result: QualificationResult) -> str:
    if not quantity.evaluated:
        return _md(
            f"{BLOCKED if not result.admitted else result.verdict}: {quantity.not_evaluated_reason}"
        )
    return _md(
        f"expected {quantity.expected}, matched {quantity.matched}, differing {quantity.differing}"
    )


def _exactness_row(quantity: QuantityResult) -> tuple[str, ...]:
    """One exactness-table row; statistics an entry does not have, or did not reach, are ``-``."""
    evaluated = quantity.evaluated
    numeric = evaluated and not _ENTRY_BY_ID[quantity.quantity_id].discrete
    return (
        _md(quantity.report_id),
        str(quantity.expected),
        str(quantity.matched) if evaluated else "not evaluated",
        str(quantity.differing) if evaluated else "-",
        f"{quantity.bit_identical}/{quantity.finite_matched}" if numeric else "-",
        _statistic(quantity.max_ulp),
        _statistic(quantity.max_abs),
        _statistic(quantity.max_rel),
        str(quantity.matched_missing) if evaluated else "-",
    )


def _shown_path(value: str, paths: RepoPaths, role: str) -> str:
    """A path for the report: relative to the checkout when it lies in it, else its role name."""
    try:
        resolved = Path(os.path.abspath(value)).resolve()
        root = paths.repo_root.resolve()
    except (OSError, RuntimeError):
        return role
    if resolved.is_relative_to(root):
        return resolved.relative_to(root).as_posix()
    return role


def _run_record_lines(run_record: RunRecord | None, result: QualificationResult) -> list[str]:
    lines = ["### Branch and step 0 (recorded)", ""]
    if run_record is None:
        lines.append(
            "No run record was supplied, so the branch, the probe and the drift check are not "
            "recorded."
        )
        return lines
    lines.append(
        f"- Branch: gate decision {_code(run_record.gate_decision)}: "
        f"{_md(run_record.gate_reason)} (recorded)"
    )
    if run_record.closeout is not None:
        decision = run_record.closeout_decision or "none"
        lines.append(
            f"- Close-out decision: {_code(decision)}"
            + (f": {_md(run_record.closeout_reason)}" if run_record.closeout_reason else "")
            + " (recorded)"
        )
    probe = run_record.probe
    release = (
        f"; SAS {probe['sysvlong']}; SAS/STAT {probe['sas_stat_release'] or 'not recorded'}"
        if probe["sysvlong"]
        else ""
    )
    error = f": {probe['error']}" if probe["error"] else ""
    lines.append(f"- Step-0 probe: {_md(probe['status'] + release + error)} (recorded)")
    if run_record.baseline:
        for command in run_record.baseline:
            summary = "; ".join(command["summary"]) or "no summary"
            lines.append(
                f"- Drift check {_code(' '.join(command['argv']))}: exit {command['exit_code']}; "
                f"{_md(summary)} (recorded)"
            )
    else:
        lines.append("- Drift check: no command recorded (recorded)")
    folder = run_record.data["supplied_folder"]
    for reason in folder["reasons"]:
        lines.append(f"- Supplied folder rejection: {_md(reason)} (recorded)")
    for attempt in run_record.attempts:
        for reason in attempt["reasons"]:
            lines.append(
                f"- Attempt {_code(attempt['id'])} ({_md(attempt['role'])}, exit "
                f"{attempt['exit_code']}) "
                f"rejection: {_md(reason)} (recorded)"
            )
    return lines


def _qualification_section(
    result: QualificationResult,
    run_record: RunRecord | None,
    carried: str | None,
    not_in_scope: Sequence[str],
    paths: RepoPaths,
    references: str,
) -> str:
    """The ``## WPCT-F.07.02 qualification`` section, in the order of AAP 0.7.3."""
    tolerance = (
        _counts_text(result.tolerance_result)
        if result.tolerance_result is not None
        else "unavailable" + (f": {carried}" if carried else "")
    )
    bridge = "unavailable" if result.bridge is None else result.bridge.status
    lines = [
        _SECTION_TITLE,
        "",
        (
            "Generated by `python -m wpct qualify --report`, which runs the production "
            "WPCT-F.07.02 "
            "driver once in memory before it opens any reference file, admits the SAS evidence and "
            "compares every in-scope quantity keyed, in both directions and bit for bit."
        ),
        "",
    ]
    if carried is not None:
        lines.extend(
            [
                (
                    "The sections above are carried byte for byte from "
                    f"`git show HEAD:{_REPORT_RELATIVE}` and are not a fresh result: {_md(carried)}"
                ),
                "",
            ]
        )
    lines.extend(
        [
            (
                f"- Verdict: **{_md(result.verdict)}**{_md(_release_label(result.release))} "
                f"(failure-table row {result.row}; `python -m wpct qualify` exits "
                f"{result.exit_code})"
            ),
            (
                f"- `residue_threshold_ulps: {RESIDUE_THRESHOLD_ULPS}`: the request's fixed "
                "residue "
                "bound, not a tolerance"
            ),
            (
                f"- Tolerance result ({PROGRAM}, `python/wpct/tolerances.json`): {_md(tolerance)}; "
                "it never changes the verdict"
            ),
            f"- Bridge to the 2016 log counts and listing cells: {bridge}",
            f"- References: {_md(references)}",
            "",
            "### Findings",
            "",
        ]
    )
    if result.reasons:
        for reason in result.reasons:
            row = f" (row {reason.row})" if reason.row else ""
            lines.append(f"- {reason.kind}{row}: {_md(reason.text)}")
    else:
        lines.append("No finding.")
    lines.append("")
    lines.extend(_run_record_lines(run_record, result))
    lines.extend(["", "### Coverage map", ""])
    by_id = {quantity.quantity_id: quantity for quantity in result.quantities}
    rows = []
    for entry in COVERAGE_MAP:
        quantity = by_id[entry.quantity_id]
        rows.append(
            (
                str(entry.number),
                _md(entry.report_id),
                _md(" ".join(entry.fields)),
                _md(" ".join(entry.key)),
                _md(entry.sas_producer),
                _md(entry.sas_source),
                _md(entry.strata_rows),
                _md(entry.python_producer),
                _sas_value_cell(entry, quantity, result),
                _result_cell(quantity, result),
            )
        )
    lines.extend(
        _md_table(
            (
                "#",
                "Quantity",
                "Fields compared",
                "Key",
                "SAS producer",
                "SAS value source",
                "Strata and rows",
                "Python producer",
                "SAS value",
                "Result",
            ),
            rows,
        )
    )
    lines.extend(["", "### Exactness", ""])
    lines.extend(
        _md_table(
            (
                "Quantity",
                "Expected",
                "Matched",
                "Differing",
                "Bit-identical",
                "Max ULP",
                "Max abs",
                "Max rel",
                "Matched missing",
            ),
            (_exactness_row(quantity) for quantity in result.quantities),
        )
    )
    totals = result.totals
    lines.extend(
        [
            "",
            (
                f"Totals: expected {totals.expected}, matched {totals.matched}, differing "
                f"{totals.differing}, matched missing {totals.matched_missing}, maximum ULP "
                f"distance {_statistic(totals.max_ulp)}."
            ),
            "",
            "### First divergence",
            "",
        ]
    )
    if result.findings:
        for finding in result.findings:
            lines.append(
                f"- {_code(finding.quantity_id)} {finding.paramcd}/{finding.atptn}: stage "
                f"{finding.stage} ({_md(STAGES[finding.stage])}), {finding.outcome}, "
                f"{finding.cells} cells, maximum ULP {_statistic(finding.ulp_max)}: "
                f"{_md(finding.cause)}"
            )
    else:
        lines.append("No triage finding is admitted.")
    lines.extend(["", "### Historical bridge", ""])
    if result.bridge is None:
        lines.extend(["Unavailable: no capture program log and listing were admitted.", ""])
    else:
        mismatches = ", ".join(result.bridge.mismatches) or "none"
        lines.extend(
            [
                f"- Log counts matched: {result.bridge.log_counts_matched} of {_LOG_COUNTS}",
                (
                    f"- Listing cells matched: {result.bridge.listing_cells_matched} of "
                    f"{_LISTING_CELLS}"
                ),
                f"- Mismatches: {_md(mismatches)}",
            ]
        )
    capture_release = (
        "none admitted"
        if result.release is None
        else f"SAS {result.release[0]}; SAS/STAT {result.release[1]}"
    )
    lines.append(
        f"- Releases: capture {_md(capture_release)}; 2016 references "
        f"{_md(provenance.REFERENCE_SAS_VERSION)}"
    )
    lines.extend(["", "### Reference hashes", ""])
    if result.manifest_sha256 is None:
        lines.append("No manifest was admitted.")
    else:
        lines.append(f"- `manifest.json` SHA-256: {_code(result.manifest_sha256)}")
        if result.committed_files:
            lines.append("")
            lines.extend(
                _md_table(
                    ("Committed file", "SHA-256"),
                    ((_code(path), _code(digest)) for path, digest in result.committed_files),
                )
            )
        if result.external_files:
            lines.append("")
            lines.extend(
                _md_table(
                    ("External role", "SHA-256"),
                    ((_md(role), _code(digest)) for role, digest in result.external_files),
                )
            )
    lines.extend(["", "### Warnings", ""])
    lines.append(f"- Expected: {_md('; '.join(result.warnings_expected) or 'none')}")
    lines.append(f"- Unexpected: {_md('; '.join(result.warnings_unexpected) or 'none')}")
    lines.extend(["", "### Success criteria", ""])
    lines.extend(
        _md_table(
            ("Criterion", "Status", "Source", "Detail"),
            (
                (_md(item.name), item.status, item.source, _md(item.detail))
                for item in result.criteria
            ),
        )
    )
    unmet = [item for item in result.criteria if item.status != _MET]
    if unmet:
        lines.extend(["", "Unmet criteria, each with the evidence delivered in its place:", ""])
        lines.extend(f"- {_md(item.name)}: {_md(item.detail)}" for item in unmet)
    lines.extend(["", f"### {schemas.PROGRAM_07_07} — not in scope for this run", ""])
    lines.extend(f"- {_md(text)}" for text in not_in_scope)
    tested = run_record.tested_sha if run_record is not None else None
    capture = result.capture_revision
    lines.extend(
        [
            "",
            "### Revisions",
            "",
            (
                f"- Code revision tested: {_code(tested) if tested else 'not recorded'} (the "
                "close-out's tested revision, equal to `HEAD` when this report was generated)"
            ),
            (
                "- Capture revision (`run.git_sha_tested`): "
                f"{_code(capture) if capture else 'none admitted'}"
            ),
            "",
            "### Replay",
            "",
        ]
    )
    lines.extend(_replay_lines(result))
    return "\n".join(lines)


#: The committed golden folder, relative to ``python/wpct/`` where the replay commands run.
_GOLDEN_RELATIVE = f"reference/sas_exports/golden/{PROGRAM}"


def _replay_lines(result: QualificationResult) -> list[str]:
    """The replay commands of the branch that ran (AAP 0.7.3), run from ``python/wpct/``.

    The full form names the committed golden folder, wherever this run admitted it from, because
    the replay is of the committed references.
    """
    base = f"python -m wpct qualify --program {PROGRAM}"
    worktree = "- Report replay, from `python/wpct/` in a worktree at the tested revision: "
    compare_text = ", then compare the report byte for byte with the committed one."
    if result.admitted:
        full = (
            f'{base} --references {_GOLDEN_RELATIVE} --external-evidence "$WPCT_EXTERNAL_EVIDENCE"'
        )
        return [
            f'{worktree}`{full} --run-record "$WPCT_RUN_RECORD" --report`{compare_text}',
            f"- Verdict-only replay without SAS: `{full}`.",
            (
                "- Wherever the external evidence store is unavailable, the full-form replay "
                "gives BLOCKED (row 5)."
            ),
        ]
    empty = f'{base} --references "$WPCT_EMPTY_REFERENCES"'
    return [
        f'{worktree}`{empty} --run-record "$WPCT_RUN_RECORD" --report`{compare_text}',
        (
            f"- Verdict-only replay without SAS: `{empty}` prints `verdict: BLOCKED` and exits 2 "
            "(row 1)."
        ),
        (
            "- The full-form replay gives BLOCKED (row 5) wherever the external evidence store is "
            "unavailable."
        ),
    ]


def _strip_section(text: str) -> str:
    """The report text without any earlier qualification section."""
    lines = text.split("\n")
    start = next((number for number, line in enumerate(lines) if line == _SECTION_TITLE), None)
    if start is None:
        return text
    end = next(
        (number for number in range(start + 1, len(lines)) if lines[number].startswith("## ")),
        len(lines),
    )
    return "\n".join(lines[:start] + lines[end:])


def _not_in_scope(comparisons: Mapping[str, Sequence[compare.ComparisonGroup]] | None) -> list[str]:
    """The WPCT-F.07.07 NOT COMPARED quantities, from the existing sections' comparison groups."""
    if comparisons is not None and schemas.PROGRAM_07_07 in comparisons:
        groups = comparisons[schemas.PROGRAM_07_07]
    else:
        empty = ProgramResult(program_id=schemas.PROGRAM_07_07, datasets={})
        groups = (compare.not_compared_rows(schemas.PROGRAM_07_07, empty, ()),)
    return [
        row.quantity
        for group in groups
        if group.key == compare.GROUP_NOT_COMPARED
        for row in group.rows
        if row.status == compare.NOT_COMPARED
    ]


def _existing_sections(
    outcome: tuple[PythonOutcome, ProgramResult | None],
    loader_csvs: Mapping[str, bytes] | None,
    paths: RepoPaths,
) -> tuple[str | None, Mapping[str, Sequence[compare.ComparisonGroup]] | None, str | None]:
    """Render the existing sections as ``reproduce`` renders them, or say why they cannot be."""
    failure, program_result = outcome
    if program_result is None:
        message = (
            failure.message
            if isinstance(failure, PythonRunFailure)
            else "the run produced no result"
        )
        return None, None, f"the {PROGRAM} run failed: {message}"
    try:
        tolerances = compare.load_tolerances(paths.tolerances_file)
        results: dict[str, ProgramResult] = {PROGRAM: program_result}
        try:
            results[schemas.PROGRAM_07_07] = wpct_f_07_07.run(wpct_f_07_07.Config(), paths)
        except AnalysisHalted as halt:
            results[schemas.PROGRAM_07_07] = ProgramResult.from_halt(halt)
        exports = _load_exports(loader_csvs, paths)
        comparisons = {}
        for program in schemas.PROGRAMS:
            listing = sas_reference.parse_glm_listing(
                paths.listing_file(program), sas_reference.GLM_TABLE_MAP[program]
            )
            log = sas_reference.parse_log_checkpoints(
                paths.log_file(program), sas_reference.LOG_CHECKPOINT_MAP[program]
            )
            comparisons[program] = compare.compare_program(
                results[program], listing, log, exports, tolerances
            )
        text = report.render_report(results, comparisons, provenance.collect(paths), tolerances)
    except (InputDataError, OSError, ValueError) as exc:
        return None, None, _environment_redact(f"{type(exc).__name__}: {exc}")
    return text, comparisons, None


def write_qualification_report(
    result: QualificationResult,
    run_record: RunRecord | None,
    outcome: tuple[PythonOutcome, ProgramResult | None],
    *,
    paths: RepoPaths | None = None,
    references: str | None = None,
) -> Path:
    """Write ``python/wpct/reports/equivalence_report.md``: the existing sections, then the
    qualification section (AAP 0.4.5, 0.7.3).

    ``outcome`` is :func:`run_python`'s pair. The existing sections are ``report.render_report``
    of both default runs, the 07.02 run reused, with the admitted loader CSVs (private copies of
    verified bytes) or the default export directory. When they cannot be rendered fresh, because
    the 07.02 run raised or an input of 07.07 cannot be read, they are carried byte for byte from
    ``git show HEAD:python/wpct/reports/equivalence_report.md`` and the section says so. The text
    is deterministic: no wall-clock time and no absolute path. ``references`` is the
    ``--references`` path as given.

    Raises:
        OutputPathError: The write guard refuses the report path.
        OSError: The report cannot be written, or the carried report cannot be read from git.
    """
    paths = RepoPaths.checkout() if paths is None else paths
    existing, comparisons, carried = _existing_sections(outcome, result.loader_csvs, paths)
    if existing is None:
        blob = show_head_report(paths.repo_root)
        if blob is None:
            raise OSError("the committed report cannot be read from HEAD for the carried sections")
        existing = _strip_section(blob.decode("utf-8"))
    else:
        result = _with_tolerance(result, compare.count_statuses(comparisons[PROGRAM]))
    if references is None or not result.admitted:
        shown = "none admitted"
    else:
        shown = _shown_path(references, paths, "the --references directory (outside the checkout)")
    section = _qualification_section(
        result, run_record, carried, _not_in_scope(comparisons), paths, shown
    )
    payload = (existing.rstrip("\n") + "\n\n" + section + "\n").encode("utf-8")
    target = paths.report_file
    resolved = vet_fixed_destination(target, paths)
    with open_fixed_destination(target, paths) as handle:
        handle.write(payload)
    return resolved


# --- Command line: python -m wpct qualify (AAP 0.6.4) ---------------------------------------------

_PROG = "python -m wpct qualify"
_LOG_FORMAT = "%(levelname)s: %(name)s: %(message)s"


class _Parser(argparse.ArgumentParser):
    """An argument parser whose usage errors are one stderr line and exit status 2."""

    def error(self, message: str) -> None:  # type: ignore[override]
        print(f"{self.prog}: error: {' '.join(message.split())}", file=sys.stderr)
        raise SystemExit(EXIT_BLOCKED)


def _build_parser() -> _Parser:
    parser = _Parser(
        prog=_PROG,
        allow_abbrev=False,
        description=(
            f"Qualify the Python {PROGRAM} port against SAS at full 8-byte precision: run the "
            "production driver in memory, admit the reference evidence and issue one verdict."
        ),
    )
    parser.add_argument("--program", required=True, metavar="PROGRAM", help=f"only {PROGRAM}")
    parser.add_argument(
        "--references", required=True, metavar="DIR", help="the golden references folder"
    )
    parser.add_argument(
        "--evidence",
        metavar="PATH",
        help="recomputation_evidence.json (default: DIR/recomputation_evidence.json)",
    )
    parser.add_argument(
        "--external-evidence",
        metavar="DIR",
        default=os.environ.get("WPCT_EXTERNAL_EVIDENCE") or None,
        help="the external evidence store (default: $WPCT_EXTERNAL_EVIDENCE)",
    )
    parser.add_argument(
        "--json",
        metavar="PATH",
        dest="json_path",
        help="also write the result as JSON (created exclusively)",
    )
    parser.add_argument("--report", action="store_true", help="regenerate the equivalence report")
    parser.add_argument(
        "--run-record", metavar="PATH", help="the run record, required with --report"
    )
    return parser


def _fail(message: str) -> int:
    print(f"{_PROG}: error: {' '.join(_environment_redact(message).split())}", file=sys.stderr)
    return EXIT_BLOCKED


def _inside(path: Path, root: str | os.PathLike[str] | None) -> bool:
    if root is None:
        return False
    container = Path(os.path.abspath(root)).resolve()
    return path == container or path.is_relative_to(container)


def _json_refusal(target: str, args: argparse.Namespace, paths: RepoPaths) -> str | None:
    """Why the ``--json`` destination is refused, or None (AAP 0.4.3)."""
    absolute = Path(os.path.abspath(target))
    try:
        resolved = absolute.resolve()
    except (OSError, RuntimeError):
        return "the --json destination cannot be resolved"
    if _inside(resolved, args.references) or _inside(resolved, args.external_evidence):
        return "the --json destination lies inside --references or --external-evidence"
    if resolved == paths.report_file.resolve():
        return "the --json destination is the report file"
    if args.run_record and resolved == Path(os.path.abspath(args.run_record)).resolve():
        return "the --json destination is the run record"
    if resolved.is_relative_to(paths.repo_root.resolve()):
        try:
            check_write_destination(absolute, paths)
        except OutputPathError:
            return "the --json destination lies inside the checkout outside python/wpct/outputs/"
    return None


def _json_payload(result: QualificationResult) -> bytes:
    payload = {
        "program": PROGRAM,
        "verdict": result.verdict,
        "row": result.row,
        "exit_code": result.exit_code,
        "release": None
        if result.release is None
        else {"sysvlong": result.release[0], "sas_stat_release": result.release[1]},
        "residue_threshold_ulps": RESIDUE_THRESHOLD_ULPS,
        "bridge": "unavailable" if result.bridge is None else result.bridge.status,
        "references": result.references_label,
        "expected_cells": result.totals.expected,
        "matched_cells": result.totals.matched,
        "differing_cells": result.totals.differing,
        "matched_missing_cells": result.totals.matched_missing,
        "max_ulp_distance": result.totals.max_ulp,
        "quantities": [
            {
                "quantity": quantity.report_id,
                "quantity_id": quantity.quantity_id,
                "evaluated": quantity.evaluated,
                "not_evaluated_reason": quantity.not_evaluated_reason,
                "expected": quantity.expected,
                "matched": quantity.matched,
                "differing": quantity.differing,
                "bit_identical": quantity.bit_identical,
                "finite_matched": quantity.finite_matched,
                "max_ulp": quantity.max_ulp,
                "max_abs": quantity.max_abs,
                "max_rel": quantity.max_rel,
                "matched_missing": quantity.matched_missing,
            }
            for quantity in result.quantities
        ],
        "reasons": [
            {"kind": reason.kind, "row": reason.row, "text": reason.text}
            for reason in result.reasons
        ],
        "tolerance_result": None
        if result.tolerance_result is None
        else dict(result.tolerance_result),
        "criteria": [dataclasses.asdict(criterion) for criterion in result.criteria],
    }
    return (json.dumps(payload, sort_keys=True, ensure_ascii=True, indent=2) + "\n").encode("ascii")


def _print_result(result: QualificationResult) -> None:
    lines = [
        f"program: {PROGRAM}",
        f"verdict: {result.verdict}{_release_label(result.release)}",
        f"residue_threshold_ulps: {RESIDUE_THRESHOLD_ULPS}",
        f"bridge: {'unavailable' if result.bridge is None else result.bridge.status}",
        f"references: {result.references_label}",
        f"expected_cells: {result.totals.expected}",
        f"matched_cells: {result.totals.matched}",
        f"differing_cells: {result.totals.differing}",
        f"matched_missing_cells: {result.totals.matched_missing}",
        f"max_ulp_distance: {_statistic(result.totals.max_ulp)}",
        *(f"quantity: {_quantity_line(quantity)}" for quantity in result.quantities),
        *(f"reason: {reason.kind}: {' '.join(reason.text.split())}" for reason in result.reasons),
    ]
    print("\n".join(lines))


def main(argv: Sequence[str] | None = None) -> int:
    """Run ``python -m wpct qualify`` on ``argv`` (``sys.argv[1:]`` when None), without the word
    ``qualify``; return 0 (a PASS), 1 (a FAIL) or 2 (BLOCKED, a usage error or an I/O error).

    The order is fixed: parse; in report mode read and validate the run record; run the production
    driver; admit and compare; print the result; write ``--json``; write the report.
    """
    try:
        args = _build_parser().parse_args(list(sys.argv[1:] if argv is None else argv))
    except SystemExit as exc:
        return exc.code if isinstance(exc.code, int) else EXIT_BLOCKED
    if args.program != PROGRAM:
        return _fail(f"--program accepts only {PROGRAM}")
    if not args.references.strip():
        return _fail("--references must not be empty")
    if args.report != bool(args.run_record):
        return _fail("--report and --run-record require each other")
    logging.basicConfig(level=logging.WARNING, format=_LOG_FORMAT, stream=sys.stderr)
    paths = RepoPaths.checkout()
    run_record = None
    if args.report:
        try:
            run_record = read_run_record(args.run_record, paths=paths)
        except ValueError as exc:
            return _fail(str(exc))
    if args.json_path:
        refusal = _json_refusal(args.json_path, args, paths)
        if refusal is not None:
            return _fail(refusal)
    outcome = run_python(paths)
    result = run_qualification(
        args.references,
        outcome[0],
        args.evidence,
        external_evidence=args.external_evidence,
        run_record=run_record,
        paths=paths,
    )
    if args.json_path:
        result = _with_tolerance(result, tolerance_result(outcome[1], result.loader_csvs, paths))
    _print_result(result)
    if args.json_path:
        try:
            create_exclusive(args.json_path, _json_payload(result))
        except (OutputPathError, OSError) as exc:
            return _fail(f"cannot write --json: {exc}")
    if args.report:
        if result.run_record_problem is not None:
            return _fail(result.run_record_problem)
        head = provenance.head_commit(paths.repo_root)
        if run_record is None or run_record.tested_sha != head:
            return _fail("HEAD differs from the run record's tested revision")
        try:
            write_qualification_report(
                result, run_record, outcome, paths=paths, references=args.references
            )
        except (OutputPathError, OSError) as exc:
            return _fail(f"cannot write the report: {exc}")
    return result.exit_code
