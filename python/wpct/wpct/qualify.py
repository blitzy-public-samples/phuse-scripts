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
  check. Parsers that need a path read verified bytes from a sealed memory file
  (:func:`sealed_memory_file`), never from a named file: where the platform has none, the run
  stops with exit 2. Only the loader CSVs are copied to a private temporary directory (AAP
  0.4.5). Nothing is ever written into either store.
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
import datetime
import difflib
import errno
import fcntl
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
from collections.abc import Callable, Iterable, Iterator, Mapping, Sequence
from dataclasses import dataclass, field
from fractions import Fraction
from pathlib import Path
from types import MappingProxyType
from typing import Any, Literal, NamedTuple, NoReturn

import numpy as np
import pandas as pd

from wpct import compare, provenance, report, sas_reference, schemas, summary
from wpct.errors import AnalysisHalted, InputDataError, OutputPathError
from wpct.paths import (
    RepoPaths,
    check_write_destination,
    vet_fixed_destination,
)
from wpct.programs import ProgramResult, wpct_f_07_02, wpct_f_07_07
from wpct.sas_semantics import is_char_missing, sas_sort

__all__ = [
    "BLOCKED",
    "COVERAGE_MAP",
    "CSV_FILE_KEYS",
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
    "INDEX_KEYS",
    "LAUNCHER_CSV_COLUMNS",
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
    "STAGE_MODULES",
    "STRATA",
    "TABLE_FORMATS",
    "TRIAGE_FINDINGS_COLUMNS",
    "TRUSTED_MANIFEST_ENV",
    "Admission",
    "AdmittedEvidence",
    "BridgeResult",
    "Cardinality",
    "ColumnSpec",
    "CompletionRecord",
    "CoverageEntry",
    "Criterion",
    "DecoderTable",
    "DifferingCell",
    "EvidenceBinding",
    "GitRun",
    "HexTable",
    "HistoricalReferences",
    "NativeColumn",
    "NativeTable",
    "ProtectedValues",
    "PythonOutcome",
    "PythonRunFailure",
    "QualificationResult",
    "QuantityResult",
    "Reason",
    "ReferenceTable",
    "RequirementPin",
    "RunRecord",
    "TableShape",
    "Totals",
    "TriageFinding",
    "UsageParser",
    "WarningClasses",
    "admit_references",
    "baseline_agreement",
    "bind_instrumentation_diff",
    "blob_sha256",
    "bound_environment_fields",
    "build_decoder_table",
    "catalog_column",
    "check_csv_bytes",
    "check_staged_diff",
    "check_table_csv",
    "classified_warnings",
    "classify",
    "classify_warnings",
    "completion_record",
    "completion_status",
    "compute_bridge",
    "consistent_substitution",
    "control_accepted",
    "control_agreement",
    "control_completion",
    "count_phrase",
    "create_exclusive",
    "delivered_manifest_sha256",
    "differing_cells",
    "environment_agreement",
    "error_lines",
    "float_bits",
    "glm_input_consistency",
    "holds_protected_value",
    "host_records",
    "is_ancestor",
    "is_sas_name",
    "is_tracked",
    "launcher_settings_diff",
    "list_contained",
    "listing_agreement",
    "main",
    "metadata_csv_columns",
    "native_cross_check",
    "ordered_key",
    "parse_csv",
    "parse_hex16",
    "parse_hex16_file",
    "pinned_cardinality",
    "pinned_glm_statement",
    "program_records",
    "program_region",
    "protected_value_forms",
    "raw_copy_path",
    "read_contained",
    "read_contained_at",
    "read_run_record",
    "recompute_6a",
    "redact",
    "requirement_pins",
    "resolve_head",
    "revision_ancestry",
    "revision_blob",
    "revision_diff",
    "row_count_warnings",
    "row_reason",
    "run_python",
    "run_qualification",
    "sas_environment",
    "scan_glm_tables",
    "scan_log_checkpoints",
    "scratch_candidates",
    "sealed_memory_file",
    "settings_copy_problems",
    "show_head_report",
    "syscc_value",
    "table_shape",
    "text_lines",
    "tolerance_result",
    "ulp_distance",
    "unified_diff",
    "utc_instant",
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


def row_reason(row: str, text: str) -> Reason:
    """The reason of failure-table row ``row``, its kind taken from the row."""
    return Reason(_ROW_VERDICTS[row][2], text, row)


def _warning(text: str) -> Reason:
    return Reason("warning", text, None)


def count_phrase(number: int, singular: str, plural: str | None = None) -> str:
    """``number`` followed by the phrase that agrees with it: ``1 cell``, ``0 cells``, ``2 cells``.

    ``singular`` is the phrase after a count of one, a following verb included where it agrees
    with the count (``count_phrase(n, "cell differs", "cells differ")``); ``plural``, the phrase
    after any other count, defaults to ``singular`` with ``s`` appended. Every count phrase of a
    reason, a warning, a printed line or the report, and of the capture driver's text, is built
    here.
    """
    if number == 1:
        return f"{number} {singular}"
    return f"{number} {singular + 's' if plural is None else plural}"


def _rows_of(reasons: Iterable[Reason]) -> set[str]:
    return {reason.row for reason in reasons if reason.row is not None}


def _admitted_apart_from_aliasing(
    reasons: Iterable[Reason],
    unestablished: Iterable[tuple[str, Reason]],
    aliasing_evidence: Iterable[Reason] = (),
) -> bool:
    """Whether no reason of failure-table rows 0-5 stands beyond the unestablished-aliasing
    reasons of ``unestablished`` (AAP 0.6.1) and the reasons of ``aliasing_evidence``, which
    concern only the evidence the SAS aliasing alone reads (:data:`_ALIASING_ONLY_EVIDENCE`).
    Both are told apart by object, never by text."""
    tagged = {id(reason) for _label, reason in unestablished}
    tagged.update(id(reason) for reason in aliasing_evidence)
    return all(id(reason) in tagged for reason in reasons if reason.row in _ADMISSION_ROWS)


#: The final run's tables only the SAS aliasing reads (AAP 0.5.4, 0.6.1): the replica fit's
#: estimates and its InvXPX. No comparison of rows 7-13 reads them: the ``ALIASED`` comparison and
#: triage read only the aliasing they establish (:meth:`_Admitter._aliasing`). Admission still
#: checks them as it checks every reference table, their shapes and cardinality and each InvXPX
#: stratum's binding to ParameterEstimates included (:meth:`_Admitter._shapes`), and any reason it
#: finds keeps the verdict BLOCKED. Such a reason confines which comparison is skipped only when its
#: site records it to concern these tables and no other (:meth:`_Admitter._concern`): it then
#: withholds just the ``ALIASED`` comparison of the strata it concerns, both strata for a whole
#: table (AAP 0.6.4). Any other reason about them, such as one that also concerns
#: ``parameter_estimates`` because an InvXPX stratum cannot be bound, stops every comparison.
_ALIASING_ONLY_TABLES = ("glm_replica_estimates", "glm_invxpx")
#: The ``(run, table)`` of each table of :data:`_ALIASING_ONLY_TABLES`.
_ALIASING_ONLY_EVIDENCE: frozenset[tuple[str, str]] = frozenset(
    ("final", table) for table in _ALIASING_ONLY_TABLES
)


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


@dataclass(frozen=True)
class HistoricalReferences:
    """The bytes of the shipped 2016 WPCT-F.07.02 log and listing, as a caller verified them.

    The ODA driver holds its copies of ``whitepapers/WPCT/outputs_sas/WPCT-F.07.02.log`` and
    ``.lst`` to their blobs at the capture revision (AAP 0.4.3, 0.6.6). Given as ``history`` to
    :func:`pinned_cardinality`, :func:`control_accepted`, :func:`compute_bridge` and
    :func:`admit_references`, these bytes are the only 2016 log and listing parsed: no file is
    opened for them and no path-keyed cache answers for them, so what is parsed is exactly what
    was hashed.
    """

    log: bytes = field(repr=False)
    listing: bytes = field(repr=False)


_CARDINALITY_CACHE: dict[Path, Cardinality] = {}


def pinned_cardinality(
    paths: RepoPaths | None = None, *, history: HistoricalReferences | None = None
) -> Cardinality:
    """Parse the shipped WPCT-F.07.02 log at its pinned lines and return the row counts.

    The counts come from ``sas_reference.parse_log_checkpoints`` of
    ``whitepapers/WPCT/outputs_sas/WPCT-F.07.02.log``: CSS_ANADATA#1 (3,548), CSS_NEXTTIMEPT#1 and
    #2 (1,774 each), CSS_STATS#2 and #4 (30 each) and CSS_PVALUES#1 and #3 (5 each). The log is
    ``paths.log_file`` (the checkout by default), or, when ``history`` is given, exactly
    ``history.log``, parsed from a sealed memory file (:func:`sealed_memory_file`); ``paths`` is
    then not read.

    Raises:
        InputDataError: The log cannot be read, or a pinned line does not name its dataset.
        OSError: ``history`` is given and its memory file cannot be made, the platform having
            none included.
    """
    if history is not None:
        with sealed_memory_file(history.log, "wpct-shipped.log") as log_file:
            return _pinned_counts(sas_reference.parse_log_checkpoints(log_file, _LOG_MAP))
    paths = RepoPaths.checkout() if paths is None else paths
    log_path = paths.log_file(PROGRAM)
    cached = _CARDINALITY_CACHE.get(log_path)
    if cached is not None:
        return cached
    cardinality = _pinned_counts(sas_reference.parse_log_checkpoints(log_path, _LOG_MAP))
    _CARDINALITY_CACHE[log_path] = cardinality
    return cardinality


def _pinned_counts(checkpoints: Sequence[sas_reference.SasCheckpoint]) -> Cardinality:
    """The row counts of the pinned checkpoints ``parse_log_checkpoints`` read from the 2016 log.

    Raises:
        InputDataError: A pinned line does not name its dataset.
    """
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
    return Cardinality(
        css_anadata=css_anadata,
        per_stratum=MappingProxyType(
            {name: MappingProxyType(rows) for name, rows in per_stratum.items()}
        ),
    )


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
    patterns are equal; it is undefined when ``finite_matched`` is 0. ``max_ulp``, ``max_abs`` and
    ``max_rel`` are ``None`` when undefined, and always for the discrete entries #1, #3, #4 and
    #13, which report counts only. ``max_abs`` and ``max_rel`` are the exact differences rounded
    once to float64, and undefined once a cell's difference lies beyond the float64 range.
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
class CompletionRecord:
    """What a session log's completion records establish (AAP 0.5.6 Completion), parsed once.

    ``problems`` are the completion condition's reasons, none when it holds. They alone decide
    acceptance: a ``syscc`` of 0 alone does not show that the condition holds.

    ``syscc`` is the SYSCC the records print, as :func:`syscc_value` reads it. From
    :func:`completion_record` it is the last failure record's whenever one stands, which can be 0,
    and ``None`` when that record prints no integer; else the success record's when it is the only
    status record; else ``None``, so two or more success records yield ``None`` whatever they
    print. From :func:`control_completion` it is the last ``(WPCT ODA)`` record's when that is a
    ``Control finished`` record, and ``None`` otherwise or when a ``Control halted`` record stands.
    The acceptance check reads ``problems``, and the attempt record and the manifest's
    ``log.syscc`` read ``syscc``, all from this one parse of the log.
    """

    syscc: int | None
    problems: tuple[str, ...]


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
    ``--references`` path as given, ``"none admitted"``, or a note that the path is not shown
    because it holds a secret or a subject value. ``release`` is the manifest's
    ``(sysvlong, sas_stat_release)`` when the manifest was valid and the bound program log's
    environment record corroborates both, otherwise ``None``. ``tolerance_result`` is the
    07.02 PASS, FAIL and NOT COMPARED counts, when the caller supplies them; it never changes the
    verdict. ``loader_csvs`` holds the verified bytes of the two loader CSVs of admitted references.
    ``run_record_problem`` says why the run record is invalid against :attr:`protected`, on every
    path row 0 included; ``main`` then exits 2 before it prints, writes ``--json`` or writes the
    report.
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
    #: Whether the capture's session, program and HEX16 logs were read and their warnings
    #: classified; when false the two warning groups were not evaluated, rather than empty.
    warnings_classified: bool = False
    findings: tuple[TriageFinding, ...] = ()
    capture_revision: str | None = None
    python_failure: PythonRunFailure | None = None
    run_record_problem: str | None = None
    loader_csvs: Mapping[str, bytes] | None = field(
        default=None, repr=False, compare=False, hash=False
    )
    #: The secret values and the subject values of the Python outcome and of a store that was read,
    #: in every byte form, that no path, label or run record an output shows may hold
    #: (:meth:`ProtectedValues.held_by`).
    protected: ProtectedValues | None = field(default=None, repr=False, compare=False, hash=False)
    #: When the comparisons ran (:attr:`Admission.comparable`), each stratum whose SAS aliasing is
    #: unestablished with its row-5 reason among ``reasons``: the comparisons ran on the admitted
    #: evidence without those strata's ``ALIASED`` comparison (AAP 0.6.1). Empty otherwise.
    unestablished_aliasing: tuple[tuple[str, Reason], ...] = ()
    #: When the comparisons ran (:attr:`Admission.comparable`), the admission reasons among
    #: ``reasons`` that concern only evidence the SAS aliasing alone reads
    #: (:data:`_ALIASING_ONLY_EVIDENCE`): that evidence was not admitted, and the strata it leaves
    #: unestablished are those of :attr:`unestablished_aliasing`. Empty otherwise.
    aliasing_evidence_reasons: tuple[Reason, ...] = ()

    @property
    def admitted(self) -> bool:
        """Whether the references were admitted: no reason of failure-table rows 0-5."""
        return not (_rows_of(self.reasons) & _ADMISSION_ROWS)

    @property
    def references_admitted(self) -> bool:
        """Whether the comparisons ran on admitted references: no reason of failure-table rows 0-5
        beyond those of :attr:`unestablished_aliasing` and :attr:`aliasing_evidence_reasons`."""
        return _admitted_apart_from_aliasing(
            self.reasons, self.unestablished_aliasing, self.aliasing_evidence_reasons
        )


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
    have their SAS values only in the external store. ``discrete_fields`` pairs each Python column
    compared exactly beside ``fields`` with its SAS source; those comparisons are required like
    ``fields`` but stay outside the entry's cell counts.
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
    discrete_fields: tuple[tuple[str, str], ...] = ()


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
    sas_parameter = schemas.SAS_PARAMETER_ESTIMATE_COLUMNS[0]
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
            (
                (
                    sas_parameter.upper(),
                    f"raw {sas_parameter} (native text, trailing blanks removed)",
                ),
                ("ALIASED", "the established SAS aliasing (glm_replica_estimates, glm_invxpx)"),
            ),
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
    per stratum; each stratum's rows and those columns must bind one-to-one, by label, to the
    stratum's ParameterEstimates parameters and the program's response variable, once each
    (:func:`_bind_matrix`). The ODS shapes are planning values from the SAS documentation,
    verified at acceptance (AAP 0.2.5); the ``glm_nobs`` and ``glm_classlevels`` columns and types
    are those observed on SAS 9.04.01M9P060525 with SAS/STAT 15.4.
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


#: The columns of the ParameterEstimates loader export: its stratum columns, then the ODS columns
#: ``Parameter Estimate StdErr tValue Probt`` it shares with ``wpct.schemas``.
_PE_EXPORT_COLUMNS: tuple[str, ...] = (
    *schemas.SAS_EXPORT_STRATUM_COLUMNS[str(_SPEC_PE.sas_export_file)],
    *schemas.SAS_PARAMETER_ESTIMATE_COLUMNS,
)
_PE_ESTIMATE_END = _PE_EXPORT_COLUMNS.index("Estimate") + 1
_PE_PARAMETER_AT = _PE_EXPORT_COLUMNS.index("Parameter")
#: The captured SAS ParameterEstimates table: the loader export's columns with the SAS-only ODS
#: columns ``Dependent`` before ``Parameter`` and ``Biased`` after ``Estimate``.
_PE_SAS_COLUMNS = " ".join(
    (
        *_PE_EXPORT_COLUMNS[:_PE_PARAMETER_AT],
        "Dependent",
        *_PE_EXPORT_COLUMNS[_PE_PARAMETER_AT:_PE_ESTIMATE_END],
        "Biased",
        *_PE_EXPORT_COLUMNS[_PE_ESTIMATE_END:],
    )
)
#: Its numeric columns: those the Python export types as numbers, and the SAS-only ``Biased``.
_PE_SAS_NUMERIC = " ".join(
    name
    for name in _PE_SAS_COLUMNS.split()
    if name == "Biased" or _SPEC_PE.column_types.get(name.upper()) in _NUMERIC_CODES
)
_STRATUM = ("PARAMCD", "ATPTN")

#: The columns each launcher export writes, in its ``%wpct_export_csv`` ``vars=`` order
#: [python/wpct/reference/sas_capture/WPCT-F.07.02_capture.sas:415-424]: the export spec's
#: columns, and for ParameterEstimates the loader export's, whose ``Parameter`` the loader splits
#: into ``EFFECT`` and ``LEVEL``. Every other table CSV, written by the HEX16 job, holds the columns
#: of its native table in storage order.
LAUNCHER_CSV_COLUMNS: Mapping[str, tuple[str, ...]] = MappingProxyType(
    {
        "css_anadata": _SPEC_ANADATA.columns,
        "css_stats": _SPEC_STATS.columns,
        "parameter_estimates": _PE_EXPORT_COLUMNS,
    }
)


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
            # The ODS ClassLevels table (Class char, Levels num, Values char), as PROC GLM wrote it
            # on SAS 9.04.01M9P060525 with SAS/STAT 15.4 for the program's fit (WHERE, numeric
            # CLASS with REF=, ODS SELECT ParameterEstimates); extension (c) adds PARAMCD and ATPTN
            # first.
            _columns("PARAMCD ATPTN Class Levels Values", "ATPTN Levels"),
            _STRATUM,
            1,
            None,
            True,
        ),
        ReferenceTable(
            "glm_nobs",
            ("PARAMCD", "ATPTN", "Label"),
            # The ODS NObs table (Label char, N NObsUsed NObsRead SumFreqsUsed SumFreqsRead num,
            # Label1 char, nvalue1 num, DependentVariables char), as PROC GLM wrote it on SAS
            # 9.04.01M9P060525 with SAS/STAT 15.4 for the same fit. Extension (c) adds PARAMCD,
            # ATPTN and the recorded WHERE, CLASS and MODEL texts first, in this storage order.
            _columns(
                "PARAMCD ATPTN WPCT_WHERE WPCT_CLASS WPCT_MODEL Label N NObsUsed NObsRead "
                "SumFreqsUsed SumFreqsRead Label1 nvalue1 DependentVariables",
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

#: The 12 aggregate tables committed in native, CSV and HEX16 form: the committed
#: :data:`REFERENCE_TABLES`, in their order.
_COMMITTED_TABLES = tuple(name for name, table in REFERENCE_TABLES.items() if table.committed)
#: The ``format`` of a table file (AAP 0.5.8): the formats a committed manifest ``files`` entry
#: may name, and the evidence-index formats whose rows bind a table and count its rows.
TABLE_FORMATS: tuple[str, ...] = ("sas7bdat", "csv", "hex16")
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
    also needs its raw copy at ``<external>/`` :func:`raw_copy_path` of its indexed path.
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


def raw_copy_path(path: str) -> str:
    """Where the external store keeps the raw copy of the committed text at golden ``path``.

    The whole golden-relative path is kept below ``raw/`` (``raw/logs/<name>``), so two committed
    texts that share a file name in different folders never share a raw copy. The driver writes
    the raw copies there and admission reads them there (AAP 0.5.8).
    """
    return f"raw/{path}"


def _required_evidence() -> tuple[EvidenceBinding, ...]:
    bindings: list[EvidenceBinding] = []
    for table in _COMMITTED_TABLES:
        for file_format in TABLE_FORMATS:
            bindings.append(EvidenceBinding("final", table, table, file_format, "", True, "always"))
    for file_format in TABLE_FORMATS:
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
#: The evidence index's key (AAP 0.5.8): one row per ``(role, run, table, format, stratum)``,
#: and the ``keys`` its manifest entry, of format ``csv``, declares.
INDEX_KEYS: tuple[str, ...] = ("role", "run", "table", "format", "stratum")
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
#: The manifest ``keys`` of each committed CSV that is no SAS table: ``role run table stratum
#: column`` and ``quantity_id paramcd atptn stage outcome``. A table file's keys are its
#: :data:`REFERENCE_TABLES` key, the evidence index's :data:`INDEX_KEYS`.
CSV_FILE_KEYS: Mapping[str, tuple[str, ...]] = MappingProxyType(
    {
        "external_columns": EXTERNAL_COLUMNS_COLUMNS[:5],
        "triage_findings": TRIAGE_FINDINGS_COLUMNS[:5],
    }
)


def _manifest_keys(role: str) -> tuple[str, ...] | None:
    """The ``keys`` a committed manifest entry bound to ``role`` must declare, exactly: its table's
    file key, or the key of a committed CSV that is no SAS table; ``None`` for any other role."""
    table = REFERENCE_TABLES.get(role)
    return table.key if table is not None else CSV_FILE_KEYS.get(role)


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
#: The ``--evidence`` default below ``--references`` (AAP 0.6.4).
_DEFAULT_EVIDENCE_NAME = "recomputation_evidence.json"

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

#: The modules a fix of each 6b stage may touch (AAP 0.6.5, 0.9.1 Group 4): the six remediation
#: modules, each under every stage it implements, so stage 1 and stage 7 share the program driver
#: and the two model stages share ``model.py``. A logic finding names its stage's modules.
STAGE_MODULES: Mapping[int, tuple[str, ...]] = MappingProxyType(
    {
        1: (
            "python/wpct/wpct/selection.py",
            "python/wpct/wpct/programs/wpct_f_07_02.py",
            "python/wpct/wpct/xpt_reader.py",
        ),
        2: ("python/wpct/wpct/selection.py", "python/wpct/wpct/sas_semantics.py"),
        3: ("python/wpct/wpct/summary.py", "python/wpct/wpct/sas_semantics.py"),
        4: ("python/wpct/wpct/summary.py",),
        5: ("python/wpct/wpct/model.py",),
        6: ("python/wpct/wpct/model.py",),
        7: ("python/wpct/wpct/programs/wpct_f_07_02.py",),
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

#: The fix cap of AAP 0.6.5 6c: at most three fix attempts per quantity class, so the
#: ``attempts`` of a ``triage_findings.csv`` row, its quantity class's count, never exceeds it.
_FIX_ATTEMPT_CAP = 3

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
#: The size caps of a contained read, per artefact class: a file larger than its cap is refused
#: from its ``fstat`` size before any byte is read, and a file that grows while it is read is
#: refused once it passes the cap, so no input can exhaust memory (AAP 0.6.4). Each is far above
#: what a real capture writes; a run record is about 320 KB.
_JSON_READ_LIMIT = 64 << 20  # manifest.json, the recomputation evidence and the run record
_TEXT_READ_LIMIT = 256 << 20  # the evidence index, CSV and HEX16 tables, logs, listings and diffs
_NATIVE_READ_LIMIT = 512 << 20  # sas7bdat files
#: The cap of each manifest and evidence-index format.
_READ_LIMITS: Mapping[str, int] = MappingProxyType(
    {
        "json": _JSON_READ_LIMIT,
        "csv": _TEXT_READ_LIMIT,
        "hex16": _TEXT_READ_LIMIT,
        "text": _TEXT_READ_LIMIT,
        "sas7bdat": _NATIVE_READ_LIMIT,
    }
)
#: The bytes one admission may read in all, both stores together: the class caps bound each file,
#: this bounds a folder that lists many files at their caps. Every byte read counts, the bytes of
#: a read that is then refused included, such as a file that changed size while it was read, and
#: no read may take more than what remains (_Admitter._read).
_ADMISSION_READ_BUDGET = 2 << 30
#: The budgets of a directory inventory (:func:`list_contained`): the entries it enumerates in
#: all, and the levels of directories below its root.
_INVENTORY_ENTRIES = 10_000
_INVENTORY_DEPTH = 16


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


def _over_limit(text: str, bound: int) -> InputDataError:
    """The ``InputDataError`` of a contained file that holds more than ``bound`` bytes, marked with
    ``read_limit`` (the bound) so a caller that keeps a byte budget or a per-format cap tells it
    from the file's other faults (:func:`_read_limit_of`)."""
    error = InputDataError(text)
    error.read_limit = bound
    return error


def _read_limit_of(error: BaseException) -> int | None:
    """The bound a contained read refused ``error``'s file past (:func:`_over_limit`), or None
    when ``error`` is any other fault."""
    bound = getattr(error, "read_limit", None)
    return bound if isinstance(error, InputDataError) and isinstance(bound, int) else None


def read_contained(
    root: str | os.PathLike[str],
    relative: str | os.PathLike[str],
    *,
    limit: int | None = None,
    size: int | None = None,
    charge: Callable[[int], object] | None = None,
) -> bytes:
    """Read the regular file ``relative`` below ``root`` through a no-follow descriptor walk.

    ``root`` is made absolute without resolving links; ``/`` and then every component of ``root``
    and ``relative`` is opened relative to the previous descriptor with ``O_NOFOLLOW``, so the path
    that was checked is the file that is read. The file must be a regular file with one hard link.
    The read is bounded as :func:`read_contained_at` bounds it, by ``limit`` (by default
    :data:`_NATIVE_READ_LIMIT`) and ``size``, and ``charge`` is told the length of every chunk
    read, as :func:`read_contained_at` tells it.

    Raises:
        FileNotFoundError: The file or a directory on its way does not exist.
        InputDataError: A component is a link or not a directory, the relative path holds an
            empty, ``.`` or ``..`` component or is absolute, or the file is a link, a special
            file or a file with more than one hard link, or it holds more bytes than the bound
            (marked as :func:`read_contained_at` marks it). The message names ``relative`` only.
        ValueError: ``limit`` is negative, or ``size`` is given and the file is not ``size``
            bytes long.
        OSError: Any other failure to open or read.
    """
    parts = _relative_parts(relative)
    shown = "/".join(parts)
    directory = _open_directories((*_absolute_parts(root), *parts[:-1]), shown)
    try:
        return read_contained_at(
            directory, parts[-1], shown=shown, limit=limit, size=size, charge=charge
        )
    finally:
        os.close(directory)


def read_contained_at(
    directory: int,
    name: str,
    *,
    shown: str | None = None,
    private: bool = False,
    owned: bool = False,
    limit: int | None = None,
    size: int | None = None,
    charge: Callable[[int], object] | None = None,
) -> bytes:
    """Read the regular file ``name`` of the open directory ``directory`` without following a link.

    The file half of :func:`read_contained`, shared with callers that hold the directory open
    already (the ODA driver's attempt directories): ``name`` is one plain path component, opened
    relative to ``directory`` with ``O_NOFOLLOW``, and the file must be a regular file with one
    hard link. ``directory`` stays open and belongs to the caller. Messages name ``shown`` when it
    is given, else ``name``.

    With ``private``, the open file must also be owned by the current user and carry no group or
    other permission bit, so no other user can have written or read it. With ``owned``, it must be
    owned by the current user and carry no group or other write bit, so no other user can have
    written it; group and other read stay allowed, as for the 0644 files :func:`create_exclusive`
    makes. Both are checked on the open descriptor before any byte is read.

    The read is always bounded. ``limit`` (a byte count, at least 0) is the caller's bound; without
    it the bound is :data:`_NATIVE_READ_LIMIT`, the largest class cap of :data:`_READ_LIMITS`. A
    file whose open descriptor shows more bytes than the bound, or a size other than ``size`` when
    that is given, is refused before any byte is read. At most one byte past the bound (``size``
    when it is given, else the bound) is ever asked for, so a file that grows while it is read is
    refused too and the bytes held never exceed the bound.

    ``charge``, when it is given, is called with the length of each chunk as soon as it is read,
    before any check of the bytes, so a caller that keeps a budget counts every byte read, the
    bytes of a read that is then refused included. Without it nothing is counted.

    Raises:
        FileNotFoundError: The file does not exist.
        InputDataError: ``name`` is not one plain path component; the file is a link, a special
            file or a file with more than one hard link; with ``private`` or ``owned``, it is owned
            by another user; with ``private``, it has a group or other permission bit; with
            ``owned``, a group or other write bit; or it holds more bytes than the bound, when it
            is opened or while it is read, a refusal that carries the bound as ``read_limit``
            (:func:`_read_limit_of`).
        ValueError: ``limit`` is negative, or ``size`` is given and the file is not ``size`` bytes
            long, when it is opened or when it is read.
        OSError: Any other failure to open or read.
    """
    if limit is not None and limit < 0:
        raise ValueError("a read limit must be at least 0 bytes")
    bound_limit = _NATIVE_READ_LIMIT if limit is None else limit
    if len(_relative_parts(name)) != 1:
        raise InputDataError("a contained file name must be one path component")
    shown = name if shown is None else shown
    try:
        descriptor = os.open(name, _READ_FLAGS, dir_fd=directory)
    except FileNotFoundError:
        raise FileNotFoundError(errno.ENOENT, "not found", shown) from None
    except OSError as exc:
        if exc.errno in (errno.ELOOP, errno.EMLINK, errno.ENXIO, errno.EISDIR):
            raise InputDataError(f"{shown}: is a link or not a regular file") from exc
        raise
    try:
        info = os.fstat(descriptor)
        if not stat.S_ISREG(info.st_mode):
            raise InputDataError(f"{shown}: is not a regular file")
        if info.st_nlink != 1:
            raise InputDataError(f"{shown}: is a file with {info.st_nlink} hard links")
        if (private or owned) and info.st_uid != os.getuid():
            raise InputDataError(f"{shown}: is owned by another user")
        if private and stat.S_IMODE(info.st_mode) & 0o077:
            raise InputDataError(
                f"{shown}: has group or other permission bits "
                f"(mode {stat.S_IMODE(info.st_mode):04o})"
            )
        if owned and info.st_mode & (stat.S_IWGRP | stat.S_IWOTH):
            raise InputDataError(
                f"{shown}: is writable by its group or others "
                f"(mode {stat.S_IMODE(info.st_mode):04o})"
            )
        if size is not None and info.st_size != size:
            raise ValueError(f"{shown}: is not of the expected size")
        if info.st_size > bound_limit:
            raise _over_limit(
                f"{shown}: holds {info.st_size} bytes, more than its limit of {bound_limit}",
                bound_limit,
            )
        os.set_blocking(descriptor, True)
        # The bytes themselves are bounded too, as the size may change after the fstat.
        bound = bound_limit if size is None else size
        chunks = []
        total = 0
        while total <= bound:
            # One byte past the bound is the most ever asked for: it tells growth from the end.
            chunk = os.read(descriptor, min(_READ_CHUNK, bound + 1 - total))
            if not chunk:
                break
            if charge is not None:
                charge(len(chunk))
            chunks.append(chunk)
            total += len(chunk)
        if total > bound_limit:
            raise _over_limit(
                f"{shown}: grew past its limit of {bound_limit} bytes while it was read",
                bound_limit,
            )
        if size is not None and total != size:
            raise ValueError(f"{shown}: changed size while it was read")
        return b"".join(chunks)
    finally:
        os.close(descriptor)


def list_contained(root: str | os.PathLike[str]) -> tuple[str, ...]:
    """Every file below the directory ``root``, as sorted relative POSIX paths.

    The walk opens each directory without following a link. A link or any entry that is neither
    a regular file nor a directory raises ``InputDataError``; a missing ``root`` raises
    ``FileNotFoundError``. The walk is bounded while it enumerates: more than
    :data:`_INVENTORY_ENTRIES` entries in all, or a directory more than :data:`_INVENTORY_DEPTH`
    levels below ``root``, raises ``OSError`` with ``errno.EFBIG``, and its message names no entry.
    """
    found: list[str] = []
    entries = 0
    top = _open_directories(_absolute_parts(root), "the directory itself")

    def walk(descriptor: int, prefix: str, depth: int) -> None:
        nonlocal entries
        names: list[str] = []
        with os.scandir(descriptor) as listing:
            for entry in listing:
                entries += 1
                if entries > _INVENTORY_ENTRIES:
                    raise OSError(
                        errno.EFBIG, f"the inventory holds more than {_INVENTORY_ENTRIES} entries"
                    )
                names.append(entry.name)
        for name in sorted(names):
            relative = f"{prefix}{name}"
            info = os.stat(name, dir_fd=descriptor, follow_symlinks=False)
            if stat.S_ISDIR(info.st_mode):
                if depth == _INVENTORY_DEPTH:
                    raise OSError(
                        errno.EFBIG, f"the inventory nests more than {_INVENTORY_DEPTH} levels"
                    )
                child = os.open(name, _DIRECTORY_FLAGS, dir_fd=descriptor)
                try:
                    walk(child, f"{relative}/", depth + 1)
                finally:
                    os.close(child)
            elif stat.S_ISREG(info.st_mode):
                found.append(relative)
            else:
                raise InputDataError(f"{relative}: is a link or a special file")

    try:
        walk(top, "", 0)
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


class _Protected(NamedTuple):
    """A directory no new output may be placed in or below, known by its device and inode, and
    the refusal that names it. Below ``exempt``, when given, placement is permitted again: the
    checkout refuses ``--json`` everywhere but below ``python/wpct/outputs/``."""

    identity: tuple[int, int]
    refusal: str
    exempt: tuple[int, int] | None = None


def _identity(path: str | os.PathLike[str] | None) -> tuple[int, int] | None:
    """The device and inode of what ``path`` names now, links followed; None when it names
    nothing that can be inspected."""
    if path is None:
        return None
    try:
        info = os.stat(path)
    except (OSError, ValueError):
        return None
    return info.st_dev, info.st_ino


def _protected_directory(
    path: str | os.PathLike[str] | None,
    refusal: str,
    exempt: str | os.PathLike[str] | None = None,
) -> tuple[_Protected, ...]:
    """``path`` as the one :class:`_Protected` directory it names now, or none when it names
    nothing: a missing directory holds no file a placement could reach."""
    identity = _identity(path)
    if identity is None:
        return ()
    return (_Protected(identity, refusal, _identity(exempt)),)


#: Why :func:`_placed_directory` refuses a shared directory where ``private`` is asked for.
_NOT_PRIVATE = (
    "the directory is not private: another user owns it or may write to it, so a file created "
    "there could be replaced before it is removed again"
)


def _placed_directory(
    parts: Sequence[str],
    protected: Sequence[_Protected],
    target: str | os.PathLike[str],
    resolved: str | os.PathLike[str] | None = None,
    *,
    private: bool = False,
) -> int:
    """Open ``/`` and then each of ``parts`` relative to the previous descriptor with
    ``O_DIRECTORY|O_NOFOLLOW``; return the last descriptor, which belongs to the caller.

    Every directory is identified by ``fstat`` of the descriptor just opened, and the last one is
    the descriptor the caller then creates in, so the placement decision is bound to the
    directories used, never to a path looked up again (CWE-367). Meeting a ``protected``
    directory refuses the placement, unless the walk then meets that directory's exemption. With
    ``private``, the last directory must be owned by this process's effective user and writable
    by no one else, so no other user can replace a name in it. ``target``, and ``resolved`` (else
    its absolute form), name the destination in a refusal.

    Raises:
        OutputPathError: The walk meets a protected directory and not its exemption, or the last
            directory is not private where ``private`` asks it to be.
        FileNotFoundError: A component is missing.
        InputDataError: A component is ``.``, ``..``, a link or not a directory.
        OSError: Any other failure to open or inspect a directory.
    """
    shown = os.path.abspath(os.fspath(target)) if resolved is None else resolved
    descriptor = os.open("/", os.O_RDONLY | os.O_DIRECTORY | os.O_CLOEXEC)
    try:
        pending: list[_Protected] = []
        info = os.fstat(descriptor)
        for index in range(len(parts) + 1):
            if index:
                part = parts[index - 1]
                if part in (".", ".."):
                    raise InputDataError(
                        f"the destination's directory: the path steps through '{part}'"
                    )
                try:
                    child = os.open(part, _DIRECTORY_FLAGS, dir_fd=descriptor)
                except FileNotFoundError:
                    raise FileNotFoundError(
                        errno.ENOENT, "not found", "the destination's directory"
                    ) from None
                except OSError as exc:
                    if exc.errno in (errno.ELOOP, errno.ENOTDIR, errno.EMLINK):
                        raise InputDataError(
                            "the destination's directory: a component of the path is a link or "
                            "not a directory"
                        ) from exc
                    raise
                os.close(descriptor)
                descriptor = child
                info = os.fstat(descriptor)
            identity = (info.st_dev, info.st_ino)
            pending = [root for root in pending if root.exempt != identity]
            pending.extend(root for root in protected if root.identity == identity)
        if pending:
            raise OutputPathError(target, shown, pending[0].refusal)
        shared = info.st_mode & (stat.S_IWGRP | stat.S_IWOTH)
        if private and (info.st_uid != os.geteuid() or shared):
            raise OutputPathError(target, shown, _NOT_PRIVATE)
    except BaseException:
        os.close(descriptor)
        raise
    return descriptor


def _refuse_protected_ancestry(
    descriptor: int,
    protected: Sequence[_Protected],
    target: str | os.PathLike[str],
    shown: str | os.PathLike[str],
) -> None:
    """Refuse a placement in the open directory ``descriptor`` that now lies in or below a
    ``protected`` directory, decided on the directories that hold it at this moment (CWE-367).

    A walk from ``/`` (:func:`_placed_directory`) judges each directory as it passes it, so an
    ancestor moved beneath a store once the walk has passed it goes unseen, while the descriptor
    walked to follows its directory to the new place. This climbs from ``descriptor`` itself
    instead: each ``..`` is opened relative to the directory before it with
    ``O_DIRECTORY|O_NOFOLLOW`` and identified by ``fstat``, until a directory is its own parent,
    as ``/`` is. The chain is then judged from the top as :func:`_placed_directory` judges the
    directories it opens: a protected directory refuses unless its exemption lies between it and
    ``descriptor``. Nothing is created or changed, and ``descriptor`` stays open. POSIX has no
    create that holds its directory's ancestry fixed, so this check and the create it guards stay
    two operations: a directory moved between them is seen by the caller's next check.

    Raises:
        OutputPathError: A protected directory holds ``descriptor`` and no exemption lies below
            it; ``target`` and ``shown`` name the destination.
        OSError: A parent cannot be opened or inspected, as when the directory was removed.
    """
    if not protected:
        return
    info = os.fstat(descriptor)
    chain = [(info.st_dev, info.st_ino)]
    current = descriptor
    try:
        while True:
            parent = os.open("..", _DIRECTORY_FLAGS, dir_fd=current)
            if current != descriptor:
                os.close(current)
            current = parent
            info = os.fstat(current)
            identity = (info.st_dev, info.st_ino)
            if identity in chain:
                break
            chain.append(identity)
    finally:
        if current != descriptor:
            os.close(current)
    pending: list[_Protected] = []
    for identity in reversed(chain):
        pending = [root for root in pending if root.exempt != identity]
        pending.extend(root for root in protected if root.identity == identity)
    if pending:
        raise OutputPathError(target, shown, pending[0].refusal)


def _exclusive_parent(
    path: str | os.PathLike[str],
    protected: Sequence[_Protected] = (),
    *,
    private: bool = False,
) -> tuple[int, str]:
    """Open the directory that is to hold the new file ``path``; return its descriptor, which
    belongs to the caller, and the file's name.

    The path is walked as given, never normalised first, so the directory checked is the one
    opened: a relative path is taken against the working directory, and ``/`` and then each
    directory component is opened with ``O_DIRECTORY|O_NOFOLLOW`` relative to the previous
    descriptor. An empty or ``.`` component names the directory already open and is skipped,
    while ``..`` and links are refused. A path ending in ``/`` or ``/.`` names a directory, not a
    file. ``protected`` and ``private`` are the placement rules of :func:`_placed_directory`,
    decided on the descriptors walked.

    Raises:
        OutputPathError: The path steps through ``..`` or a link, names a directory, its parent
            is missing or not a directory, or the placement rules refuse it.
        OSError: Any other failure to open a directory.
    """
    text = os.fspath(path)
    absolute = text if os.path.isabs(text) else os.path.join(os.getcwd(), text)
    *directories, name = absolute.split("/")
    if ".." in (*directories, name):
        raise OutputPathError(path, os.path.abspath(text), "the path steps through '..'")
    if name in ("", "."):
        raise OutputPathError(path, os.path.abspath(text), "the path names a directory, not a file")
    try:
        parent = _placed_directory(
            [part for part in directories if part not in ("", ".")],
            protected,
            path,
            private=private,
        )
    except (FileNotFoundError, InputDataError) as exc:
        raise OutputPathError(
            path, os.path.abspath(text), f"the parent directory cannot be opened safely: {exc}"
        ) from exc
    return parent, name


def _vet_exclusive(
    path: str | os.PathLike[str], protected: Sequence[_Protected] = ()
) -> None:
    """Refuse now, before any work, a destination :func:`_create_placed` would refuse.

    The parent is opened through the same walk, under the same ``protected`` directories, and the
    name must be absent. The exclusive create still decides at write time, walking again, so a
    directory or an entry changed in between is refused then.

    Raises:
        OutputPathError: As :func:`_create_placed` for the walk, or the name exists, as a
            directory, a link or any other entry.
        OSError: The name cannot be inspected, for example because it is too long.
    """
    parent, name = _exclusive_parent(path, protected)
    try:
        reason = _existing_refusal(parent, name)
    finally:
        os.close(parent)
    if reason is not None:
        raise OutputPathError(path, os.path.abspath(os.fspath(path)), reason)


def _existing_refusal(parent: int, name: str) -> str | None:
    """Why the entry ``name`` of the open directory ``parent`` refuses an exclusive create, or
    None when the name is absent. The entry is inspected without following a link.

    Raises:
        OSError: The name cannot be inspected, for example because it is too long.
    """
    try:
        info = os.stat(name, dir_fd=parent, follow_symlinks=False)
    except FileNotFoundError:
        return None
    if stat.S_ISDIR(info.st_mode):
        return "the path names a directory, not a file"
    if stat.S_ISLNK(info.st_mode):
        return "the name is a link"
    return "the file exists and is never replaced"


def create_exclusive(path: str | os.PathLike[str], data: bytes) -> None:
    """Create the file ``path`` holding ``data``; an existing name is refused, never replaced.

    The parent is opened one component at a time from ``/`` with ``O_DIRECTORY|O_NOFOLLOW``,
    skipping ``.`` and refusing ``..`` and links (:func:`_exclusive_parent`), and the file is
    created there with ``O_WRONLY|O_CREAT|O_EXCL|O_NOFOLLOW``, mode 0644.

    Raises:
        OutputPathError: The path steps through ``..`` or a link, names a directory, its parent is
            missing or not a directory, or the file already exists.
        OSError: Any other failure to create or write.
    """
    _create_placed(path, data, ())


def _create_placed(
    path: str | os.PathLike[str], data: bytes, protected: Sequence[_Protected]
) -> None:
    """:func:`create_exclusive` under the placement rules ``protected``, decided at write time on
    the very descriptors the file is created through (:func:`_placed_directory`), so a decision
    made before the run is never trusted in place of this one. The parent's ancestry, climbed
    through ``..`` (:func:`_refuse_protected_ancestry`), is checked again immediately before the
    create and once the file exists, before a byte is written: a parent moved beneath a protected
    directory after the walk is refused, and a file created in that instant is removed again
    while its name still holds it (:func:`_remove_created`).

    Raises:
        OutputPathError: As :func:`create_exclusive`, or the walk or the ancestry meets a
            protected directory.
        OSError: Any other failure to create or write, or to inspect the ancestry.
    """
    parent, name = _exclusive_parent(path, protected)
    shown = os.path.abspath(os.fspath(path))
    try:
        _refuse_protected_ancestry(parent, protected, path, shown)
        descriptor = _create_at(parent, name, path)
        identity: tuple[int, int] | None = None
        try:
            info = os.fstat(descriptor)
            identity = (info.st_dev, info.st_ino)
            _refuse_protected_ancestry(parent, protected, path, shown)
        except BaseException:
            os.close(descriptor)
            _remove_created(parent, [(name, identity)])
            raise
    finally:
        os.close(parent)
    _write_new_file(descriptor, data)


def _create_at(parent: int, name: str, path: str | os.PathLike[str]) -> int:
    """Create the file ``name`` in the open directory ``parent`` with
    ``O_WRONLY|O_CREAT|O_EXCL|O_NOFOLLOW``, mode 0644, and return its raw descriptor, which belongs
    to the caller. ``path`` is the destination as requested, for the messages.

    Raises:
        OutputPathError: The name exists or is a link.
        OSError: Any other failure to create.
    """
    text = os.fspath(path)
    try:
        return os.open(name, _CREATE_FLAGS, 0o644, dir_fd=parent)
    except FileExistsError as exc:
        raise OutputPathError(
            path, os.path.abspath(text), "the file exists and is never replaced"
        ) from exc
    except OSError as exc:
        if exc.errno in (errno.ELOOP, errno.EMLINK):
            raise OutputPathError(path, os.path.abspath(text), "the name is a link") from exc
        raise


def _create_exclusive_together(
    directory: str | os.PathLike[str],
    files: Sequence[tuple[str, bytes]],
    protected: Sequence[_Protected] = (),
    *,
    private: bool = False,
) -> tuple[Path, ...]:
    """Create each file ``name`` of ``files`` in ``directory`` holding its bytes, each exclusively,
    with a best-effort rollback: the call never promises all of them or none.

    ``directory`` is walked as given, never normalised first, and opened once through the walk of
    :func:`create_exclusive` under the placement rules ``protected`` and ``private``
    (:func:`_placed_directory`). Every name is vetted in it, as :func:`_vet_exclusive` vets one,
    before the first file is created there. The directory's ancestry, climbed through ``..``
    (:func:`_refuse_protected_ancestry`), is checked again once the names are vetted and after
    each file is created, before its bytes are written, so a directory moved beneath a protected
    one after the walk is refused there. When a create, a write or that check still fails, each
    file this call created is removed again by name through the same directory descriptor, and
    only while that name still holds the file that was created (:func:`_remove_created`). A file
    that cannot be removed, or whose name another entry took, survives, and the error names it.
    Returns the paths, in the order of ``files``, below the absolute form of ``directory``.

    Raises:
        OutputPathError: As :func:`create_exclusive`, or the placement rules, for the first file
            refused; the message names every file and says that none was written, that none was
            left, or which could not be removed.
        OSError: Any other failure to inspect, create or write, with its errno; the message names
            every file in the same way.
        ValueError: ``files`` is empty.
    """
    if not files:
        raise ValueError("there is no file to create")
    text = os.fspath(directory)
    together = f"{' and '.join(name for name, _ in files)} are written together or not at all"
    current = Path(os.path.join(text, files[0][0]))
    try:
        parent, _ = _exclusive_parent(current, protected, private=private)
    except (OutputPathError, OSError) as exc:
        raise _naming_together(exc, current, f"{together}, and none was written") from exc
    # The walk refused every '..', so the absolute form names the directory that was opened.
    paths = tuple(Path(os.path.abspath(text)) / name for name, _ in files)
    try:
        try:
            for (name, _), current in zip(files, paths):
                reason = _existing_refusal(parent, name)
                if reason is not None:
                    raise OutputPathError(current, os.path.abspath(current), reason)
            _refuse_protected_ancestry(parent, protected, current, os.path.abspath(current))
        except (OutputPathError, OSError) as exc:
            raise _naming_together(exc, current, f"{together}, and none was written") from exc
        created: list[tuple[str, tuple[int, int] | None]] = []
        try:
            for (name, data), current in zip(files, paths):
                descriptor = _create_at(parent, name, current)
                try:
                    info = os.fstat(descriptor)
                except BaseException:
                    created.append((name, None))
                    os.close(descriptor)
                    raise
                created.append((name, (info.st_dev, info.st_ino)))
                try:
                    _refuse_protected_ancestry(
                        parent, protected, current, os.path.abspath(current)
                    )
                except BaseException:
                    os.close(descriptor)
                    raise
                _write_new_file(descriptor, data)
        except BaseException as exc:
            left = _remove_created(parent, created)
            if not isinstance(exc, (OutputPathError, OSError)):
                raise
            outcome = f"{', '.join(left)} could not be removed" if left else "none was left"
            raise _naming_together(exc, current, f"{together}, and {outcome}") from exc
    finally:
        os.close(parent)
    return paths


def _remove_created(
    parent: int, created: Sequence[tuple[str, tuple[int, int] | None]]
) -> list[str]:
    """Remove, newest first, each file ``name`` this call created in the open directory ``parent``;
    return the names left behind.

    A name is removed only while it still holds the created file, the device and inode recorded at
    creation seen without following a link; a name whose identity was never recorded, that now
    holds another entry or that cannot be removed is left and returned. A name already gone is not.
    The check and the removal are two operations on the name, with no way to unlink by descriptor,
    so another user's entry is safe from them only where no other user can write to ``parent``:
    the triage writer creates its outputs only in a private directory (``private`` of
    :func:`_placed_directory`). A writer running as this same user could still swap a name in
    between, and its entry would be removed.
    """
    left = []
    for name, identity in reversed(created):
        try:
            info = os.stat(name, dir_fd=parent, follow_symlinks=False)
            if identity is None or (info.st_dev, info.st_ino) != identity:
                left.append(name)
                continue
            os.unlink(name, dir_fd=parent)
        except FileNotFoundError:
            continue
        except OSError:
            left.append(name)
    return left


def _naming_together(
    exc: OutputPathError | OSError, path: Path, tail: str
) -> OutputPathError | OSError:
    """``exc`` again, as the same kind of error with ``tail`` added to its message."""
    if isinstance(exc, OutputPathError):
        reason = f"{exc.reason}; {tail}" if exc.reason else tail
        return OutputPathError(exc.target, exc.resolved, reason)
    if exc.errno is None:
        return OSError(f"{exc}; {tail}")
    return OSError(exc.errno, f"{exc.strerror or exc} ({path}); {tail}")


def _write_new_file(descriptor: int, data: bytes) -> None:
    """Write ``data`` through the raw ``descriptor`` of a file just created, or of the report
    :func:`_open_report` just truncated, then close it.

    The descriptor is closed even when it cannot be wrapped in a file object, so no raw descriptor
    outlives the call.
    """
    try:
        handle = os.fdopen(descriptor, "wb")
    except BaseException:
        os.close(descriptor)
        raise
    with handle:
        handle.write(data)


def _report_protected(
    references: str | os.PathLike[str] | None, external_evidence: str | os.PathLike[str] | None
) -> tuple[_Protected, ...]:
    """The reference stores as the directories the report may not lie in, as they are now."""
    return (
        *_protected_directory(references, "the report destination lies inside --references"),
        *_protected_directory(
            external_evidence, "the report destination lies inside --external-evidence"
        ),
    )


def _report_parts(paths: RepoPaths) -> tuple[Path, str, tuple[str, ...]]:
    """The report file, its resolved form for messages, and the components from ``/`` of its
    directory: the resolved write root's, then those below the write root."""
    target = paths.report_file
    relative = target.relative_to(paths.write_root)
    parts = (*_absolute_parts(os.path.realpath(paths.write_root)), *relative.parts[:-1])
    return target, os.path.realpath(target), parts


def _bind_report(paths: RepoPaths, protected: Sequence[_Protected], opened: int) -> None:
    """Refuse the open report file ``opened`` unless the report's path, walked again from ``/``,
    leads through no ``protected`` store to that very file (AAP 0.6.4).

    The resolved write root and each directory below it to the report's are opened from ``/``
    without following a link and identified by ``fstat`` (:func:`_placed_directory`). Every one
    must be there, and the report's name in the last must hold the file that is open, seen
    without following a link. :func:`_open_report` calls this before it truncates the file, so a
    store moved into the place of the report's directory after that directory was opened is
    refused while every byte of the store's files is still in place.

    Raises:
        OutputPathError: A store holds the report's directory, a directory on the way is missing,
            a link or not a directory, or the open file is not the one its name holds.
        OSError: Any other failure to open or inspect a directory or the report.
    """
    target, resolved, parts = _report_parts(paths)
    try:
        parent = _placed_directory(parts, protected, target, resolved)
    except (FileNotFoundError, InputDataError) as exc:
        raise OutputPathError(
            target, resolved, f"the report's directory cannot be opened safely: {exc}"
        ) from exc
    try:
        try:
            entry = os.stat(target.name, dir_fd=parent, follow_symlinks=False)
        except FileNotFoundError:
            entry = None
        if entry is None or not os.path.samestat(entry, os.fstat(opened)):
            raise OutputPathError(
                target,
                resolved,
                "the report file that was opened is not the one its directory holds, so nothing "
                "was written to it",
            )
    finally:
        os.close(parent)


#: How the report file is opened: created when missing, never truncated by the open, never
#: through a link, and without waiting on a FIFO.
_REPORT_FLAGS = os.O_WRONLY | os.O_CREAT | os.O_NOFOLLOW | os.O_NONBLOCK | os.O_CLOEXEC
#: Why an open of the report file is refused, by the errno the open gave.
_REPORT_OPEN_REFUSALS = MappingProxyType(
    {
        errno.ELOOP: "the report file is a link",
        errno.EMLINK: "the report file is a link",
        errno.EISDIR: "the report file is a directory, not a regular file",
        errno.ENXIO: "the report file is a special file, not a regular file",
    }
)


def _open_report(
    paths: RepoPaths,
    protected: Sequence[_Protected],
    stores: tuple[str | os.PathLike[str] | None, str | os.PathLike[str] | None],
) -> int:
    """Open ``paths.report_file`` for writing and return its raw descriptor, truncated and
    blocking, which belongs to the caller. Nothing is truncated before the file and every
    directory holding it are shown to lie in no ``protected`` store (AAP 0.6.4, 0.8.3).

    ``vet_fixed_destination``, the paths guard's check, runs before this. Its opener,
    ``open_fixed_destination``, truncates the file it opens before it returns, so a store moved
    into the report directory's place before that call would lose its file's bytes before any
    check of the open file could refuse it; this opener takes its place, in the same walk
    (CWE-367):

    - The resolved write root and each directory below it to the report's are opened from ``/``
      without following a link, each identified by ``fstat`` and refused when it is a protected
      store (:func:`_placed_directory`). A missing directory is made in the one above it, once
      that one's ancestry, climbed through ``..``, holds no store
      (:func:`_refuse_protected_ancestry`), and is then opened the same way.
    - The report's name is opened in the last directory after the same ancestry check, with
      ``O_WRONLY|O_CREAT|O_NOFOLLOW|O_NONBLOCK|O_CLOEXEC`` and mode 0644: a missing file is
      created, an existing one keeps its bytes, and a link, a directory or a FIFO is refused.
    - The open file must be a regular file with a single hard link, the ancestry of its directory
      must still hold no store, and the report's path, walked again from ``/`` under the
      ``protected`` stores and those ``stores`` name now, must lead to that very file
      (:func:`_bind_report`).

    Only then is the file truncated and made blocking. A refusal or failure after the open closes
    the file untruncated and, when this call created it, removes it again while its name still
    holds it (:func:`_remove_created`). POSIX leaves a window between each check and the call it
    guards, so a directory moved beneath a store in that instant can receive a directory made on
    the way, which stays, or the new empty report file, which the next check refuses and removes.

    Raises:
        OutputPathError: A store holds the report or a directory above it; a directory on the
            way is a link or not a directory; the report is a link, a directory, a special file
            or a file with more than one hard link; or the open file is not the one its path
            names.
        OSError: Any other failure to make, open or inspect a directory or the report, or to
            truncate it.
    """
    target, resolved, parts = _report_parts(paths)
    present = len(parts)
    while True:
        try:
            parent = _placed_directory(parts[:present], protected, target, resolved)
            break
        except FileNotFoundError as exc:
            if not present:
                raise OutputPathError(
                    target, resolved, f"the report's directory cannot be opened safely: {exc}"
                ) from exc
            present -= 1
        except InputDataError as exc:
            raise OutputPathError(
                target, resolved, f"the report's directory cannot be opened safely: {exc}"
            ) from exc
    try:
        for part in parts[present:]:
            _refuse_protected_ancestry(parent, protected, target, resolved)
            with contextlib.suppress(FileExistsError):
                os.mkdir(part, dir_fd=parent)
            try:
                child = os.open(part, _DIRECTORY_FLAGS, dir_fd=parent)
            except OSError as exc:
                if exc.errno in (errno.ELOOP, errno.ENOTDIR, errno.EMLINK):
                    raise OutputPathError(
                        target,
                        resolved,
                        "the report's directory cannot be opened safely: a component of the "
                        "path is a link or not a directory",
                    ) from exc
                raise
            os.close(parent)
            parent = child
        _refuse_protected_ancestry(parent, protected, target, resolved)
        created = True
        try:
            try:
                descriptor = os.open(target.name, _REPORT_FLAGS | os.O_EXCL, 0o644, dir_fd=parent)
            except FileExistsError:
                created = False
                descriptor = os.open(target.name, _REPORT_FLAGS, 0o644, dir_fd=parent)
        except OSError as exc:
            if exc.errno in _REPORT_OPEN_REFUSALS:
                raise OutputPathError(target, resolved, _REPORT_OPEN_REFUSALS[exc.errno]) from exc
            raise
        identity: tuple[int, int] | None = None
        try:
            info = os.fstat(descriptor)
            identity = (info.st_dev, info.st_ino)
            if not stat.S_ISREG(info.st_mode):
                raise OutputPathError(target, resolved, "the report file is not a regular file")
            if info.st_nlink != 1:
                raise OutputPathError(
                    target, resolved, f"the report file has {info.st_nlink} hard links"
                )
            _refuse_protected_ancestry(parent, protected, target, resolved)
            _bind_report(paths, (*protected, *_report_protected(*stores)), descriptor)
            os.ftruncate(descriptor, 0)
            os.set_blocking(descriptor, True)
        except BaseException:
            os.close(descriptor)
            if created:
                _remove_created(parent, [(target.name, identity)])
            raise
    finally:
        os.close(parent)
    return descriptor


_SCRATCH_PREFIX = "wpct-qualify-"
_SCRATCH_SYSTEM_DIRECTORIES = ("/tmp", "/var/tmp", "/usr/tmp")


def scratch_candidates() -> list[str]:
    """Where :mod:`tempfile` looks for a temporary directory, in its order and without its write
    probe: ``tempfile.tempdir`` alone when it is set, else ``$TMPDIR``, ``$TEMP``, ``$TMP``,
    ``/tmp``, ``/var/tmp``, ``/usr/tmp`` and the working directory."""
    if tempfile.tempdir is not None:
        return [os.fspath(tempfile.tempdir)]
    candidates = [os.environ[name] for name in ("TMPDIR", "TEMP", "TMP") if os.environ.get(name)]
    candidates.extend(_SCRATCH_SYSTEM_DIRECTORIES)
    try:
        candidates.append(os.getcwd())
    except OSError:
        candidates.append(os.curdir)
    return candidates


#: Why a temporary directory is refused for the private copies.
_COPIES_INSIDE = (
    "the temporary directory for qualify's private copies lies inside the checkout, --references "
    "or --external-evidence"
)
#: Random names tried for the private copies' directory before the candidate is given up.
_SCRATCH_ATTEMPTS = 100
#: The private copies' directory as a message the report can carry names it: by its role, since
#: its path is random and lies outside the checkout (AAP 0.4.5).
_COPIES_SHOWN = "the private copies' directory (outside the checkout)"


def _remove_tree_at(directory: int) -> None:
    """Remove every entry of the open directory ``directory``, depth first, through directory
    descriptors and never following a link; the directory itself stays. An entry already gone
    is passed over.

    Raises:
        OSError: An entry cannot be inspected, opened or removed.
    """
    for name in os.listdir(directory):
        try:
            info = os.stat(name, dir_fd=directory, follow_symlinks=False)
        except FileNotFoundError:
            continue
        if stat.S_ISDIR(info.st_mode):
            child = os.open(name, _DIRECTORY_FLAGS, dir_fd=directory)
            try:
                _remove_tree_at(child)
            finally:
                os.close(child)
            os.rmdir(name, dir_fd=directory)
        else:
            os.unlink(name, dir_fd=directory)


class _PrivateCopies:
    """One private directory (mode 0700) of the export bytes :func:`_load_exports` hands the
    export loader, which reads a directory (AAP 0.4.5): the hash-verified loader CSVs of admitted
    references or, when none was admitted, the snapshots of the default export directory's fixed
    export names, read through descriptors (:func:`_default_export_snapshots`); no other bytes
    are copied.

    The directory is made in the first of :func:`scratch_candidates` that exists and can hold it,
    as :mod:`tempfile` would choose, without its write probe. Each candidate is resolved, then
    walked from ``/`` without following a link, every directory identified by ``fstat`` on its
    own descriptor (:func:`_placed_directory`), so one that is or lies in a ``protected``
    directory (the checkout and the reference stores) is refused before anything is written
    there (AAP 0.6.4, 0.8.3). The new directory is made through the candidate's descriptor with
    mode 0700, opened without following a link, accepted only as a directory this user owns, and
    held open with its parent. ``root`` is its ``/proc/self/fd/<n>`` path, so the export loader,
    which takes a path, reads the copies through that descriptor: a directory renamed or replaced
    on the way to it after the check can neither move the copies nor put other bytes in their
    place. Each copy is created exclusively, mode 0600, through the descriptors below an ``area``
    subdirectory, keeping its relative path, and :meth:`close` removes everything through the
    same descriptors. ``location`` is where the directory was made, for messages.
    ``_private_copies`` removes the directory when its context ends.

    An ancestor moved beneath a protected directory after the walk would carry the descriptors
    with it, so the ancestry is climbed again from the descriptor about to be used
    (:func:`_refuse_protected_ancestry`): the candidate's immediately before the directory is made
    in it, the new directory's once it is open, and the new directory's before each copy is
    created and after it is written, which is the last step before the loader reads. A refusal
    removes what was made first, through the descriptors: the new directory while it is still
    empty, else every copy in it, so no copy stays inside a store.

    Raises:
        OutputPathError: The first existing candidate is or lies inside a protected directory,
            or comes to lie inside one before the new directory is made or opened.
        OSError: No candidate can hold a new private directory, for example because none is
            writable or ``/proc/self/fd`` does not show the directory made.
    """

    def __init__(self, protected: Iterable[str | os.PathLike[str] | None]) -> None:
        roots = tuple(
            entry
            for root in protected
            if root is not None
            for entry in _protected_directory(root, _COPIES_INSIDE)
        )
        failure: OSError | None = None
        for candidate in scratch_candidates():
            resolved = os.path.realpath(candidate)
            try:
                parent = _placed_directory(_absolute_parts(resolved), roots, candidate, resolved)
            except (FileNotFoundError, InputDataError):
                continue
            except OSError as exc:
                failure = exc
                continue
            try:
                self._name, self._directory = self._make(parent, roots, candidate, resolved)
            except OSError as exc:
                os.close(parent)
                failure = exc
                continue
            except BaseException:
                os.close(parent)
                raise
            self._roots = roots
            self._parent = parent
            self.location = Path(resolved, self._name)
            self.root = Path(f"/proc/self/fd/{self._directory}")
            self.closed = False
            return
        raise OSError(
            "no temporary directory can hold qualify's private copies"
            + ("" if failure is None else f" ({failure.strerror or type(failure).__name__})")
        )

    @staticmethod
    def _make(
        parent: int, roots: Sequence[_Protected], candidate: str, resolved: str
    ) -> tuple[str, int]:
        """Make a new directory of a random name in the open directory ``parent`` and return its
        name and its descriptor, which belongs to the caller.

        ``parent``'s ancestry is checked against ``roots`` immediately before each ``mkdir``, and
        the new directory's once it is open (:func:`_refuse_protected_ancestry`). A directory
        made before a refusal or failure is removed again, only while its name in ``parent``
        still holds it; ``rmdir`` removes only an empty directory, and POSIX leaves a window
        between that check and the removal in which a writer as this user could swap the name.
        ``candidate`` and ``resolved`` name the candidate in a refusal.

        Raises:
            OutputPathError: ``parent`` or the new directory lies in or below one of ``roots``.
            OSError: No unused name was found, the directory cannot be made or opened, the entry
                opened is not a directory this user owns, ``/proc/self/fd`` does not show it, or
                an ancestor cannot be inspected.
        """
        for _attempt in range(_SCRATCH_ATTEMPTS):
            name = f"{_SCRATCH_PREFIX}{os.urandom(6).hex()}"
            _refuse_protected_ancestry(parent, roots, candidate, resolved)
            try:
                os.mkdir(name, 0o700, dir_fd=parent)
            except FileExistsError:
                continue
            break
        else:
            raise FileExistsError(errno.EEXIST, "no unused name for the private copies' directory")
        directory = os.open(name, _DIRECTORY_FLAGS, dir_fd=parent)
        info: os.stat_result | None = None
        try:
            info = os.fstat(directory)
            if info.st_uid != os.geteuid():
                raise OSError(
                    errno.EPERM, "the private copies' directory was replaced as it was made"
                )
            os.fchmod(directory, 0o700)
            if not os.path.samestat(os.stat(f"/proc/self/fd/{directory}"), info):
                raise OSError(
                    errno.ENOENT,
                    "the private copies' directory is not reachable through /proc/self/fd",
                )
            _refuse_protected_ancestry(directory, roots, candidate, os.path.join(resolved, name))
        except BaseException:
            os.close(directory)
            # Only the directory made here is removed again, and only while its name still holds it.
            with contextlib.suppress(OSError):
                entry = os.stat(name, dir_fd=parent, follow_symlinks=False)
                ours = info is not None and info.st_uid == os.geteuid()
                if ours and os.path.samestat(entry, info):
                    os.rmdir(name, dir_fd=parent)
            raise
        return name, directory

    def write(self, area: str, relative: str, data: bytes) -> Path:
        """Copy ``data`` to ``relative`` below the subdirectory ``area``, each missing directory
        made with mode 0700 and the copy created exclusively with mode 0600, all through the
        directory's descriptors; return the copy's path below ``root``.

        The directory's ancestry is checked before anything is made and again once the copy is
        written (:meth:`_hold_outside`), so the copies the loader then reads never lie inside a
        protected directory.

        Raises:
            InputDataError: ``area`` or ``relative`` is not a contained relative path.
            OutputPathError: The directory has come to lie inside a protected directory; every
                copy in it has been removed.
            FileExistsError: The copy exists already.
            OSError: Any other failure to make a directory, to create or write the copy, or to
                inspect the ancestry or remove the copies.
        """
        parts = (*_relative_parts(area), *_relative_parts(relative))
        self._hold_outside()
        opened: list[int] = []
        descriptor = self._directory
        try:
            for part in parts[:-1]:
                with contextlib.suppress(FileExistsError):
                    os.mkdir(part, 0o700, dir_fd=descriptor)
                descriptor = os.open(part, _DIRECTORY_FLAGS, dir_fd=descriptor)
                opened.append(descriptor)
            _write_new_file(os.open(parts[-1], _CREATE_FLAGS, 0o600, dir_fd=descriptor), data)
        finally:
            for item in opened:
                os.close(item)
        self._hold_outside()
        return self.root.joinpath(*parts)

    def _hold_outside(self) -> None:
        """Refuse the copies once their directory lies in or below a protected directory, an
        ancestor having been moved there since it was made (:func:`_refuse_protected_ancestry`):
        every copy is removed through the directory's descriptors first, and the directory itself
        is left for :meth:`close`.

        Raises:
            OutputPathError: The directory lies in or below a protected directory.
            OSError: The ancestry cannot be inspected, or a copy cannot be removed.
        """
        try:
            _refuse_protected_ancestry(self._directory, self._roots, self.location, self.location)
        except OutputPathError:
            _remove_tree_at(self._directory)
            raise

    def close(self) -> None:
        """Remove the directory and every copy in it through the descriptors held; a second call
        does nothing. The directory's name is removed only while ``fstatat`` of it in the parent
        descriptor shows the directory held open, and ``rmdir`` removes only an empty directory.
        That check and the removal are two operations on the name, with no way to remove a
        directory by descriptor, so POSIX leaves a window between them in which a writer running
        as this same user could swap the name, and its empty directory would be removed.

        Raises:
            OSError: The removal failed and the directory is still present. The directory holds
                private copies of verified bytes and must be removed by hand, so one warning of
                this module's logger, which the command line writes to stderr, gives its path,
                redacted (:func:`_environment_redact`). The message, which a report's carried
                sections can quote, names it by its role (:data:`_COPIES_SHOWN`), never by its
                random path, and never a copy's contents (AAP 0.4.5).
        """
        if self.closed:
            return
        self.closed = True
        try:
            _remove_tree_at(self._directory)
            try:
                entry = os.stat(self._name, dir_fd=self._parent, follow_symlinks=False)
            except FileNotFoundError:
                entry = None
            if entry is not None:
                if not os.path.samestat(entry, os.fstat(self._directory)):
                    raise OSError(errno.EEXIST, "its name holds another entry")
                os.rmdir(self._name, dir_fd=self._parent)
        except OSError as exc:
            _LOG.warning(
                "the private copies' directory %s cannot be removed; remove it by hand",
                _environment_redact(str(self.location)),
            )
            raise OSError(
                f"{_COPIES_SHOWN} cannot be removed ({exc.strerror or type(exc).__name__}); "
                "remove it by hand: a warning on stderr gives its path"
            ) from exc
        finally:
            os.close(self._directory)
            os.close(self._parent)


@contextlib.contextmanager
def _private_copies(
    protected: Iterable[str | os.PathLike[str] | None],
) -> Iterator[_PrivateCopies]:
    """A :class:`_PrivateCopies` outside every ``protected`` directory, removed when the context
    ends; a failed removal raises ``OSError``."""
    copies = _PrivateCopies(protected)
    try:
        yield copies
    finally:
        copies.close()


@contextlib.contextmanager
def sealed_memory_file(data: bytes, name: str) -> Iterator[str]:
    """A path that reads exactly ``data``, for a parser that takes only a path (AAP 0.6.4).

    The bytes go to an anonymous memory file (``os.memfd_create`` with ``MFD_CLOEXEC`` and
    ``MFD_ALLOW_SEALING``), sealed with ``F_SEAL_SEAL``, ``F_SEAL_SHRINK``, ``F_SEAL_GROW`` and
    ``F_SEAL_WRITE`` before the context yields its ``/proc/self/fd/<n>`` path, and closed when the
    context ends. The parser therefore reads exactly the bytes that were hashed, no store file is
    opened again by name, and nothing is written to any directory: verified evidence, subject-level
    natives included, never stands in a named file (AAP 0.8.3). ``name`` labels the memory file
    and is a plain file name.

    There is no fallback. Where the platform has no ``os.memfd_create`` (outside Linux, beyond this
    module's POSIX scope), the call is refused before anything is written: qualify's command
    boundary turns that into one stderr line and exit 2, and the ODA driver refuses its attempt.

    Raises:
        OSError: The platform has no ``memfd_create``, or the memory file cannot be made, filled,
            sealed or reached through ``/proc/self/fd``. Each is the caller's own failure, never a
            fault of the bytes.
    """
    memfd_create = getattr(os, "memfd_create", None)
    if memfd_create is None:
        raise OSError(
            "this platform has no memfd_create, so verified bytes cannot be parsed without a "
            "named file"
        )
    descriptor = memfd_create(name, os.MFD_CLOEXEC | os.MFD_ALLOW_SEALING)
    try:
        view = memoryview(data)
        while view:
            view = view[os.write(descriptor, view) :]
        fcntl.fcntl(
            descriptor,
            fcntl.F_ADD_SEALS,
            fcntl.F_SEAL_SEAL | fcntl.F_SEAL_SHRINK | fcntl.F_SEAL_GROW | fcntl.F_SEAL_WRITE,
        )
        path = f"/proc/self/fd/{descriptor}"
        # A parser reports a path it cannot open as a fault of the file, so a /proc that does not
        # show this very descriptor is refused here as the caller's own failure.
        if not os.path.samestat(os.stat(path), os.fstat(descriptor)):
            raise OSError(
                errno.ENOENT, "the sealed memory file is not reachable through /proc/self/fd"
            )
        yield path
    finally:
        os.close(descriptor)


def _sha256(data: bytes) -> str:
    return hashlib.sha256(data).hexdigest()


# --- Git: tracked files, blob digests and ancestry (AAP 0.4.3) -----------------------------------

_GIT_TIMEOUT_SECONDS = 10
_REVISION = re.compile(r"[0-9A-Za-z_][0-9A-Za-z_./^~-]*")
_OBJECT_ID = re.compile(r"[0-9a-f]{40}|[0-9a-f]{64}")
#: The git variables of every git the checker starts, its own and those ``wpct.provenance`` starts
#: for it, in place of every inherited ``GIT_*`` variable (AAP 0.4.3, 0.6.4). Each is git's
#: documented environment form of a command-line option or setting, so it also reaches a git whose
#: command line this module does not write:
#:
#: * ``GIT_NO_LAZY_FETCH`` (``--no-lazy-fetch``): a partial clone never fetches a missing object
#:   from its promisor remote;
#: * ``GIT_ALLOW_PROTOCOL`` empty: git allows no transport at all, whatever the repository sets
#:   for ``protocol.<name>.allow``, so nothing git starts reaches a remote;
#: * ``GIT_NO_REPLACE_OBJECTS`` (``--no-replace-objects``): no replace ref stands in for an object;
#: * ``GIT_CONFIG_NOSYSTEM`` and ``GIT_CONFIG_GLOBAL``: only the repository's own configuration is
#:   read, never the system's or the user's;
#: * ``core.fsmonitor=false`` as the one ``GIT_CONFIG_KEY_<n>``/``GIT_CONFIG_VALUE_<n>`` pair
#:   (``-c``): no file-system monitor hook runs;
#: * ``GIT_OPTIONAL_LOCKS=0`` (``--no-optional-locks``) and ``GIT_TERMINAL_PROMPT=0``: git takes no
#:   optional lock in the repository and never prompts.
_GIT_ENVIRONMENT = MappingProxyType(
    {
        "GIT_NO_LAZY_FETCH": "1",
        "GIT_ALLOW_PROTOCOL": "",
        "GIT_NO_REPLACE_OBJECTS": "1",
        "GIT_CONFIG_NOSYSTEM": "1",
        "GIT_CONFIG_GLOBAL": os.devnull,
        "GIT_CONFIG_COUNT": "1",
        "GIT_CONFIG_KEY_0": "core.fsmonitor",
        "GIT_CONFIG_VALUE_0": "false",
        "GIT_OPTIONAL_LOCKS": "0",
        "GIT_TERMINAL_PROMPT": "0",
    }
)


def _repo_root(repo_root: str | os.PathLike[str] | None) -> Path:
    return RepoPaths.checkout().repo_root if repo_root is None else Path(repo_root)


def _git_environment(environ: Mapping[str, str] | None = None) -> dict[str, str]:
    """The environment of every git the checker starts: ``environ`` (default: ``os.environ``)
    without any ``GIT_*`` variable, plus :data:`_GIT_ENVIRONMENT` (AAP 0.4.3, 0.6.4).

    No inherited variable can so point git at another repository, work tree, index or object
    store (``GIT_DIR``, ``GIT_WORK_TREE``, ``GIT_INDEX_FILE``, ``GIT_OBJECT_DIRECTORY`` and the
    like), add configuration (``GIT_CONFIG_PARAMETERS``, ``GIT_CONFIG_COUNT``) or undo a
    restriction: ``git -C <root>`` finds its repository from the root alone, and reads objects
    that are present without ever fetching one.
    """
    inherited = os.environ if environ is None else environ
    environment = {name: value for name, value in inherited.items() if not name.startswith("GIT_")}
    environment.update(_GIT_ENVIRONMENT)
    return environment


def _set_environ(target: Mapping[str, str]) -> None:
    """Make ``os.environ`` equal ``target``, setting or removing only the variables that differ."""
    for name in [name for name in os.environ if name not in target]:
        del os.environ[name]
    for name, value in target.items():
        if os.environ.get(name) != value:
            os.environ[name] = value


@contextlib.contextmanager
def _git_environ() -> Iterator[None]:
    """Run a delegated :mod:`wpct.provenance` git call in the checker's git environment.

    ``wpct.provenance`` starts git with the process environment and may not change, so for the
    length of the context ``os.environ`` is :func:`_git_environment`; when the context ends, by
    return or by exception, every variable is restored to what it was. Neither the checker nor
    the ODA driver starts a thread, so no other code runs while the environment is changed.
    """
    saved = dict(os.environ)
    try:
        _set_environ(_git_environment(saved))
        yield
    finally:
        _set_environ(saved)


@dataclass(frozen=True)
class GitRun:
    """The outcome of one read-only git command (AAP 0.4.3).

    ``status`` is ``"ok"`` when git exited 0 and ``"failed"`` when it exited with another status;
    ``completed`` then holds the finished process. It is ``"unavailable"`` when git is not on
    ``PATH`` or could not be started, and ``"timed out"`` when it did not finish within the git
    timeout; ``completed`` is then None. A caller can so tell git's own answer, such as a missing
    blob or a revision that is not an ancestor, from git giving no answer at all.
    """

    status: Literal["ok", "failed", "unavailable", "timed out"]
    completed: subprocess.CompletedProcess | None = None
    #: Why the command did not succeed, in words fit for a reason and naming no path: git's exit
    #: status, or why git gave no answer. Empty when it succeeded.
    cause: str = ""

    @property
    def answered(self) -> bool:
        """Whether git ran to an exit status, so that its answer, success or not, stands."""
        return self.completed is not None

    @property
    def ok(self) -> bool:
        """Whether git exited 0."""
        return self.status == "ok"

    @property
    def exit_status(self) -> int | None:
        """Git's exit status, or None when it gave no answer."""
        return None if self.completed is None else self.completed.returncode

    @property
    def stdout(self) -> bytes:
        """Git's standard output; empty when it gave no answer."""
        return b"" if self.completed is None else self.completed.stdout


def _git_run(args: Sequence[str], repo_root: str | os.PathLike[str] | None) -> GitRun:
    """Run one read-only git command as an argument list with a 10 s timeout; its outcome.

    No shell is involved and stdin is closed. A git that runs past the timeout is killed. Git runs
    in the environment of :func:`_git_environment`, so it works in the repository at the root
    whatever the caller's environment names, and never fetches or follows a replace ref.
    """
    git = shutil.which("git")
    if git is None:
        return GitRun("unavailable", cause="git is not on PATH")
    root = str(_repo_root(repo_root).absolute())
    try:
        completed = subprocess.run(
            [git, "-C", root, *args],
            cwd=root,
            env=_git_environment(),
            stdin=subprocess.DEVNULL,
            capture_output=True,
            check=False,
            timeout=_GIT_TIMEOUT_SECONDS,
        )
    except subprocess.TimeoutExpired:
        return GitRun("timed out", cause=f"git did not finish within {_GIT_TIMEOUT_SECONDS} s")
    except (OSError, subprocess.SubprocessError) as exc:
        why = (exc.strerror if isinstance(exc, OSError) else None) or type(exc).__name__
        return GitRun("unavailable", cause=f"git could not be started ({why})")
    if completed.returncode != 0:
        return GitRun("failed", completed, f"git exited with status {completed.returncode}")
    return GitRun("ok", completed)


def _git(
    args: Sequence[str], repo_root: str | os.PathLike[str] | None
) -> subprocess.CompletedProcess | None:
    """Run one read-only git command as an argument list with a 10 s timeout; None on failure.

    A failure is git giving no answer: it is not on ``PATH``, cannot be started or times out.
    :func:`_git_run` says which; a non-zero exit is an answer and is returned.
    """
    return _git_run(args, repo_root).completed


def _git_path(path: str | os.PathLike[str]) -> str:
    """A repository-relative path as git names it; ``..``, absolute and empty paths refused."""
    return "/".join(_relative_parts(Path(path).as_posix()))


def is_tracked(
    path: str | os.PathLike[str], repo_root: str | os.PathLike[str] | None = None
) -> bool:
    """Whether the repository-relative ``path`` is tracked (``git ls-files --error-unmatch``)."""
    completed = _git(["ls-files", "--error-unmatch", "--", _git_path(path)], repo_root)
    return completed is not None and completed.returncode == 0


def revision_blob(
    revision: str, path: str | os.PathLike[str], repo_root: str | os.PathLike[str] | None
) -> GitRun | None:
    """``git cat-file blob <revision>:<path>``; None, with no git started, for a ``revision``
    that is not a revision name."""
    if not isinstance(revision, str) or not _REVISION.fullmatch(revision):
        return None
    return _git_run(["cat-file", "blob", f"{revision}:{_git_path(path)}"], repo_root)


def _blob_bytes(
    revision: str, path: str | os.PathLike[str], repo_root: str | os.PathLike[str] | None
) -> bytes | None:
    shown = revision_blob(revision, path, repo_root)
    return shown.stdout if shown is not None and shown.ok else None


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
    paths: Iterable[str | os.PathLike[str]],
    repo_root: str | os.PathLike[str] | None = None,
    *,
    head: str = "HEAD",
) -> tuple[Reason, ...]:
    """Bind each repository-relative file to ``HEAD`` (AAP 0.4.3).

    A file passes when it is tracked and the SHA-256 of its working-tree bytes equals that of
    ``git cat-file blob HEAD:<path>``. Every other file gives a reason: untracked, unreadable or
    modified. A clean status or the existence of a commit is never taken as this proof.

    ``head`` is the commit ``HEAD`` was resolved to once (:func:`resolve_head`), so that every
    file is bound to that one commit even if ``HEAD`` moves meanwhile; the default resolves the
    symbolic ``HEAD`` for each file.
    """
    reasons = []
    for path in paths:
        shown = _git_path(path)
        if not is_tracked(shown, repo_root):
            reasons.append(row_reason("5", f"{shown} is not tracked by git"))
            continue
        working = working_sha256(shown, repo_root)
        committed = blob_sha256(head, shown, repo_root)
        if working is None:
            reasons.append(row_reason("5", f"{shown} cannot be read from the working tree"))
        elif committed is None:
            reasons.append(row_reason("5", f"{shown} has no blob at HEAD"))
        elif working != committed:
            reasons.append(row_reason("5", f"{shown} differs from its blob at HEAD"))
    return tuple(reasons)


def is_ancestor(
    ancestor: str, descendant: str, repo_root: str | os.PathLike[str] | None = None
) -> bool:
    """Whether ``git merge-base --is-ancestor <ancestor> <descendant>`` succeeds."""
    ancestry = revision_ancestry(ancestor, descendant, repo_root)
    return ancestry is not None and ancestry.ok


def revision_ancestry(
    ancestor: str, descendant: str, repo_root: str | os.PathLike[str] | None
) -> GitRun | None:
    """``git merge-base --is-ancestor <ancestor> <descendant>``; None, with no git started, when
    either is not a revision name. Git exits 1 for "not an ancestor" and otherwise fails only
    when it cannot compare the two."""
    if not all(isinstance(rev, str) and _REVISION.fullmatch(rev) for rev in (ancestor, descendant)):
        return None
    return _git_run(["merge-base", "--is-ancestor", ancestor, descendant], repo_root)


def revision_diff(
    old: str, new: str, path: str | os.PathLike[str], repo_root: str | os.PathLike[str] | None = None
) -> GitRun | None:
    """``git diff --no-color --no-ext-diff -U0 <old> <new> -- <path>``: the zero-context hunks of
    the repository-relative ``path`` between two commits, such as the launcher instrumentation
    diff compared with RUNBOOK section 11 (AAP 0.5.5).

    Both revisions must be full object ids, otherwise None is returned and no git is started.
    The driver commits this output and admission recomputes it byte for byte, possibly on another
    machine and after the repository has grown, so every setting that could change the bytes is
    fixed on the command line at git's defaults: colour, external diff drivers and text
    conversion are off, the ``index`` line carries full object ids (an abbreviation lengthens as
    the object count grows), the ``a/`` and ``b/`` prefixes, the Myers algorithm with the indent
    heuristic, and no inter-hunk context.
    """
    if not all(isinstance(rev, str) and _OBJECT_ID.fullmatch(rev) for rev in (old, new)):
        return None
    return _git_run(
        [
            "diff",
            "--no-color",
            "--no-ext-diff",
            "--no-textconv",
            "--full-index",
            "--src-prefix=a/",
            "--dst-prefix=b/",
            "--diff-algorithm=myers",
            "--indent-heuristic",
            "--inter-hunk-context=0",
            "-U0",
            old,
            new,
            "--",
            _git_path(path),
        ],
        repo_root,
    )


def _head_commit(repo_root: str | os.PathLike[str] | None = None) -> str:
    """:func:`wpct.provenance.head_commit` of ``repo_root`` (default: this checkout), its git run
    in the checker's git environment (:func:`_git_environ`)."""
    with _git_environ():
        return provenance.head_commit(None if repo_root is None else Path(repo_root))


def _provenance_collect(paths: RepoPaths) -> provenance.Provenance:
    """:func:`wpct.provenance.collect` for the existing report sections, its git run in the
    checker's git environment (:func:`_git_environ`)."""
    with _git_environ():
        return provenance.collect(paths)


def resolve_head(repo_root: str | os.PathLike[str] | None = None) -> tuple[str | None, str]:
    """The full ``HEAD`` commit, resolved once by :func:`wpct.provenance.head_commit` in the
    checker's git environment (:func:`_git_environ`).

    Returns ``(commit, "")``, or ``(None, problem)`` when git cannot give it. The problem names
    the cause for a reason or a refusal: git is not on ``PATH``, cannot be started or timed out,
    it cannot resolve ``HEAD`` (its exit status), or it answered with no object id. The commit is
    never taken from that second, diagnostic git command.
    """
    root = _repo_root(repo_root)
    head = _head_commit(root)
    if head != provenance.UNAVAILABLE:
        return head, ""
    probe = _git_run(["rev-parse", "--verify", "--quiet", "HEAD"], root)
    if not probe.answered:
        return None, probe.cause
    if not probe.ok:
        return None, f"git cannot resolve HEAD ({probe.cause})"
    return None, "git did not give HEAD as an object id"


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

    The writer reads each value's stored bytes with both ``put(x, RB8.)`` and
    ``PEEKCLONG(ADDRLONG(x), 8)``, which must agree, never through ``HEX16.``, which prints a
    marker for a missing value.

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
            f"the {len(DECODER_LABELS)} labels and "
            f"{count_phrase(len(labels - set(DECODER_LABELS)), 'other')}"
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
        not_nan_codes = count_phrase(
            len(not_nan), "missing code is not a NaN pattern", "missing codes are not NaN patterns"
        )
        problems.append(f"decoder check failed: {not_nan_codes}")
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
            "decoder check failed: pyreadstat does not recover "
            f"{count_phrase(len(wrong_finite), 'finite value')} bit for bit"
        )
    wrong_codes = [label for label in _MISSING_CODES if markers[seen[label]] != label]
    if wrong_codes:
        problems.append(
            "decoder check failed: pyreadstat markers name "
            f"{count_phrase(len(wrong_codes), 'missing code')} otherwise"
        )
    return problems


# --- CSV files: parsing and the digit and ASCII checks (AAP 0.4.4) -------------------------------

#: A number as the CSVs write it; its mantissa digits are counted.
_CSV_NUMBER = re.compile(r"^[+-]?(?P<mantissa>\d+\.?\d*|\.\d+)(?:[Ee][+-]?\d+)?$")
_CSV_MISSING = re.compile(r"^\.[A-Za-z_]?$")
#: ``BEST16.`` writes at most 16 characters, so at most 16 significant digits.
_MAX_SIGNIFICANT_DIGITS = 16


def parse_csv(data: bytes) -> tuple[list[str], list[list[str]]]:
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
                f"data row {number} has {count_phrase(len(record), 'field')}, "
                f"the header {len(header)}"
            )
    return header, records


def _csv_text(header: Sequence[str], rows: Iterable[Sequence[str]]) -> bytes:
    """An ASCII CSV with one header row, comma separators and LF line ends."""
    buffer = io.StringIO()
    writer = csv.writer(buffer, lineterminator="\n")
    writer.writerow(header)
    writer.writerows(rows)
    return buffer.getvalue().encode("ascii")


def metadata_csv_columns(data: bytes) -> list[dict[str, Any]]:
    """The manifest ``columns`` of a committed CSV that is no SAS table, computed from its bytes.

    These are ``evidence_index.csv``, ``external_columns.csv`` and ``triage_findings.csv``
    (AAP 0.5.8): one ``{"name", "type", "length"}`` entry per header column, in header order, each
    of type ``char``. ``length`` is the storage width a SAS character column holding the values
    would need: the longest value, in bytes (the file is ASCII, so in characters), and at least
    1, SAS's shortest character width and the least length the manifest schema accepts. The header
    name is not counted: it names the column and is no stored value, so the declared width, like
    a native or ``external_columns.csv`` width, is the width of the data alone. The driver
    declares these files with this function, admission verifies each declaration against the
    file's own bytes with it, and the test fixture builds its declarations with it.

    Raises:
        ValueError: The bytes are not a CSV :func:`parse_csv` accepts: ASCII, one header row of
            distinct names, and every record as wide as the header.
    """
    header, records = parse_csv(data)
    return [
        {
            "name": name,
            "type": "char",
            "length": max([1, *(len(record[position]) for record in records)]),
        }
        for position, name in enumerate(header)
    ]


def _csv_fault_text(fault: str, cells: int) -> str:
    """The text of one numeric CSV fault held by ``cells`` cells: ``digits``, more than 16
    significant digits; ``number``, no number; ``range``, outside double precision."""
    if fault == "digits":
        return count_phrase(
            cells,
            "cell has more than 16 significant digits",
            "cells have more than 16 significant digits",
        )
    if fault == "number":
        return count_phrase(cells, "cell is not a number", "cells are not numbers")
    return f"cells outside double precision: {cells}"


def check_csv_bytes(
    data: bytes,
    numeric_columns: Iterable[str] = (),
    *,
    declared_columns: Iterable[str] | None = None,
) -> tuple[str, ...]:
    """Check one committed CSV: ASCII only, and every numeric cell a number of at most 16
    significant digits within double precision.

    ``numeric_columns`` names the numeric columns, matched ignoring case. Missing values (``.``,
    ``._``, ``.A``-``.Z`` and blank) are not counted, and blanks around a cell are ignored, as the
    loader reads them. Digits are counted in the mantissa, ignoring the sign, leading zeros and
    the exponent. A number the loader refuses, one that overflows double precision or a nonzero
    one that underflows to zero, is out of range. Each problem names the column and the number of
    cells, never a value; an empty result means the file passes.

    ``declared_columns``, when given, are the columns a problem may name, matched ignoring case.
    The faults of every other numeric column, whose header name is the file's own and may hold a
    subject value, are counted together, fault by fault, as undeclared columns and their cells,
    never named. Without it every numeric column is named.
    """
    problems = []
    outside = sum(1 for byte in data if byte >= 0x80)
    if outside:
        problems.append(count_phrase(outside, "byte lies outside ASCII", "bytes lie outside ASCII"))
        return tuple(problems)
    try:
        header, records = parse_csv(data)
    except ValueError as exc:
        return (str(exc),)
    wanted = {name.upper() for name in numeric_columns}
    declared = None if declared_columns is None else {name.upper() for name in declared_columns}
    # Each fault of the undeclared numeric columns: the columns that hold it and their cells.
    undeclared: dict[str, list[int]] = {}
    for position, name in enumerate(header):
        if name.upper() not in wanted:
            continue
        too_long = invalid = out_of_range = 0
        for record in records:
            token = record[position].strip(" ")
            if not token or _CSV_MISSING.match(token):
                continue
            match = _CSV_NUMBER.match(token)
            if match is None:
                invalid += 1
                continue
            digits = re.sub(r"\D", "", match["mantissa"])
            if len(digits.lstrip("0")) > _MAX_SIGNIFICANT_DIGITS:
                too_long += 1
            number = float(token)
            if not math.isfinite(number) or (number == 0.0 and digits.strip("0")):
                out_of_range += 1
        for fault, cells in (("digits", too_long), ("number", invalid), ("range", out_of_range)):
            if not cells:
                continue
            if declared is None or name.upper() in declared:
                problems.append(f"column {name}: {_csv_fault_text(fault, cells)}")
                continue
            columns_cells = undeclared.setdefault(fault, [0, 0])
            columns_cells[0] += 1
            columns_cells[1] += cells
    for fault, (columns, cells) in undeclared.items():
        columns_text = count_phrase(columns, "undeclared column")
        problems.append(f"{columns_text}: {_csv_fault_text(fault, cells)}")
    return tuple(problems)


def check_table_csv(
    data: bytes,
    role: str,
    *,
    rows: int | None = None,
    native_columns: Sequence[str] | None = None,
) -> tuple[str, ...]:
    """Check one table CSV against the file ``%wpct_export_csv`` writes for it (AAP 0.4.4, 0.5.6).

    ``role`` names its :data:`REFERENCE_TABLES` entry. The file must be ASCII and parse with one
    header row, and that header must be exactly the columns the export writes, matched ignoring
    case and in order, so an index column, named or unnamed, and a missing or renamed column fail:

    - a launcher export holds its ``vars=`` columns, :data:`LAUNCHER_CSV_COLUMNS`;
    - every other table, which the HEX16 job exports whole, holds the reference table's columns
      plus, for ``XPX`` and ``InvXPX``, one dynamic column per design column and the response,
      and, when ``native_columns`` is given, exactly the native table's columns in storage order.

    Then every numeric cell passes :func:`check_csv_bytes`, every numeric key cell is an integer,
    each key occurs once, every ParameterEstimates label splits into an effect and a level, and
    the file holds ``rows`` data rows when that is given. These are the rules under which the
    loader reads the CSV for the tolerance result; a CSV never supplies a bit (AAP 0.6.3). The
    driver at acceptance and ``qualify`` on admission apply this one check. Problems name only the
    columns the reference table declares, and count every other header column, an XPX or InvXPX
    matrix column included, since its name is the file's own; they never give a value. An empty
    result means the file passes. On admission, ``qualify`` then holds each loader CSV's cells to
    its admitted HEX16 and native table (:func:`_loader_csv_problems`).
    """
    outside = sum(1 for byte in data if byte >= 0x80)
    if outside:
        return (count_phrase(outside, "byte lies outside ASCII", "bytes lie outside ASCII"),)
    try:
        header, records = parse_csv(data)
    except ValueError as exc:
        return (str(exc),)
    spec = REFERENCE_TABLES[role]
    problems = _csv_header_problems(spec, header, native_columns)
    numeric = [
        name
        for name in header
        if spec.column_type(name) == "num"
        or (spec.extra_numeric and spec.column_type(name) is None)
    ]
    problems.extend(
        check_csv_bytes(
            data, numeric, declared_columns=[column.name for column in spec.columns]
        )
    )
    problems.extend(_csv_key_problems(spec, header, records))
    if rows is not None and len(records) != rows:
        problems.append(f"data rows: {len(records)}, not the {rows} expected")
    return tuple(problems)


def _csv_header_problems(
    spec: ReferenceTable, header: Sequence[str], native_columns: Sequence[str] | None
) -> list[str]:
    """How a table CSV's header departs from the columns its export writes."""
    names = [name.upper() for name in header]
    launcher = LAUNCHER_CSV_COLUMNS.get(spec.name)
    wanted = list(launcher) if launcher is not None else [column.name for column in spec.columns]
    dynamic = int(spec.rows_per_stratum or 0) if launcher is None and spec.extra_numeric else 0
    problems = []
    missing = [name for name in wanted if name.upper() not in names]
    if missing:
        problems.append(f"the header lacks the export columns {' '.join(missing)}")
    known = {name.upper() for name in wanted}
    others = sum(1 for name in names if name not in known)
    if others != dynamic:
        problems.append(
            f"header columns the export does not write: {others}"
            if not dynamic
            else f"dynamic header columns: {others}, not the {dynamic} design and response columns"
        )
    if problems:
        return problems
    if launcher is not None:
        if names != [name.upper() for name in launcher]:
            problems.append("the header holds the export columns in another order")
    elif native_columns is not None and names != [str(name).upper() for name in native_columns]:
        problems.append("the header is not the native table's columns in storage order")
    return problems


def _csv_integer(token: str) -> float | None:
    """A CSV numeric key cell as its integer value, or ``None`` when it is no finite integer."""
    if _CSV_NUMBER.match(token) is None:
        return None
    number = float(token)
    if not math.isfinite(number) or not number.is_integer():
        return None
    return number


def _csv_key_problems(
    spec: ReferenceTable, header: Sequence[str], records: Sequence[Sequence[str]]
) -> list[str]:
    """Integer numeric keys, unique keys and splittable ParameterEstimates labels of a table CSV.

    A key column the header lacks is reported by the header check, so the keys are then skipped.
    Character keys are compared without trailing blanks, numeric keys by value.
    """
    names = [name.upper() for name in header]
    if any(name.upper() not in names for name in spec.key):
        return []
    positions = [names.index(name.upper()) for name in spec.key]
    kinds = [spec.column_type(name) or "char" for name in spec.key]
    keys: list[tuple[str | float, ...]] = []
    not_integer = 0
    for record in records:
        key: list[str | float] = []
        for position, kind in zip(positions, kinds, strict=True):
            text = record[position].rstrip(" ")
            if kind == "char":
                key.append(text)
                continue
            number = _csv_integer(text.strip(" "))
            if number is None:
                not_integer += 1
            key.append(text if number is None else number)
        keys.append(tuple(key))
    problems = []
    if not_integer:
        problems.append(f"numeric key cells that are not integers: {not_integer}")
    duplicated = sum(count - 1 for count in Counter(keys).values() if count > 1)
    if duplicated:
        problems.append(f"duplicated keys: {duplicated}")
    if spec.parameter_key and "PARAMETER" in names:
        position = names.index("PARAMETER")
        unsplit = 0
        for record in records:
            try:
                sas_reference.split_parameter(record[position].rstrip(" "))
            except ValueError:
                unsplit += 1
        if unsplit:
            problems.append(f"Parameter labels that name no effect and level: {unsplit}")
    return problems


#: The first characters a spreadsheet reads as the start of a formula (CWE-1236). A loader CSV's
#: character cell that begins with one is refused, whatever the native file holds.
_FORMULA_PREFIXES = ("=", "+", "@", "\t", "\r")
#: The widest numeric cell a loader CSV may hold: the 32 characters of the widest format the
#: launcher names (``E32.17``, ``BEST32.``). A wider cell is no format's text of a double.
_LOADER_NUMBER_WIDTH = 32
#: The width of ``BEST16.``, the loader CSVs' numeric format (AAP 0.4.4). It prints every digit its
#: 16 characters hold and drops only trailing zeros, so a narrower cell is exact to the digits that
#: width would show, and no cell is a shortened, coarser text of its value.
_LOADER_CELL_WIDTH = 16
#: The largest decimal exponent a numeric cell may print: beyond every double's, from the 324 of
#: the smallest subnormal, so the exact arithmetic of the check stays small.
_LOADER_EXPONENT_LIMIT = 400


def _loader_fault_text(fault: str, cells: int) -> str:
    """The text of one loader CSV cell fault held by ``cells`` cells (:func:`_loader_csv_problems`):
    ``text``, a character cell that is not its native text; ``form``, ``missing`` and ``value``,
    a numeric cell's faults (:func:`_loader_number_fault`)."""
    if fault == "text":
        return count_phrase(
            cells, "cell differs from its native text", "cells differ from their native texts"
        )
    if fault == "form":
        return count_phrase(
            cells, "cell is not canonical numeric text", "cells are not canonical numeric text"
        )
    if fault == "missing":
        return count_phrase(
            cells,
            "cell differs from its HEX16 value in missingness or missing code",
            "cells differ from their HEX16 values in missingness or missing code",
        )
    return count_phrase(
        cells,
        "cell is not its HEX16 value at the cell's printed precision",
        "cells are not their HEX16 values at their printed precision",
    )


def _loader_number_fault(cell: str, pattern: int, decoder: DecoderTable | None) -> str | None:
    """How a loader CSV's numeric ``cell`` departs from its HEX16 ``pattern``, or ``None``.

    - ``form``: the cell is not canonical numeric text: blanks around it, a ``+`` sign, more than
      :data:`_LOADER_NUMBER_WIDTH` characters, neither a number nor a missing form, an exponent
      beyond :data:`_LOADER_EXPONENT_LIMIT`, or a negative zero (``-0``) where the pattern is not
      the negative-zero pattern.
    - ``missing``: a missing form (``.``, ``._``, ``.A``-``.Z`` or blank) where the pattern is
      finite, a number where it is missing, or a special code other than the one ``decoder``
      gives the pattern. ``.`` and blank stand for every missing code, because the launcher
      writes a special missing value as the ordinary one; without a decoder, which its own
      reason reports, no code is compared.
    - ``value``: the pattern's double does not round to the cell at the cell's own printed
      precision: the cell is more than half a unit of its last digit away from the double, read
      exactly or through its 17-significant-digit decimal form, through which a formatter may
      round. A tie is accepted either way. A cell narrower than :data:`_LOADER_CELL_WIDTH`
      characters is held to the digits that width shows, as zeros after its own, so a cell
      cut short of its value's digits is refused.
    """
    if cell != cell.strip() or cell.startswith("+") or len(cell) > _LOADER_NUMBER_WIDTH:
        return "form"
    if not cell or _CSV_MISSING.match(cell):
        if not _non_finite(pattern):
            return "missing"
        code = None if decoder is None else classify(pattern, decoder)
        return None if cell in ("", ".") or code is None or code == cell else "missing"
    match = _CSV_NUMBER.match(cell)
    if match is None:
        return "form"
    exponent = int(cell[match.end("mantissa") + 1 :] or "0")
    if abs(exponent) > _LOADER_EXPONENT_LIMIT:
        return "form"
    if _non_finite(pattern):
        return "missing"
    shown = Fraction(cell)
    if shown == 0 and cell.startswith("-") and pattern != _SIGN_BIT:
        return "form"
    places = len(match["mantissa"].partition(".")[2]) - exponent
    places += max(0, _LOADER_CELL_WIDTH - len(cell) - ("." not in match["mantissa"]))
    half = Fraction(1, 2 * 10**places) if places >= 0 else Fraction(10**-places, 2)
    value = _bits_float(pattern)
    if abs(Fraction(value) - shown) <= half:
        return None
    if abs(Fraction(format(value, ".17g")) - shown) <= half:
        return None
    return "value"


def _loader_csv_problems(
    data: bytes, role: str, table: _SasTable | None, decoder: DecoderTable | None
) -> list[str]:
    """Cross-check a loader CSV with its admitted HEX16 and native table, row by row (row 5).

    The loader reads the two :data:`LOADER_CSV_NAMES` files for the tolerance result alone, and a
    CSV never supplies a bit (AAP 0.6.3), so each must hold what the bit-verified table holds, or
    the printed tolerance result could be steered (CWE-1236). ``role`` names the table, ``table``
    is its admitted pair, or ``None`` when it was not admitted and its own reasons stand, and
    ``decoder`` is the verified decoder table, or ``None``. Over the
    :data:`LAUNCHER_CSV_COLUMNS` columns of the role:

    - a character cell that begins with a :data:`_FORMULA_PREFIXES` character is refused
      outright, admitted table or not;
    - rows pair with the admitted table by key, character keys without trailing blanks and
      numeric keys by their double, each CSV key and each admitted key once;
    - in a paired row, a character cell without trailing blanks equals the native text, and a
      numeric cell, numeric keys included, is canonical text of its HEX16 pattern
      (:func:`_loader_number_fault`).

    A CSV that does not parse, lacks a key column or repeats a key is left unpaired, since the
    form check (:func:`check_table_csv`) reports it. Each problem names a declared column, or
    counts rows by the key, and gives the number of cells or rows, never a value.
    """
    try:
        header, records = parse_csv(data)
    except ValueError:
        return []
    spec = REFERENCE_TABLES[role]
    names = [name.upper() for name in header]
    columns = [
        (name, names.index(name.upper()), spec.column_type(name) or "char")
        for name in LAUNCHER_CSV_COLUMNS[role]
        if name.upper() in names
    ]
    problems = []
    for name, position, kind in columns:
        if kind != "char":
            continue
        formulas = sum(1 for record in records if record[position].startswith(_FORMULA_PREFIXES))
        if formulas:
            cells = count_phrase(formulas, "cell begins", "cells begin")
            problems.append(f"column {name}: {cells} with a spreadsheet formula character")
    if table is None or any(name.upper() not in names for name in spec.key):
        return problems
    key_columns = [
        (names.index(name.upper()), spec.column_type(name) or "char") for name in spec.key
    ]
    keys: list[tuple[str | int | None, ...]] = []
    for record in records:
        key: list[str | int | None] = []
        for position, kind in key_columns:
            text = record[position].rstrip(" ")
            if kind == "char":
                key.append(text)
                continue
            number = _csv_integer(text.strip(" "))
            key.append(None if number is None else float_bits(number))
        keys.append(tuple(key))
    if len(set(keys)) != len(keys):
        return problems
    admitted = table.index()
    unpaired = [key for key in keys if key not in admitted]
    if unpaired:
        held = [{key[at] for key in table.keys} for at in range(len(spec.key))]
        named: Counter[str] = Counter()
        unnamed = 0
        for key in unpaired:
            off = [name for at, name in enumerate(spec.key) if key[at] not in held[at]]
            named.update(off)
            if not off:
                unnamed += 1
        for name in spec.key:
            if named[name]:
                cells = count_phrase(named[name], "cell names", "cells name")
                problems.append(f"key column {name}: {cells} no admitted key value")
        if unnamed:
            rows = count_phrase(unnamed, "row has a key", "rows have keys")
            problems.append(f"{rows} the admitted table does not hold")
    absent = len(admitted.keys() - set(keys))
    if absent:
        problems.append(count_phrase(absent, "admitted key has no row", "admitted keys have no row"))
    faults: Counter[tuple[str, str]] = Counter()
    for record, key in zip(records, keys, strict=True):
        row = admitted.get(key)
        if row is None:
            continue
        for name, position, kind in columns:
            cell = record[position]
            fault = None
            if kind == "num":
                patterns = table.num.get(name.upper())
                if patterns is not None:
                    fault = _loader_number_fault(cell, patterns[row], decoder)
            else:
                texts = table.char.get(name.upper())
                if texts is not None and cell.rstrip(" ") != texts[row]:
                    fault = "text"
            if fault is not None:
                faults[name, fault] += 1
    for name, _position, _kind in columns:
        for fault in ("text", "form", "missing", "value"):
            if faults[name, fault]:
                problems.append(f"column {name}: {_loader_fault_text(fault, faults[name, fault])}")
    return problems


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
    data: bytes, key_columns: Sequence[str], *, declared_columns: Iterable[str] = ()
) -> tuple[HexTable | None, tuple[str, ...]]:
    """Parse a HEX16 file whose leading text columns are ``key_columns`` (matched ignoring case).

    Every other column must hold exactly 16 lowercase hex digits in every row, and each key must
    occur once. Problems name a column or count, never a value.

    ``declared_columns`` are the columns the file's table declares, its reference table's
    columns. A problem names a pattern column only when its name, ignoring case, is one of them or
    ``<DECLARED>_hex16``, a numeric key's counterpart; every other header column is the file's own
    and is counted, never named, since its name may hold a subject value. The default declares
    none, so every pattern column is counted.
    """
    try:
        header, records = parse_csv(data)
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
    declared = {name.upper() for name in declared_columns}
    nameable = declared | {f"{name}{_HEX_KEY_SUFFIX.upper()}" for name in declared}
    undeclared_columns = undeclared_values = 0
    for name, count in bad.items():
        if name.upper() not in nameable:
            undeclared_columns += 1
            undeclared_values += count
            continue
        values_text = count_phrase(
            count, "value is not 16 hex digits", "values are not 16 hex digits"
        )
        problems.append(f"HEX16 column {name}: {values_text}")
    if undeclared_columns:
        columns_text = count_phrase(
            undeclared_columns, "undeclared HEX16 column holds", "undeclared HEX16 columns hold"
        )
        values_text = count_phrase(
            undeclared_values,
            "value that is not 16 hex digits",
            "values that are not 16 hex digits",
        )
        problems.append(f"{columns_text} {values_text}")
    keys = tuple(tuple(cell.rstrip(" ") for cell in record[:width]) for record in records)
    duplicated = sum(count - 1 for count in Counter(keys).values() if count > 1)
    if duplicated:
        problems.append(
            f"HEX16 file: {count_phrase(duplicated, 'key is duplicated', 'keys are duplicated')}"
        )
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

    This is the only reader of native files and the one native-reading seam: callers always look
    it up as the module global at call time, so synthetic tests that replace it supply native
    frames, markers and column metadata through it. Dates stay SAS numbers.

    Raises:
        InputDataError: pyreadstat refuses the bytes (``ReadstatError`` or ``PyreadstatError``):
            the file does not parse. The message names the reader's error class and text, with
            the path left out. Every other failure, such as a missing or broken pyreadstat, is
            the reader's own and propagates as it is.
    """
    import pyreadstat

    target = os.fspath(path)
    try:
        frame, metadata = pyreadstat.read_sas7bdat(
            target, user_missing=True, disable_datetime_conversion=True
        )
    except (pyreadstat.ReadstatError, pyreadstat.PyreadstatError) as exc:
        # The reader's refusal of these bytes. Its text can name the path it was given, which
        # says nothing about the bytes, so the path is left out of the message.
        detail = " ".join(str(exc).replace(target, "<path>").split())
        raise InputDataError(
            f"the native file does not parse: {type(exc).__name__}"
            + (f": {detail}" if detail else "")
        ) from exc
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
    """Apply the one redaction rule: each value given becomes its token where it stands whole.

    The ``SODA_USER`` value becomes ``<SODA_USER>``, the session's home ``<ODA_HOME>``, the local
    work root ``<WORK_ROOT>`` and the local home ``<HOME>``. The three directories are replaced at
    path boundaries and the user value at word boundaries (:func:`_value_pattern`), so a home
    ``/home/example-user`` leaves ``/home/example-user2`` and ``/srv/home/example-user`` as they
    are. The text is read once, longer values first at each position, so a work root below the
    home keeps its own token and no token already written is read again. Empty and missing values
    are skipped, and so is a directory that is ``/`` alone, which would name every absolute path.
    """
    return _redact_values(
        text,
        (
            (user, REDACTION_TOKENS[0], False),
            (oda_home, REDACTION_TOKENS[1], True),
            (work_root, REDACTION_TOKENS[2], True),
            (home, REDACTION_TOKENS[3], True),
        ),
    )


def _redact_values(text: str, values: Iterable[tuple[str | None, str, bool]]) -> str:
    """:func:`redact` over any number of values per token: each ``(value, token, path)`` becomes
    ``token`` where ``value`` stands whole, at path boundaries when ``path`` is true and at word
    boundaries otherwise (:func:`_value_pattern`).

    The text is read once, longer values first at each position and, among values of one length,
    in the order given, so no token already written is read again. Empty and missing values are
    skipped, and so is a directory that is ``/`` alone, which would name every absolute path.
    """
    kept = sorted(
        dict.fromkeys(
            (value, token, path)
            for value, token, path in values
            if value and (not path or value.strip("/"))
        ),
        key=lambda item: len(item[0]),
        reverse=True,
    )
    if not kept:
        return text
    pattern = re.compile(
        "|".join(
            f"(?P<v{number}>{_value_pattern(value, path=path)})"
            for number, (value, _token, path) in enumerate(kept)
        )
    )
    tokens = {f"v{number}": token for number, (_value, token, _path) in enumerate(kept)}
    return pattern.sub(lambda match: tokens[match.lastgroup or ""], text)


#: The neighbours that continue a path segment (a letter, digit, ``_``, ``-`` or ``.``) and a
#: word (a letter or digit), as lookarounds: a redacted value counts only where none joins it.
_PATH_BEFORE = r"(?<![\w.\-])"
_PATH_AFTER = r"(?![\w\-])(?!\.[\w\-])"
_WORD_BEFORE = r"(?<![^\W_])"
_WORD_AFTER = r"(?![^\W_])"


def _value_pattern(value: str, *, path: bool) -> str:
    """The pattern of ``value`` where it stands whole in a text.

    A ``path`` counts where no path-segment character precedes it and none follows its last
    character when that is one; a ``.`` after it counts as continuing it only before another
    segment character, so a sentence may end at the path. Any other value counts unless a letter
    or digit joins it at an end that is itself a letter or digit, as :func:`_holds_token` reads a
    protected value.
    """
    escaped = re.escape(value)
    if path:
        after = _PATH_AFTER if re.fullmatch(r"[\w.\-]", value[-1]) else ""
        return f"{_PATH_BEFORE}{escaped}{after}"
    before = _WORD_BEFORE if value[0].isalnum() else ""
    after = _WORD_AFTER if value[-1].isalnum() else ""
    return f"{before}{escaped}{after}"


def _environment_redact(text: str, paths: RepoPaths | None = None) -> str:
    """Redact a message of this run for any output.

    A path below the checkout (``paths.repo_root``, as given and resolved) is printed relative to
    it and the checkout itself as ``.``, so a message reads the same from every checkout of a
    revision (AAP 0.4.5). The ``SODA_PASSWORD`` value, which must never occur, becomes
    ``<SODA_PASSWORD>`` wherever it stands whole, as the driver masks it. Then the rest of the one
    redaction rule (AAP 0.5.8) applies in a single pass, longer values first
    (:func:`_redact_values`): the ``SODA_USER`` value becomes ``<SODA_USER>``; a SAS OnDemand home
    (:data:`_ODA_HOME_PATH`) ``<ODA_HOME>``; the local work root ``$WPCT_ODA_WORK`` ``<WORK_ROOT>``;
    and the local home (``$HOME`` and ``~``) ``<HOME>``, each local directory as given and resolved
    (:func:`_directory_forms`). A message therefore reaches stdout, ``--json``, the report or
    stderr with the role tokens a run record and a committed artefact carry.
    """
    root = (RepoPaths.checkout() if paths is None else paths).repo_root
    forms = {str(root)}
    try:
        forms.add(str(Path(root).resolve()))
    except (OSError, RuntimeError):
        pass
    for form in sorted((form for form in forms if form.strip("/")), key=len, reverse=True):
        text = re.sub(
            rf"{_PATH_BEFORE}{re.escape(form)}(?:/(?=[\w.\-])|{_PATH_AFTER})",
            lambda match: "" if match.group().endswith("/") else ".",
            text,
        )
    password = os.environ.get("SODA_PASSWORD")
    if password:
        text = re.sub(_value_pattern(password, path=False), "<SODA_PASSWORD>", text)
    homes = _directory_forms(os.environ.get("HOME"), os.path.expanduser("~"))
    work_roots = _directory_forms(os.environ.get("WPCT_ODA_WORK"))
    local = {*homes, *work_roots}
    oda_homes = sorted({match.group() for match in _ODA_HOME_PATH.finditer(text)} - local)
    return _redact_values(
        text,
        (
            (os.environ.get("SODA_USER"), REDACTION_TOKENS[0], False),
            *((oda_home, REDACTION_TOKENS[1], True) for oda_home in oda_homes),
            *((work_root, REDACTION_TOKENS[2], True) for work_root in work_roots),
            *((home, REDACTION_TOKENS[3], True) for home in homes),
        ),
    )


#: A SAS OnDemand session's home, ``/home/u<digits>``, the form the service gives each account's
#: home folder. ``qualify`` opens no SAS session that could name it, so every absolute path of this
#: form that is not a local directory of the run takes ``<ODA_HOME>`` (:func:`_environment_redact`).
_ODA_HOME_PATH = re.compile(rf"{_PATH_BEFORE}/home/u[0-9]+{_PATH_AFTER}")


def _directory_forms(*values: str | None) -> tuple[str, ...]:
    """The absolute forms of the local directories ``values``, for redaction: each as given when
    it is absolute, trailing ``/`` removed, as made absolute and normalised
    (``os.path.abspath``) and as resolved (``os.path.realpath``). An unset or empty value has none,
    and ``/`` alone is never a form, as :func:`redact` skips it."""
    forms: dict[str, None] = {}
    for value in values:
        if not value:
            continue
        candidates = [value.rstrip("/")] if os.path.isabs(value) else []
        try:
            candidates.extend((os.path.abspath(value), os.path.realpath(value)))
        except (OSError, ValueError):
            # A value the platform cannot resolve, a NUL byte included, keeps its given form.
            pass
        for form in candidates:
            if form.strip("/"):
                forms.setdefault(form, None)
    return tuple(forms)


def protected_value_forms(value: str) -> frozenset[bytes]:
    """Every byte form ``value`` takes in a file, a record or an output, for the secret, identity
    and subject scans of qualify and the ODA driver alike.

    The forms are UTF-8 (the session's logs, listings and native files), Latin-1 where the value
    has one (the CSVs), the ASCII escape of a JSON string (the records, the manifest and the
    recomputation evidence are written with ``ensure_ascii``), and the UTF-8 JSON string of a
    writer without ``ensure_ascii``, which escapes only ``"``, ``\\`` and control characters. A
    value decoded from the environment with ``surrogateescape`` is also sought in the bytes it came
    from; a form the value cannot take is not sought, and an empty value has none.
    """
    if not value:
        return frozenset()
    forms = {json.dumps(value, ensure_ascii=True)[1:-1].encode("ascii")}
    unescaped = json.dumps(value, ensure_ascii=False)[1:-1]
    for text, codec in ((value, "utf-8"), (value, "latin-1"), (unescaped, "utf-8")):
        try:
            forms.add(text.encode(codec, "surrogateescape"))
        except UnicodeEncodeError:
            pass
    return frozenset(forms)


@dataclass(frozen=True)
class ProtectedValues:
    """The secret and subject values no output may show, each in every byte form it can take
    (:func:`protected_value_forms`); :meth:`held_by` is the one check every output boundary uses.

    ``secret_forms`` holds the Latin-1 view of each form of a secret value (the ``SODA_USER`` and
    ``SODA_PASSWORD`` values), ``subject_forms`` each form of a ``STUDYID`` or ``USUBJID`` value.
    """

    secret_forms: frozenset[str] = frozenset()
    subject_forms: frozenset[bytes] = frozenset()

    @classmethod
    def of(cls, secrets: Iterable[str] = (), subjects: Iterable[str] = ()) -> ProtectedValues:
        """The protection of the secret values ``secrets`` and the subject values ``subjects``,
        each in every byte form it can take (:func:`protected_value_forms`); an empty value
        protects nothing.

        The two domains are held apart because :meth:`held_by` matches them differently: a secret
        only where it stands as a whole token, a subject value wherever it stands, inside longer
        text included.
        """
        return cls(
            frozenset(
                form.decode("latin-1") for value in secrets for form in protected_value_forms(value)
            ),
            frozenset(form for value in subjects for form in protected_value_forms(value)),
        )

    def held_by(self, data: bytes | str) -> bool:
        """Whether ``data`` holds a protected value in any of its forms.

        Bytes are read as they are. A text is read as each byte form it can stand for: its UTF-8
        bytes (a ``surrogateescape`` character as the byte it stands for, any other lone surrogate
        as its three bytes), and its Latin-1 bytes where it has them, so the Latin-1 view of a
        UTF-8 file is read as the file's own bytes. A subject form counts wherever it stands; a
        secret form only where it stands as a whole token of the Latin-1 view
        (:func:`_holds_token`), as secrets are matched everywhere else.
        """
        if isinstance(data, str):
            try:
                candidates = [data.encode("utf-8", "surrogateescape")]
            except UnicodeEncodeError:
                candidates = [data.encode("utf-8", "surrogatepass")]
            try:
                candidates.append(data.encode("latin-1"))
            except UnicodeEncodeError:
                pass
        else:
            candidates = [bytes(data)]
        for candidate in candidates:
            if any(form in candidate for form in self.subject_forms):
                return True
            if self.secret_forms:
                view = candidate.decode("latin-1")
                if any(_holds_token(view, form) for form in self.secret_forms):
                    return True
        return False


def holds_protected_value(
    data: bytes | str, *, secrets: Iterable[str] = (), subjects: Iterable[str] = ()
) -> bool:
    """Whether ``data`` holds a value of ``secrets`` or ``subjects`` in any byte form
    (:meth:`ProtectedValues.held_by`)."""
    return ProtectedValues.of(secrets, subjects).held_by(data)


#: The bounds of :func:`consistent_substitution`: the most characters either text may hold, the
#: longest string a token may stand for (``PATH_MAX``: the tokens stand for a login and three
#: directories), and the most steps and characters one check may spend comparing and searching.
_SUBSTITUTION_MAX_TEXT = 1 << 26
_SUBSTITUTION_MAX_VALUE = 4096
_SUBSTITUTION_MAX_STEPS = 1 << 20
_SUBSTITUTION_MAX_CHARACTERS = 1 << 28

#: A line of a committed text that holds a token, as its pieces, literal text and tokens in turn
#: (literal, token, literal, ..., literal), beside the raw line it must match.
_SubstitutionLine = tuple[tuple[str, ...], str]


class _SubstitutionRefused(Exception):
    """A consistent-substitution check reached a bound of its work; the check answers no."""


class _SubstitutionWork:
    """The steps and characters a consistent-substitution check has left to spend."""

    def __init__(self) -> None:
        self.steps = _SUBSTITUTION_MAX_STEPS
        self.characters = _SUBSTITUTION_MAX_CHARACTERS

    def spend(self, characters: int) -> None:
        """Spend one step that compares or searches ``characters`` characters; once either
        budget is overdrawn the check is refused (:class:`_SubstitutionRefused`)."""
        self.steps -= 1
        self.characters -= characters
        if self.steps < 0 or self.characters < 0:
            raise _SubstitutionRefused


def consistent_substitution(committed: str, raw: str) -> bool:
    """Whether ``raw`` equals ``committed`` with each token replaced by one string throughout.

    Each token stands for one non-empty string without a line feed, used at every occurrence of
    that token, and the text around the tokens must match exactly; no secret value or digest is
    needed. The match is deterministic and bounded, so no pair of texts makes it search at length
    (CWE-1333). As no token's string holds a line feed, the line feeds of the two texts pair off
    in order: text without a token is compared whole, and each line holding a token only with its
    own raw line (:func:`_substitution_lines`). In those lines a bound token is compared as its
    string, and a free token is bound at its first occurrence to an end the fixed text after it
    allows (:func:`_bind_token`); lines with fewer adjacent tokens are matched first.

    The answer is False, as for any other mismatch and never by an exception, when a text holds
    more than ``_SUBSTITUTION_MAX_TEXT`` characters, when a token would stand for more than
    ``_SUBSTITUTION_MAX_VALUE`` characters, and when the check would take more than
    ``_SUBSTITUTION_MAX_STEPS`` steps (a token occurrence, a comparison, a search or an end tried)
    or, beyond reading each text once for its tokens and line feeds, compare and search more than
    ``_SUBSTITUTION_MAX_CHARACTERS`` characters.
    """
    if len(committed) > _SUBSTITUTION_MAX_TEXT or len(raw) > _SUBSTITUTION_MAX_TEXT:
        return False
    work = _SubstitutionWork()
    try:
        lines = _substitution_lines(committed, raw, work)
        if lines is None:
            return False
        lines.sort(key=lambda line: sum(not literal for literal in line[0][2:-1:2]))
        return _substitute(lines, 0, 0, 0, {}, work)
    except _SubstitutionRefused:
        return False


def _substitution_lines(
    committed: str, raw: str, work: _SubstitutionWork
) -> list[_SubstitutionLine] | None:
    """Each line of ``committed`` that holds a token, beside its raw line, in order; None when
    the text outside those lines differs or one of them cannot match (:func:`_cut_line`).

    The n-th line feed of ``raw`` stands for the n-th of ``committed``, so the text from the end
    of one line holding a token to the start of the next is compared whole, and each raw line
    runs from there to the next line feed.
    """
    lines: list[_SubstitutionLine] = []
    pieces: list[str] = []
    start = position = 0
    for match in _TOKEN_PATTERN.finditer(committed):
        work.spend(0)
        literal = committed[position : match.start()]
        if "\n" in literal:
            first, last = literal.index("\n"), literal.rindex("\n") + 1
            between = literal[:last]
            if pieces:
                pieces.append(literal[:first])
                line, start = _cut_line(pieces, raw, start, work)
                if line is None:
                    return None
                lines.append(line)
                between = literal[first:last]
            work.spend(len(between))
            if not raw.startswith(between, start):
                return None
            start += len(between)
            pieces = [literal[last:]]
        else:
            pieces.append(literal)
        pieces.append(match.group())
        position = match.end()
    rest = committed[position:]
    if not pieces:
        work.spend(len(rest))
        return [] if rest == raw else None
    first = rest.find("\n")
    pieces.append(rest if first < 0 else rest[:first])
    line, end = _cut_line(pieces, raw, start, work)
    rest = "" if first < 0 else rest[first:]
    work.spend(len(rest))
    if line is None or len(raw) - end != len(rest) or not raw.startswith(rest, end):
        return None
    lines.append(line)
    return lines


def _cut_line(
    pieces: list[str], raw: str, start: int, work: _SubstitutionWork
) -> tuple[_SubstitutionLine | None, int]:
    """The line of ``pieces`` beside its raw line, which runs from ``start`` to the next line
    feed or the end of ``raw``, and where that raw line ends.

    The line is None when it cannot match: its raw line is shorter than its literal text and one
    character per token, or does not start with its first literal or end with its last.
    """
    end = raw.find("\n", start)
    end = len(raw) if end < 0 else end
    text = raw[start:end]
    work.spend(len(text))
    literals = pieces[::2]
    if (
        len(text) < sum(map(len, literals)) + len(pieces) // 2
        or not text.startswith(literals[0])
        or not text.endswith(literals[-1])
    ):
        return None, end
    return (tuple(pieces), text), end


def _substitute(
    lines: Sequence[_SubstitutionLine],
    line: int,
    piece: int,
    offset: int,
    bound: dict[str, str],
    work: _SubstitutionWork,
) -> bool:
    """Whether ``lines`` match on from piece ``piece`` of line ``line``, at ``offset`` of its raw
    line: each token of ``bound`` stands for its string, and each other token for one string bound
    at its first occurrence (:func:`_bind_token`)."""
    while line < len(lines):
        pieces, text = lines[line]
        while piece < len(pieces):
            fixed = bound.get(pieces[piece]) if piece % 2 else pieces[piece]
            if fixed is None:
                return _bind_token(lines, line, piece, offset, bound, work)
            work.spend(len(fixed))
            if not text.startswith(fixed, offset):
                return False
            offset += len(fixed)
            piece += 1
        if offset != len(text):
            return False
        line, piece, offset = line + 1, 0, 0
    return True


def _bind_token(
    lines: Sequence[_SubstitutionLine],
    line: int,
    piece: int,
    offset: int,
    bound: dict[str, str],
    work: _SubstitutionWork,
) -> bool:
    """Whether a string for the free token at piece ``piece`` of line ``line``, from ``offset`` of
    its raw line, lets ``lines`` match (:func:`_substitute`).

    The string holds 1 to ``_SUBSTITUTION_MAX_VALUE`` characters and ends only where the fixed
    text after the token (literal text and bound tokens up to the next free token) can follow it:
    where that text ends the line when it runs to the line's end, else wherever it occurs with a
    character left for the next free token. Ends are tried shortest first. Each call binds one
    more token, so the calls nest no deeper than there are tokens.
    """
    pieces, text = lines[line]
    index = piece + 1
    anchor: list[str] = []
    while index < len(pieces):
        fixed = bound.get(pieces[index]) if index % 2 else pieces[index]
        if fixed is None:
            break
        work.spend(0)
        anchor.append(fixed)
        index += 1
    follow = "".join(anchor)
    ends: Iterable[int]
    if index == len(pieces):
        end = len(text) - len(follow)
        ends = (end,) if offset < end <= offset + _SUBSTITUTION_MAX_VALUE else ()
    else:
        last = min(offset + _SUBSTITUTION_MAX_VALUE, len(text) - len(follow) - 1)
        ends = _anchored_ends(text, follow, offset + 1, last, work)
    token = pieces[piece]
    for end in ends:
        work.spend(end - offset)
        bound[token] = text[offset:end]
        if _substitute(lines, line, piece + 1, end, bound, work):
            return True
        del bound[token]
    return False


def _anchored_ends(
    text: str, follow: str, first: int, last: int, work: _SubstitutionWork
) -> Iterator[int]:
    """The positions of ``text`` from ``first`` to ``last`` at which ``follow`` occurs, in order;
    every one of them when ``follow`` is empty."""
    if not follow:
        yield from range(first, last + 1)
        return
    while first <= last:
        found = text.find(follow, first, last + len(follow))
        work.spend((last if found < 0 else found) - first + len(follow))
        if found < 0:
            return
        yield found
        first = found + 1


# --- Unified diffs: staged copies, launcher settings and instrumentation (AAP 0.5.3, 0.5.8) ------

_HUNK_HEADER = re.compile(r"^@@ -(\d+)(?:,(\d+))? \+(\d+)(?:,(\d+))? @@")


@dataclass(frozen=True)
class _Hunk:
    old_start: int
    old_count: int
    new_start: int
    new_count: int
    removed: tuple[str, ...]
    added: tuple[str, ...]

    @property
    def header(self) -> str:
        """The hunk's range line as a unified diff writes it, for example ``@@ -177 +177 @@``."""

        def side(start: int, count: int) -> str:
            return str(start) if count == 1 else f"{start},{count}"

        return (
            f"@@ -{side(self.old_start, self.old_count)} "
            f"+{side(self.new_start, self.new_count)} @@"
        )


def unified_diff(old: str, new: str, old_name: str, new_name: str) -> str:
    """The zero-context unified diff of two texts, every line ending in LF.

    The driver writes with it the staged and control staged diffs, from the original program to
    each copy, and, through :func:`launcher_settings_diff`, the launcher settings diff, which
    :func:`settings_copy_problems` recomputes with it, in the driver and at admission, so the raw
    diff and the recomputation can agree byte for byte. The launcher instrumentation diff is git's,
    from :func:`revision_diff`, in the driver and at admission (:func:`_instrumentation_baseline`).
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
            current = {
                "old_start": int(header[1]),
                "old_count": 1 if header[2] is None else int(header[2]),
                "new_start": int(header[3]),
                "new_count": 1 if header[4] is None else int(header[4]),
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
        if len(hunk.removed) != hunk.old_count or len(hunk.added) != hunk.new_count:
            problems.append(
                f"the hunk {hunk.header} removes or adds another number of lines than it states"
            )
    return hunks, problems


#: Lines 85 and 126 as the launcher's writer and the control copy replace them; the group is the
#: attempt folder, which both lines must name alike.
_LINE_85 = re.compile(r"^%util_access_test_data\(advs, local=(\S+)/repo/data/adam/cdisc/\) ;$")
_LINE_126 = {
    "control": re.compile(r"^%let outputs_folder = (\S+)/control/pdf;$"),
    "baseline": re.compile(r"^%let outputs_folder = (\S+)/work/pdf;$"),
    "instrumented": re.compile(r"^%let outputs_folder = (\S+)/work/pdf;$"),
}
_ANCHOR_TEXT = {85: "%util_access_test_data(advs, local=)", 126: "%let outputs_folder = ;"}


def _capture_append(
    name: str, base: str, source: str, extra: Sequence[str] = ()
) -> tuple[str, ...]:
    """One capture append as the launcher's writer emits it: ``source`` with the stratum columns
    (and ``extra`` assignments) as ``work._wpct_<name>``, appended to ``wpctcap.<base>``."""
    length = "length PARAMCD $8 ATPTN 8"
    if extra:
        length += " WPCT_WHERE WPCT_CLASS WPCT_MODEL $200"
    return (
        f"data work._wpct_{name};",
        f"{length};",
        'PARAMCD = "&&paramcd_val&pdx";',
        "ATPTN = &&atptn_val&tdx;",
        *extra,
        f"set {source};",
        "run;",
        f"%wpct_append(base=wpctcap.{base}, data=work._wpct_{name}, rc=&syserr)",
    )


_LEGACY_APPEND_C = _capture_append("pe", "parameter_estimates", "&css_pval_ds")
_LEGACY_APPEND_D = _capture_append("stats", "css_stats", "css_stats")
#: The permitted insertions of each copy kind (AAP 0.5.3): anchor line of the original program to
#: the lines inserted after it, in order and without leading or trailing blanks, as the launcher's
#: staged-copy writer emits them. The control copy inserts nothing. The baseline launcher, as
#: committed at build base, appends ParameterEstimates after line 280 (c) and css_stats after
#: line 308 (d). The instrumentation exception adds (e) after line 262 and (f) after line 274,
#: extends (c) with the five ODS tables and the GLM input, and extends (d) with summary_sums.
_PERMITTED_INSERTS: Mapping[str, Mapping[int, tuple[str, ...]]] = MappingProxyType(
    {
        "control": MappingProxyType({}),
        "baseline": MappingProxyType({280: _LEGACY_APPEND_C, 308: _LEGACY_APPEND_D}),
        "instrumented": MappingProxyType(
            {
                262: ("output out=work._wpct_sums sum=sum css=css uss=uss;",),
                274: (
                    (
                        "ods output overallanova=work._wpct_oa fitstatistics=work._wpct_fs "
                        "modelanova=work._wpct_ma classlevels=work._wpct_cl nobs=work._wpct_nobs;"
                    ),
                ),
                280: (
                    *_LEGACY_APPEND_C,
                    *_capture_append("oa", "glm_overallanova", "work._wpct_oa"),
                    *_capture_append("fs", "glm_fitstatistics", "work._wpct_fs"),
                    *_capture_append("ma", "glm_modelanova", "work._wpct_ma"),
                    *_capture_append("cl", "glm_classlevels", "work._wpct_cl"),
                    *_capture_append(
                        "nobs",
                        "glm_nobs",
                        "work._wpct_nobs",
                        (
                            'WPCT_WHERE = "&endpoint_definition";',
                            'WPCT_CLASS = "&tn_var (ref=""&ref_trtn"")";',
                            'WPCT_MODEL = "&c_var = &b_var &tn_var / solution";',
                        ),
                    ),
                    "data wpctcap.glm_input_&&paramcd_val&pdx.._&&atptn_val&tdx;",
                    "set css_nexttimept;",
                    "_WPCT_SEQ = _n_;",
                    "run;",
                ),
                308: (
                    *_LEGACY_APPEND_D,
                    *_capture_append("sums", "summary_sums", "work._wpct_sums"),
                ),
            }
        ),
    }
)
_RESERVED_NAME = re.compile(r"^(?:work\._wpct_[\w&.]*|wpctcap\.[\w&.]+)$", re.IGNORECASE)
#: The statements of a capture DATA step that write no data set: LENGTH, SET of one data set, RUN,
#: and the assignment of a stratum or WPCT column from a quoted literal, a macro reference or _N_.
_STEP_STATEMENT = re.compile(
    r"length(?: [A-Za-z_]\w*)+ \$?\d+\.?(?:(?: [A-Za-z_]\w*)+ \$?\d+\.?)*"
    r"|set [\w&.]+"
    r"|run"
    r'|(?:PARAMCD|ATPTN|WPCT_\w+|_WPCT_\w+) ?= ?(?:"(?:[^"]|"")*"|&[\w&.]+|_n_)',
    re.IGNORECASE,
)


def _statement_problems(statement: str) -> list[str]:
    """Why one inserted statement is not a statement that only observes, or ``[]``.

    Only these forms are recognized, matched whole and ignoring case and runs of blanks: a DATA
    statement, the ``OUTPUT OUT=`` of PROC SUMMARY, ``ODS OUTPUT`` and ``%wpct_append(base=,
    data=, rc=&syserr)``, every data set they name being a ``work._wpct_*`` or ``wpctcap.*`` name;
    and the step statements of :data:`_STEP_STATEMENT`. Any other statement, a step, a setting,
    another macro call or a function call among them, is refused.
    """
    text = " ".join(statement.split())
    if not text:
        return []
    targets: list[str] | None = None
    data_statement = re.fullmatch(r"data((?: [\w&.]+)+)", text, re.IGNORECASE)
    output = re.fullmatch(r"output out ?= ?([\w&.]+)(?: \w+ ?= ?\w+)+", text, re.IGNORECASE)
    append = re.fullmatch(
        r"%wpct_append\(base=([\w&.]+), data=([\w&.]+), rc=&syserr\)", text, re.IGNORECASE
    )
    if data_statement:
        targets = data_statement[1].split()
    elif output:
        targets = [output[1]]
    elif re.fullmatch(r"ods output(?: \w+ ?= ?[\w&.]+)+", text, re.IGNORECASE):
        targets = re.findall(r"= ?([\w&.]+)", text)
    elif append:
        targets = [append[1], append[2]]
    elif _STEP_STATEMENT.fullmatch(text):
        targets = []
    if targets is None:
        return ["an inserted statement is not one of the capture statements that only observe"]
    if any(not _RESERVED_NAME.match(target) for target in targets):
        return ["an inserted statement writes a name outside work._wpct_* and wpctcap.*"]
    return []


def check_staged_diff(diff: str, mode: str) -> tuple[str, ...]:
    """Check that a staged copy holds exactly the permitted anchored edits (AAP 0.5.3).

    The diff runs from the original program, trailing carriage returns removed, to the copy.
    Every mode replaces lines 85 and 126, each by one line in the launcher's form and both naming
    one attempt folder: ``mode="control"`` writes the box plots to ``<attempt>/control/pdf`` and
    inserts nothing; ``"baseline"`` and ``"instrumented"`` write them to ``<attempt>/work/pdf``
    and insert, after each anchor of :data:`_PERMITTED_INSERTS` for the mode and nowhere else,
    exactly that anchor's lines in order, compared without leading and trailing blanks. Every
    inserted statement must also be one :func:`_statement_problems` recognizes. Any other hunk,
    and any omitted, changed or additional line, is a problem naming its hunk; an empty result
    passes.
    """
    permitted = _PERMITTED_INSERTS.get(mode)
    if permitted is None:
        raise ValueError(f"mode must be one of {', '.join(_PERMITTED_INSERTS)}, got {mode!r}")
    hunks, problems = _hunks(diff)
    replaced: dict[int, _Hunk] = {}
    inserted: dict[int, _Hunk] = {}
    for hunk in hunks:
        if hunk.old_count == 1 and hunk.old_start in _ANCHOR_TEXT:
            slot = replaced
        elif hunk.old_count == 0 and hunk.old_start in permitted:
            slot = inserted
        else:
            problems.append(f"the {mode} copy changes lines it may not change: {hunk.header}")
            continue
        if hunk.old_start in slot:
            problems.append(f"the {mode} copy changes line {hunk.old_start} twice: {hunk.header}")
        slot[hunk.old_start] = hunk
    folders = set()
    for line_number, pattern in ((85, _LINE_85), (126, _LINE_126[mode])):
        hunk = replaced.get(line_number)
        if hunk is None:
            problems.append(f"the {mode} copy does not replace line {line_number}")
            continue
        old = hunk.removed[0].strip() if hunk.removed else ""
        new = pattern.match(hunk.added[0].strip()) if len(hunk.added) == 1 else None
        if not old.startswith(_ANCHOR_TEXT[line_number]) or new is None:
            problems.append(f"line {line_number} is not replaced in the {mode} form")
        else:
            folders.add(new[1])
    if len(folders) > 1:
        problems.append(f"lines 85 and 126 of the {mode} copy name different attempt folders")
    for anchor, expected in permitted.items():
        hunk = inserted.get(anchor)
        if hunk is None:
            problems.append(f"the {mode} copy has no insertion after line {anchor}")
            continue
        lines = tuple(line.strip() for line in hunk.added)
        if lines != expected:
            first = next(
                (n for n, pair in enumerate(zip(lines, expected), 1) if pair[0] != pair[1]),
                min(len(lines), len(expected)) + 1,
            )
            problems.append(
                f"the insertion after line {anchor} ({hunk.header}) is not the permitted {mode} "
                f"insert: {count_phrase(len(lines), 'line')} where "
                f"{count_phrase(len(expected), 'is permitted', 'are permitted')}, the first "
                f"difference at its line {first}"
            )
    for hunk in hunks:
        if hunk.old_count == 1 and hunk.old_start in _ANCHOR_TEXT:
            continue
        for line in hunk.added:
            for statement in line.split(";"):
                for problem in _statement_problems(statement):
                    if problem not in problems:
                        problems.append(problem)
    return tuple(problems)


_SETTINGS_START = "USER SETTINGS: the only block to edit"
_SETTINGS_END = "end of USER SETTINGS"
#: One ``%let`` line of the settings block: its text up to the value, the setting's name, the
#: value, and the rest of the line from the blanks before the semicolon, comment included.
_SETTING_PARTS = re.compile(r"(%let (wpct_\w+)\s*=\s*)(.*?)(\s*;.*)", re.DOTALL)
#: The settings the settings copy fills (AAP 0.5.2); every other line keeps its committed bytes.
_FILLED_SETTINGS = ("wpct_repo", "wpct_workdir", "wpct_numfmt")
#: The numeric CSV format the settings copy sets (AAP 0.4.4).
_SETTINGS_NUMFMT = "BEST16."


def settings_copy_problems(
    committed: bytes,
    uploaded: bytes,
    raw_diff: bytes,
    numfmt: str,
    *,
    attempt: str | None = None,
) -> list[str]:
    """Check the settings-filled launcher against the committed one (AAP 0.5.2, 0.5.8).

    The diff recomputed from the two must equal ``raw_diff`` byte for byte. The settings block
    runs from the rule above its ``USER SETTINGS`` heading to the rule below its closing line
    (lines 173-185 of the committed launcher). Every hunk must lie inside it and replace setting
    lines one for one, each keeping its text up to the value and from the semicolon on. The copy
    fills exactly ``wpct_repo`` with ``<attempt>/repo`` and ``wpct_workdir`` with
    ``<attempt>/work`` under one absolute attempt folder, named ``attempt`` when that is given,
    and ``wpct_numfmt`` with ``BEST16.``, which ``numfmt`` must also name. Every other line,
    ``wpct_csvdir`` and ``wpct_encoding`` included, keeps its committed bytes. A problem about a
    hunk names its range; an empty result passes.
    """
    problems = []
    recomputed = launcher_settings_diff(committed, uploaded)
    if recomputed != raw_diff:
        problems.append("the recomputed launcher settings diff differs from the raw settings diff")
    lines = committed.decode("latin-1").split("\n")
    start = next((n for n, line in enumerate(lines, 1) if _SETTINGS_START in line), None)
    end = next((n for n, line in enumerate(lines, 1) if _SETTINGS_END in line), None)
    if start is None or end is None or end <= start:
        return [*problems, "the committed launcher has no settings block"]
    first, last = start - 1, end + 1
    hunks, parse_problems = _hunks(recomputed.decode("latin-1"))
    problems.extend(parse_problems)
    values: dict[str, list[str]] = {name: [] for name in _FILLED_SETTINGS}
    for hunk in hunks:
        bottom = hunk.old_start + max(hunk.old_count, 1) - 1
        if hunk.old_start < first or bottom > last:
            problems.append(
                f"the launcher settings hunk {hunk.header} lies outside lines {first}-{last}, "
                "the settings block"
            )
            continue
        if not hunk.removed or len(hunk.removed) != len(hunk.added):
            problems.append(
                f"the launcher settings hunk {hunk.header} deletes or adds lines; the settings "
                "copy only fills values"
            )
            continue
        for old, new in zip(hunk.removed, hunk.added, strict=True):
            before, after = _SETTING_PARTS.fullmatch(old), _SETTING_PARTS.fullmatch(new)
            if before is None or after is None or before[2] != after[2] or after[2] not in values:
                problems.append(
                    f"the launcher settings hunk {hunk.header} changes a line other than "
                    "wpct_repo, wpct_workdir and wpct_numfmt"
                )
                break
            if (before[1], before[4]) != (after[1], after[4]):
                problems.append(
                    f"the launcher settings hunk {hunk.header} changes the {after[2]} line "
                    "beyond its value"
                )
                break
            values[after[2]].append(after[3])
    for name, filled in values.items():
        if len(filled) != 1:
            problems.append(f"the settings copy fills {name} {len(filled)} times, not once")
    if len(values["wpct_numfmt"]) == 1:
        if values["wpct_numfmt"][0] != _SETTINGS_NUMFMT:
            problems.append(f"the settings copy's wpct_numfmt is not {_SETTINGS_NUMFMT}")
        if values["wpct_numfmt"][0] != numfmt:
            problems.append("the settings copy's wpct_numfmt differs from the manifest's")
    if len(values["wpct_repo"]) == 1 and len(values["wpct_workdir"]) == 1:
        folder = re.fullmatch(r"([/<]\S*)/repo", values["wpct_repo"][0])
        if folder is None:
            problems.append(
                "the settings copy's wpct_repo is not <attempt>/repo under an absolute attempt "
                "folder"
            )
        elif values["wpct_workdir"][0] != f"{folder[1]}/work":
            problems.append(
                "the settings copy's wpct_workdir is not <attempt>/work beside its wpct_repo"
            )
        elif attempt is not None and folder[1].rsplit("/", 1)[-1] != attempt:
            problems.append("the settings copy's attempt folder is not named after the attempt")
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


_LAUNCHER_DIFF_HEADER = re.compile(
    rf"diff --git a/{re.escape(_LAUNCHER_RELATIVE)} b/{re.escape(_LAUNCHER_RELATIVE)}"
    r"|index [0-9a-f]+\.\.[0-9a-f]+(?: [0-7]{6})?"
    rf"|--- a/{re.escape(_LAUNCHER_RELATIVE)}"
    rf"|\+\+\+ b/{re.escape(_LAUNCHER_RELATIVE)}"
)


def _instrumentation_problems(launcher: bytes, raw_diff: bytes, runbook: bytes) -> list[str]:
    """Bind the launcher instrumentation diff to the capture revision, then to RUNBOOK §11.

    ``launcher`` is the committed launcher at ``run.git_sha_tested`` and ``runbook`` the RUNBOOK
    of that revision. The diff, as ``git diff -U0`` writes it from the baseline revision to the
    capture revision, may carry only the launcher's file headers before its first hunk. Taken in
    order, its hunks must apply to the capture revision's launcher: each hunk's old position
    follows from its new one and the hunks before it, and its added lines are that launcher's
    lines at the position its header gives. The baseline launcher the diff starts from is thereby
    recomputed from the capture revision, so a diff that merely repeats RUNBOOK text, or runs to
    another launcher, fails. Its hunks must then equal the RUNBOOK section 11 hunks. A problem
    about a hunk names its range; an empty result passes.
    """
    text = raw_diff.decode("latin-1")
    lines = text.split("\n")
    body = next((n for n, line in enumerate(lines) if line.startswith("@@")), len(lines))
    problems = []
    if any(line and not _LAUNCHER_DIFF_HEADER.fullmatch(line) for line in lines[:body]):
        problems.append(
            "the launcher instrumentation diff has a file header that does not name the launcher"
        )
    hunks, parse_problems = _hunks("\n".join(lines[body:]))
    problems.extend(f"the launcher instrumentation diff: {problem}" for problem in parse_problems)
    capture = launcher.decode("latin-1").split("\n")
    offset = applied = 0
    for hunk in hunks:
        old_before = hunk.old_start - (1 if hunk.old_count else 0)
        new_before = hunk.new_start - (1 if hunk.new_count else 0)
        if (
            old_before < applied
            or new_before - old_before != offset
            or new_before + hunk.new_count > len(capture)
            or tuple(capture[new_before : new_before + hunk.new_count]) != hunk.added
        ):
            problems.append(
                f"the launcher instrumentation diff hunk {hunk.header} does not run to the "
                "launcher of run.git_sha_tested"
            )
        offset += hunk.new_count - hunk.old_count
        applied = old_before + hunk.old_count
    if _hunk_text(text) != _runbook_hunks(runbook.decode("latin-1")):
        problems.append("the launcher instrumentation diff differs from the RUNBOOK section 11 hunks")
    return problems


def _launcher_old_side(launcher: bytes, raw_diff: bytes) -> bytes | None:
    """The launcher the instrumentation diff starts from: ``raw_diff`` reverse-applied to
    ``launcher``, the launcher at ``run.git_sha_tested``, byte for byte (Latin-1 text).

    Taken in order, each hunk's added lines must be the launcher's lines at the new position its
    header gives, its old position must follow from that position and the hunks before it, and
    the hunks must not overlap; its added lines are then replaced by its removed lines, and every
    other line is kept with its line ending. A ``\\ No newline at end of file`` marker after a
    removed line leaves that line, which must be the old launcher's last, without its newline.
    None when the diff is not a well-formed zero-context diff or its hunks do not apply.
    """
    lines = raw_diff.decode("latin-1").split("\n")
    body = next((n for n, line in enumerate(lines) if line.startswith("@@")), len(lines))
    hunks, problems = _hunks("\n".join(lines[body:]))
    if problems:
        return None
    # The hunks whose old side ends without a newline: a marker line right after a removed line.
    unterminated: set[int] = set()
    number, previous = -1, ""
    for line in lines[body:]:
        if _HUNK_HEADER.match(line):
            number += 1
        elif line.startswith("\\") and previous.startswith("-"):
            unterminated.add(number)
        previous = line
    parts = launcher.decode("latin-1").split("\n")
    records = [f"{part}\n" for part in parts[:-1]]
    if parts[-1]:
        records.append(parts[-1])
    old: list[str] = []
    position = offset = 0
    for number, hunk in enumerate(hunks):
        start = hunk.new_start - (1 if hunk.new_count else 0)
        end = start + hunk.new_count
        old_start = hunk.old_start - (1 if hunk.old_count else 0)
        if (
            start < position
            or end > len(records)
            or start - old_start != offset
            or tuple(record.removesuffix("\n") for record in records[start:end]) != hunk.added
        ):
            return None
        removed = [f"{line}\n" for line in hunk.removed]
        if number in unterminated:
            if not removed or number != len(hunks) - 1 or end != len(records):
                return None
            removed[-1] = removed[-1][:-1]
        old.extend(records[position:start])
        old.extend(removed)
        position = end
        offset += hunk.new_count - hunk.old_count
    old.extend(records[position:])
    return "".join(old).encode("latin-1")


def _git_blob_id(data: bytes, object_id: str) -> str:
    """The object id git gives ``data`` as a blob, in the object format of ``object_id``: SHA-1
    for a 40-digit id, SHA-256 for a 64-digit one."""
    algorithm = "sha1" if len(object_id) == 40 else "sha256"
    return hashlib.new(algorithm, b"blob %d\0" % len(data) + data).hexdigest()


#: One entry of ``git log --raw --no-abbrev``: source and destination modes and blobs, then the
#: status letter (with its score, if any), a tab and the path.
_RAW_ENTRY = re.compile(
    r":([0-7]{6}) ([0-7]{6}) ([0-9a-f]{40}|[0-9a-f]{64}) ([0-9a-f]{40}|[0-9a-f]{64}) "
    r"[A-Z][0-9]*\t(.*)"
)
_FILE_MODES = ("100644", "100755")


def _instrumentation_baseline(
    tested: str, old_side: bytes, raw_diff: bytes, repo_root: str | os.PathLike[str] | None
) -> tuple[str | None, list[str]]:
    """The baseline revision of the launcher instrumentation diff, and the problems binding it.

    The candidates are the commits at or before ``tested`` that set the launcher to the blob of
    ``old_side``, most recent first, from ``git log --raw --full-history --diff-merges=separate
    <tested> -- <launcher>``, which walks every ancestor, side branches behind a merge included,
    and lists each commit that sets the launcher, a merge once per parent, with the blob and mode
    it sets; both options are explicit, so no history simplification or ``log.diffMerges``
    setting narrows the search or changes its format. For the most recent candidate of each file
    mode, git recomputes the launcher diff from it to ``tested`` (:func:`revision_diff`); the first
    that equals ``raw_diff`` byte for byte is the baseline revision. Every candidate holds the
    same blob, so any of them gives the same hunks.
    """
    listing = _git_run(
        [
            "log",
            "--no-color",
            "--no-show-signature",
            "--no-follow",
            "--format=%H",
            "--raw",
            "--no-abbrev",
            "--no-renames",
            "--full-history",
            "--diff-merges=separate",
            tested,
            "--",
            _LAUNCHER_RELATIVE,
        ],
        repo_root,
    )
    if not listing.ok:
        return None, [
            f"git cannot list the launcher's revisions up to run.git_sha_tested: {listing.cause}"
        ]
    wanted = _git_blob_id(old_side, tested)
    candidates: dict[str, str] = {}
    commit = None
    for line in listing.stdout.decode("latin-1").split("\n"):
        if _OBJECT_ID.fullmatch(line):
            commit = line
            continue
        entry = _RAW_ENTRY.fullmatch(line)
        if (
            commit is not None
            and entry is not None
            and entry[5] == _LAUNCHER_RELATIVE
            and entry[4] == wanted
            and entry[2] in _FILE_MODES
        ):
            candidates.setdefault(entry[2], commit)
    if not candidates:
        return None, [
            "no ancestor of run.git_sha_tested has the launcher the instrumentation diff starts from"
        ]
    for candidate in candidates.values():
        recomputed = revision_diff(candidate, tested, _LAUNCHER_RELATIVE, repo_root)
        if recomputed is None or not recomputed.ok:
            cause = "a revision is not a full object id" if recomputed is None else recomputed.cause
            return None, [
                (
                    "git cannot diff the launcher from the baseline revision to "
                    f"run.git_sha_tested: {cause}"
                )
            ]
        if recomputed.stdout == raw_diff:
            return candidate, []
    return None, [
        (
            "the launcher instrumentation diff differs from the diff git computes from its "
            "baseline revision to run.git_sha_tested"
        )
    ]


def bind_instrumentation_diff(
    tested: str,
    launcher: bytes,
    raw_diff: bytes,
    runbook: bytes,
    repo_root: str | os.PathLike[str] | None = None,
) -> tuple[str | None, list[str]]:
    """Bind the launcher instrumentation diff to its baseline and capture revisions and to RUNBOOK
    section 11 (AAP 0.5.5, 0.5.8); the baseline revision found, and the problems.

    ``tested`` is the capture revision, ``run.git_sha_tested``, as a full object id; ``launcher``
    and ``runbook`` are the launcher and the RUNBOOK at that revision. The diff must pass
    :func:`_instrumentation_problems`. The launcher it starts from is recomputed by reverse-applying
    it to ``launcher``; the baseline revision is a commit at or before ``tested`` whose launcher is
    that file, and the diff git computes from it to ``tested`` must equal ``raw_diff`` byte for
    byte (:func:`_instrumentation_baseline`). So the removed lines are bound to a revision the
    capture descends from, as the hunks are bound to RUNBOOK section 11. Git runs through the
    shared interface of :func:`_git_run`, and a git that fails or gives no answer is named. The
    driver applies this before its first upload and admission applies it again; an empty problem
    list passes.
    """
    problems = _instrumentation_problems(launcher, raw_diff, runbook)
    if not isinstance(tested, str) or not _OBJECT_ID.fullmatch(tested):
        return None, [*problems, "run.git_sha_tested is not a full object id"]
    old_side = _launcher_old_side(launcher, raw_diff)
    if old_side is None:
        if not problems:
            problems.append(
                "the launcher instrumentation diff cannot be reverse-applied to the launcher of "
                "run.git_sha_tested"
            )
        return None, problems
    baseline, binding = _instrumentation_baseline(tested, old_side, raw_diff, repo_root)
    return baseline, [*problems, *binding]


# --- The manifest (AAP 0.5.8) ---------------------------------------------------------------------

_SHA256 = re.compile(r"[0-9a-f]{64}")
_UTC_TIME = re.compile(
    r"([0-9]{4})-([0-9]{2})-([0-9]{2})T([0-9]{2}):([0-9]{2}):([0-9]{2})(?:\.([0-9]+))?Z"
)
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
#: The pin files below ``RepoPaths.project_dir`` whose names ``python.dependencies`` records (AAP
#: 0.3.1): the project's pins, then the SAS-side tooling pin, counted where the checkout has it.
_PIN_FILES = ("requirements.txt", "reference/sas_capture/requirements-sas.txt")
#: The one range a pin may give: the first-install line of requirements-sas.txt, which a probe that
#: opened a session rewrites as the exact pin of the verified saspy (AAP 0.3.1, K11).
_FIRST_INSTALL_RANGE = ">=5.0,<6"
#: The package whose ``python.dependencies`` version ``sas.options.saspy_version`` restates.
_SASPY = "saspy"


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
        # An unknown key is unvalidated document text, so only the number of them is reported.
        unknown = sum(1 for key in value if key not in keys and key not in optional)
        if missing:
            self.problems.append(f"{where} lacks {', '.join(missing)}")
        if unknown:
            self.problems.append(f"{where} has {count_phrase(unknown, 'unknown key')}")
        return not missing and not unknown

    def members(
        self, value: object, where: str, keys: Sequence[str], optional: Sequence[str] = ()
    ) -> dict[str, Any]:
        """The schema keys the object ``value`` holds, in schema order, once :meth:`object` has
        recorded its key-set problems; nothing when ``value`` is not an object.

        A missing or unknown key does not hide the values of the keys that are present: the caller
        checks each one, so every fault of the document is reported together (AAP 0.6.4).
        """
        self.object(value, where, keys, optional)
        if not isinstance(value, dict):
            return {}
        return {key: value[key] for key in (*keys, *optional) if key in value}

    def text(self, value: object, where: str, pattern: re.Pattern[str] | None = None) -> bool:
        if not isinstance(value, str) or (pattern is not None and not pattern.fullmatch(value)):
            self.problems.append(f"{where} is not a {'valid ' if pattern else ''}string")
            return False
        return True

    def integer(
        self, value: object, where: str, minimum: int | None = 0, maximum: int | None = None
    ) -> bool:
        if (
            isinstance(value, bool)
            or not isinstance(value, int)
            or (minimum is not None and value < minimum)
            or (maximum is not None and value > maximum)
        ):
            if minimum is not None and maximum is not None:
                bound = f" from {minimum} to {maximum}"
            elif minimum is not None:
                bound = f" of at least {minimum}"
            elif maximum is not None:
                bound = f" of at most {maximum}"
            else:
                bound = ""
            self.problems.append(f"{where} is not an integer{bound}")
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
    """Parse UTF-8 JSON, refusing repeated keys, non-finite numbers and over-long integers.

    A non-finite number is a ``NaN``, ``Infinity`` or ``-Infinity`` token, or a number such as
    ``1e999`` that overflows a float. An over-long integer has more digits than the interpreter
    converts (``sys.get_int_max_str_digits``, 4,300 by default). The refusal of an overflowing
    number or an over-long integer repeats neither its digits nor the interpreter's message.
    """

    def refuse(constant: str) -> float:
        raise ValueError(f"holds the non-finite number {constant}")

    def finite(text: str) -> float:
        value = float(text)
        if not math.isfinite(value):
            raise ValueError("holds a number beyond the finite float range")
        return value

    def whole(text: str) -> int:
        try:
            return int(text)
        except ValueError:
            # JSON's integer grammar leaves the digit limit as int()'s only refusal.
            raise ValueError("holds an integer too long to read") from None

    return json.loads(
        data.decode("utf-8"),
        object_pairs_hook=_reject_duplicates,
        parse_constant=refuse,
        parse_float=finite,
        parse_int=whole,
    )


def utc_instant(value: object) -> tuple[datetime.datetime, str] | None:
    """The instant an ISO 8601 UTC timestamp ``YYYY-MM-DDTHH:MM:SS[.fraction]Z`` names.

    The result orders as the instants do: the whole second, then the fraction's digits without
    trailing zeros, which compare as text exactly as the fractions compare as numbers. ``None``
    for any other value, and for a date or time that does not exist (month 13, 24:00, 30 February).
    """
    match = _UTC_TIME.fullmatch(value) if isinstance(value, str) else None
    if match is None:
        return None
    try:
        second = datetime.datetime(*(int(part) for part in match.groups()[:6]))
    except ValueError:
        return None
    return second, (match.group(7) or "").rstrip("0")


class RequirementPin(NamedTuple):
    """One pin of the checkout's pin files, as :func:`requirement_pins` reads it (AAP 0.3.1).

    ``name`` is the package as its line writes it, ``source`` the repository-relative pin file,
    and ``specifier`` the line's normalised version specifier: ``==<version>``, or the
    first-install range ``>=5.0,<6``, which normalises to ``<6,>=5.0``.
    """

    name: str
    source: str
    specifier: str

    def admits(self, version: str) -> bool:
        """Whether ``version`` meets the pin: the pinned version character for character, or a
        version inside the first-install range."""
        if self.specifier.startswith("=="):
            return self.specifier == f"=={version}"
        from packaging.specifiers import SpecifierSet

        return SpecifierSet(self.specifier).contains(version, prereleases=True)


def requirement_pins(paths: RepoPaths | None = None) -> tuple[RequirementPin, ...]:
    """Every pin of the checkout's pin files, in file and line order (AAP 0.3.1).

    The files are ``python/wpct/requirements.txt`` and, where the checkout has it,
    ``python/wpct/reference/sas_capture/requirements-sas.txt``, read below ``paths`` (the checkout
    by default) through the no-follow descriptor walk. Text after ``#`` and blank lines are
    skipped; every other line must be a PEP 508 requirement whose specifier is one exact version,
    ``name==<version>``, or requirements-sas.txt's first-install line ``saspy>=5.0,<6``, and no
    package may be pinned twice. Admission holds the manifest's ``python.dependencies`` to these pins
    (:func:`validate_manifest`), and the ODA driver holds the installed versions to them.

    Raises:
        InputDataError: A pin file is not UTF-8 text, holds a line that is no such pin or pins a
            package twice, or is a link, a special file or a file with more than one hard link.
        FileNotFoundError: ``requirements.txt`` does not exist.
        OSError: A pin file cannot be read.
    """
    from packaging.requirements import InvalidRequirement, Requirement
    from packaging.specifiers import SpecifierSet
    from packaging.utils import canonicalize_name

    paths = RepoPaths.checkout() if paths is None else paths
    first_install = str(SpecifierSet(_FIRST_INSTALL_RANGE))
    pins: list[RequirementPin] = []
    problems: list[str] = []
    for position, name in enumerate(_PIN_FILES):
        relative = (paths.project_dir / name).relative_to(paths.repo_root).as_posix()
        try:
            text = read_contained(paths.repo_root, relative).decode("utf-8")
        except FileNotFoundError:
            if position == 0:
                raise
            continue
        except UnicodeDecodeError:
            problems.append(f"{relative} is not UTF-8 text")
            continue
        for raw in text.splitlines():
            line = raw.split("#", 1)[0].strip()
            if not line:
                continue
            try:
                requirement = Requirement(line)
            except InvalidRequirement:
                problems.append(f"{relative} holds a line that is not a requirement")
                continue
            specifiers = list(requirement.specifier)
            exact = (
                len(specifiers) == 1
                and specifiers[0].operator == "=="
                and not specifiers[0].version.endswith(".*")
            )
            specifier = str(requirement.specifier)
            # The range is saspy's first-install line, so requirements-sas.txt alone may give it.
            first = position == 1 and requirement.name == _SASPY and specifier == first_install
            if not exact and not first:
                problems.append(
                    f"{relative} pins {requirement.name} to neither one exact version nor "
                    f"{_SASPY}{_FIRST_INSTALL_RANGE} of requirements-sas.txt, the only range pin "
                    "allowed"
                )
            elif any(
                canonicalize_name(pin.name) == canonicalize_name(requirement.name) for pin in pins
            ):
                problems.append(f"{relative} pins {requirement.name} a second time")
            else:
                pins.append(RequirementPin(requirement.name, relative, specifier))
    if problems:
        raise InputDataError("; ".join(problems))
    return tuple(pins)


def _check_dependencies(
    schema: _Schema, dependencies: object, saspy_version: object, paths: RepoPaths
) -> None:
    """Hold ``python.dependencies`` to the checkout's pin inventory (AAP 0.3.1).

    It must name every package :func:`requirement_pins` reads from ``paths``, each with a version
    its pin admits, and no package the pins do not name; an unpinned name is unvalidated manifest
    text, so only their number is reported. A ``saspy`` version must equal
    ``sas.options.saspy_version`` when that is a string (AAP 0.5.8).

    A member that is not a non-empty name with a non-empty version string is counted, never
    echoed, and hides nothing: the well-formed members are still held to the pins and to
    ``saspy_version``, so every fault is reported together (AAP 0.6.4). A pin whose member is
    malformed is not named correctly, which the malformed count already reports, so it is neither
    called absent nor held to its version.
    """
    if not isinstance(dependencies, dict):
        schema.problems.append("python.dependencies is not an object of non-empty strings")
        return
    named = {
        name: version
        for name, version in dependencies.items()
        if isinstance(name, str) and name and isinstance(version, str) and version
    }
    malformed = len(dependencies) - len(named)
    if malformed:
        schema.problems.append(
            "python.dependencies is not an object of non-empty strings: "
            f"{count_phrase(malformed, 'malformed member')}"
        )
    try:
        pins = requirement_pins(paths)
    except (InputDataError, OSError) as exc:
        cause = (
            str(exc)
            if isinstance(exc, InputDataError)
            else f"{exc.filename or 'a pin file'}: {exc.strerror or type(exc).__name__}"
        )
        schema.problems.append(
            f"python.dependencies cannot be held to the checkout's pins: {cause}"
        )
    else:
        absent = [pin.name for pin in pins if pin.name not in dependencies]
        if absent:
            schema.problems.append(f"python.dependencies does not name {', '.join(absent)}")
        for pin in pins:
            if pin.name in named and not pin.admits(named[pin.name]):
                schema.problems.append(
                    f"python.dependencies.{pin.name} does not meet its pin {pin.specifier} in "
                    f"{pin.source}"
                )
        pinned = {pin.name for pin in pins}
        # An empty or non-string name is a fault of the name alone, counted as malformed above;
        # a named member outside the pins is unpinned whatever its version holds.
        unpinned = sum(
            1 for name in dependencies if isinstance(name, str) and name and name not in pinned
        )
        if unpinned:
            schema.problems.append(
                f"python.dependencies has {count_phrase(unpinned, 'unpinned package')}"
            )
    if _SASPY in named and isinstance(saspy_version, str) and named[_SASPY] != saspy_version:
        schema.problems.append(
            f"sas.options.saspy_version differs from python.dependencies.{_SASPY}"
        )


def validate_manifest(manifest: object, *, paths: RepoPaths | None = None) -> tuple[Reason, ...]:
    """Check ``manifest.json`` against schema version 1 (failure-table row 2).

    Every key, type and enumeration of AAP 0.5.8 is checked; an unknown key, a wrong type, a
    missing required key, ``schema_version`` other than the integer 1 or a missing or malformed
    ``bridge`` each give a reason. ``run.started_utc`` and ``run.finished_utc`` must be real UTC
    instants in that order, and the bridge counts may not exceed the 15 log checkpoints and 46
    listing cells they are counted out of. ``python.dependencies`` must name exactly the packages
    pinned in the pin files of ``paths`` (the checkout by default), each with a version its pin
    admits, and its ``saspy`` version must be ``sas.options.saspy_version``
    (:func:`requirement_pins`, AAP 0.3.1). Committed ``files`` entries have exactly ``path bytes
    sha256 rows format keys columns committed``; external ones exactly ``committed bytes sha256
    rows``. Whether a listed path stays inside the golden folder is a committed-file check (row
    3), made when the file is opened.
    """
    schema = _Schema()
    # A missing or unknown key never hides a fault of a present one: each object's schema keys
    # that are present are checked, so every reason of the manifest is reported (AAP 0.6.4).
    top = schema.members(manifest, "the manifest", _MANIFEST_KEYS, ("evidence",))
    # 1.0 equals 1 and True equals 1 in Python, so the type must be exactly int.
    if "schema_version" in top and (
        type(top["schema_version"]) is not int or top["schema_version"] != 1
    ):
        schema.problems.append("schema_version is not the integer 1")
    if "program" in top and top["program"] != PROGRAM:
        schema.problems.append(f"program is not {PROGRAM}")
    run = schema.members(top["run"], "run", _RUN_KEYS) if "run" in top else {}
    if "attempt" in run:
        schema.text(run["attempt"], "run.attempt", _ATTEMPT_ID)
    if "git_sha_tested" in run:
        schema.text(run["git_sha_tested"], "run.git_sha_tested", _OBJECT_ID)
    instants = {
        key: utc_instant(run[key]) for key in ("started_utc", "finished_utc") if key in run
    }
    for key, instant in instants.items():
        if instant is None:
            schema.problems.append(
                f"run.{key} is not a real ISO 8601 UTC instant (YYYY-MM-DDTHH:MM:SSZ)"
            )
    started, finished = instants.get("started_utc"), instants.get("finished_utc")
    if started is not None and finished is not None and started > finished:
        schema.problems.append("run.started_utc is after run.finished_utc")
    # The run_id's type, and its form of the program and a UTC instant, are its own rules; whether
    # it names run.started_utc is judged only when that is a real instant, so a missing or invalid
    # start hides no fault of the run_id, and neither is reported twice.
    if "run_id" in run and schema.text(run["run_id"], "run.run_id"):
        run_id, prefix = run["run_id"], f"{PROGRAM}-"
        if started is not None:
            if run_id != f"{prefix}{run['started_utc']}":
                schema.problems.append("run.run_id is not the program and run.started_utc")
        elif not run_id.startswith(prefix) or utc_instant(run_id[len(prefix) :]) is None:
            schema.problems.append("run.run_id is not the program and a UTC instant")
    sas = schema.members(top["sas"], "sas", _SAS_KEYS) if "sas" in top else {}
    for key in ("sysvlong", "sas_stat_release", "encoding", "host"):
        if key in sas:
            schema.text(sas[key], f"sas.{key}")
    options = (
        schema.members(sas["options"], "sas.options", _SAS_OPTION_KEYS) if "options" in sas else {}
    )
    for key, value in options.items():
        schema.text(value, f"sas.options.{key}")
    python = (
        schema.members(top["python"], "python", ("version", "dependencies"))
        if "python" in top
        else {}
    )
    if "version" in python:
        schema.text(python["version"], "python.version")
    if "dependencies" in python:
        _check_dependencies(
            schema,
            python["dependencies"],
            options.get("saspy_version"),
            RepoPaths.checkout() if paths is None else paths,
        )
    digests = ("advs_xpt_sha256", "program_sha256", "launcher_sha256")
    inputs = (
        schema.members(top["inputs"], "inputs", (*digests, "macros")) if "inputs" in top else {}
    )
    for key in digests:
        if key in inputs:
            schema.text(inputs[key], f"inputs.{key}", _SHA256)
    macros = (
        schema.members(inputs["macros"], "inputs.macros", LAUNCHER_MACROS)
        if "macros" in inputs
        else {}
    )
    for name, digest in macros.items():
        schema.text(digest, f"inputs.macros.{name}", _SHA256)
    if "commands" in top:
        schema.strings(top["commands"], "commands")
    log = schema.members(top["log"], "log", _LOG_KEYS) if "log" in top else {}
    if "path" in log:
        schema.text(log["path"], "log.path")
    if "sha256" in log:
        schema.text(log["sha256"], "log.sha256", _SHA256)
    if "syscc" in log:
        schema.integer(log["syscc"], "log.syscc", None)
    if "error_count" in log:
        schema.integer(log["error_count"], "log.error_count")
    if "warnings" in log:
        schema.strings(log["warnings"], "log.warnings")
    if "files" in top:
        if not isinstance(top["files"], list):
            schema.problems.append("files is not a list")
        else:
            for number, entry in enumerate(top["files"], start=1):
                _check_file_entry(schema, entry, f"files[{number}]")
    evidence = (
        schema.members(top["evidence"], "evidence", ("path", "sha256")) if "evidence" in top else {}
    )
    if "path" in evidence:
        schema.text(evidence["path"], "evidence.path")
    if "sha256" in evidence:
        schema.text(evidence["sha256"], "evidence.sha256", _SHA256)
    bridge = schema.members(top["bridge"], "bridge", _BRIDGE_KEYS) if "bridge" in top else {}
    if "status" in bridge and bridge["status"] not in ("match", "mismatch"):
        schema.problems.append("bridge.status is neither match nor mismatch")
    counted: dict[str, int] = {}
    for key in ("log_counts_matched", "listing_cells_matched"):
        if key in bridge and schema.integer(bridge[key], f"bridge.{key}"):
            counted[key] = bridge[key]
    if "mismatches" in bridge:
        schema.strings(bridge["mismatches"], "bridge.mismatches")
    for key, total, counted_items in (
        ("log_counts_matched", _LOG_COUNTS, "pinned log checkpoints"),
        ("listing_cells_matched", _LISTING_CELLS, "pinned listing cells"),
    ):
        if key in counted and counted[key] > total:
            schema.problems.append(f"bridge.{key} is more than the {total} {counted_items}")
    if len(counted) == 2 and "status" in bridge and "mismatches" in bridge:
        complete = (
            counted["log_counts_matched"] == _LOG_COUNTS
            and counted["listing_cells_matched"] == _LISTING_CELLS
            and not bridge["mismatches"]
        )
        if (bridge["status"] == "match") != complete:
            schema.problems.append("bridge.status disagrees with its matched counts")
    return tuple(row_reason("2", f"manifest.json: {problem}") for problem in schema.problems)


def _check_file_entry(schema: _Schema, entry: object, where: str) -> None:
    """Check one ``files`` entry as its ``committed`` flag makes it committed or external.

    As in :func:`validate_manifest`, a missing or unknown key leaves the present keys checked, and
    a missing or non-boolean ``committed`` leaves checked every field whose rule is the same for
    both kinds, so it hides no other fault of the entry (AAP 0.6.4).
    """
    if not isinstance(entry, dict):
        schema.problems.append(f"{where} is not a file entry")
        return
    committed = entry.get("committed")
    if committed is True:
        fields = schema.members(entry, where, _COMMITTED_FILE_KEYS)
        # Only the type is a schema matter: a typed path that escapes the golden folder is a
        # committed-file failure (row 3), checked where the file is opened.
        if "path" in fields:
            schema.text(fields["path"], f"{where}.path")
        if "format" in fields and fields["format"] not in TABLE_FORMATS:
            schema.problems.append(f"{where}.format is not sas7bdat, csv or hex16")
        if "keys" in fields:
            schema.strings(fields["keys"], f"{where}.keys")
        if "columns" in fields and not isinstance(fields["columns"], list):
            schema.problems.append(f"{where}.columns is not a list")
        elif "columns" in fields:
            for position, column in enumerate(fields["columns"], start=1):
                label = f"{where}.columns[{position}]"
                declared = schema.members(column, label, ("name", "type", "length"))
                if "name" in declared:
                    schema.text(declared["name"], f"{label}.name")
                if "type" in declared and declared["type"] not in ("num", "char"):
                    schema.problems.append(f"{label}.type is neither num nor char")
                if "length" in declared:
                    schema.integer(declared["length"], f"{label}.length", 1)
    elif committed is False:
        fields = schema.members(entry, where, _EXTERNAL_FILE_KEYS)
    else:
        # The kind is unknown. An external entry's keys are the ones both kinds require, so a
        # missing one (committed included) and a key of neither kind are faults whatever the kind.
        # path, format, keys and columns are required of a committed entry and unknown in an
        # external one: their presence and values depend on the kind, so they are not judged here.
        kind_only = tuple(key for key in _COMMITTED_FILE_KEYS if key not in _EXTERNAL_FILE_KEYS)
        fields = schema.members(entry, where, _EXTERNAL_FILE_KEYS, kind_only)
        if "committed" in fields:
            schema.problems.append(f"{where}.committed is not a boolean")
    if "bytes" in fields:
        schema.integer(fields["bytes"], f"{where}.bytes")
    if "sha256" in fields:
        schema.text(fields["sha256"], f"{where}.sha256", _SHA256)
    if "rows" in fields:
        schema.integer(fields["rows"], f"{where}.rows")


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
    *,
    native_refused: bool = False,
) -> _SasTable | None:
    """Pair one HEX16 file with its native file and cross-check them cell by cell (row 5).

    Key sets must be equal in both directions, each key once on each side; a finite native value
    must carry the HEX16 bits; a missing cell's marker must name the code the decoder gives; every
    native numeric column must have a HEX16 counterpart under its own name or as ``<KEY>_hex16``.
    Without a ``native`` table the reason says the native file was refused when
    ``native_refused`` (it was present and rejected), and unavailable otherwise.

    It reads each key column by its declared type, so its callers, :func:`native_cross_check` and
    admission, pass only a native file that stores each declared column once with its declared
    type (:func:`_column_problems`) and refuse any other before pairing it.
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
        cells = count_phrase(
            bad_numeric_keys,
            "numeric key cell lacks an integer-valued HEX16 counterpart equal to its key text",
            "numeric key cells lack an integer-valued HEX16 counterpart equal to their key text",
        )
        reasons.append(row_reason("5", f"{label}: {cells}"))
    for key in [
        key.upper() for key, kind in zip(spec.key, key_types, strict=True) if kind == "num"
    ]:
        if _numeric_key_column(key).upper() not in hex_columns:
            reasons.append(row_reason("5", f"{label}: numeric key {key} has no {key}_hex16 column"))
    if decoder is not None:
        unverified = sum(
            1
            for patterns in num.values()
            for pattern in patterns
            if classify(pattern, decoder) is None
        )
        if unverified:
            cells = count_phrase(unverified, "cell holds", "cells hold")
            reasons.append(row_reason("5", f"{label}: {cells} an unverified missing pattern"))
    if native is None:
        state = "was refused" if native_refused else "is unavailable"
        reasons.append(row_reason("5", f"{label}: the native file {state}"))
        return None
    names = {column.name.upper(): column.name for column in native.columns}
    native_numeric = {column.name.upper() for column in native.columns if column.type == "num"}
    missing_counterparts = sorted(native_numeric - set(num))
    if missing_counterparts:
        columns = count_phrase(
            len(missing_counterparts), "numeric column has", "numeric columns have"
        )
        reasons.append(row_reason("5", f"{label}: {columns} no HEX16 counterpart"))
    extra_hex = sorted(set(num) - native_numeric)
    if extra_hex:
        columns = count_phrase(len(extra_hex), "HEX16 column has", "HEX16 columns have")
        reasons.append(row_reason("5", f"{label}: {columns} no numeric native column"))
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
        reasons.append(row_reason("5", f"{label}: a key is duplicated in the reference file"))
    only_hex = len(set(hex_index) - set(native_index))
    only_native = len(set(native_index) - set(hex_index))
    if only_hex or only_native:
        reasons.append(
            row_reason(
                "5",
                f"{label}: the HEX16 and native key sets differ "
                f"({count_phrase(only_hex, 'key')} only in HEX16, "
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
            row_reason(
                "5",
                f"{label}: the HEX16 and sas7bdat values disagree on "
                f"{count_phrase(disagreements, 'cell')}",
            )
        )
        return None
    # A declared column is named by its reference name; any other stored column is the file's own
    # and is counted, so no warning echoes a stored name, which may hold a subject value.
    declared = {column.name.upper(): column.name for column in spec.columns}
    short = [column for column in native.columns if column.type == "num" and column.length < 8]
    for column in short:
        if column.name.upper() in declared:
            reasons.append(
                _warning(
                    f"{label}: column {declared[column.name.upper()]} is stored in "
                    f"{column.length} bytes and is compared as its 8-byte in-memory pattern"
                )
            )
    undeclared_short = sum(1 for column in short if column.name.upper() not in declared)
    if undeclared_short:
        kind = "matrix column" if spec.extra_numeric else "undeclared column"
        columns = count_phrase(
            undeclared_short,
            f"{kind} is stored in fewer than 8 bytes and is compared as its 8-byte in-memory "
            "pattern",
            f"{kind}s are stored in fewer than 8 bytes and are compared as their 8-byte "
            "in-memory patterns",
        )
        reasons.append(_warning(f"{label}: {columns}"))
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


def native_cross_check(
    name: str,
    spec: ReferenceTable,
    stratum: str,
    hex_table: HexTable | None,
    native: NativeTable | None,
    decoder: DecoderTable | None,
) -> tuple[str, ...]:
    """The native cross-check of one HEX16 and native pair (AAP 0.6.3), as problem texts.

    With a verified ``decoder`` it is :func:`_build_sas_table`'s. Without one, as for a baseline
    attempt, whose HEX16 job builds no ``decoder_check`` (AAP 0.5.4), a missing cell cannot be tied
    to the code SAS stores for it. Every missing native cell must then hold a NaN pattern, with one
    pattern for each marker and one marker for each pattern across the pair, and the pair is
    cross-checked through that table of its own: keys in both directions, the bits of every finite
    cell and every marker. A side that is unavailable is a problem, never a pass.

    The cross-check reads the declared columns by their declared types, so a native file whose
    metadata departs from them (a declared column absent, repeated or stored with another type, or
    a matrix column that is not a number) is refused before any pairing or conversion: its
    problems, each naming the table and the declared column, are returned and nothing is paired.
    """
    label = f"{name}{f' ({stratum})' if stratum else ''}"
    if hex_table is None or native is None:
        side = "HEX16" if hex_table is None else "native"
        return (f"{label}: the {side} file is unavailable, so the pair cannot be cross-checked",)
    untyped = _column_problems(label, spec, native)[0]
    if untyped:
        return untyped
    problems: tuple[str, ...] = ()
    if decoder is None:
        decoder, problems = _pair_decoder(label, spec, hex_table, native)
    reasons: list[Reason] = []
    _build_sas_table(name, spec, stratum, hex_table, native, decoder, reasons)
    return (*problems, *(reason.text for reason in reasons if reason.row is not None))


def _pair_decoder(
    label: str, spec: ReferenceTable, hex_table: HexTable, native: NativeTable
) -> tuple[DecoderTable, tuple[str, ...]]:
    """The table one HEX16 and native pair gives itself where no verified decoder exists.

    Each missing native cell is paired, by its row's key text, with the HEX16 pattern of the same
    cell; the table maps every NaN pattern tied to one marker to that marker. The problems are a
    paired pattern that is not a NaN pattern and a code or pattern paired more than once. The
    table ties no pattern to the code SAS stores for it, which only ``decoder_check`` verifies.
    """
    problems: list[str] = []
    # The native rows by their key text as the HEX16 file writes it, to pair the missing cells.
    key_types = [spec.column_type(column) or "char" for column in spec.key]
    key_columns = [_find_column(native.frame.columns, column) for column in spec.key]
    positions: dict[tuple[str | None, ...], int] = {}
    for position in range(len(native.frame)):
        key: list[str | None] = []
        for column, kind in zip(key_columns, key_types, strict=True):
            if column is None:
                key.append(None)
                continue
            value = native.frame[column].iloc[position]
            if kind == "char":
                key.append(_trim(value))
                continue
            key_markers = native.markers.get(column)
            if key_markers is None or key_markers[position] is not None:
                key.append(None)
                continue
            number = float(value)
            integral = math.isfinite(number) and number.is_integer()
            key.append(str(int(number)) if integral else None)
        positions.setdefault(tuple(key), position)
    patterns_of: dict[str, set[int]] = {}
    markers_of: dict[int, set[str]] = {}
    for column, markers in native.markers.items():
        patterns = hex_table.pattern_column(column)
        if patterns is None:
            continue
        for row, key_text in enumerate(hex_table.keys):
            position = positions.get(tuple(key_text))
            if position is None or markers[position] is None:
                continue
            patterns_of.setdefault(markers[position], set()).add(patterns[row])
            markers_of.setdefault(patterns[row], set()).add(markers[position])
    if any(not _non_finite(p) or p & _MANTISSA_MASK == 0 for p in markers_of):
        problems.append(
            f"{label}: a cell missing in the native file holds a pattern that is not a NaN pattern"
        )
    if any(len(seen) > 1 for seen in (*patterns_of.values(), *markers_of.values())):
        problems.append(
            f"{label}: the missing cells do not give one pattern for each missing code and one "
            "code for each pattern"
        )
    decoder = DecoderTable(
        MappingProxyType(
            {
                pattern: next(iter(codes))
                for pattern, codes in markers_of.items()
                if len(codes) == 1 and _non_finite(pattern) and pattern & _MANTISSA_MASK
            }
        )
    )
    return decoder, tuple(problems)


# --- The declared shape and cardinality of one captured table (AAP 0.5.4, 0.5.6 Shapes) ----------


class TableShape(NamedTuple):
    """What :func:`table_shape` found for one captured table.

    ``typed`` is true when the native file stores every column the reference table declares once,
    with its declared SAS type, and every matrix column of an XPX or InvXPX table as a number: only
    then may a check read a column's values by its type. ``problems`` lists every departure from
    the declared shape and cardinality; each names the table and, for a declared column, the
    column. Columns the reference table does not declare are counted, never named, and no problem
    names a record key or a value.
    """

    typed: bool
    problems: tuple[str, ...]


def _native_numbers(native: NativeTable, column: str) -> list[float | None]:
    """The values of the numeric native ``column``, ``None`` for a missing or non-finite cell; a
    cell is missing when its marker names a code, as the native cross-check reads it."""
    values = native.frame[column].tolist()
    markers = native.markers.get(column)
    numbers: list[float | None] = []
    for position, value in enumerate(values):
        marked = markers is not None and position < len(markers) and markers[position] is not None
        try:
            number = None if marked else float(value)
        except (TypeError, ValueError):
            number = None
        numbers.append(number if number is not None and math.isfinite(number) else None)
    return numbers


def _column_problems(
    name: str, spec: ReferenceTable, native: NativeTable
) -> tuple[tuple[str, ...], tuple[str, ...]]:
    """How the native file's own column metadata departs from ``spec`` (AAP 0.5.6 Shapes), as
    ``(untyped, other)`` problems, each naming the table ``name``.

    ``untyped`` holds each departure under which a check cannot read the declared columns by
    their declared types: a declared column that is absent, stored more than once or stored with
    another SAS type than ``spec`` declares, a repeated undeclared column, and, for an XPX or
    InvXPX table, a matrix column that is not a number. ``other`` holds the rest: the undeclared
    columns of a table, or the matrix column count of an XPX or InvXPX table.

    A problem names a column only when ``spec`` declares it. Every other stored column is the
    file's own and is counted, never named, so no reason echoes a stored name, which may hold a
    subject value.
    """
    declared = {column.name.upper(): column for column in spec.columns}
    stored_count = Counter(column.name.upper() for column in native.columns)
    stored: dict[str, NativeColumn] = {}
    for column in native.columns:
        stored.setdefault(column.name.upper(), column)
    untyped: list[str] = []
    other: list[str] = []
    kind = "matrix column" if spec.extra_numeric else "undeclared column"
    for upper, column in declared.items():
        found = stored.get(upper)
        if found is None:
            untyped.append(f"{name}: the declared column {column.name} is absent")
        elif stored_count[upper] > 1:
            untyped.append(f"{name}: column {column.name} is stored more than once")
        elif found.type != column.type:
            untyped.append(
                f"{name}: column {column.name} is stored as {found.type}, not as the declared "
                f"{column.type}"
            )
    others = [column for upper, column in stored.items() if upper not in declared]
    repeated = sum(1 for column in others if stored_count[column.name.upper()] > 1)
    if repeated:
        untyped.append(
            f"{name}: {count_phrase(repeated, f'{kind} is', f'{kind}s are')} stored more than once"
        )
    if spec.extra_numeric:
        not_numeric = sum(1 for column in others if column.type != "num")
        if not_numeric:
            untyped.append(
                f"{name}: {count_phrase(not_numeric, f'{kind} is', f'{kind}s are')} not numeric"
            )
        if len(others) != spec.rows_per_stratum:
            other.append(
                f"{name}: it holds {count_phrase(len(others), kind)}, not the "
                f"{spec.rows_per_stratum} of its rows per stratum"
            )
    elif others:
        other.append(
            f"{name}: "
            + count_phrase(
                len(others),
                "stored column is not a declared column",
                "stored columns are not declared columns",
            )
        )
    return tuple(untyped), tuple(other)


def _declared_names(uppers: Sequence[str], spec: ReferenceTable) -> str:
    """The upper-cased column names ``uppers`` as a reason lists them: each column ``spec``
    declares by its name, every other one counted, never named, since its name is the file's own
    and may hold a subject value."""
    declared = {column.name.upper() for column in spec.columns}
    named = [name for name in uppers if name in declared]
    undeclared = len(uppers) - len(named)
    if undeclared:
        named.append(count_phrase(undeclared, "undeclared column"))
    return ", ".join(named)


def table_shape(
    name: str,
    spec: ReferenceTable,
    native: NativeTable,
    cardinality: Cardinality,
    *,
    hex_table: HexTable | None = None,
    stratum: str = "",
) -> TableShape:
    """The declared shape and cardinality of one captured table ``name`` (AAP 0.5.4, 0.5.6).

    This is the one Shapes rule: the capture driver applies it to every table of a baseline or
    final attempt before acceptance, and admission applies it again to every admitted table. It
    holds the native file, by its own column metadata, to ``spec``, the :data:`REFERENCE_TABLES`
    entry whose export-spec tables take their columns from ``wpct.schemas``:

    * columns: each declared column stored once, with its declared SAS type, and no other column;
      an XPX or InvXPX table adds exactly ``rows_per_stratum`` numeric matrix columns instead;
    * rows: the native file, and ``hex_table`` when given, hold the pinned rows
      (:meth:`ReferenceTable.expected_rows`); the checks below need those rows;
    * keys: each file key occurs once in the native file;
    * strata: a table with stratum columns, and ``css_anadata`` through its key, holds each
      stratum's pinned rows; a ``glm_input`` file holds only the rows of its bound ``stratum``,
      which ``_WPCT_SEQ`` numbers 1 to that count, each once, so it gives the SAS record order.

    The key and stratum checks read a column only when it is stored with its declared type, so a
    wrongly typed column is a column problem and never an error. A problem names a column only
    when ``spec`` declares it (:func:`_column_problems`).
    """
    untyped, other = _column_problems(name, spec, native)
    typed = not untyped
    problems = [*untyped, *other]
    declared = {column.name.upper(): column for column in spec.columns}
    stored_count = Counter(column.name.upper() for column in native.columns)
    stored: dict[str, NativeColumn] = {}
    for column in native.columns:
        stored.setdefault(column.name.upper(), column)

    expected = spec.expected_rows(cardinality, stratum or None)
    sides = [
        side
        for side, rows in (
            ("native", len(native.frame)),
            ("HEX16", None if hex_table is None else hex_table.rows),
        )
        if rows is not None and rows != expected
    ]
    if sides:
        problems.append(f"{name}: {' and '.join(sides)} rows differ from the {expected} expected")
        return TableShape(typed, tuple(problems))

    def readable(column: str) -> str | None:
        """The frame column of declared ``column`` when it is stored once with its type."""
        upper = column.upper()
        found, want = stored.get(upper), declared.get(upper)
        if found is None or want is None or stored_count[upper] != 1 or found.type != want.type:
            return None
        return _find_column(native.frame.columns, found.name)

    key_columns = [found for found in map(readable, spec.key) if found is not None]
    if len(key_columns) == len(spec.key):
        cells: list[list[object]] = []
        for column, found in zip(spec.key, key_columns, strict=True):
            if declared[column.upper()].type == "char":
                cells.append([_trim(value) for value in native.frame[found].tolist()])
            else:
                cells.append(
                    [None if n is None else float_bits(n) for n in _native_numbers(native, found)]
                )
        duplicated = sum(count - 1 for count in Counter(zip(*cells)).values() if count > 1)
        if duplicated:
            keys = count_phrase(duplicated, "key is", "keys are")
            problems.append(f"{name}: {keys} duplicated in the native file")

    paramcd, atptn = readable("PARAMCD"), readable("ATPTN")
    if paramcd is None or atptn is None:
        return TableShape(typed, tuple(problems))
    strata = [
        "" if number is None else _stratum_label(_trim(code), number)
        for code, number in zip(
            native.frame[paramcd].tolist(), _native_numbers(native, atptn), strict=True
        )
    ]
    if spec.stratum_columns or spec.name == "css_anadata":
        expected_strata = {
            label: spec.rows_in_stratum(cardinality, label) for label in _STRATUM_LABELS
        }
        if dict(Counter(strata)) != expected_strata:
            problems.append(f"{name}: its rows per stratum differ from the pinned strata")
    elif spec.name == "glm_input":
        outside = sum(1 for label in strata if label != stratum)
        if outside:
            problems.append(
                f"{name}: rows lie outside its bound stratum {stratum} ({outside} of "
                f"{len(strata)})"
            )
        sequence = readable("_WPCT_SEQ")
        numbers = (
            sorted(number for number in _native_numbers(native, sequence) if number is not None)
            if sequence is not None
            else []
        )
        if sequence is not None and numbers != [float(n) for n in range(1, expected + 1)]:
            problems.append(
                f"{name}: its _WPCT_SEQ is not a permutation of 1 to {expected}, so it does not "
                "give the SAS record order"
            )
    return TableShape(typed, tuple(problems))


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
        """The decoded table ``name`` of the run ``run``: ``final`` by default, or ``control`` or
        ``baseline``. None when admission bound no such table for that run."""
        return self.tables.get((run, name))


@dataclass(frozen=True, eq=False)
class Admission:
    """What admitting one references folder established.

    ``reasons`` lists every admission finding (rows 1-5) and warnings. ``evidence`` is ``None``
    when the folder could not be read far enough to decode its tables; comparisons run only when
    :attr:`comparable` is true. ``release`` is the manifest's ``(sysvlong, sas_stat_release)`` once
    full admission corroborated both with the bound program log, otherwise ``None``.
    ``store_reason`` is the admission reason that kept the external store from being read, which
    the subject-level entries #1 and #2 carry; ``None`` when the store was read or not reached.
    ``unestablished_aliasing`` pairs each stratum whose SAS aliasing is unestablished with the
    row-5 reason, among ``reasons``, that names it and the missing evidence (AAP 0.6.1).
    ``aliasing_evidence`` holds the admission reasons, among ``reasons``, that concern only
    evidence the SAS aliasing alone reads (:data:`_ALIASING_ONLY_EVIDENCE`), as each reason's
    site records it; the strata that evidence would establish are then unestablished.
    ``warnings`` holds each classified warning as the outputs may show it: a line of a log that
    failed the subject scan, or one that holds a secret or a subject value in any byte form, is
    replaced by a note saying so (:meth:`_Admitter._shown_warning`). Nothing read from a
    ``manifest.json`` or an evidence index that failed the subject scan is shown
    (:meth:`_Admitter._folder_scan`): for the manifest, ``release``, ``manifest_sha256`` and
    ``capture_revision`` are ``None``; for the index, ``committed_files`` and ``external_files``
    are empty and ``subject_evidence`` is ``None``.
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
    store_reason: str | None = None
    unestablished_aliasing: tuple[tuple[str, Reason], ...] = ()
    aliasing_evidence: tuple[Reason, ...] = ()

    @property
    def admitted(self) -> bool:
        """Whether the folder was admitted outright: no reason among :attr:`reasons` stands on a
        failure-table row from 0 to 5, warnings having none. Stricter than :attr:`comparable`,
        which also lets the comparisons run where every admission finding concerns only the SAS
        aliasing; such a finding still makes this false and keeps the verdict BLOCKED."""
        return not (_rows_of(self.reasons) & _ADMISSION_ROWS)

    @property
    def comparable(self) -> bool:
        """Whether the comparisons of rows 7-13 run on the admitted evidence (AAP 0.6.4).

        True when the references were admitted, and also when each of their admission findings is
        a reason of :attr:`unestablished_aliasing` or of :attr:`aliasing_evidence`: evidence the
        SAS aliasing alone reads, unestablished or not admitted, leaves out just the affected
        strata's ``ALIASED`` comparison, the one comparison that depends on it, while those
        reasons keep the verdict BLOCKED (AAP 0.6.1). Any other admission finding stops every
        comparison.
        """
        return self.evidence is not None and _admitted_apart_from_aliasing(
            self.reasons, self.unestablished_aliasing, self.aliasing_evidence
        )


def text_lines(text: str) -> list[str]:
    """Lines as ``sas_reference`` numbers them: split on LF, CR and trailing blanks dropped."""
    lines = text.split("\n")
    if lines and lines[-1] == "":
        lines.pop()
    return [line.rstrip("\r").rstrip(" ") for line in lines]


#: The environment variable that delivers the trusted SHA-256 of a references folder's
#: ``manifest.json``, the digest that authorizes that exact capture (AAP 0.5.1, 0.8.1): for a
#: supplied folder, the digest the user delivers; for a promoted stage, the one the ODA driver
#: recorded and printed when qualify admitted the stage. 64 lowercase hexadecimal digits; any
#: other value delivers no digest. Neither the folder's own hashes nor its presence in git history
#: stand in for it.
TRUSTED_MANIFEST_ENV = "WPCT_TRUSTED_MANIFEST_SHA256"


def delivered_manifest_sha256() -> str | None:
    """The manifest digest delivered in :data:`TRUSTED_MANIFEST_ENV`; None when the variable is
    unset or is not 64 lowercase hexadecimal digits."""
    value = os.environ.get(TRUSTED_MANIFEST_ENV)
    return value if value is not None and _SHA256.fullmatch(value) else None


class _Admitter:
    """One admission run over a references folder and, in full scope, its external store.

    Full scope reads nothing the folder states until a trusted digest from outside the folder
    authorizes its ``manifest.json`` bytes (:meth:`_authorized`).
    """

    def __init__(
        self,
        references_dir: str | os.PathLike[str],
        external_dir: str | os.PathLike[str] | None,
        *,
        scope: str,
        evidence_path: str | os.PathLike[str] | None,
        run_record: RunRecord | None,
        paths: RepoPaths,
        trusted_manifest_sha256: str | None = None,
        history: HistoricalReferences | None = None,
    ) -> None:
        if scope not in ("committed", "full"):
            raise ValueError(f"scope must be 'committed' or 'full', got {scope!r}")
        if trusted_manifest_sha256 is not None and (
            not isinstance(trusted_manifest_sha256, str)
            or _SHA256.fullmatch(trusted_manifest_sha256) is None
        ):
            raise ValueError("trusted_manifest_sha256 must be 64 lowercase hexadecimal digits")
        self.root = Path(references_dir)
        self.external = None if external_dir is None else Path(external_dir)
        self.scope = scope
        # The digest the caller trusts for manifest.json, which full admission checks before
        # anything the folder states is read (_authorized); None takes the digest delivered in
        # TRUSTED_MANIFEST_ENV.
        self.trusted_manifest_sha256 = trusted_manifest_sha256
        self.evidence_path = None if evidence_path is None else Path(evidence_path)
        self.run_record = run_record
        self.paths = paths
        # The verified bytes of the shipped log and listing, or None to read those of ``paths``.
        self.history = history
        self.reasons: list[Reason] = []
        self.manifest: dict[str, Any] = {}
        self.manifest_sha: str | None = None
        # The bytes of the valid manifest, kept for the subject scan of the folder (_folder_scan).
        self.manifest_bytes: bytes | None = None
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
        self.shapes: dict[tuple[str, str], TableShape] = {}
        self.texts: dict[tuple[str, str], str] = {}
        self.bridge: BridgeResult | None = None
        self.warnings: WarningClasses | None = None
        # The warnings as the outputs show them (_shown_warning), set with self.warnings.
        self.shown_warnings: WarningClasses | None = None
        self.aliasing: dict[str, dict[tuple[str, str], bool]] = {}
        self.glm_specs: dict[str, dict[str, str]] = {}
        self.findings: tuple[TriageFinding, ...] = ()
        self.subject_values: frozenset[str] = frozenset()
        # The subject values the run already holds in memory, protected from the start
        # (protect_subjects); _subject_values adds the external store's to them.
        self.seeded_subjects: frozenset[str] = frozenset()
        # The values no output of this run may show, in every byte form: the secrets and the
        # seeded subject values from the start, the store's subject values once it is read
        # (_subject_values).
        self.protected = ProtectedValues.of(_secret_values())
        # The bindings whose committed file failed the subject scan; no text quoted from such a
        # file is shown (_shown_warning, _findings).
        self.scan_rejected: set[tuple[str, str, str, str, str]] = set()
        # Whether manifest.json or the evidence index, which no index row binds, failed the subject
        # scan; nothing read from such a file is shown (_folder_scan, _result).
        self.manifest_scan_failed = False
        self.index_scan_failed = False
        self.release: tuple[str, str] | None = None
        self.store_reason: str | None = None
        # Each stratum whose aliasing is unestablished, with the reason _aliasing added for it.
        self.unestablished_aliasing: list[tuple[str, Reason]] = []
        # The evidence each admission reason concerns, recorded where the reason is made
        # (_concern): by id, the reason itself and the (run, table, stratum) of each table, file or
        # binding it is about, stratum "" for the whole table. A reason with none recorded concerns
        # the admission as a whole.
        self.concerns: dict[int, tuple[Reason, frozenset[tuple[str, str, str]]]] = {}
        # Each reason about a committed manifest entry, with the entry's ordinal and listed path,
        # which _name_listed labels once the index binds the path (_add_listed).
        self.listed: list[tuple[Reason, int, str]] = []
        # The (area, path) of every file that was present but refused: by the no-follow walk, its
        # size, digest or row count, or its CSV format (_native_refused).
        self.refused: set[tuple[str, str]] = set()
        # The reason that counts the golden folder's unlisted files, and those files, which
        # _name_unlisted names once every protected value is known.
        self.unlisted: tuple[Reason, tuple[str, ...]] | None = None
        # The native reader's tool failure, with the file's (area, path): held while the committed
        # files are counted, before the index binds a path, then raised (_native).
        self.reader_failure: tuple[str, str, Exception] | None = None
        # Whether the index was read, so a reader failure is raised at once, and whether the store's
        # subject values are known, so held_by covers them (_reader_failure_error).
        self.index_read = False
        self.subjects_known = False
        # The bytes this admission's reads took, failed reads included, held within
        # _ADMISSION_READ_BUDGET (_read).
        self.bytes_read = 0

    def protect_subjects(self, values: Iterable[str]) -> None:
        """Protect ``values``, subject values the run already holds in memory, before :meth:`run`
        shows any text of the folder (AAP 0.4.2, 0.6.4).

        :func:`run_qualification` passes the ``STUDYID`` and ``USUBJID`` values of the Python
        outcome (:func:`_python_subjects`), so a subject value is protected even where no external
        store is read; the store's values are added to them once it is (:meth:`_subject_values`).
        Empty values are dropped.
        """
        self.seeded_subjects = frozenset(value for value in values if value)
        self.subject_values = self.seeded_subjects
        self.protected = ProtectedValues.of(_secret_values(), self.subject_values)

    def add(self, row: str, text: str, *, concerns: Iterable[tuple[str, str, str]] = ()) -> None:
        """Add the reason ``text`` of failure-table row ``row``; ``concerns`` holds the
        ``(run, table, stratum)`` of each table, file or binding it is about (:meth:`_concern`)."""
        self.reasons.append(row_reason(row, text))
        self._concern(len(self.reasons) - 1, *concerns)

    def _concern(self, start: int, *evidence: tuple[str, str, str]) -> None:
        """Record that each admission reason added since position ``start`` of the reasons
        concerns ``evidence``, beside what it is already recorded to concern: each item the
        ``(run, table, stratum)`` of a table, file or binding, stratum ``""`` for the whole table.
        """
        for reason in self.reasons[start:]:
            self._concern_reason(reason, evidence)

    def _concern_reason(self, reason: Reason, evidence: Iterable[tuple[str, str, str]]) -> None:
        """Record that the admission reason ``reason`` concerns ``evidence`` (:meth:`_concern`)."""
        about = frozenset(evidence)
        if reason.row not in _ADMISSION_ROWS or not about:
            return
        held = self.concerns.get(id(reason))
        known = held[1] if held is not None else frozenset()
        self.concerns[id(reason)] = (reason, known | about)

    def _aliasing_evidence(self) -> tuple[Reason, ...]:
        """The admission reasons that concern only evidence the SAS aliasing alone reads
        (:data:`_ALIASING_ONLY_EVIDENCE`), as their sites recorded it (:meth:`_concern`).

        Empty until :meth:`_aliasing` has decided every stratum, withholding the aliasing of each
        stratum such evidence would establish: before then no such reason is apart from the
        comparisons."""
        decided = {*self.aliasing, *(label for label, _reason in self.unestablished_aliasing)}
        if decided != set(_STRATUM_LABELS):
            return ()
        return tuple(
            reason
            for reason in self.reasons
            if reason.row in _ADMISSION_ROWS
            and (held := self.concerns.get(id(reason))) is not None
            and held[0] is reason
            and all((run, table) in _ALIASING_ONLY_EVIDENCE for run, table, _stratum in held[1])
        )

    def _withdrawn(self, label: str) -> list[str]:
        """The tables of :data:`_ALIASING_ONLY_EVIDENCE` that an admission reason concerns, as a
        whole or for the stratum ``label``: their evidence was not admitted there, so it
        establishes no aliasing (AAP 0.6.1, 0.6.4)."""
        concerned = {
            table
            for reason, evidence in self.concerns.values()
            if reason.row in _ADMISSION_ROWS
            for run, table, stratum in evidence
            if (run, table) in _ALIASING_ONLY_EVIDENCE and stratum in ("", label)
        }
        return [table for table in _ALIASING_ONLY_TABLES if table in concerned]

    # --- reading ------------------------------------------------------------------------------

    def _native(self, area: str, relative: str, data: bytes) -> NativeTable | None:
        """The native file of verified ``data``, parsed once from a sealed memory file; ``None``
        when the bytes do not parse (the reader's ``InputDataError``), which the caller reports
        with the file's role.

        A reader that fails otherwise, for example a pyreadstat that cannot be imported, is a tool
        failure, never a fault of the file. ``relative`` is unvalidated manifest or index text, so
        the failure names the file only by trusted text (:meth:`_reader_failure_error`), and the
        index alone binds a path to a label. A failure met before the index is read, while the
        committed files are counted, is therefore held: ``None`` is returned and no other native
        file is read until :meth:`_admit` raises it, once the index is read.

        Raises:
            OSError: The memory file cannot be made, the platform having none included: qualify's
                own I/O failure, never a fault of the file, so it is not a reason.
            RuntimeError: The reader's tool failure, once the index is read; the failure is the
                cause.
        """
        if self.reader_failure is not None:
            return None
        cache = (area, relative)
        if cache not in self.natives:
            with sealed_memory_file(data, "wpct-native.sas7bdat") as path:
                try:
                    self.natives[cache] = _read_native(path)
                except InputDataError:
                    self.natives[cache] = None
                except Exception as exc:
                    self.reader_failure = (area, relative, exc)
                    if self.index_read:
                        raise self._reader_failure_error(area, relative, exc) from exc
                    return None
        return self.natives[cache]

    def _reader_failure_error(self, area: str, relative: str, exc: Exception) -> RuntimeError:
        """The native reader's failure ``exc`` on the file ``relative`` of ``area`` as the
        ``RuntimeError`` to raise from it: qualify's tool failure, which its command boundary
        turns into one stderr line and exit 2 (AAP 0.6.4).

        The message names the file only by trusted text: by the label of the validated index row
        that binds its path (:func:`_identity_label`); else, once the store's subject values are
        known, by its path when that is a plain path (:data:`_SHOWN_PATH`) holding no protected
        value (:meth:`ProtectedValues.held_by`); else as a committed or external native file. It
        gives the failure's class and, unless it holds a protected value, its text.
        """
        committed = area == "golden"
        store = "committed" if committed else "external"
        bound = [
            identity
            for identity, row in self.index_rows.items()
            if row.committed == committed and row.path == relative
        ]
        if len(bound) == 1:
            name = f"the {store} native file ({_identity_label(bound[0])})"
        elif (
            self.subjects_known
            and _SHOWN_PATH.fullmatch(relative) is not None
            and not self.protected.held_by(relative)
        ):
            name = f"the {store} native file {relative}"
        else:
            name = "a committed native file" if committed else "an external native file"
        text = str(exc)
        shown = "" if not text or self.protected.held_by(text) else f": {text}"
        return RuntimeError(f"{name} cannot be read: {type(exc).__name__}{shown}")

    def _rows(self, area: str, relative: str, file_format: str, data: bytes) -> int | None:
        if file_format == "sas7bdat":
            native = self._native(area, relative, data)
            return None if native is None else len(native.frame)
        try:
            return len(parse_csv(data)[1])
        except ValueError:
            return None

    def _read(
        self, root: Path, relative: str, *, size: int | None = None, file_format: str = "json"
    ) -> tuple[bytes | None, str | None]:
        """The bytes of the contained file ``relative`` below ``root``, or ``None`` with the
        problem that refused it, phrased to follow the file's name and naming no value.

        ``file_format`` is the file's manifest or index format, whose cap (:data:`_READ_LIMITS`)
        bounds the read; the default is the cap of a JSON document, the manifest's. ``size``, the
        bytes the manifest or the index lists, refuses a file of any other size before any byte
        is read. All reads of one admission together stay within
        :data:`_ADMISSION_READ_BUDGET`: every byte read is charged to :attr:`bytes_read` as it is
        read, so a read that fails after reading, such as a file that changed size while it was
        read, counts as much as one that succeeds and is never refunded, and a file that would
        pass what remains is refused before any byte of it is read.
        """
        cap = _READ_LIMITS.get(file_format, _JSON_READ_LIMIT)
        remaining = max(0, _ADMISSION_READ_BUDGET - self.bytes_read)
        # A read may take one byte past its bound to see that the file grew (read_contained_at),
        # so the bound keeps that byte within what remains. With nothing left no file is opened.
        limit = min(cap, remaining - 1)
        budget_spent = (
            f"would pass the {_ADMISSION_READ_BUDGET >> 20} MiB that one admission may read in all"
        )
        if limit < 0:
            return None, budget_spent

        def charge(length: int) -> None:
            self.bytes_read += length

        try:
            data = read_contained(root, relative, limit=limit, size=size, charge=charge)
        except FileNotFoundError:
            return None, "is missing"
        except ValueError:
            # Without ``size`` it is the caller's own fault, such as a NUL in ``root``, never
            # the file's, so it propagates.
            if size is None:
                raise
            return None, "is not of its listed size"
        except (InputDataError, OSError) as exc:
            if _read_limit_of(exc) is None:
                return None, "is not a contained regular file with one hard link"
            if limit < cap:
                return None, budget_spent
            return None, f"is larger than the {cap >> 20} MiB limit of a {file_format} file"
        return data, None

    # --- the stages ------------------------------------------------------------------------------

    def run(self) -> Admission:
        """Admit the folder.

        Raises:
            OSError: A sealed memory file cannot be made (:func:`sealed_memory_file`), the
                platform having none included.
            RuntimeError: A native reader failed otherwise than by refusing the bytes
                (:meth:`_native`).
        """
        self._admit()
        self._folder_scan()
        self._name_unlisted()
        return self._result()

    def _admit(self) -> None:
        if not self._manifest():
            return
        try:
            self.cardinality = pinned_cardinality(self.paths, history=self.history)
        except InputDataError as exc:
            self.add("5", f"the pinned cardinality cannot be read from the shipped log: {exc}")
            return
        self._committed_files()
        indexed = self._index()
        # The index now names a native file by its binding: a reader failure held while the
        # committed files were counted is raised, and a later one at once (_native).
        self.index_read = True
        if self.reader_failure is not None:
            area, relative, exc = self.reader_failure
            raise self._reader_failure_error(area, relative, exc) from exc
        if not indexed:
            return
        self._evidence_file()
        self._external()
        self._catalog()
        self._tables()
        # The pinned shapes and row counts hold in both scopes: committed-only validation checks
        # every admitted table as full admission does (AAP 0.6.4 validate_references).
        self._shapes()
        self._subject_values()
        self.subjects_known = True
        self._subject_scan()
        self._native_text_scan()
        if self.scope == "full":
            self._bindings()
            self._acceptance()
            self._sas_environment()
            self._bridge()
            self._aliasing()
            self._freq_cross_check()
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
        if self.scope == "full" and not self._authorized(data):
            return False
        try:
            manifest = _load_json(data)
        except (UnicodeDecodeError, ValueError, RecursionError):
            self.add("2", "manifest.json is not valid JSON")
            return False
        problems = validate_manifest(manifest, paths=self.paths)
        if problems:
            self.reasons.extend(problems)
            return False
        self.manifest = manifest
        self.manifest_sha = _sha256(data)
        self.manifest_bytes = data
        return True

    def _authorized(self, data: bytes) -> bool:
        """Whether a trusted digest authorizes the manifest bytes ``data``, checked before they
        are parsed (AAP 0.5.1, 0.8.1); when none does, a reason of row 3 is added and admission
        stops, so no listed file is read and no native file is parsed.

        The one trusted digest is the ``trusted_manifest_sha256`` the caller passed, as the
        driver passes that of the stage manifest it wrote, whenever it is given; otherwise it is
        the digest delivered in :data:`TRUSTED_MANIFEST_ENV` (:func:`delivered_manifest_sha256`):
        the user's for a supplied folder, or the one the driver recorded and printed for the stage
        promoted into the golden folder, as on the promotion check and every later replay (AAP
        0.5.8). Neither the folder's own hashes nor its presence in git history authorize it, so a
        folder committed at the golden path is no more trusted than a copy elsewhere, and no
        reason shows a digest.
        """
        if self.trusted_manifest_sha256 is not None:
            trusted = self.trusted_manifest_sha256
        else:
            trusted = delivered_manifest_sha256()
        if trusted is None:
            self.add("3", "authorization unconfirmed: no trusted manifest digest is supplied")
            return False
        if _sha256(data) != trusted:
            self.add("3", "manifest.json does not match the trusted manifest digest")
            return False
        return True

    def _committed_files(self) -> None:
        """Open, hash and count every committed ``files`` entry (row 3).

        A listed path is unvalidated manifest text, so a reason names the entry by its ordinal,
        ``files[N]`` as :func:`validate_manifest` counts them, and never repeats the path; once the
        evidence index binds the path, :meth:`_name_listed` adds the binding's label.

        Row 3 is a listed file that is missing or refused by the no-follow walk, a size or SHA-256
        that differs, or a counted row count that differs from the listed one. A hash-correct CSV
        or HEX16 file that the strict CSV parser refuses has no row count to differ: it is a CSV
        ASCII or format failure, row 5 (AAP 0.4.4, 0.6.4), and is not admitted.
        """
        seen: dict[str, int] = {}
        for number, entry in enumerate(self.manifest["files"], start=1):
            if not entry["committed"]:
                continue
            where = f"manifest files[{number}]"
            path = entry["path"]
            try:
                _relative_parts(path)
            except InputDataError:
                self.add(
                    "3",
                    f"{where} lists a path that is not golden-relative: it is absolute or holds "
                    "an empty, '.' or '..' component",
                )
                continue
            if path in seen:
                self._add_listed(
                    "3", number, path, f"{where} lists the same path as files[{seen[path]}]"
                )
                continue
            seen[path] = number
            data, problem = self._read(
                self.root, path, size=entry["bytes"], file_format=entry["format"]
            )
            if data is None:
                if problem != "is missing":
                    self.refused.add(("golden", path))
                self._add_listed("3", number, path, f"the committed file {where} lists {problem}")
                continue
            # The file was read: until it is admitted below, it stands refused.
            self.refused.add(("golden", path))
            if len(data) != entry["bytes"] or _sha256(data) != entry["sha256"]:
                self._add_listed(
                    "3", number, path, f"{where}: its SHA-256 or size differs from the manifest"
                )
                continue
            rows = self._rows("golden", path, entry["format"], data)
            if rows is None and entry["format"] != "sas7bdat":
                for problem in check_csv_bytes(data) or ("does not parse as CSV",):
                    self._add_listed(
                        "5", number, path, f"{where}: the CSV format check fails: {problem}"
                    )
                continue
            if rows is None:
                self._add_listed(
                    "3", number, path, f"{where}: its rows cannot be counted as {entry['format']}"
                )
                continue
            if rows != entry["rows"]:
                self._add_listed(
                    "3", number, path, f"{where}: its row count differs from the manifest"
                )
                continue
            self.refused.discard(("golden", path))
            self.committed_bytes[path] = data

    def _add_listed(self, row: str, number: int, path: str, text: str) -> None:
        """Add the reason ``text`` about the committed manifest entry ``files[number]``, listed at
        ``path``, for :meth:`_name_listed` to label."""
        self.add(row, text)
        self.listed.append((self.reasons[-1], number, path))

    def _name_listed(self) -> None:
        """Label each reason about a committed manifest entry with the known binding the evidence
        index binds its path to: ``manifest files[8] (final glm_fitstatistics hex16)``.

        The label is :func:`_identity_label` of a validated index row, this module's own
        vocabulary, so no manifest or index text is shown. An entry whose path no bound index row
        names, or several do, keeps its ordinal alone. A labelled reason concerns the binding's
        table (:meth:`_concern`); any other stands for the admission as a whole.
        """
        bindings = {row.path: identity for identity, row in self.index_rows.items() if row.committed}
        for reason, number, path in self.listed:
            identity = bindings.get(path)
            position = next((i for i, r in enumerate(self.reasons) if r is reason), None)
            if identity is None or position is None:
                continue
            where = f"manifest files[{number}]"
            text = reason.text.replace(where, f"{where} ({_identity_label(identity)})", 1)
            labelled = dataclasses.replace(reason, text=text)
            self.reasons[position] = labelled
            held = self.concerns.pop(id(reason), None)
            self._concern_reason(
                labelled, {*(held[1] if held is not None else ()), _binding_evidence(identity)}
            )

    def _name_unlisted(self) -> None:
        """Name the golden folder's unlisted files in the reason that counts them (row 5).

        A name is the folder's own, unvalidated text, so a file is named only when its path is a
        plain path (:data:`_SHOWN_PATH`) that holds no protected value of this run in any byte form
        (:meth:`ProtectedValues.held_by`); any other file is counted under the nearest folder that
        may be named, or at the top level. It runs once admission is over, so the subject values of
        a store that was read are protected beside those the run seeded (:meth:`protect_subjects`).
        While no subject value is known, neither seeded nor read from a store, no path can be shown
        to hold none, so no file or folder is named and every file is counted at the top level.
        """
        if self.unlisted is None:
            return
        reason, paths = self.unlisted
        position = next((i for i, r in enumerate(self.reasons) if r is reason), None)
        if position is None:
            return
        established = bool(self.subject_values)

        def shown(path: str) -> bool:
            return (
                established
                and _SHOWN_PATH.fullmatch(path) is not None
                and not self.protected.held_by(path)
            )

        named = [path for path in paths if shown(path)]
        hidden: Counter[str] = Counter()
        for path in paths:
            if shown(path):
                continue
            folder = path.rpartition("/")[0]
            while folder and not shown(folder):
                folder = folder.rpartition("/")[0]
            hidden[folder] += 1
        parts = [
            *named,
            *(
                count_phrase(
                    count, "file whose name is not shown", "files whose names are not shown"
                )
                + (f" in {folder}/" if folder else " at the top level")
                for folder, count in sorted(hidden.items())
            ),
        ]
        self.reasons[position] = dataclasses.replace(reason, text=f"{reason.text}: {', '.join(parts)}")

    def _evidence_file(self) -> None:
        """Bind the recomputation evidence to the indexed ``final recomputation_evidence json``
        row (AAP 0.5.8, 0.6.4).

        The bytes used are those :meth:`_committed_rows` read below the references root and
        verified against that row; no manifest path opens a file. The manifest's ``evidence``
        entry must name the row's path and SHA-256, and an explicit ``--evidence`` file, read
        through the same no-follow walk, must hold the same bytes; either disagreement is row 3.
        Without an ``evidence`` entry a present evidence file is ignored with a warning, and so is
        an explicit ``--evidence`` file that cannot be read, whose warning says why: the file the
        caller named never vanishes without notice. An absent default file is not reported.
        """
        entry = self.manifest.get("evidence")
        identity = ("final", "recomputation_evidence", "", "json", "")
        row = self.index_rows.get(identity)
        bound = self.bound.get(identity)
        explicit, problem = None, None
        if self.evidence_path is not None:
            absolute = Path(os.path.abspath(self.evidence_path))
            explicit, problem = self._read(absolute.parent, absolute.name)
        if entry is None:
            default = None
            if self.evidence_path is None and bound is None:
                default = self._read(self.root, _DEFAULT_EVIDENCE_NAME)[0]
            if self.evidence_path is not None and explicit is None:
                self.reasons.append(
                    _warning(
                        f"the --evidence file {problem} and the manifest has no evidence entry, "
                        "so --evidence is ignored"
                    )
                )
            if bound is not None or explicit is not None or default is not None:
                self.reasons.append(
                    _warning(
                        "an evidence file is present but the manifest has no evidence entry, so "
                        "nothing authenticates it and it is ignored"
                    )
                )
            return
        if row is None:
            # The unbound or duplicated index row already stands as a missing required file.
            return
        if entry["path"] != row.path or entry["sha256"] != row.sha256:
            self.add(
                "3",
                "the manifest's evidence entry does not match the indexed recomputation evidence: "
                "its path or SHA-256 differs from the index row",
            )
            return
        if bound is None:
            self.add(
                "3",
                "the evidence file the manifest's evidence entry names is missing, is not a "
                "contained regular file or does not match its index row",
            )
            return
        if self.evidence_path is not None and explicit != bound:
            self.add(
                "3",
                f"the --evidence file {problem}"
                if explicit is None
                else "the --evidence file is not the indexed evidence file the manifest's "
                "evidence entry binds",
            )
            return
        self.evidence_bytes = bound

    def _index(self) -> bool:
        # The index is identified by its verified contents, never by a manifest schema signature
        # or a file name (AAP 0.2.6): exactly one hash-verified committed manifest entry must parse
        # as a CSV with the evidence-index columns. Its manifest metadata is checked separately.
        candidates: dict[str, dict[str, Any]] = {}
        for entry in self.manifest["files"]:
            path = entry["path"] if entry["committed"] else None
            if (
                path is not None
                and path not in candidates
                and _is_evidence_index(self.committed_bytes.get(path))
            ):
                candidates[path] = entry
        if len(candidates) != 1:
            self.add(
                "5",
                f"{len(candidates)} hash-verified committed manifest entries are evidence indexes "
                "(a CSV with exactly the evidence-index columns), not one",
            )
            return False
        self.index_path, entry = next(iter(candidates.items()))
        if entry["format"] != "csv" or entry["keys"] != list(INDEX_KEYS):
            self.add(
                "5",
                "the evidence index's manifest entry is not of format csv with the keys "
                f"{' '.join(INDEX_KEYS)}",
            )
        self._metadata_columns("the evidence index", entry, self.committed_bytes[self.index_path])
        rows = self._parse_index(self.committed_bytes[self.index_path])
        if rows is None:
            return False
        counts = Counter(row.identity for row in rows)
        duplicated = sorted(identity for identity, count in counts.items() if count > 1)
        if duplicated:
            # Only labels of known bindings are shown; an unknown row's role and table are
            # supplier text and stand counted under the unknown-role reason below.
            shown = [_identity_label(i) for i in duplicated if i in _BINDING_BY_IDENTITY]
            self.add(
                "5",
                count_phrase(
                    len(duplicated),
                    "evidence-index binding is duplicated",
                    "evidence-index bindings are duplicated",
                )
                + (f": {', '.join(shown)}" if shown else ""),
                # An unknown row's binding is supplier text: the reason then concerns the index.
                concerns=[_binding_evidence(i) for i in duplicated]
                if len(shown) == len(duplicated)
                else (),
            )
        unknown = [row for row in rows if row.identity not in _BINDING_BY_IDENTITY]
        if unknown:
            rows_text = count_phrase(
                len(unknown), "evidence-index row binds", "evidence-index rows bind"
            )
            self.add("5", f"{rows_text} no known evidence role")
        for row in rows:
            binding = _BINDING_BY_IDENTITY.get(row.identity)
            if binding is not None and binding.committed != row.committed:
                self.add(
                    "5",
                    f"the {row.run} {row.role} {row.format} binding has the wrong store",
                    concerns=[_binding_evidence(row.identity)],
                )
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
            names = ", ".join(_identity_label(binding.identity) for binding in missing)
            files = count_phrase(
                len(missing),
                "required evidence file is not bound",
                "required evidence files are not bound",
            )
            self.add(
                "5",
                f"{files}: {names}",
                concerns=[_binding_evidence(binding.identity) for binding in missing],
            )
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
        self._name_listed()
        return True

    def _parse_index(self, data: bytes) -> list[_IndexRow] | None:
        try:
            header, records = parse_csv(data)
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
            self.add(
                "5",
                count_phrase(
                    bad, "evidence-index row is malformed", "evidence-index rows are malformed"
                ),
            )
        return rows

    def _committed_rows(self, rows: list[_IndexRow]) -> None:
        # One file serves one binding. A file that rows of different identities name, in either
        # store, would let one artefact stand for two (a listing as its own control), so none of
        # those rows is bound.
        identities: dict[tuple[bool, str], set[tuple[str, str, str, str, str]]] = {}
        for row in rows:
            identities.setdefault((row.committed, row.path), set()).add(row.identity)
        shared = {place for place, found in identities.items() if len(found) > 1}
        if shared:
            self.add(
                "5",
                f"{count_phrase(len(shared), 'file is', 'files are')} named by "
                "evidence-index rows of more than one binding, so none of those rows is bound",
            )
            for row in rows:
                if (row.committed, row.path) in shared:
                    self.index_rows.pop(row.identity, None)
        manifest_paths = {
            entry["path"]: entry for entry in self.manifest["files"] if entry["committed"]
        }
        indexed: set[str] = set()
        for row in rows:
            if not row.committed:
                continue
            indexed.add(row.path)
            if row.identity not in _BINDING_BY_IDENTITY:
                # Counted by _index already; its role is unvalidated text, never named here.
                continue
            label = f"the {row.run} {row.role} {row.format} file"
            about = [_binding_evidence(row.identity)]
            data = self.committed_bytes.get(row.path)
            if data is None and row.path not in manifest_paths:
                data, problem = self._read(
                    self.root, row.path, size=row.bytes, file_format=row.format
                )
                if data is None:
                    if problem != "is missing":
                        self.refused.add(("golden", row.path))
                    self.add("5", f"{label} the index binds {problem}", concerns=about)
                    continue
            if data is None:
                continue
            if not self._row_matches(row, data, "golden"):
                continue
            if row.format in TABLE_FORMATS:
                entry = manifest_paths.get(row.path)
                if entry is None or entry["sha256"] != row.sha256 or entry["format"] != row.format:
                    self.refused.add(("golden", row.path))
                    self.add(
                        "5",
                        f"the index binds {label} to a path the manifest does not list with that "
                        "digest and format",
                        concerns=about,
                    )
                    continue
                declared = _manifest_keys(row.role)
                if declared is not None and entry["keys"] != list(declared):
                    self.add(
                        "5",
                        f"{row.run} {row.table or row.role} {row.format}: the manifest's keys are "
                        f"not the key {' '.join(declared)}",
                        concerns=about,
                    )
                if row.role in CSV_FILE_KEYS:
                    self._metadata_columns(_identity_label(row.identity), entry, data)
            if row.identity in self.index_rows:
                self.bound[row.identity] = data
        unlisted_manifest = set(manifest_paths) - indexed - {self.index_path}
        if unlisted_manifest:
            # Named by ordinal: a listed path is unvalidated manifest text.
            ordinals: dict[str, int] = {}
            for number, entry in enumerate(self.manifest["files"], start=1):
                if entry["committed"] and entry["path"] in unlisted_manifest:
                    ordinals.setdefault(entry["path"], number)
            self.add(
                "5",
                f"the manifest lists {count_phrase(len(unlisted_manifest), 'file')} the index "
                f"does not bind: {', '.join(f'files[{n}]' for n in sorted(ordinals.values()))}",
            )
        try:
            present = set(list_contained(self.root))
        except (FileNotFoundError, InputDataError, OSError) as exc:
            self.add(
                "5",
                f"the golden folder holds more than {_INVENTORY_ENTRIES} entries or directories "
                f"more than {_INVENTORY_DEPTH} levels deep, so it is not inventoried"
                if isinstance(exc, OSError) and exc.errno == errno.EFBIG
                else "the golden folder holds a link or a special file",
            )
            return
        unlisted = present - indexed - {"manifest.json", self.index_path}
        if unlisted:
            files = count_phrase(
                len(unlisted),
                "file in the golden folder is not listed",
                "files in the golden folder are not listed",
            )
            self.add("5", f"{files} in the index")
            self.unlisted = (self.reasons[-1], tuple(sorted(unlisted)))
        for table, name in zip(_LOADER_TABLES, LOADER_CSV_NAMES, strict=True):
            row = self.index_rows.get(("final", table, table, "csv", ""))
            if row is not None and row.path != name:
                self.add(
                    "5", f"the final {table} CSV is not the loader file {name} at the top level"
                )

    def _row_matches(self, row: _IndexRow, data: bytes, area: str) -> bool:
        """Whether the read ``data`` match ``row``'s size, digest and row count (row 5); a file
        that does not is refused, and its reason names the binding, its stratum included."""
        label = f"the {_identity_label(row.identity)} file"
        about = [_binding_evidence(row.identity)]
        if len(data) != row.bytes or _sha256(data) != row.sha256:
            self.refused.add((area, row.path))
            self.add("5", f"{label} does not match its index row", concerns=about)
            return False
        if row.format in TABLE_FORMATS:
            rows = self._rows(area, row.path, row.format, data)
            if rows is None or rows != row.rows:
                self.refused.add((area, row.path))
                if rows is not None:
                    self.add("5", f"{label}'s rows differ from its index row", concerns=about)
                elif row.format == "sas7bdat":
                    self.add(
                        "5",
                        f"{label} cannot be read, so its rows cannot be counted",
                        concerns=about,
                    )
                else:
                    for problem in check_csv_bytes(data) or ("does not parse as CSV",):
                        self.add(
                            "5",
                            f"{label}: the CSV format check fails: {problem}",
                            concerns=about,
                        )
                return False
        return True

    def _metadata_columns(self, label: str, entry: Mapping[str, Any], data: bytes) -> None:
        """The manifest ``columns`` of a committed CSV that is no SAS table, the evidence index
        included, must be those :func:`metadata_csv_columns` computes from the file's verified
        bytes; any disagreement in a name, its order, a type or a length is a column-catalog
        mismatch (row 5, AAP 0.5.8, 0.6.3). ``label`` names the file by its role."""
        try:
            described = metadata_csv_columns(data)
        except ValueError:
            # A file that does not parse as CSV has no header to describe; that failure is
            # reported where the file is parsed.
            return
        if entry["columns"] != described:
            self.add(
                "5",
                f"{label}: the manifest's columns are not the file's header, each column char "
                "and as long as its longest value",
            )

    def _external(self) -> None:
        if self.scope != "full":
            return
        if self.external is None:
            self.add(
                "5",
                "no external evidence store was supplied (--external-evidence or "
                "$WPCT_EXTERNAL_EVIDENCE), so the subject-level evidence cannot be admitted",
            )
            self.store_reason = self.reasons[-1].text
            return
        if not _is_directory(self.external):
            self.add("5", "the external evidence store is not a directory reached without links")
            self.store_reason = self.reasons[-1].text
            self.external = None
            return
        placement = self._store_placement(self.external)
        if placement is not None:
            self.add(
                "5",
                f"the external evidence store {placement}, so no subject-level evidence is read "
                "from it",
            )
            self.store_reason = self.reasons[-1].text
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
            data, problem = self._read(
                self.external, row.path, size=row.bytes, file_format=row.format
            )
            # The binding's label names its table and stratum, so each stratum's file has its own
            # reason.
            label = f"the external {_identity_label(row.identity)} file"
            if data is None:
                if problem != "is missing":
                    self.refused.add(("external", row.path))
                self.add("5", f"{label} {problem}")
                continue
            if not self._row_matches(row, data, "external"):
                continue
            if row.format in TABLE_FORMATS:
                identity = (row.bytes, row.sha256, int(row.rows or 0))
                if matched[identity] >= external_entries[identity]:
                    self.refused.add(("external", row.path))
                    self.add("5", f"{label} matches no remaining external manifest entry")
                    continue
                matched[identity] += 1
            self.bound[row.identity] = data
        unmatched = sum((external_entries - matched).values())
        if unmatched:
            self.add(
                "5",
                f"the manifest lists {count_phrase(unmatched, 'external file')} the index does "
                "not bind",
            )

    def _store_placement(self, external: Path) -> str | None:
        """Why the external store ``external`` may not be read, or None (AAP 0.5.8, 0.8.3).

        Subject-level files live outside the checkout and apart from the golden folder, so the
        resolved store may not lie in the checkout, and it and ``--references`` may not lie one
        in the other, compared both ways.
        """
        try:
            store = Path(os.path.abspath(external)).resolve()
            references = Path(os.path.abspath(self.root)).resolve()
            checkout = Path(os.path.abspath(self.paths.repo_root)).resolve()
        except (OSError, RuntimeError):
            return "or --references cannot be resolved"
        if store.is_relative_to(checkout):
            return "lies inside the checkout"
        if store.is_relative_to(references) or references.is_relative_to(store):
            return "and --references lie one inside the other"
        return None

    def _raw_copy(self, row: _IndexRow) -> None:
        committed = self.bound.get(row.identity)
        if committed is None:
            return
        if not _SHA256.fullmatch(row.raw_sha256):
            self.add("5", f"the {row.run} {row.role} index row has no raw_sha256")
            return
        data, problem = self._read(self.external, raw_copy_path(row.path), file_format="text")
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
        """Read ``external_columns.csv`` (row 5): every row names an external native binding, a
        SAS column name, a type and a storage width SAS stores; each external table's columns
        are listed once each, exactly its reference table's columns with their types."""
        data = self.bound.get(("final", "external_columns", "", "csv", ""))
        if data is None:
            return
        try:
            header, records = parse_csv(data)
        except ValueError as exc:
            self.add("5", f"external_columns.csv {exc}")
            return
        if tuple(header) != EXTERNAL_COLUMNS_COLUMNS:
            self.add("5", "external_columns.csv does not have the column-catalog columns")
            return
        external = {
            (binding.role, binding.run, binding.table, binding.stratum): binding
            for binding in REQUIRED_EVIDENCE
            if not binding.committed and binding.format == "sas7bdat"
        }
        bad = stray = 0
        for record in records:
            value = dict(zip(header, record, strict=True))
            key = (value["role"], value["run"], value["table"], value["stratum"])
            column = catalog_column(value)
            if key not in external:
                stray += 1
            elif column is None:
                bad += 1
            else:
                self.catalog.setdefault(key, []).append(column)
        if bad:
            self.add("5", f"external_columns.csv has {count_phrase(bad, 'malformed row')}")
        if stray:
            self.add(
                "5",
                f"external_columns.csv has {count_phrase(stray, 'row')} on no external native "
                "table",
            )
        for key, binding in external.items():
            label = f"{binding.run} {binding.table}"
            if binding.stratum:
                label = f"{label} ({binding.stratum})"
            spec = REFERENCE_TABLES["glm_input" if binding.role == "glm_input" else binding.role]
            columns = self.catalog.get(key, [])
            names = Counter(column.name.upper() for column in columns)
            repeated = sorted(name for name, count in names.items() if count > 1)
            if repeated:
                self.add(
                    "5",
                    f"external_columns.csv lists a column of the {label} more than once: "
                    f"{_declared_names(repeated, spec)}",
                )
            described = {column.name.upper(): column.type for column in columns}
            wanted = {column.name.upper(): column.type for column in spec.columns}
            if described != wanted:
                differing = sorted(
                    name
                    for name in set(described) | set(wanted)
                    if described.get(name) != wanted.get(name)
                )
                self.add(
                    "5",
                    f"external_columns.csv does not describe exactly the columns and types of the "
                    f"{label}: {_declared_names(differing, spec)}",
                )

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
            # Every reason this table's files and their pairing give concerns the table.
            start, about = len(self.reasons), (run, table, "")
            hex_table = self._hex(run, role, table, stratum)
            self._csv_check(run, role, table, stratum)
            self._concern(start, about)
            if hex_table is None:
                continue
            self.hex_tables[(run, table)] = hex_table
            if run == "baseline":
                continue
            native = self._native_of(run, role, table, stratum)
            if native is not None:
                self.native_tables[(run, table)] = native
            spec = REFERENCE_TABLES["glm_input" if role == "glm_input" else role]
            if native is not None:
                # The one Shapes rule before the pair is read (AAP 0.5.6): a native file that does
                # not store each declared column once with its declared type is neither paired nor
                # admitted, so no check reads a column by a type it does not have. Its shape
                # problems, naming the table and the declared column, stand for it; each check
                # that depends on the table gives its reason that the table was not admitted.
                shape = table_shape(
                    table, spec, native, self.cardinality, hex_table=hex_table, stratum=stratum
                )
                if not shape.typed:
                    for problem in shape.problems:
                        self.add("4", problem)
                    self._concern(start, about)
                    continue
                self.shapes[(run, table)] = shape
            decoder = self.decoder
            if decoder is None and native is not None:
                # Without the verified decoder no missing cell can be decoded: the pair is
                # cross-checked through the table it gives itself, as a baseline pair is, so an
                # undecodable missing cell is never counted as a HEX16 and native disagreement.
                label = f"{table}{f' ({stratum})' if stratum else ''}"
                decoder, problems = _pair_decoder(label, spec, hex_table, native)
                for problem in problems:
                    self.add("5", problem)
            built = _build_sas_table(
                table,
                spec,
                stratum,
                hex_table,
                native,
                decoder,
                self.reasons,
                native_refused=native is None and self._native_refused(run, role, table, stratum),
            )
            self._concern(start, about)
            if built is not None:
                self.tables[(run, table)] = built
        self._loader_csv_check()
        if self.decoder is None:
            # The one reason the checks that read HEX16 values stand on while they are not run.
            self.add(
                "5",
                "missing cells cannot be decoded: the decoder check did not pass, so the HEX16 "
                "values are not established; each HEX16 and native pair's missing cells are "
                "checked only against one another, and the GLM input counts, the _FREQ_ "
                "cross-check and aliasing are not evaluated",
            )

    def _hex(self, run: str, role: str, table: str, stratum: str) -> HexTable | None:
        identity = (run, role, table, "hex16", stratum)
        if identity in self.hex_cache:
            return self.hex_cache[identity]
        data = self.bound.get(identity)
        parsed = None
        if data is not None:
            spec = REFERENCE_TABLES["glm_input" if role == "glm_input" else role]
            parsed, problems = parse_hex16_file(
                data, spec.key, declared_columns=[column.name for column in spec.columns]
            )
            for problem in problems:
                self.add("5", f"{run} {table}: {problem}")
            if parsed is not None:
                self._declared_columns(
                    identity, parsed.header, self._bound_native(run, role, table, stratum)
                )
        self.hex_cache[identity] = parsed
        return parsed

    def _csv_check(self, run: str, role: str, table: str, stratum: str) -> None:
        """The table CSV check of :func:`check_table_csv` and its manifest columns (row 5)."""
        identity = (run, role, table, "csv", stratum)
        data = self.bound.get(identity)
        if data is None:
            return
        spec = REFERENCE_TABLES["glm_input" if role == "glm_input" else role]
        native = self._bound_native(run, role, table, stratum)
        rows = (
            None
            if self.cardinality is None
            else spec.expected_rows(self.cardinality, stratum or None)
        )
        problems = check_table_csv(
            data,
            spec.name,
            rows=rows,
            native_columns=None if native is None else [column.name for column in native.columns],
        )
        for problem in problems:
            self.add("5", f"{run} {table} CSV: {problem}")
        try:
            header = parse_csv(data)[0]
        except ValueError:
            return
        self._declared_columns(identity, header, native)

    def _loader_csv_check(self) -> None:
        """Cross-check each bound loader CSV with its admitted final table, once every table pair
        is admitted (:func:`_loader_csv_problems`, row 5); each reason concerns the table, as the
        reasons of its CSV check do."""
        for table in _LOADER_TABLES:
            data = self.bound.get(("final", table, table, "csv", ""))
            if data is None:
                continue
            admitted = self.tables.get(("final", table))
            for problem in _loader_csv_problems(data, table, admitted, self.decoder):
                self.add("5", f"final {table} CSV: {problem}", concerns=[("final", table, "")])

    def _bound_native(self, run: str, role: str, table: str, stratum: str) -> NativeTable | None:
        """The bound native file of a table, or ``None``; :meth:`_native_of` reports its faults."""
        identity = (run, role, table, "sas7bdat", stratum)
        data = self.bound.get(identity)
        row = self.index_rows.get(identity)
        if data is None or row is None:
            return None
        return self._native("golden" if row.committed else "external", row.path, data)

    def _native_refused(self, run: str, role: str, table: str, stratum: str) -> bool:
        """Whether a table's native file was present and refused: bound but unreadable
        (:meth:`_native_of`), or rejected by the no-follow walk, its size, digest or row count
        before it could be bound. A file never bound because it is missing, or because no single
        index row binds it, is unavailable instead."""
        identity = (run, role, table, "sas7bdat", stratum)
        row = self.index_rows.get(identity)
        if row is None:
            return False
        if identity in self.bound:
            return True
        return ("golden" if row.committed else "external", row.path) in self.refused

    def _declared_columns(
        self,
        identity: tuple[str, str, str, str, str],
        header: Sequence[str],
        native: NativeTable | None,
    ) -> None:
        """The manifest's ``columns`` of a committed CSV or HEX16 table file (row 5).

        As the driver declares them, they are the file's header, in order, each column with the
        SAS type and storage length of its native column, or its reference type when the run binds
        no native file; a HEX16 pattern column, ``<KEY>_hex16`` included, is text 16 wide.
        """
        run, role, table, file_format, _stratum = identity
        row = self.index_rows.get(identity)
        if row is None or not row.committed:
            return
        entry = next(
            (e for e in self.manifest["files"] if e["committed"] and e["path"] == row.path), None
        )
        if entry is None or entry["format"] != file_format:
            return
        spec = REFERENCE_TABLES["glm_input" if role == "glm_input" else role]
        stored = {} if native is None else {column.name.upper(): column for column in native.columns}
        keys = {name.upper() for name in spec.key}
        expected: list[tuple[str, str, int | None]] = []
        for name in header:
            if file_format == "hex16" and name.upper() not in keys:
                expected.append((name, "char", 16))
                continue
            column = stored.get(name.upper())
            if column is not None:
                expected.append((name, column.type, column.length))
            else:
                kind = spec.column_type(name) or ("num" if spec.extra_numeric else "char")
                expected.append((name, kind, None))
        declared = [(column["name"], column["type"], column["length"]) for column in entry["columns"]]
        if len(declared) != len(expected) or any(
            have[:2] != want[:2] or (want[2] is not None and have[2] != want[2])
            for have, want in zip(declared, expected, strict=True)
        ):
            self.add(
                "5",
                f"{run} {table} {file_format}: the manifest's columns are not the file's header "
                "with its SAS types and storage lengths",
            )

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
        """Bind the inputs, the launcher and its settings copy to the capture revision, and the
        launcher instrumentation diff to its baseline revision and RUNBOOK section 11 (row 5)."""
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
            self.add(
                "5",
                "inputs.macros differs from the repository for "
                f"{count_phrase(len(differing), 'macro')}",
            )
        tested = manifest["run"]["git_sha_tested"]
        shown = revision_blob(tested, _LAUNCHER_RELATIVE, repo)
        launcher = shown.stdout if shown is not None and shown.ok else None
        # Once git gives no answer (not on PATH, not startable, timed out) nothing is known of
        # run.git_sha_tested: one reason names that cause rather than reasons blaming the manifest,
        # and no further git command is started, so a hanging git costs one timeout.
        unanswered = None if shown is None or shown.answered else shown.cause
        if unanswered is not None:
            self.add(
                "5",
                f"the launcher and HEAD cannot be checked against run.git_sha_tested: {unanswered}",
            )
        else:
            if launcher is None:
                self.add("5", "the launcher has no blob at run.git_sha_tested")
            elif _sha256(launcher) != inputs["launcher_sha256"]:
                self.add(
                    "5", "inputs.launcher_sha256 is not the launcher's blob at run.git_sha_tested"
                )
            ancestry = revision_ancestry(tested, "HEAD", repo)
            if ancestry is None or ancestry.exit_status == 1:
                self.add("5", "run.git_sha_tested is not an ancestor of HEAD")
            elif not ancestry.ok:
                self.add(
                    "5",
                    "git cannot tell whether run.git_sha_tested is an ancestor of HEAD: "
                    f"{ancestry.cause}",
                )
                if not ancestry.answered:
                    unanswered = ancestry.cause
        uploaded = self.bound.get(("final", "launcher_uploaded", "", "text", ""))
        raw_settings = self.bound.get(("raw", "launcher_settings_diff", "", "text", ""))
        if launcher is not None and uploaded is not None and raw_settings is not None:
            numfmt = manifest["sas"]["options"]["wpct_numfmt"]
            for problem in settings_copy_problems(
                launcher, uploaded, raw_settings, numfmt, attempt=manifest["run"]["attempt"]
            ):
                self.add("5", problem)
        if any(row.run == "baseline" for row in self.index_rows.values()):
            raw_instrumentation = self.bound.get(
                ("raw", "launcher_instrumentation_diff", "", "text", "")
            )
            runbook = (
                None if unanswered is not None else _blob_bytes(tested, _RUNBOOK_RELATIVE, repo)
            )
            if raw_instrumentation is None or runbook is None or launcher is None:
                self.add(
                    "5",
                    "the launcher instrumentation diff, or the launcher or RUNBOOK section 11 at "
                    "run.git_sha_tested, is unavailable",
                )
            else:
                _baseline, problems = bind_instrumentation_diff(
                    tested, launcher, raw_instrumentation, runbook, repo
                )
                for problem in problems:
                    self.add("5", problem)

    def _text(self, run: str, role: str) -> str | None:
        data = self.bound.get((run, role, "", "text", ""))
        return None if data is None else data.decode("latin-1")

    def _sas_environment(self) -> None:
        """Corroborate the manifest's ``sas`` block with the bound logs, and the bound control's and
        baseline's environment with the final run's.

        ``sas.sysvlong``, ``sas.sas_stat_release``, ``sas.encoding`` and the ``sas.options``
        ``ENCODING``, ``LOCALE``, ``wpct_encoding`` and ``wpct_numfmt`` must each equal every value
        the launcher's environment and settings records in the bound final program log state:
        SYSVLONG, the SAS/STAT line of PROC PRODUCT_STATUS, SYSENCODING, ENCODING, LOCALE,
        WPCT_ENCODING and WPCT_NUMFMT [WPCT-F.07.02_capture.sas:1168-1173]. ``java_version``,
        ``saspy_version`` and ``iom_host_configured`` have no SAS-log record and stay recorded
        strings. ``sas.host`` must equal every host record of the bound HEX16 log; a log without
        one leaves the host a recorded string, as a supplier's may (AAP 0.5.8). The bound control
        program log, and the baseline program log whenever baseline roles are bound, must state
        the final run's environment (:func:`environment_agreement`, AAP 0.5.5, 0.5.6); a bound log
        that is missing is acceptance's row-4 reason. A missing or disagreeing record is a row-5
        reason naming the field, never its value. The verdict's release label is set only once
        both release fields are corroborated (AAP 0.6.4, 0.6.6).
        """
        sas = self.manifest["sas"]
        options = sas["options"]
        hex16 = self._text("final", "hex16_log")
        if hex16 is not None and any(host != sas["host"] for host in host_records(hex16)):
            self.add(
                "5", "sas.host differs from the SYSHOSTNAME of the bound HEX16 log's host record"
            )
        program = self._text("final", "program_log")
        if program is None:
            return
        records = environment_records(program)
        corroborated = set()
        for key, expected, stated, record in (
            ("sysvlong", sas["sysvlong"], "sysvlong", "SYSVLONG"),
            (
                "sas_stat_release",
                sas["sas_stat_release"],
                "sas_stat_release",
                "SAS/STAT release of PROC PRODUCT_STATUS",
            ),
            ("encoding", sas["encoding"], "sysencoding", "SYSENCODING"),
            ("options.ENCODING", options["ENCODING"], "encoding", "ENCODING"),
            ("options.LOCALE", options["LOCALE"], "locale", "LOCALE"),
            ("options.wpct_encoding", options["wpct_encoding"], "wpct_encoding", "WPCT_ENCODING"),
            ("options.wpct_numfmt", options["wpct_numfmt"], "wpct_numfmt", "WPCT_NUMFMT"),
        ):
            values = records[stated]
            if not values:
                self.add(
                    "5", f"sas.{key} is not corroborated: the bound program log states no {record}"
                )
            elif any(value != expected for value in values):
                self.add("5", f"sas.{key} differs from the {record} the bound program log states")
            else:
                corroborated.add(key)
        if {"sysvlong", "sas_stat_release"} <= corroborated:
            self.release = (sas["sysvlong"], sas["sas_stat_release"])
        bound_runs = [("control", "control_program_log")]
        if any(row.run == "baseline" for row in self.index_rows.values()):
            bound_runs.append(("baseline", "baseline_program_log"))
        for run, role in bound_runs:
            bound = self._text(run, role)
            if bound is None:
                continue
            for problem in environment_agreement(program, bound, run="final", bound=run):
                self.add("5", problem)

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
        # A missing artefact skips only the checks that read it; every other condition is still
        # recomputed, so every admission reason is reported (AAP 0.6.4).
        self._missing_texts(
            "final",
            (
                ("session log", session),
                ("program log", program),
                ("HEX16 log", hex16),
                ("program listing", listing),
            ),
        )
        for problem in completion_status(session) if session is not None else ():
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
        logs = [text for text in (session, program, hex16) if text is not None]
        errors = sum(len(error_lines(text)) for text in logs)
        if log["error_count"] != 0:
            self.add("4", "the manifest's log.error_count is not 0 (a partial capture)")
        if errors:
            for problem in _error_line_problems(
                (("session", session), ("program", program), ("HEX16", hex16))
            ):
                self.add("4", problem)
        elif len(logs) == 3 and log["error_count"] != errors:
            self.add("4", "the manifest's log.error_count differs from the logs")
        for name, text in (("session", session), ("program", program), ("HEX16", hex16)):
            if text is None:
                continue
            lines = row_count_warnings(text)
            if lines:
                self.add(
                    "4",
                    f"the {name} log holds "
                    f"{count_phrase(len(lines), 'launcher row-count warning')}",
                )
        for problem in check_staged_diff(self._text("final", "staged_diff") or "", "instrumented"):
            self.add("4", f"final staged copy: {problem}")
        self._control_acceptance(program, listing)
        self._baseline_acceptance()
        self._glm_input_consistency()
        control_program = self._text("control", "control_program_log")
        if session is None or program is None or hex16 is None:
            # The warning classes and the manifest's log.warnings need all three logs.
            return
        lines = _warning_lines(
            session_log=session,
            program_log=program,
            hex16_log=hex16,
            control_program_log=control_program,
            capture_attempt=self.attempts.get("final", ""),
            control_attempt=self.attempts.get("control", ""),
        )
        self.warnings = _warning_classes(lines)
        self.shown_warnings = _warning_classes(
            (kind, log, self._shown_warning(log, text)) for kind, log, text in lines
        )
        if self.warnings.rejecting:
            rejecting = count_phrase(
                len(self.warnings.rejecting), "warning rejects", "warnings reject"
            )
            self.add("4", f"{rejecting} the capture")
        for text in self.shown_warnings.unexpected:
            self.reasons.append(_warning(f"unexpected capture warning: {text}"))
        if list(self.warnings.expected) != list(log["warnings"]):
            self.add(
                "4", "the manifest's log.warnings differs from the expected warnings in the logs"
            )

    def _shown_warning(self, log: str, text: str) -> str:
        """A warning line of the final ``log`` as a reason or the report may show it.

        No text of a log that failed the subject scan is shown, and a line that holds a secret
        value of this run or a subject value of the Python outcome or the external store, in any
        byte form either takes (:meth:`ProtectedValues.held_by` over the line's bytes), is
        replaced by a note saying so. Any other line is shown redacted
        (:func:`_environment_redact`), so a local or SAS OnDemand path it names takes its token.
        """
        if ("final", _WARNING_LOG_ROLES[log], "", "text", "") in self.scan_rejected:
            return _NOT_SHOWN_SCANNED
        if self.protected.held_by(text):
            return _NOT_SHOWN_PROTECTED
        return _environment_redact(text, self.paths)

    def _control_acceptance(self, program: str | None, listing: str | None) -> None:
        """Control acceptance and agreement; each check runs when the artefacts it reads are
        bound, and every missing one is named."""
        control_session = self._text("control", "control_session_log")
        control_program = self._text("control", "control_program_log")
        control_listing = self._text("control", "control_listing")
        control_diff = self._text("control", "control_staged_diff")
        self._missing_texts(
            "control",
            (
                ("session log", control_session),
                ("program log", control_program),
                ("listing", control_listing),
                ("staged diff", control_diff),
            ),
        )
        if control_diff is not None:
            for problem in check_staged_diff(control_diff, "control"):
                self.add("4", f"control staged copy: {problem}")
        if (
            control_session is not None
            and control_program is not None
            and control_listing is not None
        ):
            for problem in control_accepted(
                control_session,
                control_program,
                control_listing,
                paths=self.paths,
                history=self.history,
            ):
                self.add("4", f"control: {problem}")
        if program is not None and control_program is not None:
            for problem in control_agreement(
                program,
                control_program,
                capture_attempt=self.attempts.get("final", ""),
                control_attempt=self.attempts.get("control", ""),
            ):
                self.add("4", f"control agreement: {problem}")
        if listing is not None and control_listing is not None:
            for problem in listing_agreement(listing, control_listing):
                self.add("4", f"control agreement: {problem}")

    def _missing_texts(self, run: str, texts: Sequence[tuple[str, str | None]]) -> None:
        """One row-4 reason naming every text artefact of ``run`` that is not bound."""
        missing = [name for name, text in texts if text is None]
        if missing:
            verb = "is" if len(missing) == 1 else "are"
            self.add("4", f"the {run} {', '.join(missing)} {verb} missing")

    def _baseline_acceptance(self) -> None:
        """The baseline's acceptance recomputed from its own bound logs and listing (AAP 0.5.5,
        0.5.6) whenever baseline roles are bound: completion, no ERROR lines, no row-count warning,
        and agreement of its program log and listing with the bound control's, before its HEX16
        files serve as the noninterference reference (baseline agreement)."""
        if not any(row.run == "baseline" for row in self.index_rows.values()):
            return
        session = self._text("baseline", "baseline_session_log")
        program = self._text("baseline", "baseline_program_log")
        listing = self._text("baseline", "baseline_listing")
        self._missing_texts(
            "baseline",
            (("session log", session), ("program log", program), ("listing", listing)),
        )
        for problem in completion_status(session) if session is not None else ():
            self.add("4", f"baseline: {problem}")
        for problem in _error_line_problems((("session", session), ("program", program))):
            self.add("4", f"baseline: {problem}")
        for name, text in (("session", session), ("program", program)):
            if text is None:
                continue
            lines = row_count_warnings(text)
            if lines:
                self.add(
                    "4",
                    f"baseline: the {name} log holds "
                    f"{count_phrase(len(lines), 'launcher row-count warning')}",
                )
        control_program = self._text("control", "control_program_log")
        control_listing = self._text("control", "control_listing")
        if program is not None and control_program is not None:
            for problem in control_agreement(
                program,
                control_program,
                capture_attempt=self.attempts.get("baseline", ""),
                control_attempt=self.attempts.get("control", ""),
            ):
                self.add("4", f"baseline control agreement: {problem}")
        if listing is not None and control_listing is not None:
            for problem in listing_agreement(listing, control_listing):
                self.add("4", f"baseline control agreement: {problem}")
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
        """Each admitted table's declared shape and cardinality (:func:`table_shape`), each XPX
        and InvXPX table's binding to its run's ParameterEstimates, and each baseline HEX16 file's
        rows, against the pinned cardinality (AAP 0.5.6 Shapes, Row counts), in both scopes.

        :meth:`_tables` applied :func:`table_shape` to each native file before pairing it and
        admitted none whose declared columns are not each stored once with their declared types,
        so every admitted table here is typed; this reports the shape problems of each one.
        """
        for identity in self.tables:
            shape = self.shapes.get(identity)
            if shape is not None:
                for problem in shape.problems:
                    self.add("4", problem, concerns=[(*identity, "")])
        for (run, _name), table in self.tables.items():
            if table.spec.extra_numeric:
                self._matrix_shape(run, table)
        for (run, name), hex_table in self.hex_tables.items():
            if run != "baseline":
                continue
            expected = REFERENCE_TABLES[name].expected_rows(self.cardinality)
            if hex_table.rows != expected:
                self.add("4", f"baseline {name}: HEX16 rows differ from the {expected} expected")
        compared = [
            self.tables.get(("final", name))
            for name in ("css_anadata", "css_stats", "summary_sums", "parameter_estimates")
        ]
        if not self.tables:
            self.add("5", "empty comparison: no captured table was admitted")
        elif not any(table is not None and table.rows for table in compared):
            self.add("5", "empty comparison: the compared SAS tables hold no rows")

    def _matrix_shape(self, run: str, matrix: _SasTable) -> None:
        """Bind each stratum's XPX or InvXPX rows and columns, by label, to the same run's
        ParameterEstimates parameters and the pinned response (AAP 0.5.4, 0.5.6 Shapes): an
        unrelated, extra or missing matrix row or column is a shape difference."""
        estimates = self.tables.get((run, "parameter_estimates"))
        dependent = wpct_f_07_02.Config().c_var
        for label in _STRATUM_LABELS:
            parameters = None if estimates is None else _parameter_rows(estimates, label)
            if not parameters:
                cause = (
                    "parameter_estimates was not admitted"
                    if estimates is None
                    else "parameter_estimates gives the stratum no parameters, or a Parameter "
                    "label that is blank, unsplittable or repeated"
                )
                self.add(
                    "5",
                    f"{matrix.name} ({label}): its rows and columns cannot be bound: {cause}",
                    concerns=[(run, matrix.name, label), (run, "parameter_estimates", "")],
                )
                continue
            problem = _bind_matrix(matrix, label, parameters, dependent)[1]
            if problem:
                # One stratum's binding: the other stratum's rows of the matrix stand.
                self.add("4", problem, concerns=[(run, matrix.name, label)])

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
        if self.decoder is not None:
            # Without the verified decoder the HEX16 values the counts read are not established
            # (AAP 0.5.7); _tables states that they are not evaluated.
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
        self.bridge, problems = compute_bridge(
            program, listing, paths=self.paths, history=self.history
        )
        for problem in problems:
            self.add("5", f"historical bridge: {problem}")
        if self.bridge is not None and self.bridge.as_manifest() != self.manifest["bridge"]:
            self.add(
                "5",
                "the manifest's bridge differs from the bridge recomputed from the bound log and "
                "listing",
            )

    def _aliasing(self) -> None:
        """Establish each stratum's SAS aliasing from the replica fit and InvXPX (AAP 0.6.1), or
        add the row-5 reason naming the stratum and the missing evidence.

        Evidence that an admission reason concerns, for the whole table or for the stratum
        (:meth:`_withdrawn`), was not admitted, so it establishes nothing even where its tables
        were built: the stratum's aliasing is then unestablished and its ``ALIASED`` comparison
        is not made (AAP 0.6.4).
        """
        if self.decoder is None:
            # The HEX16 bits aliasing reads are not established without the verified decoder
            # (AAP 0.5.7); _tables states that it is not evaluated.
            return
        estimates = self.tables.get(("final", "parameter_estimates"))
        replica = self.tables.get(("final", "glm_replica_estimates"))
        inverse = self.tables.get(("final", "glm_invxpx"))
        absent = [
            name
            for name, table in (
                ("parameter_estimates", estimates),
                ("glm_replica_estimates", replica),
                ("glm_invxpx", inverse),
            )
            if table is None
        ]
        dependent = wpct_f_07_02.Config().c_var
        for label in _STRATUM_LABELS:
            established, problem = None, f"missing evidence: {', '.join(absent)}, not admitted"
            if estimates is not None and replica is not None and inverse is not None:
                established, problem = _established_aliasing(
                    label, estimates, replica, inverse, dependent
                )
            withdrawn = self._withdrawn(label)
            if established is not None and withdrawn:
                established, problem = None, (
                    f"missing evidence: {', '.join(withdrawn)}, not admitted"
                )
            if established is None:
                self.add("5", f"aliasing unestablished for {label}: {problem}")
                self.unestablished_aliasing.append((label, self.reasons[-1]))
            else:
                self.aliasing[label] = established

    def _freq_cross_check(self) -> None:
        """``summary_sums._FREQ_`` must equal the external ``css_anadata`` counts (row 5).

        Both sides are SAS evidence, so this is part of full admission: it runs whatever the
        Python run gave and before any quantity is compared (AAP 0.6.1, entry #3). A table that
        was not admitted, or that lacks a stratum column, already stands as its own reason, and
        without the verified decoder the check is not evaluated, as :meth:`_tables` states.
        """
        sums = self.tables.get(("final", "summary_sums"))
        anadata = self.tables.get(("final", "css_anadata"))
        if (
            self.decoder is None
            or sums is None
            or anadata is None
            or not sums.has("_FREQ_")
            or not all(anadata.has(column) for column in _SPEC_ANADATA.count_strata)
        ):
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
            self.add(
                "5",
                "summary_sums._FREQ_ differs from the per-stratum counts of the external "
                "css_anadata",
            )

    def _findings(self) -> None:
        """Admit the triage findings; a row whose cause or detail holds a secret value or a
        subject value of the external store is rejected under row 5 and never admitted. No row of
        a findings file that failed the subject scan, a row-5 reason already, is admitted, so
        none of its text is shown."""
        if "evidence" not in self.manifest:
            return
        identity = ("final", "triage_findings", "", "csv", "")
        data = self.bound.get(identity)
        if data is None:
            return
        findings, problems = _parse_findings(data, protected=self.protected)
        for problem in problems:
            self.add("5", f"triage_findings.csv: {problem}")
        if identity not in self.scan_rejected:
            self.findings = findings

    # --- the result ---------------------------------------------------------------------------

    def _subject_values(self) -> None:
        """The subject values no output may show: every ``STUDYID`` and ``USUBJID`` value of each
        ``css_anadata`` and ``glm_input`` native file read, a withdrawn table's included, taken
        only from a column the file stores as character, so no column is read by a type it does
        not have, beside the values the run seeded (:meth:`protect_subjects`)."""
        values: set[str] = set(self.seeded_subjects)
        for (_run, name), native in self.native_tables.items():
            if name != "css_anadata" and not name.startswith("glm_input_"):
                continue
            for column in native.columns:
                if column.name.upper() not in ("STUDYID", "USUBJID") or column.type != "char":
                    continue
                found = _find_column(native.frame.columns, column.name)
                if found is not None:
                    values.update(text for text in map(_trim, native.frame[found].tolist()) if text)
        self.subject_values = frozenset(values)
        self.protected = ProtectedValues.of(_secret_values(), self.subject_values)

    def _subject_scan(self) -> None:
        """Back each committed index row's ``subject_scan`` label with the scan it records.

        The index records ``pass`` for every row it admits (AAP 0.5.8); here a bound committed
        file passes only when its bytes hold no subject value of the external store or of the
        run's Python outcome (:meth:`protect_subjects`) and no secret value of this run (as a whole
        token), in any byte form either takes
        (:meth:`ProtectedValues.held_by`), and a table file has no ``STUDYID`` or ``USUBJID``
        column. A failure is row 5 and names the binding, never the value, and no text quoted from
        the file is shown. In the committed scope no store is read, so only secrets and columns
        are scanned.
        """
        for identity in sorted(self.index_rows):
            row = self.index_rows[identity]
            data = self.bound.get(identity)
            if not row.committed or data is None:
                continue
            if self.protected.held_by(data) or {"STUDYID", "USUBJID"} & self._column_names(
                row, data
            ):
                self.scan_rejected.add(identity)
                self.add(
                    "5",
                    f"{_identity_label(identity)}: the committed file fails the subject scan its "
                    "index row records as passed",
                )

    def _native_text_scan(self) -> None:
        """Scan the character data of each bound committed native file as it is decoded, trailing
        blanks removed (:func:`_trim`), as :meth:`_subject_scan` scans the file's bytes.

        A compressed native file holds a character value only in its decoded form, and a non-key
        character cell has no HEX16 counterpart, yet the coverage map shows an aggregate entry's
        decoded character values (AAP 0.5.8, 0.7.3). A cell that holds a protected value of this
        run, a secret value as a whole token or a subject value, in any byte form
        (:meth:`ProtectedValues.held_by`), fails the scan: row 5 naming the binding, never the
        value, and no text quoted from the file is shown. A binding whose bytes already failed the
        scan is not scanned again. The external native files hold the subject values themselves,
        and no output shows their text.
        """
        for identity in sorted(self.index_rows):
            row = self.index_rows[identity]
            data = self.bound.get(identity)
            if (
                not row.committed
                or row.format != "sas7bdat"
                or data is None
                or identity in self.scan_rejected
            ):
                continue
            native = self._native("golden", row.path, data)
            if native is None:
                continue
            held = False
            for column in native.columns:
                found = _find_column(native.frame.columns, column.name)
                if column.type != "char" or found is None:
                    continue
                if any(self.protected.held_by(_trim(value)) for value in native.frame[found]):
                    held = True
                    break
            if held:
                self.scan_rejected.add(identity)
                self.add(
                    "5",
                    f"{_identity_label(identity)}: the committed file's decoded character data "
                    "fails the subject scan its index row records as passed",
                )

    def _folder_scan(self) -> None:
        """Scan the folder's own committed files, ``manifest.json`` and the evidence index, which
        no index row binds (AAP 0.5.8), as :meth:`_subject_scan` scans the bound ones: neither may
        hold a secret value of this run as a whole token or a subject value of the external store,
        in any byte form (:meth:`ProtectedValues.held_by`). Neither is a table, so the column rule
        does not apply.

        It runs whichever stage admission stopped at, once the manifest is valid, and scans the
        index once one is identified, with the subject values when the store was read. A failure
        is row 5 naming the file by its role, never the value or the index's path, and nothing
        read from the file is shown (:meth:`_result`).
        """
        if self.manifest_bytes is not None and self.protected.held_by(self.manifest_bytes):
            self.manifest_scan_failed = True
            self.add("5", "manifest.json: the committed file fails the subject scan")
        index = self.committed_bytes.get(self.index_path) if self.index_path else None
        if index is not None and self.protected.held_by(index):
            self.index_scan_failed = True
            self.add("5", "the evidence index: the committed file fails the subject scan")

    def _column_names(self, row: _IndexRow, data: bytes) -> set[str]:
        """The upper-cased column names of a committed table file; none for another format, or
        for a file that does not parse, which its own check reports."""
        if row.format in ("csv", "hex16"):
            try:
                return {name.upper() for name in parse_csv(data)[0]}
            except ValueError:
                return set()
        if row.format == "sas7bdat":
            native = self._native("golden", row.path, data)
            return set() if native is None else {column.name.upper() for column in native.columns}
        return set()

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
        # Nothing read from a manifest or an index that failed the subject scan is shown.
        shown_manifest = valid and not self.manifest_scan_failed
        shown_rows = {} if self.index_scan_failed else self.index_rows
        # A committed path is named only once its file was opened and matched its index row.
        committed_files = tuple(
            sorted(
                (_shown_committed_path(row, self), row.sha256)
                for row in shown_rows.values()
                if row.committed and row.identity in self.bound
            )
        )
        external_files = tuple(
            sorted(
                (
                    " ".join(part for part in (row.run, row.role, row.format, row.stratum) if part),
                    row.sha256,
                )
                for row in shown_rows.values()
                if not row.committed
            )
        )
        subject = None
        hex_row = shown_rows.get(("final", "css_anadata", "css_anadata", "hex16", ""))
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
            release=self.release if shown_manifest else None,
            manifest_sha256=self.manifest_sha if shown_manifest else None,
            bridge=self.bridge,
            committed_files=committed_files,
            external_files=external_files,
            warnings=self.shown_warnings,
            subject_evidence=subject,
            capture_revision=manifest["run"]["git_sha_tested"] if shown_manifest else None,
            store_reason=self.store_reason,
            unestablished_aliasing=tuple(self.unestablished_aliasing),
            aliasing_evidence=self._aliasing_evidence(),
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
    if value["format"] in TABLE_FORMATS and not value["rows"]:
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


def _is_evidence_index(data: bytes | None) -> bool:
    """Whether ``data`` parses as a CSV whose header is exactly :data:`EVIDENCE_INDEX_COLUMNS`."""
    if data is None:
        return False
    try:
        header = parse_csv(data)[0]
    except ValueError:
        return False
    return tuple(header) == EVIDENCE_INDEX_COLUMNS


def _identity_label(identity: tuple[str, str, str, str, str]) -> str:
    """A binding's ``run role table format stratum`` label; the table is shown when it is not the
    role's own name, and empty parts are left out."""
    run, role, table, file_format, stratum = identity
    parts = (run, role, "" if table == role else table, file_format, stratum)
    return " ".join(part for part in parts if part)


def _binding_evidence(identity: tuple[str, str, str, str, str]) -> tuple[str, str, str]:
    """The ``(run, table, stratum)`` a reason about the binding ``identity`` concerns
    (:meth:`_Admitter._concern`): the whole of its table, or of its role's artefact when it binds
    no table."""
    run, role, table, _format, _stratum = identity
    return (run, table or role, "")


#: A path below the golden folder that an admission reason may show: components of ASCII letters,
#: digits, ``.``, ``_`` and ``-``, none leading with ``.`` or ``-``, 128 characters in all at most.
_SHOWN_PATH = re.compile(
    r"(?=.{1,128}\Z)[A-Za-z0-9_][A-Za-z0-9._-]*(?:/[A-Za-z0-9_][A-Za-z0-9._-]*)*"
)


#: A SAS column name (``VALIDVARNAME=V7``) and a storage width as ``external_columns.csv`` writes
#: them; SAS stores a numeric in 3 to 8 bytes and a character value in 1 to 32,767.
_SAS_NAME = re.compile(r"[A-Za-z_][A-Za-z0-9_]{0,31}")
_CATALOG_LENGTH = re.compile(r"[1-9][0-9]{0,4}")
_STORAGE_WIDTHS: Mapping[str, range] = MappingProxyType(
    {"num": range(3, 9), "char": range(1, 32768)}
)


def is_sas_name(text: str) -> bool:
    """Whether ``text`` is a SAS name under ``VALIDVARNAME=V7``: a letter or underscore followed by
    at most 31 letters, digits or underscores, as a column or member name of a catalog row."""
    return _SAS_NAME.fullmatch(text) is not None


def catalog_column(value: Mapping[str, str]) -> NativeColumn | None:
    """The column one ``external_columns.csv`` row describes, or ``None`` when its name is no SAS
    name, or its type or storage width is one SAS does not store."""
    kind, length = value["type"], value["length"]
    if (
        kind not in _STORAGE_WIDTHS
        or not is_sas_name(value["column"])
        or not _CATALOG_LENGTH.fullmatch(length)
        or int(length) not in _STORAGE_WIDTHS[kind]
    ):
        return None
    return NativeColumn(value["column"], kind, int(length))


def _row_stratum(table: _SasTable, row: int) -> str:
    """The stratum label of one row of a table carrying ``PARAMCD`` and ``ATPTN``; ``""`` unless
    the table holds ``PARAMCD`` as text and ``ATPTN`` as patterns, their declared types."""
    if "PARAMCD" not in table.char or "ATPTN" not in table.num:
        return ""
    pattern = table.patterns("ATPTN")[row]
    if _non_finite(pattern):
        return ""
    return _stratum_label(table.texts("PARAMCD")[row], _bits_float(pattern))


#: The final logs whose WARNING lines are classified, by the log name :func:`_warning_lines` gives.
_WARNING_LOG_ROLES: Mapping[str, str] = MappingProxyType(
    {"session": "session_log", "program": "program_log", "hex16": "hex16_log"}
)
#: The notes that stand for a warning line no output shows (:meth:`_Admitter._shown_warning`).
_NOT_SHOWN_PROTECTED = "(text not shown: it holds a secret or a subject value)"
_NOT_SHOWN_SCANNED = "(text not shown: its log fails the subject scan)"


def _shown_committed_path(row: _IndexRow, admitter: _Admitter) -> str:
    """A bound committed path for the report: the path when it holds no secret or subject value
    in any byte form (:meth:`ProtectedValues.held_by`), else its role."""
    if admitter.protected.held_by(row.path):
        label = f"{row.run} {row.role} {row.format}"
        return f"(the {label} path is not shown: it holds a secret or a subject value)"
    return row.path


#: The ``references`` label of stdout, ``--json`` and the report when the ``--references`` path
#: holds a secret or a subject value (:func:`_shown_references`).
_REFERENCES_NOT_SHOWN = "(the --references path is not shown: it holds a secret or a subject value)"


def _shown_references(label: str, protected: ProtectedValues) -> str:
    """A ``--references`` path for an output, or :data:`_REFERENCES_NOT_SHOWN` when it holds a
    ``SODA_USER`` or ``SODA_PASSWORD`` value or a subject value of the admitted store in any byte
    form (:meth:`ProtectedValues.held_by`)."""
    return _REFERENCES_NOT_SHOWN if protected.held_by(label) else label


# --- Capture acceptance (AAP 0.5.6): the functions the driver applies and admission recomputes ---

_CAPTURE_SUCCESS = re.compile(r"^NOTE: \(WPCT CAPTURE\) Capture finished with SYSCC=(\d+):")
_CAPTURE_FAILURE = re.compile(r"^ERROR: \(WPCT CAPTURE\) Capture failed with SYSCC=(\d*)")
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
#: Any echoed line of an included file: ``<n> +<source>``, or ``<n> !+<source>`` continuing a long
#: one.
_INCLUDED_SOURCE = re.compile(r"^\d+ +!?\+")
#: Any echoed source line, its text in ``text``: an included file's (:data:`_INCLUDED_SOURCE`), or
#: a line the job itself echoes (``<n> <source>``, ``<n> ! <source>`` continuing it), as in the
#: 2016 log.
_ECHOED_SOURCE = re.compile(r"^\d+ +!?\+?(?P<text>.*)$")


class _Finish(NamedTuple):
    """What runs after the included copy in one run kind's program log (AAP 0.5.6)."""

    #: The finish as a reason names it.
    name: str
    #: Any record of it: an MPRINT line of its macro, or its call as the job echoes it.
    record: re.Pattern[str]
    #: Its call as the job echoes it, at level 0 and never as a line of the included copy.
    call: re.Pattern[str]
    #: The first MPRINT record of one invocation: the OPTIONS statement the macro opens with, which
    #: restores the saved SYNTAXCHECK setting and occurs nowhere else in the macro.
    opening: re.Pattern[str]


def _finish(name: str, macro: str) -> _Finish:
    mprint = rf"^MPRINT\((?:[^)]*\.)?{macro}\):"
    call = rf"^\d+ +%{macro}\b"
    return _Finish(
        name,
        re.compile(rf"{mprint}|{call}", re.IGNORECASE),
        re.compile(call, re.IGNORECASE),
        re.compile(rf"{mprint} +options +(?:no)?syntaxcheck *;", re.IGNORECASE),
    )


#: What runs after the included copy, by the run kind whose program log it ends: the launcher's
#: ``%wpct_finish`` [WPCT-F.07.02_capture.sas:1605-1612] for a capture or baseline, the driver's
#: control epilogue ``%wpct_oda_control_finish`` for the control. The launcher's call is not
#: echoed, so its first record is the MPRINT line of the OPTIONS statement the macro opens with;
#: the control job echoes its call before that line.
_FINISH_RECORDS: Mapping[bool, _Finish] = MappingProxyType(
    {
        False: _finish("%wpct_finish", "WPCT_FINISH"),
        True: _finish("the control epilogue", "WPCT_ODA_CONTROL_FINISH"),
    }
)
#: SAS's records of the %INCLUDE nesting that close the included copy. Their level is the depth
#: at which the job includes the copy (1 for the control, 2 under the launcher), not program output.
_INCLUDE_LEVEL_NOTE = re.compile(r"^NOTE: %INCLUDE \(level \d+\) (?:ending|resuming)\.$")
#: Any %INCLUDE record of SAS: a file opened, ending or resuming.
_INCLUDE_RECORD = re.compile(r"^NOTE: %INCLUDE \(level \d+\) ")
#: The process-time note that completes a step, naming its kind: ``DATA statement`` or
#: ``PROCEDURE <name>``.
_STEP_COMPLETION = re.compile(
    r"^NOTE: (?:(?P<data>DATA) statement|PROCEDURE (?P<proc>\w+)) used \(Total process time\):$"
)
#: The first word of a DATA or PROC statement, either of which opens a step; ``proc`` captures the
#: procedure's name when the statement names it on the same line.
_STEP_OPENING = re.compile(
    r"(?:(?P<data>data)|proc(?:\s+(?P<proc>\w+))?)(?=[\s;]|$)", re.IGNORECASE
)
_MACRO_WORD = re.compile(r"%(\w+)")
#: The macro statements, each of which ends at its semicolon. Any other ``%name`` that starts a
#: statement is a macro call, which ends with its argument list.
_MACRO_STATEMENTS = frozenset(
    {
        "abort", "copy", "display", "do", "else", "end", "global", "goto", "if", "include",
        "input", "keydef", "let", "local", "put", "return", "symdel", "syscall", "sysexec",
        "sysmacdelete", "sysmstoreclear", "sysrput", "then", "until", "while", "window",
    }
)
_STEP_END = re.compile(r"^NOTE: .*used \(Total process time\):$")
_MPRINT = re.compile(r"^MPRINT\(([^)]*)\): +(.*)$")
_RESERVED_NOTE = re.compile(r"\b(?:WORK\._WPCT_\w*|WPCTCAP\.\w+)", re.IGNORECASE)
_CONTROL_FINISHED = "NOTE: (WPCT ODA) Control finished with SYSCC=0."
_CONTROL_SUCCESS = re.compile(r"^NOTE: \(WPCT ODA\) Control finished with SYSCC=(\d+)\.$")
_CONTROL_HALTED = re.compile(r"^ERROR: \(WPCT ODA\) Control halted")
_ATTEMPT_MASK = "<ATTEMPT>"
#: The folder below its attempt folder that a run's program writes into (AAP 0.5.2, 0.5.3): the
#: launcher's ``wpct_workdir`` ``work/`` for a capture or baseline, ``control/`` for the control.
_LAUNCHER_RUN_FOLDER = "work"
_CONTROL_RUN_FOLDER = "control"
_RUN_FOLDER_MASK = f"{_ATTEMPT_MASK}/<RUN>"
#: A page-header date-time stamp, in either of two forms. The first is the traditional
#: ``HH:MM Weekday, Month D, YYYY``. The second, ``Weekday, Month DD, YYYY HH:MM:SS AM`` with the
#: day right-aligned in two characters, is the page header observed on SAS 9.4M9
#: (9.04.01M9P060525) on SAS OnDemand.
_DATE_TIME = (
    r"(?:\d{1,2}:\d{2} (?:Monday|Tuesday|Wednesday|Thursday|Friday|Saturday|Sunday), "
    r"(?:January|February|March|April|May|June|July|August|September|October|November|December) "
    r"\d{1,2}, \d{4}"
    r"|(?:Monday|Tuesday|Wednesday|Thursday|Friday|Saturday|Sunday), "
    r"(?:January|February|March|April|May|June|July|August|September|October|November|December)"
    r" +\d{1,2}, \d{4} \d{2}:\d{2}:\d{2} [AP]M)"
)
#: The first line of a listing page as SAS prints it after the page's form feed: the title, then
#: the date-time stamp and the page number at the right margin, as observed on SAS 9.4M9
#: (``The SAS System ... Wednesday, December  2, 2026 12:29:00 AM   1``) and in the 2016 listing.
_PAGE_HEADER = re.compile(rf"^\f?(?:.*\S +| *){_DATE_TIME} +\d+ *$")
#: The two-line form, used when the stamp does not fit beside a long title: the title and the page
#: number, then the next line (blank or the second title) ending with the stamp at the right margin,
#: as on the 2016 listings' later pages.
_PAGE_NUMBER_LINE = re.compile(r"^\f?.*\S +\d+ *$")
_PAGE_DATE_LINE = re.compile(rf"^(?:.*\S +| *){_DATE_TIME} *$")


def syscc_value(text: str) -> int | None:
    """The SYSCC a completion record prints, as SAS prints an integer; ``None`` for any other
    text, so a value no check reads as 0 is never recorded as 0."""
    return int(text) if re.fullmatch(r"0|[1-9][0-9]{0,17}", text) else None


def completion_record(session_log: str) -> CompletionRecord:
    """Parse the launcher's completion records in a session log (AAP 0.5.6 Completion).

    The log must hold exactly one launcher status record, in the success form ``NOTE: (WPCT
    CAPTURE) Capture finished with SYSCC=0:``, and no ``ERROR: (WPCT CAPTURE) Capture failed with
    SYSCC=`` record anywhere. The record alone never shows the program ran without ERRORs; the logs
    are scanned for those separately (:func:`error_lines`).

    The SYSCC is the last failure record's whenever one stands, so a success record beside it is
    never taken; else the success record's when it is the only status record; else ``None``.
    """
    lines = text_lines(session_log)
    successes = [match for match in map(_CAPTURE_SUCCESS.match, lines) if match]
    failed = [match for match in map(_CAPTURE_FAILURE.match, lines) if match]
    failures = len(failed)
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
    if failed:
        syscc = syscc_value(failed[-1][1])
    elif len(successes) == 1:
        syscc = syscc_value(successes[0][1])
    else:
        syscc = None
    return CompletionRecord(syscc, tuple(problems))


def completion_status(session_log: str) -> tuple[str, ...]:
    """Check the launcher's completion record in a session log (AAP 0.5.6 Completion): the
    problems :func:`completion_record` finds, none when the condition holds."""
    return completion_record(session_log).problems


def control_completion(session_log: str) -> CompletionRecord:
    """Parse the control epilogue's completion records in a control session log (AAP 0.5.6
    Control acceptance).

    The log's last ``(WPCT ODA)`` record must be ``Control finished with SYSCC=0.``, and no
    ``Control halted`` record may stand anywhere. The SYSCC is the one that last record prints when
    it is a ``Control finished`` record; a halted control prints none, so it is ``None`` whenever a
    ``Control halted`` record stands, and when the log ends with no ``Control finished`` record.
    """
    lines = text_lines(session_log)
    oda_records = [
        line for line in lines if line.startswith(("NOTE: (WPCT ODA)", "ERROR: (WPCT ODA)"))
    ]
    problems = []
    if not oda_records or oda_records[-1] != _CONTROL_FINISHED:
        problems.append(
            "the control session log does not end with 'Control finished with SYSCC=0.'"
        )
    halted = any(_CONTROL_HALTED.match(line) for line in lines)
    if halted:
        problems.append("the control session log holds a 'Control halted' record")
    finished = _CONTROL_SUCCESS.match(oda_records[-1]) if oda_records else None
    syscc = None if halted or finished is None else syscc_value(finished[1])
    return CompletionRecord(syscc, tuple(problems))


def error_lines(text: str) -> tuple[int, ...]:
    """The 1-based numbers of the lines beginning ``ERROR``.

    No legacy exception applies: ERRORs from the original program's lines 76 and 82 count like
    any other, and are reported as the unmet condition.
    """
    return tuple(
        number for number, line in enumerate(text_lines(text), 1) if line.startswith("ERROR")
    )


def _error_line_problems(logs: Iterable[tuple[str, str | None]]) -> tuple[str, ...]:
    """One problem per named log with lines beginning ``ERROR`` (AAP 0.5.6 No ERROR lines): the
    log, the count and the first line's number. A log that is not bound (``None``) is skipped."""
    problems = []
    for name, text in logs:
        numbers = error_lines(text) if text is not None else ()
        if len(numbers) == 1:
            problems.append(f"the {name} log holds 1 line beginning ERROR, at line {numbers[0]}")
        elif numbers:
            problems.append(
                f"the {name} log holds {len(numbers)} lines beginning ERROR, the first at line "
                f"{numbers[0]}"
            )
    return tuple(problems)


def row_count_warnings(text: str) -> tuple[int, ...]:
    """The 1-based lines of the launcher's row-count warnings [WPCT-F.07.02_capture.sas:288,370]."""
    return tuple(
        number for number, line in enumerate(text_lines(text), 1) if _ROW_COUNT_WARNING.match(line)
    )


# The environment records of the launcher [WPCT-F.07.02_capture.sas:1168-1173] and the driver, and
# the host record of the driver's HEX16 job (AAP 0.5.4, 0.5.8).
_ENV_RELEASE = re.compile(
    r"^NOTE: \((?:WPCT CAPTURE|WPCT ODA)\) SYSVLONG=(?P<sysvlong>\S+) .*?"
    r"SYSENCODING=(?P<sysencoding>\S+)"
)
_ENV_OPTIONS = re.compile(
    r"^NOTE: \((?:WPCT CAPTURE|WPCT ODA)\) ENCODING=(?P<encoding>\S+) LOCALE=(?P<locale>\S+)"
)
_ENV_SETTINGS = re.compile(
    r"^NOTE: \(WPCT CAPTURE\) WPCT_ENCODING=(?P<wpct_encoding>\S+) WPCT_NUMFMT=(?P<wpct_numfmt>\S+)"
)
_SAS_STAT_PRODUCT = re.compile(r"^For SAS/STAT \.\.\.")
_CUSTOM_VERSION = re.compile(r"^\s+Custom version information: (?P<release>\S+)")
_HOST_RECORD = re.compile(r"^NOTE: \(WPCT ODA\) .*\bSYSHOSTNAME=(?P<host>\S+)")
_ENVIRONMENT_FIELDS = (
    "sysvlong",
    "sysencoding",
    "encoding",
    "locale",
    "wpct_encoding",
    "wpct_numfmt",
    "sas_stat_release",
)


def environment_records(text: str) -> dict[str, tuple[str, ...]]:
    """Every value the environment records of a SAS log state, per field, in log order.

    ``sysvlong`` and ``sysencoding`` come from the ``SYSVLONG=... SYSENCODING=...`` record of the
    launcher (``WPCT CAPTURE``) or the driver (``WPCT ODA``); ``encoding`` and ``locale`` from its
    ``ENCODING=... LOCALE=...`` record; ``wpct_encoding`` and ``wpct_numfmt`` from the launcher's
    settings record; ``sas_stat_release`` from the ``Custom version information`` line that follows
    PROC PRODUCT_STATUS's ``For SAS/STAT ...`` line. The driver records the first value of each
    (:func:`sas_environment`), and admission requires every value to equal the manifest's.
    """
    found: dict[str, list[str]] = {key: [] for key in _ENVIRONMENT_FIELDS}
    lines = text_lines(text)
    for number, line in enumerate(lines):
        for pattern in (_ENV_RELEASE, _ENV_OPTIONS, _ENV_SETTINGS):
            match = pattern.match(line)
            if match:
                for key, value in match.groupdict().items():
                    found[key].append(value)
        if _SAS_STAT_PRODUCT.match(line) and number + 1 < len(lines):
            release = _CUSTOM_VERSION.match(lines[number + 1])
            if release:
                found["sas_stat_release"].append(release["release"])
    return {key: tuple(values) for key, values in found.items()}


def sas_environment(text: str) -> dict[str, str | None]:
    """The first value each environment field of a SAS log states, or ``None`` when none does."""
    return {key: values[0] if values else None for key, values in environment_records(text).items()}


#: The environment fields a bound control or baseline run shares with the run it is bound to,
#: each with the record that states it (AAP 0.5.5): both match in SYSVLONG, SYSENCODING, ENCODING
#: and LOCALE, and a baseline, which runs the launcher, also in WPCT_NUMFMT. The control job never
#: runs the launcher, so its program log has no settings record.
_BOUND_ENVIRONMENT: Mapping[str, tuple[tuple[str, str], ...]] = MappingProxyType(
    {
        "control": (
            ("sysvlong", "SYSVLONG"),
            ("sysencoding", "SYSENCODING"),
            ("encoding", "ENCODING"),
            ("locale", "LOCALE"),
        ),
        "baseline": (
            ("sysvlong", "SYSVLONG"),
            ("sysencoding", "SYSENCODING"),
            ("encoding", "ENCODING"),
            ("locale", "LOCALE"),
            ("wpct_numfmt", "WPCT_NUMFMT"),
        ),
    }
)


def bound_environment_fields(bound: str) -> tuple[str, ...]:
    """The :func:`sas_environment` fields a bound ``"control"`` or ``"baseline"`` run shares with
    the run it is bound to, in record order (AAP 0.5.5): ``sysvlong``, ``sysencoding``,
    ``encoding`` and ``locale``, and for a baseline also ``wpct_numfmt``. They are the fields
    :func:`environment_agreement` compares for ``bound``.

    Raises:
        KeyError: ``bound`` is neither ``"control"`` nor ``"baseline"``.
    """
    return tuple(name for name, _record in _BOUND_ENVIRONMENT[bound])


def environment_agreement(
    program_log: str, bound_log: str, *, run: str, bound: str
) -> tuple[str, ...]:
    """The problems of a bound run's environment against the run it is bound to (AAP 0.5.5).

    ``program_log`` is the program log of the run ``run`` names, and ``bound_log`` that of its
    bound ``"control"`` or ``"baseline"`` run, which ``bound`` names and whose fields
    (``_BOUND_ENVIRONMENT``) it selects. The bound log must state each field, and every value the
    two logs state for it must be one and the same. A field ``program_log`` states no value for is
    not compared: the run's own environment check reports it, admission's corroboration of the
    manifest and the driver's environment condition alike. The driver applies this at binding and
    after the run, and admission applies it again from the bound program logs (AAP 0.5.6). A
    problem names the field and the logs, never a value.

    Raises:
        KeyError: ``bound`` is neither ``"control"`` nor ``"baseline"``.
    """
    fields = _BOUND_ENVIRONMENT[bound]
    mine, theirs = environment_records(program_log), environment_records(bound_log)
    problems = []
    for key, record in fields:
        if not mine[key]:
            continue
        if not theirs[key]:
            problems.append(f"the bound {bound} program log states no {record}")
        elif len({*mine[key], *theirs[key]}) != 1:
            problems.append(
                f"the {record} the bound {bound} program log states differs from the {run} "
                "program log's"
            )
    return tuple(problems)


def host_records(text: str) -> tuple[str, ...]:
    """Every ``SYSHOSTNAME=`` value the driver's ``NOTE: (WPCT ODA)`` records state, in order."""
    return tuple(match["host"] for line in text_lines(text) if (match := _HOST_RECORD.match(line)))


def _region_bounds(
    lines: Sequence[str], control: bool
) -> tuple[tuple[int, int] | None, str | None]:
    """:func:`program_region`'s ``(start, end)``, or ``None`` with the reason there is none; a
    reason names the 1-based line that breaks the boundary."""
    finish = _FINISH_RECORDS[control]
    other = _FINISH_RECORDS[not control]
    start = next((number for number, line in enumerate(lines) if _INCLUDED_ECHO.match(line)), None)
    if start is None:
        return None, "no line of an included copy is echoed, so there is no program region"
    foreign = next((number for number, line in enumerate(lines) if other.record.match(line)), None)
    if foreign is not None:
        return None, (
            f"it holds a record of {other.name}, which no such run executes, at line {foreign + 1}"
        )
    early = next((number for number in range(start) if finish.record.match(lines[number])), None)
    if early is not None:
        return None, (
            f"a record of {finish.name} stands before the included copy, at line {early + 1}"
        )
    end = next(
        (number for number in range(start, len(lines)) if finish.record.match(lines[number])), None
    )
    if end is None:
        return None, f"no record of {finish.name} follows the included copy"
    invocations: list[int] = []
    called = False
    for number in range(end, len(lines)):
        line = lines[number]
        mprint = _MPRINT.match(line)
        if (
            _INCLUDED_SOURCE.match(line)
            or _INCLUDE_RECORD.match(line)
            or (mprint is not None and not _reserved_macro(mprint[1]))
        ):
            return None, (
                f"the included copy continues at line {number + 1}, after the first record of "
                f"{finish.name} at line {end + 1}"
            )
        if finish.call.match(line):
            invocations.append(number)
            called = True
        elif finish.opening.match(line):
            if not called:
                invocations.append(number)
            called = False
    if len(invocations) > 1:
        return None, (
            f"it holds {len(invocations)} invocations of {finish.name}, the second at line "
            f"{invocations[1] + 1}"
        )
    return (start, end), None


def program_region(lines: Sequence[str], *, control: bool = False) -> tuple[int, int] | None:
    """The program region of a capture, baseline or control program log, as 0-based
    ``(start, end)`` with ``end`` exclusive (AAP 0.5.6).

    It runs from the first echoed line of the included copy (``<n> +<source>``, the
    ``%include ... / source2`` echo) to the first record of the launcher's ``%wpct_finish`` or,
    with ``control``, of the control epilogue: its echoed call or its macro's first MPRINT line.
    ``None`` when the region would not prove that the scan reached the finish after the whole
    copy: either boundary is missing; the log holds a record of the other run kind's finish, or of
    its own before the included copy; the copy continues after the end (an echoed line of it, an
    MPRINT line of a macro other than a reserved ``WPCT_*`` one, or a %INCLUDE record); or the log
    holds more than one invocation of the finish.
    """
    return _region_bounds(lines, control)[0]


def _step_targets(code: Sequence[str]) -> list[str]:
    """The data sets a step's generated code writes: DATA targets, ``out=``, ``base=``, ODS, and
    the members a PROC DATASETS ``delete`` statement removes from its library (WORK by default)."""
    targets: list[str] = []
    library: str | None = None
    for statement in " ".join(code).split(";"):
        text = statement.strip()
        datasets = re.match(r"^proc\s+datasets\b(.*)$", text, re.IGNORECASE)
        if datasets:
            named = re.search(r"\b(?:library|lib)\s*=\s*(\w+)", datasets[1], re.IGNORECASE)
            library = named[1] if named else "work"
        delete = re.match(r"^delete\s+(.+)$", text, re.IGNORECASE)
        if delete and library is not None:
            members = re.sub(r"\([^)]*\)", " ", delete[1]).split()
            targets.extend(f"{library}.{member}" for member in members)
        data_statement = re.match(r"^data\s+(.+)$", text, re.IGNORECASE)
        if data_statement:
            names = re.sub(r"\([^)]*\)", " ", data_statement[1]).split()
            targets.extend(name for name in names if name.lower() != "_null_")
        if re.match(r"^ods\s+output\b", text, re.IGNORECASE):
            targets.extend(re.findall(r"\w+\s*=\s*([\w&.]+)", text))
        targets.extend(re.findall(r"\b(?:out|base)\s*=\s*([\w&.]+)", text, re.IGNORECASE))
    return targets


def _instrumentation_step(code: Sequence[str]) -> bool:
    """Whether a step's generated code names only reserved objects (AAP 0.5.6 exclusion (a)).

    The objects are the concrete data sets the code writes (:func:`_step_targets`): at least one
    must be found, and every one must be ``work._wpct_*`` or ``wpctcap.*``. The macro that
    generated the code never decides this on its own name.
    """
    targets = _step_targets(code)
    return bool(targets) and all(_RESERVED_NAME.match(target) for target in targets)


def _reserved_macro(name: str) -> bool:
    """Whether an MPRINT macro name, innermost last, names a reserved ``WPCT_*`` macro."""
    return name.split(".")[-1].upper().startswith("WPCT_")


def _reserved_note(line: str) -> bool:
    """Whether a log line is a NOTE naming a ``WORK._WPCT_*`` or ``WPCTCAP.*`` data set."""
    return line.startswith("NOTE") and _RESERVED_NOTE.search(line) is not None


#: Where reading inside a statement stops: its semicolon, a quote or a block comment.
_STATEMENT_STOP = re.compile(r"[;'\"]|/\*")


class _StepOpenings:
    """Finds the DATA and PROC statements that open a step in SAS source fed to it line by line
    (AAP 0.5.6, record attribution).

    The source is read as SAS reads statements: a block comment, a ``*`` or ``%*`` comment
    statement and a quoted string never start one; a macro statement (:data:`_MACRO_STATEMENTS`)
    ends at its semicolon, a macro call with its argument list; and nothing between ``%macro`` and
    ``%mend`` opens a step, because a macro definition runs only when the macro is called, which
    the log shows as MPRINT lines. The state carries from line to line, so one instance reads the
    echoed source of one log in order; an MPRINT line is a generated statement read on its own.
    """

    def __init__(self) -> None:
        self._comment = False
        self._quote: str | None = None
        self._mode: Literal["start", "statement", "skip", "call"] = "start"
        self._parens = 0
        self._definitions = 0

    def feed(self, text: str) -> list[tuple[str, str | None]]:
        """The steps the statements starting in ``text`` open, in order: ``("DATA", None)`` or
        ``("PROCEDURE", NAME)``, ``NAME`` being ``None`` when the line does not name it."""
        openings: list[tuple[str, str | None]] = []
        position = 0
        while position < len(text):
            if self._comment or self._quote is not None or self._mode == "skip":
                closing = "*/" if self._comment else self._quote or ";"
                close = text.find(closing, position)
                if close < 0:
                    break
                position = close + len(closing)
                if self._comment:
                    self._comment = False
                elif self._quote is not None:
                    self._quote = None
                else:
                    self._mode = "start"
            elif self._mode == "start":
                position = self._statement(text, position, openings)
            elif self._mode == "call":
                position = self._call(text, position)
            else:
                stop = _STATEMENT_STOP.search(text, position)
                if stop is None:
                    break
                position = stop.end()
                if stop[0] == ";":
                    self._mode = "start"
                elif stop[0] == "/*":
                    self._comment = True
                else:
                    self._quote = stop[0]
        return openings

    def _statement(self, text: str, position: int, openings: list[tuple[str, str | None]]) -> int:
        """Read what starts at ``position`` where a statement may start; where reading goes on."""
        char = text[position]
        if char.isspace() or char == ";":
            return position + 1
        if text.startswith("/*", position):
            self._comment = True
            return position + 2
        if text.startswith(("*", "%*"), position):
            self._mode = "skip"
            return position + 1
        word = _MACRO_WORD.match(text, position)
        if word is not None:
            name = word[1].lower()
            if name == "macro":
                self._definitions += 1
            elif name == "mend":
                self._definitions = max(0, self._definitions - 1)
            known = name in ("macro", "mend") or name in _MACRO_STATEMENTS
            self._mode = "skip" if known else "call"
            return word.end()
        opening = _STEP_OPENING.match(text, position)
        if opening is not None and self._definitions == 0:
            procedure = opening["proc"]
            openings.append(
                ("DATA", None)
                if opening["data"]
                else ("PROCEDURE", procedure.upper() if procedure else None)
            )
        self._mode = "statement"
        return position

    def _call(self, text: str, position: int) -> int:
        """Read on through a macro call: its argument list, if any, ends it."""
        char = text[position]
        if self._parens == 0 and char.isspace():
            return position + 1
        if self._parens == 0 and char != "(":
            self._mode = "start"
            return position
        if char in "'\"":
            self._quote = char
        elif char == "(":
            self._parens += 1
        elif char == ")":
            self._parens -= 1
            if self._parens == 0:
                self._mode = "start"
        return position + 1


@dataclass
class _OpenStep:
    """A step the attribution walk has seen open and not yet seen complete (AAP 0.5.6)."""

    #: What the opening statement opens, as :meth:`_StepOpenings.feed` gives it.
    kind: tuple[str, str | None]
    #: The text of its MPRINT lines and their macro names.
    code: list[str] = field(default_factory=list)
    macros: list[str] = field(default_factory=list)
    #: Whether any of its code is echoed source rather than generated code.
    echoed: bool = False
    #: Its records, with their 0-based line numbers.
    records: list[tuple[int, str]] = field(default_factory=list)

    def add(self, mprint: re.Match[str] | None) -> None:
        """Add one line of its code: an MPRINT line, or (``None``) an echoed source line."""
        if mprint is None:
            self.echoed = True
        else:
            self.macros.append(mprint[1])
            self.code.append(mprint[2])

    def completed_by(self, completion: re.Match[str]) -> bool:
        """Whether a :data:`_STEP_COMPLETION` note names this kind of step."""
        kind, name = self.kind
        if completion["data"]:
            return kind == "DATA"
        return kind == "PROCEDURE" and name in (None, completion["proc"].upper())

    def owner(self) -> Literal["instrumentation", "program"] | None:
        """Who owns the step once it completes: instrumentation when its code is all generated and
        names only reserved objects, ``None`` when a reserved macro generated any of it otherwise
        (it is not told apart from the program), else the program."""
        if not self.echoed and _instrumentation_step(self.code):
            return "instrumentation"
        if any(_reserved_macro(name) for name in self.macros):
            return None
        return "program"


def _run_attempts(capture_attempt: str, control_attempt: str) -> tuple[tuple[str, str], ...]:
    """The ``(attempt, run folder)`` pairs :func:`_mask_attempts` masks for a launcher run (a
    capture or baseline) compared with its control."""
    return ((capture_attempt, _LAUNCHER_RUN_FOLDER), (control_attempt, _CONTROL_RUN_FOLDER))


def _mask_attempts(text: str, attempts: Iterable[tuple[str, str]]) -> str:
    """Mask the attempt folders of the compared runs with one token (AAP 0.5.6).

    ``attempts`` pairs each run's attempt identifier with the folder below it that the run's
    program writes into (:func:`_run_attempts`). ``<folder>/<attempt>/<run folder>`` becomes
    ``<ATTEMPT>/<RUN>`` and any other ``<folder>/<attempt>`` becomes ``<ATTEMPT>``; the rest of
    every path is kept. Distinct paths below an attempt folder therefore stay distinct, while the
    outputs the two programs write to the same place in their own run folders (the launcher's
    ``work/pdf``, the control's ``control/pdf``) compare equal.
    """
    for attempt, folder in attempts:
        if not attempt:
            continue
        attempt_folder = rf"(?:<ODA_HOME>/[^/\s\"']+|<WORK_ROOT>)/{re.escape(attempt)}"
        text = re.sub(rf"{attempt_folder}/{re.escape(folder)}(?![\w.-])", _RUN_FOLDER_MASK, text)
        text = re.sub(rf"{attempt_folder}(?![\w.-])", _ATTEMPT_MASK, text)
    return text


def _attributed_records(
    lines: Sequence[str], region: tuple[int, int]
) -> tuple[list[tuple[int, str]], list[int]]:
    """The program records of a region with their 0-based line numbers (AAP 0.5.6), and the
    lines of those among them that cannot be attributed.

    Records are the NOTE lines holding a decimal number and every WARNING line; SAS's
    ``%INCLUDE (level n) ending.`` and ``resuming.`` records are not program output, and neither
    are the process-time notes. Each record has exactly one owner, read from the log's own
    structure: the code (echoed source or MPRINT lines) that precedes it.

    - A DATA or PROC statement in that code (:class:`_StepOpenings`) opens a step, which owns
      every record up to its process-time note, through any further code that opens no step (a
      ``quit;``, a global statement). A completed step whose generated code names only reserved
      objects is instrumentation (:func:`_instrumentation_step`); one holding code a reserved
      ``WPCT_*`` macro generated is not told apart from the program; any other is a program step.
    - A record outside any open step belongs to the code just before it: a global statement, a
      macro's ``%put``, or a step a macro generated without MPRINT showing it.

    Excluded, and only these: the records of an instrumentation step, and NOTE lines naming
    ``WORK._WPCT_*`` or ``WPCTCAP.*`` inside a program step. Every other record is kept, and these
    cannot be attributed, so their lines are returned as well: a record in a step that never
    completes before the next step opens or the region ends, or whose process-time note names
    another kind of step; a record in a step not told apart from the program, or after one, or
    after a reserved macro's own code; a record outside a program step naming a reserved data
    set; and a record before any code.
    """
    start, end = region
    records: list[tuple[int, str]] = []
    unattributable: list[int] = []
    source = _StepOpenings()
    step: _OpenStep | None = None
    #: Whether the program's code owns a record outside any open step: the code just before it is
    #: the program's.
    program_owned = False

    def keep(number: int, line: str, attributable: bool) -> None:
        records.append((number, line))
        if not attributable:
            unattributable.append(number)

    def settle(done: _OpenStep, completed: bool) -> bool:
        """Keep or exclude the records of a step that ends; whether the program owns what follows
        it before the next code."""
        owner = done.owner() if completed else None
        for number, line in done.records:
            if owner == "instrumentation" or (owner == "program" and _reserved_note(line)):
                continue
            keep(number, line, owner == "program")
        return owner == "program"

    for number in range(start, end):
        line = lines[number]
        mprint = _MPRINT.match(line)
        echo = None if mprint is not None else _ECHOED_SOURCE.match(line)
        if mprint is not None:
            openings = _StepOpenings().feed(mprint[2])
        elif echo is not None:
            openings = source.feed(echo["text"])
        else:
            if _STEP_END.match(line):
                if step is not None:
                    completion = _STEP_COMPLETION.match(line)
                    program_owned = settle(
                        step, completion is not None and step.completed_by(completion)
                    )
                    step = None
            elif not _INCLUDE_LEVEL_NOTE.match(line) and (
                line.startswith("WARNING") or (line.startswith("NOTE") and re.search(r"\d", line))
            ):
                if step is not None:
                    step.records.append((number, line))
                else:
                    keep(number, line, program_owned and not _reserved_note(line))
            continue
        if openings:
            if step is not None:
                program_owned = settle(step, False)
            step = _OpenStep(openings[-1])
        if step is not None:
            step.add(mprint)
        else:
            program_owned = mprint is None or not _reserved_macro(mprint[1])
    if step is not None:
        settle(step, False)
    return sorted(records), unattributable


def _region_records(lines: Sequence[str], region: tuple[int, int]) -> list[tuple[int, str]]:
    """The program records of a region with their 0-based line numbers (AAP 0.5.6), as
    :func:`_attributed_records` finds them."""
    return _attributed_records(lines, region)[0]


def program_records(
    lines: Sequence[str],
    region: tuple[int, int],
    *,
    attempts: Iterable[tuple[str, str]] = (),
) -> tuple[str, ...]:
    """The program records of ``region``, attempt folders masked with one token (AAP 0.5.6);
    ``attempts`` holds ``(attempt, run folder)`` pairs as :func:`_mask_attempts` takes them."""
    pairs = tuple(attempts)
    return tuple(_mask_attempts(text, pairs) for _, text in _region_records(lines, region))


def control_agreement(
    capture_log: str, control_log: str, *, capture_attempt: str, control_attempt: str
) -> tuple[str, ...]:
    """Compare the program records of the capture and control program logs (AAP 0.5.6).

    Each log must have its program region (:func:`program_region`: the capture's ends at
    ``%wpct_finish``, the control's at the control epilogue), and every record it keeps must be
    attributable as :func:`_attributed_records` reads the log: to a completed program step, or,
    outside any open step, to the program's own code just before it, such as a global statement
    or a macro's ``%put``. The two sequences must have equal length and be equal element by
    element, each run's attempt folder masked with the same token; a reduced intersection is never
    compared.
    """
    capture_lines = text_lines(capture_log)
    control_lines = text_lines(control_log)
    capture_region, capture_problem = _region_bounds(capture_lines, False)
    control_region, control_problem = _region_bounds(control_lines, True)
    if capture_region is None or control_region is None:
        return tuple(
            f"the {name} program log: {problem}"
            for name, problem in (("capture", capture_problem), ("control", control_problem))
            if problem is not None
        )
    attempts = _run_attempts(capture_attempt, control_attempt)
    problems = []
    sequences = []
    for name, lines, region in (
        ("capture", capture_lines, capture_region),
        ("control", control_lines, control_region),
    ):
        records, unattributable = _attributed_records(lines, region)
        if unattributable:
            problems.append(
                f"the {name} program log holds "
                f"{count_phrase(len(unattributable), 'program record')} that cannot be attributed "
                f"to a step, the first at line {unattributable[0] + 1}"
            )
        sequences.append(tuple(_mask_attempts(text, attempts) for _, text in records))
    capture, control = sequences
    if len(capture) != len(control):
        records_text = count_phrase(len(capture), "program record")
        return (*problems, f"the capture has {records_text} and the control {len(control)}")
    differing = [position for position, (a, b) in enumerate(zip(capture, control), 1) if a != b]
    if differing:
        records_text = count_phrase(
            len(differing), "program record differs", "program records differ"
        )
        problems.append(
            f"{records_text} from the control's, the first at record {differing[0]}"
        )
    return tuple(problems)


def _listing_lines(text: str) -> list[str]:
    """Listing lines split on LF with only the line ending normalized: a CR before the LF is
    dropped and every other character, trailing blanks included, is kept."""
    lines = text.split("\n")
    if lines and lines[-1] == "":
        lines.pop()
    return [line.removesuffix("\r") for line in lines]


def _page_header_lines(lines: Sequence[str]) -> set[int]:
    """The page header lines of a listing: only a complete header at the top of a page.

    A page begins at the first line and at each line that starts with a form feed. Its header is
    either one line holding the title, the date-time stamp and the page number
    (:data:`_PAGE_HEADER`), or the title and page number line followed by the line that ends with
    the stamp (:data:`_PAGE_NUMBER_LINE`, :data:`_PAGE_DATE_LINE`). Any other line is a body line,
    whatever date or time it prints.
    """
    headers: set[int] = set()
    for number, line in enumerate(lines):
        if number > 0 and not line.startswith("\f"):
            continue
        if _PAGE_HEADER.match(line):
            headers.add(number)
        elif (
            _PAGE_NUMBER_LINE.match(line)
            and number + 1 < len(lines)
            and _PAGE_DATE_LINE.match(lines[number + 1])
        ):
            headers.update((number, number + 1))
    return headers


def listing_agreement(capture_listing: str, control_listing: str) -> tuple[str, ...]:
    """Compare two listings line for line once page header lines are removed (AAP 0.5.6).

    Only the complete header at the top of each page is removed (:func:`_page_header_lines`);
    every other line is compared as printed, trailing blanks included. This covers every printed
    cell, every ``B`` flag and the difference between a blank and ``.``.
    """
    bodies = []
    for text in (capture_listing, control_listing):
        lines = _listing_lines(text)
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
    session_log: str,
    program_log: str,
    listing: str,
    *,
    paths: RepoPaths | None = None,
    history: HistoricalReferences | None = None,
) -> tuple[str, ...]:
    """Check one control run (AAP 0.5.6 Control acceptance).

    The session log's last ``(WPCT ODA)`` record is ``Control finished with SYSCC=0.`` and no
    ``Control halted`` record stands anywhere; neither log has a line beginning ``ERROR``; the
    listing holds both ParameterEstimates tables, each structurally valid with its expected
    parameter rows (:func:`_listing_tables`, the bridge's own rule); the bridge scanner finds all
    15 checkpoints in the program log. The scanner's ordinals come from the 2016 log of ``paths``
    (the checkout by default), or exactly from ``history.log`` when ``history`` is given.

    The listing is parsed from a sealed memory file, so its verified bytes never stand in a named
    file; where the platform has none, the check is refused (:func:`sealed_memory_file`).

    Raises:
        OSError: The memory file cannot be made, the platform having none included.
        InputDataError: The memory file cannot be read back.
    """
    problems = list(control_completion(session_log).problems)
    problems.extend(
        _error_line_problems(
            (("control session", session_log), ("control program", program_log))
        )
    )
    problems.extend(_listing_tables(listing, "control listing")[1])
    lines = text_lines(program_log)
    region, region_problem = _region_bounds(lines, True)
    if region_problem is not None:
        problems.append(f"the control program log: {region_problem}")
    found = 0
    if region is not None:
        scanned = scan_log_checkpoints(lines, region)
        try:
            ordinals = _checkpoint_ordinals(paths, history)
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
                f"{name}: {count_phrase(len(set(mine_index) - set(theirs_index)), 'key')} only in "
                f"the capture, {len(set(theirs_index) - set(mine_index))} only in the baseline"
            )
            continue
        differing = 0
        for column, patterns in mine.patterns.items():
            other = theirs.pattern_column(column) or ()
            differing += sum(
                1 for key, row in mine_index.items() if patterns[row] != other[theirs_index[key]]
            )
        if differing:
            cells = count_phrase(differing, "cell differs", "cells differ")
            problems.append(f"{name}: {cells} from the baseline's bits")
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
    return _warning_classes(
        _warning_lines(
            session_log=session_log,
            program_log=program_log,
            hex16_log=hex16_log,
            control_program_log=control_program_log,
            capture_attempt=capture_attempt,
            control_attempt=control_attempt,
        )
    )


#: The classes of :class:`WarningClasses`, in its field order.
_WARNING_CLASSES = ("expected", "unexpected", "rejecting")


def _warning_classes(lines: Iterable[tuple[str, str, str]]) -> WarningClasses:
    """The :class:`WarningClasses` of ``(class, log, text)`` lines, in their order."""
    kept = tuple(lines)
    return WarningClasses(
        *(tuple(text for kind, _log, text in kept if kind == wanted) for wanted in _WARNING_CLASSES)
    )


def _warning_lines(
    *,
    session_log: str,
    program_log: str,
    hex16_log: str,
    control_program_log: str | None,
    capture_attempt: str,
    control_attempt: str,
) -> tuple[tuple[str, str, str], ...]:
    """Each WARNING line of a capture as ``(class, log, text)``: :func:`classified_warnings`
    without the line numbers."""
    return tuple(
        (kind, log, text)
        for kind, log, _number, text in classified_warnings(
            session_log=session_log,
            program_log=program_log,
            hex16_log=hex16_log,
            control_program_log=control_program_log,
            capture_attempt=capture_attempt,
            control_attempt=control_attempt,
        )
    )


def classified_warnings(
    *,
    session_log: str,
    program_log: str,
    hex16_log: str = "",
    control_program_log: str | None = None,
    capture_attempt: str = "",
    control_attempt: str = "",
) -> tuple[tuple[str, str, int, str], ...]:
    """Each WARNING line of a capture as ``(class, log, line, text)``, in the order
    :func:`classify_warnings` lists them (AAP 0.5.6): its class there (``expected``,
    ``unexpected`` or ``rejecting``, :data:`_WARNING_CLASSES`), the log it stands in
    (``session``, ``program`` or ``hex16``), its 1-based line number in that log and its text with
    attempt folders masked. The line number lets a caller that must not quote a warning, such as
    the ODA driver for one that holds a subject value, name it by its log and line."""
    attempts = _run_attempts(capture_attempt, control_attempt)
    lines: list[tuple[str, str, int, str]] = []
    program_lines = text_lines(program_log)
    region = program_region(program_lines)
    matched_positions: set[int] = set()
    if region is not None and control_program_log is not None:
        control_lines = text_lines(control_program_log)
        control_region = program_region(control_lines, control=True)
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
        for number, line in enumerate(text_lines(text)):
            if not line.startswith("WARNING"):
                continue
            masked = _mask_attempts(line, attempts)
            if _ROW_COUNT_WARNING.match(line):
                lines.append(("rejecting", name, number + 1, masked))
            elif _READBACK_WARNING.match(line) or (
                name == "program" and number in matched_positions
            ):
                lines.append(("expected", name, number + 1, masked))
            else:
                lines.append(("unexpected", name, number + 1, masked))
    return tuple(lines)


#: The program's PROC GLM [whitepapers/WPCT/WPCT-F.07.02.sas:268-279], ``where avisitn = &e_visn;
#: class &tn_var (ref="&ref_trtn"); model &c_var = &b_var &tn_var / solution;``, under the default
#: settings ``Config()`` mirrors [whitepapers/WPCT/WPCT-F.07.02.sas:108-124]. The launcher records
#: the three resolved texts in ``glm_nobs`` [WPCT-F.07.02_capture.sas:1492-1498]. Each recorded text
#: must be exactly its statement here: names and keywords in any case, blanks only between tokens,
#: so the evidence never chooses a column. The ODA driver's replica fit validates the texts with
#: the same patterns (SAS ``PRXMATCH`` with ``/.../i``) and runs these statements, never the texts.
_GLM_CONFIG = wpct_f_07_02.Config()
_GLM_VISIT = "AVISITN"
_GLM_STATEMENTS: Mapping[str, str] = MappingProxyType(
    {
        "where": f"{_GLM_VISIT} = {_number_text(_GLM_CONFIG.e_visn)}",
        "class": f'{_GLM_CONFIG.tn_var} (ref="{_number_text(_GLM_CONFIG.ref_trtn)}")',
        "model": f"{_GLM_CONFIG.c_var} = {_GLM_CONFIG.b_var} {_GLM_CONFIG.tn_var} / solution",
    }
)
_GLM_TEXT_PATTERNS: Mapping[str, str] = MappingProxyType(
    {
        "where": (
            rf"^\s*{_GLM_VISIT}\s*=\s*{re.escape(_number_text(_GLM_CONFIG.e_visn))}\s*$"
        ),
        "class": (
            rf"^\s*{_GLM_CONFIG.tn_var}\s*\(\s*ref\s*=\s*"
            rf'"{re.escape(_number_text(_GLM_CONFIG.ref_trtn))}"\s*\)\s*$'
        ),
        "model": (
            rf"^\s*{_GLM_CONFIG.c_var}\s*=\s*{_GLM_CONFIG.b_var}\s+{_GLM_CONFIG.tn_var}"
            r"\s*\/\s*solution\s*$"
        ),
    }
)


def pinned_glm_statement(key: str) -> tuple[str, str]:
    """The pinned fit's ``key`` statement, ``"where"``, ``"class"`` or ``"model"``, as ``(pattern,
    statement)``: the regular expression a recorded text must match in full, ignoring case, to be
    that statement, and the statement text a fit runs in its place, so the evidence never chooses
    a column. Admission holds the recorded texts to the same patterns.

    Raises:
        KeyError: ``key`` names no statement of the pinned fit.
    """
    return _GLM_TEXT_PATTERNS[key], _GLM_STATEMENTS[key]


#: The columns of the pinned fit, spelled as the ``glm_input`` tables store them:
#: ``((WHERE variable, endpoint), CLASS variable, (response, *regressors))``.
_GLM_FIT: tuple[tuple[str, float], str, tuple[str, ...]] = (
    (_GLM_VISIT, float(_GLM_CONFIG.e_visn)),
    _GLM_CONFIG.tn_var,
    (_GLM_CONFIG.c_var, str(_GLM_CONFIG.b_var), _GLM_CONFIG.tn_var),
)


def _unpinned_glm_texts(where: str, class_text: str, model: str) -> tuple[str, ...]:
    """``WHERE``, ``CLASS`` or ``MODEL`` for each recorded text that is not the pinned fit's."""
    texts = {"where": where, "class": class_text, "model": model}
    return tuple(
        key.upper()
        for key, pattern in _GLM_TEXT_PATTERNS.items()
        if re.fullmatch(pattern, texts[key], re.IGNORECASE | re.ASCII) is None
    )


def _parse_glm_texts(
    where: str, class_text: str, model: str
) -> tuple[tuple[str, float], str, tuple[str, ...]] | None:
    """The pinned fit's columns (:data:`_GLM_FIT`) when the recorded texts are exactly its
    statements, else None: the counts and the refit never use a column the texts name."""
    if _unpinned_glm_texts(where, class_text, model):
        return None
    return _GLM_FIT


def _column(frame: pd.DataFrame, name: str) -> pd.Series | None:
    found = _find_column(frame.columns, name)
    return None if found is None else frame[found]


def glm_input_consistency(
    glm_input: Mapping[str, pd.DataFrame], glm_nobs: pd.DataFrame, glm_classlevels: pd.DataFrame
) -> tuple[str, ...]:
    """Check each stratum's GLM input against its NObs and ClassLevels (AAP 0.5.6).

    ``glm_input`` maps a stratum label to its decoded table; ``glm_nobs`` and ``glm_classlevels``
    are decoded, missing numerics NaN. The recorded WHERE, CLASS and MODEL texts must be exactly
    the pinned fit's statements (:data:`_GLM_TEXT_PATTERNS`), and the counts use its columns. NObs
    Read must equal the rows satisfying the WHERE (``AVISITN`` equal to the endpoint visit), NObs
    Used those among them with CHG, BASE and TRTPN all non-missing, and ClassLevels must list
    exactly the TRTPN levels of the used rows. Each NObs count is checked in both of its
    representations: ``N`` of the one row whose Label is exactly the release's text for it
    (``Number of Observations Read`` or ``Number of Observations Used``), and ``NObsRead`` or
    ``NObsUsed`` of every row of the stratum. A missing or repeated Label row, or a row with any
    other Label, is a fault. Python's NOBS plays no part.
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
        unpinned = _unpinned_glm_texts(
            *(next(iter(texts[key])) for key in ("where", "class", "model"))
        )
        if unpinned:
            problems.append(
                f"{label}: the recorded {' and '.join(unpinned)} "
                f"{'text differs' if len(unpinned) == 1 else 'texts differ'} from the pinned "
                f"fit's (where {_GLM_STATEMENTS['where']}; class {_GLM_STATEMENTS['class']}; "
                f"model {_GLM_STATEMENTS['model']})"
            )
            continue
        (where_variable, where_value), class_variable, model_variables = _GLM_FIT
        selector = _column(frame, where_variable)
        if selector is None or any(_column(frame, name) is None for name in model_variables):
            problems.append(f"{label}: glm_input lacks a WHERE or MODEL variable")
            continue
        read = selector.to_numpy(dtype="float64") == where_value
        used = read.copy()
        for name in model_variables:
            used &= ~np.isnan(_column(frame, name).to_numpy(dtype="float64"))
        labels = _column(nobs, "Label")
        values = _column(nobs, "N")
        if labels is None or values is None:
            problems.append(f"{label}: glm_nobs lacks its Label or N column")
            continue
        # PROC GLM labels each count's row with a fixed text (SAS 9.04.01M9P060525, SAS/STAT
        # 15.4). A Label is that text whole, trailing blanks aside and case kept, as SAS compares
        # character values; a word it merely contains never makes it one. The stratum's NObs
        # shape is exactly these two rows (AAP 0.5.4), so a row with any other Label is a fault.
        release = {kind: f"Number of Observations {kind}" for kind in ("Read", "Used")}
        trimmed = [_trim(text) for text in labels]
        other = sum(text not in release.values() for text in trimmed)
        if other:
            problems.append(
                f"{label}: glm_nobs holds {other} {'row' if other == 1 else 'rows'} whose Label "
                f'is neither "{release["Read"]}" nor "{release["Used"]}"'
            )
        for kind, selected, computed in (
            ("Read", read, "the glm_input rows the WHERE text selects"),
            ("Used", used, "the complete cases of glm_input"),
        ):
            # Each count is held in two representations: N on its own Label row, and the
            # NObsRead and NObsUsed columns, which this release writes on every NObs row.
            expected = int(selected.sum())
            disagreeing = []
            numbers = [
                number
                for text, number in zip(trimmed, values, strict=True)
                if text == release[kind]
            ]
            if not numbers:
                disagreeing.append(f'no row labelled "{release[kind]}"')
            elif len(numbers) > 1:
                disagreeing.append(f'{len(numbers)} rows labelled "{release[kind]}"')
            elif numbers[0] != expected:
                disagreeing.append(f"N of the {kind} row")
            structured = _column(nobs, f"NObs{kind}")
            if structured is None or not pd.api.types.is_numeric_dtype(structured):
                disagreeing.append(f"no numeric NObs{kind} column")
            else:
                off = int(np.count_nonzero(structured.to_numpy(dtype="float64") != expected))
                if off:
                    disagreeing.append(f"NObs{kind} of {off} of the {len(structured)} rows")
            if disagreeing:
                problems.append(
                    f"{label}: NObs {kind} differs from {computed} ({'; '.join(disagreeing)})"
                )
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


def _listing_tables(
    listing: str, name: str
) -> tuple[tuple[sas_reference.ListingTable, ...] | None, tuple[str, ...]]:
    """The ParameterEstimates tables of a capture listing when it is structurally valid, else
    ``None`` with every structural problem (AAP 0.5.6 Control acceptance, 0.6.6 Listing cells).

    The tables are located by their column header lines (:func:`scan_glm_tables`) and parsed by
    ``sas_reference.parse_glm_listing`` against the ``GLM_TABLE_MAP`` entries, in loop order
    DIABP/815 then SYSBP/816, each with its scanned lines. The listing is valid only when it holds
    exactly the mapped tables and the parser reports no problem for any of them: ``Dependent
    Variable: CHG`` and no BY line precede each table, a blank line follows its column header,
    every row parses, and its ``(EFFECT, LEVEL)`` rows are exactly the entry's parameters, in
    order. A column header without its rows is therefore never one of the tables.

    Each problem names the listing by ``name`` (``control listing``, ``program listing``), then
    the table's position, stratum and header line and the fault, never a printed token, so no
    text of a listing that fails the subject scan is shown. The parser reads the listing's Latin-1
    bytes from a sealed memory file (:func:`sealed_memory_file`), so they never stand in a named
    file.

    Raises:
        OSError: The memory file cannot be made, the platform having none included.
        InputDataError: The memory file cannot be read back.
    """
    try:
        data = listing.encode("latin-1")
    except UnicodeEncodeError:
        return None, (f"the {name} holds a character outside Latin-1",)
    table_map = sas_reference.GLM_TABLE_MAP[PROGRAM]
    lines = text_lines(listing)
    found = scan_glm_tables(lines)
    specs = [
        dataclasses.replace(spec, lines=found[position]) if position < len(found) else spec
        for position, spec in enumerate(table_map)
    ]
    with sealed_memory_file(data, "wpct-listing.lst") as path:
        tables = sas_reference.parse_glm_listing(path, specs)
    problems: list[str] = []
    if len(found) < len(table_map):
        problems.append(f"the {name} does not hold both ParameterEstimates tables")
    extra = [table for table in tables if table.spec is None]
    if extra:
        problems.append(
            f"the {name} holds {count_phrase(len(extra), 'ParameterEstimates table')} beyond the "
            f"{len(table_map)} expected, the first at line {extra[0].first_line}"
        )
    for table in tables:
        if table.spec is not None and table.first_line is not None:
            problems.extend(_table_faults(table, table.spec, table.first_line, lines, name))
    return (None, tuple(problems)) if problems else (tables, ())


def _table_faults(
    table: sas_reference.ListingTable,
    spec: sas_reference.GlmTableSpec,
    first: int,
    lines: Sequence[str],
    name: str,
) -> list[str]:
    """Each structural fault of one located table, whose column header is line ``first`` of
    ``lines``, against its map entry ``spec``: every problem ``parse_glm_listing`` records for it,
    worded from the parsed table without a printed token."""
    faults = []
    if table.dependent is None:
        faults.append("no 'Dependent Variable:' line precedes it")
    elif table.dependent.upper() != _GLM_CONFIG.c_var.upper():
        faults.append(f"its dependent variable is not {_GLM_CONFIG.c_var}")
    if table.by_line != spec.by_line:
        faults.append(
            "a BY line precedes it"
            if spec.by_line is None
            else "its BY line is not the expected one"
        )
    blank = first < len(lines) and lines[first] == ""
    if not blank:
        faults.append("no blank line follows its column header")
    parsed = {row.line for row in table.rows}
    unparsed = [
        number
        for number in range(first + (2 if blank else 1), (table.last_line or first) + 1)
        if number not in parsed
    ]
    if unparsed:
        rows = count_phrase(len(unparsed), "row does not parse", "rows do not parse")
        faults.append(f"{rows}, the first at line {unparsed[0]}")
    if not table.rows and not unparsed:
        faults.append("it holds no parameter rows")
    elif tuple((row.EFFECT, row.LEVEL) for row in table.rows) != spec.parameters:
        expected = ", ".join(f"{effect} {level}".rstrip() for effect, level in spec.parameters)
        faults.append(f"its parameter rows are not the expected {expected}")
    if table.problems and not faults:
        faults.append(f"the listing parser reports {count_phrase(len(table.problems), 'problem')}")
    where = (
        f"the {name}'s ParameterEstimates table {table.index} "
        f"({spec.PARAMCD}/{_number_text(spec.ATPTN)}) at line {first}"
    )
    return [f"{where}: {fault}" for fault in faults]


_ORDINALS_CACHE: dict[Path, tuple[tuple[sas_reference.LogCheckpointSpec, int], ...]] = {}


def _reference_lines(paths: RepoPaths, path: Path) -> list[str]:
    relative = path.relative_to(paths.repo_root).as_posix()
    return text_lines(read_contained(paths.repo_root, relative).decode("latin-1"))


def _checkpoint_ordinals(
    paths: RepoPaths | None, history: HistoricalReferences | None = None
) -> tuple[tuple[sas_reference.LogCheckpointSpec, int], ...]:
    """Each pinned checkpoint with its 0-based ordinal, from scanning the 2016 log (self-check).

    The log is ``paths.log_file`` (the checkout by default), or exactly ``history.log`` when
    ``history`` is given, which no cache answers for.

    Raises:
        ValueError: The scanner does not reproduce a pinned line of ``LOG_CHECKPOINT_MAP``.
    """
    log_path: Path | None = None
    if history is not None:
        lines = text_lines(history.log.decode("latin-1"))
    else:
        paths = RepoPaths.checkout() if paths is None else paths
        log_path = paths.log_file(PROGRAM)
        if log_path in _ORDINALS_CACHE:
            return _ORDINALS_CACHE[log_path]
        lines = _reference_lines(paths, log_path)
    scanned = scan_log_checkpoints(lines)
    ordinals = []
    for spec in _LOG_MAP:
        numbers = scanned.get((spec.kind, spec.SAS_DATASET), ())
        if spec.line not in numbers:
            raise ValueError(f"the scanner does not reproduce the pinned log line {spec.line}")
        ordinals.append((spec, numbers.index(spec.line)))
    result = tuple(ordinals)
    if log_path is not None:
        _ORDINALS_CACHE[log_path] = result
    return result


#: The pinned checkpoints as the bridge reads them, in map order. Every dataset and table NOTE
#: prints its variable count, so the bridge parses and compares it on both logs for each of the
#: 15, the eight whose tolerance entry leaves ``has_nvars`` False included (AAP 0.6.6). The
#: tolerance map itself is unchanged.
_BRIDGE_LOG_MAP = tuple(
    dataclasses.replace(spec, has_nvars=spec.kind != sas_reference.KIND_WARNING_COUNT)
    for spec in _LOG_MAP
)


@contextlib.contextmanager
def _shipped_files(
    paths: RepoPaths | None, history: HistoricalReferences | None
) -> Iterator[tuple[str | Path, str | Path, list[str]]]:
    """The 2016 log and listing the bridge parses, and the listing's lines.

    Without ``history`` they are ``paths``' files (the checkout by default), the listing's lines
    read through :func:`read_contained`. With it they are sealed memory files holding exactly its
    bytes (:func:`sealed_memory_file`), closed when the context ends, and no file is opened.

    Raises:
        FileNotFoundError, InputDataError, OSError: The listing of ``paths`` cannot be read, or a
            memory file cannot be made.
    """
    if history is None:
        paths = RepoPaths.checkout() if paths is None else paths
        listing_path = paths.listing_file(PROGRAM)
        yield paths.log_file(PROGRAM), listing_path, _reference_lines(paths, listing_path)
        return
    with (
        sealed_memory_file(history.log, "wpct-shipped.log") as log_file,
        sealed_memory_file(history.listing, "wpct-shipped.lst") as listing_file,
    ):
        yield log_file, listing_file, text_lines(history.listing.decode("latin-1"))


def compute_bridge(
    program_log: str,
    listing: str,
    *,
    paths: RepoPaths | None = None,
    history: HistoricalReferences | None = None,
) -> tuple[BridgeResult | None, tuple[str, ...]]:
    """The bridge of a capture's program log and listing to the 2016 references (AAP 0.6.6).

    The scanner's self-check runs first: on the 2016 log it must reproduce the 15 pinned lines,
    and on the 2016 listing the two pinned tables, which parse against their entries without a
    problem. A checkpoint matches when its line is a NOTE naming its dataset and every number it
    prints, its observation count and its variable count (:data:`_BRIDGE_LOG_MAP`), equals the
    2016 value as printed; a listing cell matches when its displayed token equals the 2016 token,
    ``<.0001`` and blank versus ``.`` included. ``B`` flags are not bridge cells.

    Returns ``None`` with the problems when the self-check fails, when the log or listing holds a
    character outside Latin-1, the encoding both are read in, or when the listing is not
    structurally valid (:func:`_listing_tables`, the rule control acceptance applies): a listing
    whose tables are missing, malformed or under another dependent variable is not verified
    evidence, so it gives no bridge, never a match or a count of mismatched cells. A printed token
    that differs in a valid table is a mismatch cell ``lst:<stratum>/<parameter>/<slot>``.

    The 2016 log and listing are ``paths``' files (the checkout by default), or, when ``history``
    is given, exactly its bytes; ``paths`` is then not read (:func:`_shipped_files`). The parsers
    read the two texts' Latin-1 bytes from sealed memory files (:func:`sealed_memory_file`), so
    nothing is written to any directory; where the platform has none, the bridge is refused.

    Raises:
        OSError: A memory file cannot be made, the platform having none included.
        InputDataError: A memory file cannot be read back.
    """
    table_map = sas_reference.GLM_TABLE_MAP[PROGRAM]
    try:
        ordinals = _checkpoint_ordinals(paths, history)
        with _shipped_files(paths, history) as (log_file, listing_file, listing_lines):
            reference_tables = scan_glm_tables(listing_lines)
            if reference_tables != tuple(spec.lines for spec in table_map):
                raise ValueError("the scanner does not reproduce the pinned listing tables")
            old_points = sas_reference.parse_log_checkpoints(log_file, _BRIDGE_LOG_MAP)
            old_tables = sas_reference.parse_glm_listing(listing_file, table_map)
        if any(table.problems for table in old_tables):
            raise ValueError("the pinned listing tables do not parse against their entries")
    except (InputDataError, OSError, ValueError) as exc:
        return None, (f"the scanner's self-check failed: {exc}",)
    mismatches: list[str] = []
    lines = text_lines(program_log)
    region = program_region(lines)
    scanned = scan_log_checkpoints(lines, region) if region is not None else MappingProxyType({})
    try:
        log_bytes = program_log.encode("latin-1")
        listing.encode("latin-1")
    except UnicodeEncodeError:
        return None, ("the program log or listing holds a character outside Latin-1",)
    new_tables, structure = _listing_tables(listing, "program listing")
    if new_tables is None:
        return None, structure
    new_specs = []
    for (spec, ordinal), bridge_spec in zip(ordinals, _BRIDGE_LOG_MAP, strict=True):
        numbers = scanned.get((spec.kind, spec.SAS_DATASET), ())
        new_specs.append(
            dataclasses.replace(bridge_spec, line=numbers[ordinal])
            if ordinal < len(numbers)
            else None
        )
    present = [spec for spec in new_specs if spec is not None]
    new_points: tuple[sas_reference.SasCheckpoint, ...] = ()
    if present:
        with sealed_memory_file(log_bytes, "wpct-bridge-program.log") as log_path:
            new_points = sas_reference.parse_log_checkpoints(log_path, present)
    parsed = iter(new_points)
    matched_logs = 0
    for spec, old in zip(new_specs, old_points, strict=True):
        new = next(parsed) if spec is not None else None
        same = (
            new is not None
            and new.ok
            and new.NOBS == old.NOBS
            and new.NVARS == old.NVARS
        )
        if same:
            matched_logs += 1
        else:
            mismatches.append(f"log:{old.spec.SAS_DATASET}#{old.spec.OCCURRENCE}")
    matched_cells = 0
    for position, spec in enumerate(table_map):
        # Both tables hold exactly the entry's (EFFECT, LEVEL) rows, once each and in order.
        old_rows = {(row.EFFECT, row.LEVEL): row for row in old_tables[position].rows}
        new_rows = {(row.EFFECT, row.LEVEL): row for row in new_tables[position].rows}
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
    """Each ``(EFFECT, LEVEL)`` of one stratum's ParameterEstimates-shaped rows, or None; None
    too when the table holds no ``Parameter`` text, its declared type."""
    rows: dict[tuple[str, str], int] = {}
    if "PARAMETER" not in table.char:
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


class _MatrixBinding(NamedTuple):
    """One stratum's ``glm_xpx`` or ``glm_invxpx`` cells, bound by label (AAP 0.5.4, 0.6.1).

    ``rows`` and ``columns`` map each parameter's ``(EFFECT, LEVEL)`` to its row position and its
    upper-cased matrix column; ``response_row`` and ``response_column`` are the dependent's.
    """

    rows: Mapping[tuple[str, str], int]
    columns: Mapping[tuple[str, str], str]
    response_row: int
    response_column: str


def _bind_matrix(
    matrix: _SasTable, label: str, parameters: Iterable[tuple[str, str]], dependent: str
) -> tuple[_MatrixBinding | None, str]:
    """Bind one stratum's XPX or InvXPX rows and columns, by label, to its parameters.

    The rows of stratum ``label`` must name through ``Parameter`` each ``(EFFECT, LEVEL)`` of
    ``parameters`` and the response ``dependent`` exactly once. The matrix columns, every column
    the table's spec does not fix, must be numeric and bind one-to-one to those rows by label,
    compared upper-cased without the characters other than letters and digits, so the row
    ``TRTPN 54`` binds the V7 column ``TRTPN_54``. Two labels or two columns that collapse to one
    name, a column no row names, or a row no column names refuse the binding: a storage position
    never stands in for a label.

    Returns the binding and an empty text, or ``None`` and the problem, which names the table and
    the stratum but no label.
    """
    where = f"{matrix.name} ({label})"
    if "PARAMETER" not in matrix.char:
        return None, f"{where}: there is no character Parameter column"
    fixed = {column.name.upper() for column in matrix.spec.columns}
    matrix_columns = [upper for upper in matrix.names if upper not in fixed]
    if any(upper not in matrix.num for upper in matrix_columns):
        return None, f"{where}: a matrix column is not numeric"
    texts = matrix.texts("Parameter")
    response = sas_reference.split_parameter(dependent)
    keys: dict[tuple[str, str], int] = {}
    for row in matrix.native_order:
        if _row_stratum(matrix, row) != label:
            continue
        try:
            key = sas_reference.split_parameter(texts[row])
        except ValueError:
            return None, f"{where}: a Parameter label names no parameter"
        if key in keys:
            return None, f"{where}: two Parameter labels name one parameter"
        keys[key] = row
    expected = set(parameters)
    if response in expected or set(keys) != expected | {response}:
        return None, (
            f"{where}: its rows are not the stratum's ParameterEstimates parameters and the "
            f"response {dependent}, once each"
        )
    by_label = {_alnum(texts[row]): key for key, row in keys.items()}
    if len(by_label) != len(keys):
        return None, f"{where}: two Parameter labels collapse to one name, so no column binds them"
    by_column = {_alnum(upper): upper for upper in matrix_columns}
    if len(by_column) != len(matrix_columns):
        return None, f"{where}: two matrix columns collapse to one name, so no label binds them"
    unbound = len(set(by_column) - set(by_label))
    unmatched = len(set(by_label) - set(by_column))
    if unbound or unmatched:
        return None, (
            f"{where}: its matrix columns do not bind one-to-one to its rows by label (columns "
            f"naming no row: {unbound}; rows naming no column: {unmatched})"
        )
    columns = {key: by_column[name] for name, key in by_label.items()}
    response_row = keys.pop(response)
    response_column = columns.pop(response)
    return (
        _MatrixBinding(
            MappingProxyType(keys), MappingProxyType(columns), response_row, response_column
        ),
        "",
    )


def _established_aliasing(
    label: str, estimates: _SasTable, replica: _SasTable, inverse: _SasTable, dependent: str
) -> tuple[dict[tuple[str, str], bool] | None, str]:
    """The SAS aliasing of one stratum, or None and the evidence that cannot establish it.

    It is established only when the replica fit's estimates equal the captured ParameterEstimates
    by key and bits, and the stratum's InvXPX rows and columns bind one-to-one, by label, to those
    parameters and the response ``dependent`` (:func:`_bind_matrix`). A parameter is then aliased
    exactly when its whole InvXPX row and column, the response cells included, are zero bits. A
    storage position, a zero estimate, missing SE, t and p, a singularity note or row order are
    never evidence of aliasing. The problem text names the missing evidence but no label.
    """
    captured = _parameter_rows(estimates, label)
    if not captured:
        return None, (
            "the captured parameter_estimates gives the stratum no parameters, or a Parameter "
            "label that is blank, unsplittable or repeated (missing evidence: parameter_estimates)"
        )
    replicated = _parameter_rows(replica, label)
    if replicated is None or set(captured) != set(replicated):
        return None, (
            "the replica fit does not reproduce the captured ParameterEstimates by key (missing "
            "evidence: glm_replica_estimates)"
        )
    for column, patterns in estimates.num.items():
        other = replica.num.get(column)
        if other is None or any(
            patterns[captured[key]] != other[replicated[key]] for key in captured
        ):
            return None, (
                "the replica fit does not reproduce the captured ParameterEstimates by bits "
                "(missing evidence: glm_replica_estimates)"
            )
    binding, problem = _bind_matrix(inverse, label, captured, dependent)
    if binding is None:
        return None, f"{problem} (missing evidence: glm_invxpx)"
    matrix_rows = [*binding.rows.values(), binding.response_row]
    matrix_columns = [*binding.columns.values(), binding.response_column]
    aliased = {}
    for key, row in binding.rows.items():
        own = binding.columns[key]
        in_row = all(inverse.num[column][row] == 0 for column in matrix_columns)
        in_column = all(inverse.num[own][other] == 0 for other in matrix_rows)
        aliased[key] = in_row and in_column
    return aliased, ""


# --- Triage findings as committed (AAP 0.6.5) -----------------------------------------------------


#: The most digits a count field of ``triage_findings.csv`` may have: a ULP distance is below
#: 2**64, so 20 digits hold every valid count and ``int`` never meets an unbounded digit string.
_FINDING_COUNT_DIGITS = 20


def _finding_problem(
    value: Mapping[str, str], strata: set[tuple[str, str]], protected: ProtectedValues
) -> str | None:
    """Why one ``triage_findings.csv`` row breaks the triage schema (AAP 0.6.5), or None.

    ``cause`` and ``detail`` are checked as every output boundary checks text
    (:meth:`ProtectedValues.held_by`): a subject value in any byte form wherever it stands, a
    secret value in any byte form where it stands as a whole token. The problem names the rule
    the row fails and never repeats a field's text.
    """

    def count(text: str) -> bool:
        return text.isdigit() and len(text) <= _FINDING_COUNT_DIGITS

    if not (
        value["quantity_id"] in _ENTRY_BY_ID
        and (value["paramcd"], value["atptn"]) in strata
        and count(value["stage"])
        and int(value["stage"]) in STAGES
        and value["outcome"] in _OUTCOMES
        and count(value["attempts"])
        and (not value["ulp_max"] or count(value["ulp_max"]))
        and count(value["cells"])
        and _OBJECT_ID.fullmatch(value["revision"]) is not None
    ):
        return "is malformed"
    if any(protected.held_by(value[column]) for column in ("cause", "detail")):
        return "holds a secret or a subject value in its cause or detail (text not shown)"
    if value["fix_commit"] and _OBJECT_ID.fullmatch(value["fix_commit"]) is None:
        return "has a fix_commit that is neither empty nor a git object ID"
    attempts = int(value["attempts"])
    if attempts > _FIX_ATTEMPT_CAP:
        return (
            f"records more fix attempts than the cap of {_FIX_ATTEMPT_CAP} per quantity class"
        )
    if value["fix_commit"] and attempts == 0:
        return "has a fix_commit but records no fix attempt"
    if int(value["cells"]) < 1:
        return "counts no differing cell"
    if value["outcome"] == "residue" and (
        not value["ulp_max"] or int(value["ulp_max"]) > RESIDUE_THRESHOLD_ULPS
    ):
        return f"is residue without a maximum ULP distance of at most {RESIDUE_THRESHOLD_ULPS}"
    return None


def _parse_findings(
    data: bytes, *, protected: ProtectedValues
) -> tuple[tuple[TriageFinding, ...], tuple[str, ...]]:
    """Parse ``triage_findings.csv``; every rejected row is a problem naming its position and rule.

    A row is admitted only under the schema of AAP 0.6.5 (:func:`_finding_problem`): a
    coverage-map quantity and a pinned stratum, a stage from 1 to 7, an outcome of
    :data:`_OUTCOMES`, the revision and any ``fix_commit`` as git object IDs, a ``fix_commit``
    only with a fix attempt, ``attempts`` within :data:`_FIX_ATTEMPT_CAP`, at least one differing
    cell, and a residue row's maximum ULP distance within the 4-ULP threshold. ``cause`` and
    ``detail`` must hold none of the ``protected`` values, the secret values and the subject
    values of the external store, in any byte form (:meth:`ProtectedValues.held_by`), so a row
    that does is never admitted and its text reaches no output. :func:`write_triage_outputs`
    applies the same rules before it writes.
    """
    try:
        header, records = parse_csv(data)
    except ValueError as exc:
        return (), (str(exc),)
    if tuple(header) != TRIAGE_FINDINGS_COLUMNS:
        return (), ("it does not have the triage-findings columns",)
    strata = {(paramcd, _number_text(atptn)) for paramcd, atptn in STRATA}
    findings = []
    problems = []
    for number, record in enumerate(records, start=1):
        value = dict(zip(header, record, strict=True))
        problem = _finding_problem(value, strata, protected)
        if problem is not None:
            problems.append(f"data row {number} {problem}")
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
    trusted_manifest_sha256: str | None = None,
    history: HistoricalReferences | None = None,
) -> Admission:
    """Admit a references folder and, in full scope, its external store (AAP 0.5.8, 0.6.4).

    ``scope`` is ``"committed"`` or ``"full"``. ``"committed"`` checks the manifest, the index,
    committed hashes and row counts, keys, HEX16 coverage, the native cross-check of committed
    pairs, the decoder, the digit and ASCII checks of each table CSV, and the cross-check of each
    loader CSV with its admitted HEX16 and native table (:func:`_loader_csv_problems`, row 5).
    ``"full"`` first binds the manifest to a trusted digest, then makes those checks, the
    loader-CSV cross-check included, and adds the external files and their raw copies, the git
    bindings, the acceptance recomputation, the corroboration of the manifest's release,
    encodings, locale, settings and host with the bound logs, the bound control's and baseline's
    environment against the final run's, the bridge recomputation and the established aliasing.

    The trust anchor (AAP 0.5.1, 0.8.1): in full scope nothing the folder states is parsed until
    the SHA-256 of its ``manifest.json`` bytes equals the trusted digest. That is
    ``trusted_manifest_sha256`` when it is given, as the ODA driver gives the digest of the stage
    manifest it just wrote; otherwise it is the digest delivered in :data:`TRUSTED_MANIFEST_ENV`
    (:func:`delivered_manifest_sha256`): the user's for a supplied folder, or the one the driver
    recorded and printed for the stage promoted into the golden folder. Without one, or when the
    bytes do not match it, admission stops with one reason of row 3, "authorization unconfirmed"
    or the mismatch, which shows no digest, and no listed file is read. Neither the folder's own
    hashes nor its presence in git history authorize it: a folder committed at the golden path
    needs the delivered digest as any other does. Committed scope takes no anchor.

    Every file is read through :func:`read_contained` and nothing is written into either store.
    Native files and the bridge texts are parsed from sealed memory files
    (:func:`sealed_memory_file`), so admission writes nothing to any directory; where the platform
    has none, admission is refused. The result holds every reason, warnings included
    (:class:`Admission`).

    The pinned row counts, the control's scanner ordinals and the bridge read the shipped 2016 log
    and listing of ``paths`` (the checkout by default), or, when ``history`` is given, exactly its
    bytes, and neither file is then opened; ``paths`` still locates every other repository file.

    Raises:
        ValueError: ``scope`` is neither ``"committed"`` nor ``"full"``, or
            ``trusted_manifest_sha256`` is given and is not 64 lowercase hexadecimal digits.
        OSError: A memory file cannot be made, the platform having none included.
        RuntimeError: A native reader failed otherwise than by refusing the bytes, a tool failure
            named by the file's binding, never by unvalidated text.
    """
    return _Admitter(
        references_dir,
        external_evidence,
        scope=scope,
        evidence_path=evidence,
        run_record=run_record,
        paths=RepoPaths.checkout() if paths is None else paths,
        trusted_manifest_sha256=trusted_manifest_sha256,
        history=history,
    ).run()


def validate_references(
    references_dir: str | os.PathLike[str],
    *,
    scope: str,
    external_evidence: str | os.PathLike[str] | None = None,
    paths: RepoPaths | None = None,
) -> tuple[Reason, ...]:
    """The admission reasons of a references folder that bear a failure-table row, without a
    verdict (AAP 0.6.4): those of :func:`admit_references` in ``scope``, warnings left out.

    ``scope`` is ``"committed"``, which the committed-reference test calls and which needs neither
    the external store nor a trusted digest, or ``"full"``, which :func:`run_qualification` always
    applies: it reads ``external_evidence`` and first binds ``manifest.json`` to the digest
    delivered in :data:`TRUSTED_MANIFEST_ENV`, else stops at row 3; a commit of the folder never
    stands in for that digest. Either scope holds each loader CSV to its admitted HEX16 and
    native table (:func:`_loader_csv_problems`, row 5). An empty result means the folder passes
    the chosen scope; a warning never fails it.

    Raises:
        ValueError: ``scope`` is neither ``"committed"`` nor ``"full"``.
        OSError: A memory file cannot be made, the platform having none included.
        RuntimeError: A native reader failed otherwise than by refusing the bytes, a tool failure
            named by the file's binding, never by unvalidated text.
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
#: The ParameterEstimates matching key, the Python export's ``PARAMCD ATPTN EFFECT LEVEL``; the
#: stored SAS key keeps the raw ``Parameter`` (``REFERENCE_TABLES["parameter_estimates"].key``).
_PARAMETER_KEY = _SPEC_PE.key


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


def _finite_float(value: Fraction) -> float | None:
    """``value`` rounded once to float64, or None when it lies beyond the float64 range."""
    try:
        number = float(value)
    except OverflowError:
        return None
    return number if math.isfinite(number) else None


class _Stats:
    """The exactness statistics of one quantity as its cells are compared.

    ``not_evaluated`` holds the reason when the quantity's values could not be compared, and its
    result then says ``not evaluated`` with that reason instead of statistics.
    """

    def __init__(self, entry: CoverageEntry, expected: int) -> None:
        self.entry = entry
        self.expected = expected
        self.not_evaluated: str | None = None
        self.matched = self.differing = self.bit_identical = self.finite = self.missing = 0
        self.max_ulp: int | None = None
        self.max_abs: float | None = None
        self.max_rel: float | None = None
        # Set once a cell's difference lies beyond the float64 range: that maximum is undefined.
        self.beyond_abs = self.beyond_rel = False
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
        self.max_ulp = max(self.max_ulp or 0, distance)
        # Exact rational differences, each rounded once: two finite operands can differ by more
        # than the float64 range, where float arithmetic would give inf.
        exact = abs(Fraction(number) - Fraction(sas_value))
        difference = _finite_float(exact)
        if difference is None:
            self.beyond_abs = True
        else:
            self.max_abs = max(self.max_abs or 0.0, difference)
        if sas_value != 0:
            relative = _finite_float(exact / abs(Fraction(sas_value)))
            if relative is None:
                self.beyond_rel = True
            else:
                self.max_rel = max(self.max_rel or 0.0, relative)
        if outcome == _SAME:
            self.bit_identical += 1
        else:
            self.differing += 1

    def discrete(self, same: bool) -> None:
        self.matched += 1
        if not same:
            self.differing += 1

    def result(self) -> QuantityResult:
        if self.not_evaluated is not None:
            return QuantityResult(
                self.entry.quantity_id,
                self.entry.report_id,
                False,
                self.not_evaluated,
                self.expected,
            )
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
            max_abs=None if discrete or self.beyond_abs else self.max_abs,
            max_rel=None if discrete or self.beyond_rel else self.max_rel,
            matched_missing=self.missing,
            first_key_value=self.first if aggregate else None,
            first_differing_value=self.first_differing if aggregate else None,
        )


def _python_columns(entry: CoverageEntry) -> tuple[str, ...]:
    """The Python columns an entry's values are read from: its table's key and its fields, or,
    for the per-stratum counts, the stratum columns its rows are grouped by."""
    if entry.quantity_id == "css_anadata.counts":
        return _SPEC_ANADATA.count_strata
    return (*schemas.export_spec(PROGRAM, entry.table).key, *entry.fields)


def _exact_integer(value: object) -> bool:
    """Whether a numeric cell is an integer that float64 holds exactly, as SAS stores a count."""
    if pd.isna(value):
        return False
    if isinstance(value, (int, np.integer)):
        return int(float(value)) == int(value)
    number = float(value)
    return math.isfinite(number) and number.is_integer()


def _python_column_problem(series: pd.Series, declared: str) -> str | None:
    """Why one Python column cannot stand as its declared ``schemas`` type, or None when it can.

    A character column holds text or missing values only. A numeric column has an integer or
    float dtype, never object, text, boolean or complex, and float64 holds each of its integer
    cells exactly; a declared integer count holds an exact integer in every cell (a nullable one
    may also hold a missing value). A boolean column's flag domain is the ``ALIASED``
    comparison's own (row 8), so it is not checked here.
    """
    cells = series.to_numpy(dtype=object)
    if declared == schemas.CHAR:
        foreign = sum(1 for cell in cells if not isinstance(cell, str) and not is_char_missing(cell))
        if foreign:
            return "has " + count_phrase(
                foreign,
                "cell that is neither text nor missing",
                "cells that are neither text nor missing",
            )
        return None
    if declared not in _NUMERIC_CODES:
        return None
    dtype = series.dtype
    if not (pd.api.types.is_float_dtype(dtype) or pd.api.types.is_integer_dtype(dtype)):
        return f"is not numeric: {count_phrase(len(cells), 'cell')} of dtype {dtype}"
    if declared in (schemas.INT, schemas.NULLABLE_INT):
        missing_allowed = declared == schemas.NULLABLE_INT
        uncounted = sum(
            1
            for cell in cells
            if not _exact_integer(cell) and not (missing_allowed and pd.isna(cell))
        )
        if uncounted:
            return "has " + count_phrase(
                uncounted, "cell that is not an integer count", "cells that are not integer counts"
            )
        return None
    if pd.api.types.is_integer_dtype(dtype):
        inexact = sum(1 for cell in cells if not pd.isna(cell) and not _exact_integer(cell))
        if inexact:
            return f"has {count_phrase(inexact, 'integer')} that float64 cannot hold exactly"
    return None


def _python_refusals(name: str, frame: pd.DataFrame) -> dict[str, tuple[str, str]]:
    """The columns of the Python table ``name`` that cannot stand as ``schemas.EXPORTS`` declares
    them, each with its failure-table row and reason, checked before any pairing (AAP 0.4.3,
    0.6.1); an absent column is the comparison's own row-7 reason.

    A column is refused when its name repeats, or when its cells lie outside its declared type
    (:func:`_python_column_problem`). A refused column is never read for comparison, so no cell is
    converted into a value it does not hold, and no conversion failure passes for a missing value.
    The row reuses the comparison's mapping: a repeated name, and any refusal of a key column or
    of a value column compared by bit pattern, is coverage (row 7: the compared column does not
    exist as declared); a refused count or code holds a count or code that differs from any SAS
    value of its kind (row 8).
    """
    spec = schemas.export_spec(PROGRAM, name)
    bits_compared = {
        *spec.record_numeric,
        *spec.summary_fields,
        *spec.glm_fields,
        *spec.p_value_fields,
    }
    occurrences = Counter(frame.columns)
    refused: dict[str, tuple[str, str]] = {}
    for column in spec.columns:
        if column not in occurrences:
            continue
        if occurrences[column] > 1:
            refused[column] = (
                "7",
                (
                    f"the Python {name} has {count_phrase(occurrences[column], 'column')} "
                    f"named {column}"
                ),
            )
            continue
        problem = _python_column_problem(frame[column], spec.column_types[column])
        if problem is not None:
            row = "7" if column in spec.key or column in bits_compared else "8"
            refused[column] = (row, f"the Python {name} {column} {problem}")
    return refused


def _aliased_flag(value: object) -> bool | None:
    """A Python ``ALIASED`` value as a flag: a boolean, or the integer 0 or 1; otherwise None."""
    if isinstance(value, (bool, np.bool_)):
        return bool(value)
    if isinstance(value, (int, np.integer)) and value in (0, 1):
        return bool(value)
    return None


@dataclass(frozen=True)
class _LogicCell:
    """One cell that differs in a count, code, flag, missingness or finiteness (rows 8, 9), or one
    missing, extra or duplicated key of a pinned stratum (row 7, ``field`` ``key set``).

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
    #: ``(table, key columns, key)`` of every missing, extra or duplicated Python key (row 7), of
    #: any stratum: every cell at that key differs in its key, whatever its field.
    key_differences: frozenset[tuple[str, tuple[str, ...], tuple[Any, ...]]] = frozenset()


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
        self.key_differences: set[tuple[str, tuple[str, ...], tuple[Any, ...]]] = set()
        self.columns: dict[tuple[str, str], np.ndarray] = {}
        #: quantity ID -> why its values cannot be compared (a Python table or column is absent,
        #: or a column it reads is refused at the boundary).
        self.unavailable: dict[str, str] = {}
        #: Python table -> its columns refused at the boundary (:func:`_python_refusals`), which
        #: are read no further, as absent ones.
        self.refused: dict[str, frozenset[str]] = {}
        #: Python table -> each repeated occurrence of a key (row 7), kept for the 6b walk.
        self.duplicates: dict[str, list[tuple[Any, ...]]] = {}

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

        A row-8 or row-9 cell given with its ``key`` is also kept for the 6b walk, and so is a
        row-7 key of a pinned stratum: triage findings name only the pinned strata, and a key
        outside them stands in its reason, which names its stratum. A row-7 key of any stratum is
        kept among the key differences, which an evidence record naming a cell there is held to.
        """
        self.counts[(row, entry.report_id if entry else "", stratum, field_name, what, noun)] += 1
        if entry is None or key is None:
            return
        if row == "7":
            self.key_differences.add((entry.table, entry.key, key))
        if row in ("8", "9") or (row == "7" and stratum in _STRATUM_LABELS):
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
        for (row, report_id, stratum, field_name, what, noun), count in sorted(self.counts.items()):
            where = ": ".join(part for part in (report_id, stratum, field_name) if part)
            self.reasons.append(row_reason(row, f"{where}: {count_phrase(count, noun)}: {what}"))
        quantities = tuple(item.result() for item in stats)
        paired = sum(quantity.matched for quantity in quantities)
        if not any(table is not None and table.rows for table, _index in sas_rows.values()):
            # Only an empty SAS side is an empty comparison (row 5); SAS rows that no Python key
            # pairs with are missing keys (row 7), and their quantities say not evaluated.
            self.reasons.append(
                row_reason("5", "empty comparison: the compared SAS tables hold no rows")
            )
        return _ComparisonOutcome(
            quantities,
            tuple(self.reasons),
            tuple(self.cells),
            paired,
            tuple(self.logic_cells),
            frozenset(self.key_differences),
        )

    # --- keys -------------------------------------------------------------------------------

    def _python_keys(self) -> dict[str, dict[tuple[Any, ...], int]]:
        """Each Python table's normalized key per row; rows 7 coverage problems are counted.

        A table that is absent or lacks a key column has no keys: it is left out, its row-7
        reason stands, and no SAS key is counted missing for it. Before any key is formed, every
        column is checked against its declared type (:func:`_python_refusals`): a refused column
        stands as its row-7 or row-8 reason and is treated as absent, so a refused key column
        leaves the table without keys.
        """
        keyed: dict[str, dict[tuple[Any, ...], int]] = {}
        for name in _PYTHON_TABLES:
            spec = schemas.export_spec(PROGRAM, name)
            frame = self.frames.get(name)
            entries = [entry for entry in COVERAGE_MAP if entry.table == name]
            if not isinstance(frame, pd.DataFrame):
                self.reasons.append(row_reason("7", f"the Python output lacks the {name} table"))
                for entry in entries:
                    self.unavailable[entry.quantity_id] = f"the Python output lacks the {name} table"
                continue
            needed = list(spec.key)
            for entry in entries:
                needed.extend(_python_columns(entry))
                needed.extend(python for python, _source in entry.discrete_fields)
            absent = sorted({column for column in needed if column not in frame.columns})
            if absent:
                self.reasons.append(
                    row_reason(
                        "7", f"the Python {name} lacks the compared columns {' '.join(absent)}"
                    )
                )
            refusals = _python_refusals(name, frame)
            refused = self.refused[name] = frozenset(refusals)
            for row, text in refusals.values():
                self.reasons.append(row_reason(row, text))
            # A quantity whose own columns are absent or refused is not evaluated; the others go
            # on. A missing or refused discrete field beside the values stands as the reason
            # above, and its comparison is never made against a column that is not there.
            for entry in entries:
                lacking = sorted(set(_python_columns(entry)) - set(frame.columns))
                withheld = [
                    refusals[column][1]
                    for column in dict.fromkeys(_python_columns(entry))
                    if column in refused
                ]
                if lacking:
                    self.unavailable[entry.quantity_id] = (
                        f"the Python {name} lacks the compared columns {' '.join(lacking)}"
                    )
                elif withheld:
                    self.unavailable[entry.quantity_id] = "; ".join(withheld)
            if any(column not in frame.columns or column in refused for column in spec.key):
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
                    self.duplicates.setdefault(name, []).append(key)
                rows[key] = position
            if invalid:
                keys_text = count_phrase(
                    invalid,
                    "numeric key that is not integer-valued",
                    "numeric keys that are not integer-valued",
                )
                self.reasons.append(row_reason("7", f"the Python {name} has {keys_text}"))
            if duplicated:
                self.reasons.append(
                    row_reason(
                        "7", f"the Python {name} has {count_phrase(duplicated, 'duplicated key')}"
                    )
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
                row_reason(
                    "7",
                    f"the Python {name} has {count_phrase(len(frame), 'row')}, the pinned "
                    f"cardinality {expected_total}",
                )
            )
        pinned = "glm_input" if name == "css_anadata" else name
        counts = Counter(_key_stratum(spec.key, key) for key in rows)
        for label in _STRATUM_LABELS:
            expected = self.card.per_stratum[pinned][label]
            if counts.get(label, 0) != expected:
                self.reasons.append(
                    row_reason(
                        "7",
                        f"the Python {name} has {count_phrase(counts.get(label, 0), 'row')} in "
                        f"{label}, the pinned {expected}",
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
        """The keys present on both sides, with SAS-only and Python-only keys counted (row 7).

        Key coverage is counted under the entry that compares its table's key set: #1 for the
        ``css_anadata`` record keys, #3 for its per-stratum count keys, #13 for the ``css_stats``
        rows and #14 for the ParameterEstimates rows, each per stratum and on its own.
        """
        sas_name = "summary_sums" if entry.quantity_id == "css_anadata.counts" else entry.table
        table, sas_index = sas_rows[sas_name]
        if entry.quantity_id == "css_anadata.counts":
            python_index = self._python_strata()
        else:
            python_index = python_rows.get(entry.table)
        if table is None:
            return [], None
        if python_index is None:
            return [], table
        if entry.number in (1, 3, 13, 14):
            spec_key = entry.key if entry.table != "parameter_estimates" else _PARAMETER_KEY
            for key in set(sas_index) - set(python_index):
                self.note(
                    "7",
                    entry,
                    _key_stratum(spec_key, key),
                    "key set",
                    "missing key (SAS only)",
                    "key",
                    key=key,
                )
            for key in set(python_index) - set(sas_index):
                self.note(
                    "7",
                    entry,
                    _key_stratum(spec_key, key),
                    "key set",
                    "extra key (Python only)",
                    "key",
                    key=key,
                )
            if entry.number != 3:
                # A repeated Python key stands as its table's row-7 reason; it is walked as a
                # key-set difference of the quantity that compares the table's keys.
                for key in self.duplicates.get(entry.table, ()):
                    stratum = _key_stratum(spec_key, key)
                    self.key_differences.add((entry.table, entry.key, key))
                    if stratum in _STRATUM_LABELS:
                        self.logic_cells.append(_LogicCell(entry, "key set", stratum, key))
        common = sorted(set(sas_index) & set(python_index), key=_key_sort)
        return [(key, python_index[key], sas_index[key]) for key in common], table

    def _python_strata(self) -> dict[tuple[Any, ...], int] | None:
        """Python per-stratum record counts of ``css_anadata``, keyed like ``summary_sums``.

        None when the table or one of its stratum columns is absent or refused: that stands as a
        row-7 or row-8 reason already, and the counts cannot be formed.
        """
        frame = self.frames.get("css_anadata")
        counts: Counter[tuple[Any, ...]] = Counter()
        refused = self.refused.get("css_anadata", frozenset())
        if not isinstance(frame, pd.DataFrame) or any(
            column not in frame.columns or column in refused
            for column in _SPEC_ANADATA.count_strata
        ):
            return None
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
        unavailable = self.unavailable.get(entry.quantity_id)
        if unavailable is not None:
            stats.not_evaluated = unavailable
            return stats
        if table is not None and table.rows and not pairs:
            # SAS holds the quantity but no Python key pairs with it: that is key coverage
            # (row 7, counted by _pairs), not an empty comparison, and no value is compared.
            stats.not_evaluated = "no Python key pairs with a SAS key (key coverage, row 7)"
            return stats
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

    def _parameter_checks(self, python_rows, sas_rows) -> None:
        """Raw ``Parameter`` text and ``ALIASED`` against the established SAS aliasing (row 8).

        Both are discrete fields of entry #14 compared on every paired key, apart from its 40
        value cells. A Python column that is absent already stands as a row-7 reason, and one
        refused at the boundary as its row-7 or row-8 reason; neither is compared. An
        ``ALIASED`` value that is not a flag differs from any SAS flag. In a stratum whose SAS
        aliasing is unestablished, a row-5 admission reason already, ``ALIASED`` is not compared,
        and a warning counts the flags left out (AAP 0.6.1).
        """
        entry = _ENTRY_BY_ID["parameter_estimates.values"]
        table, sas_index = sas_rows["parameter_estimates"]
        frame = self.frames.get("parameter_estimates")
        if table is None or not isinstance(frame, pd.DataFrame):
            return
        refused = self.refused.get("parameter_estimates", frozenset())
        python_index = python_rows.get("parameter_estimates", {})
        uncompared: Counter[str] = Counter()
        for key in sorted(set(sas_index) & set(python_index), key=_key_sort):
            stratum = _key_stratum(_PARAMETER_KEY, key)
            python_row, sas_row = python_index[key], sas_index[key]
            if (
                "PARAMETER" in frame.columns
                and "PARAMETER" not in refused
                and _trim(frame["PARAMETER"].iloc[python_row]) != table.texts("Parameter")[sas_row]
            ):
                self.note(
                    "8", entry, stratum, "Parameter", "the raw Parameter text differs", key=key
                )
            if "ALIASED" not in frame.columns or "ALIASED" in refused:
                continue
            aliasing = self.evidence.aliasing.get(stratum)
            if aliasing is None:
                uncompared[stratum] += 1
                continue
            sas_aliased = aliasing.get((key[2], key[3]))
            if sas_aliased is None:
                self.note(
                    "5",
                    entry,
                    stratum,
                    "ALIASED",
                    "the established SAS aliasing has no flag for the parameter",
                )
                continue
            python_aliased = _aliased_flag(frame["ALIASED"].iloc[python_row])
            if python_aliased is None:
                self.note(
                    "8",
                    entry,
                    stratum,
                    "ALIASED",
                    "ALIASED is not a flag (a boolean, or the integer 0 or 1)",
                    key=key,
                )
            elif python_aliased != sas_aliased:
                self.note(
                    "8",
                    entry,
                    stratum,
                    "ALIASED",
                    "ALIASED differs from the established SAS aliasing",
                    key=key,
                )
        for stratum, count in sorted(uncompared.items()):
            self.reasons.append(
                _warning(
                    f"{entry.report_id}: {stratum}: ALIASED: {count_phrase(count, 'flag')} not "
                    "compared: the stratum's SAS aliasing is unestablished"
                )
            )


# --- Stage inputs and the 6a recomputations (AAP 0.6.5) -------------------------------------------

#: The program's full PROC SUMMARY BY list, ``by avisitn &tn_var avisit &t_var``
#: [whitepapers/WPCT/WPCT-F.07.02.sas:259], under the default ``Config()``: the two numeric BY
#: variables, then the two character ones. A BY group's key holds the numerics' patterns and the
#: texts without trailing blanks, so operands group as BY processing groups the records.
_SUMMARY_BY = (_GLM_VISIT, _GLM_CONFIG.tn_var, "AVISIT", _GLM_CONFIG.t_var)
#: The ``summary_sums`` columns of the capture's ``output out=work._wpct_sums sum=sum css=css
#: uss=uss;``, the stage-4 sums compared with the sums Python forms from its own operands.
_SUMMARY_SUMS = ("sum", "css", "uss")
#: A 6a match of the mean (SUM / N) or the standard deviation (sqrt(CSS / (N - 1))) is read only
#: after Python's own SUM or CSS is compared with SAS's (AAP 0.6.5, 6a).
_SUMMARY_FOLLOW_UP: Mapping[str, str] = MappingProxyType({"mean": "SUM", "std": "CSS"})
_ESTIMATES_ENTRY = _ENTRY_BY_ID["parameter_estimates.values"]
#: The stage-6 values each field is computed from beyond stage 5's inputs: the standard error
#: and t through MSE on the error DF; a p-value, PROBT or the merged ``pval``, from its TRTPN
#: row's t and the error DF (AAP 0.6.5, 6a p-value). An estimate needs none.
_STAGE6_INPUTS: Mapping[str, tuple[str, ...]] = MappingProxyType(
    {
        "STDERR": ("DFE",),
        "TVALUE": ("DFE",),
        "PROBT": ("DFE", "TVALUE"),
        "pval": ("DFE", "TVALUE"),
    }
)


def _by_group(
    groups: Mapping[tuple[Any, ...], object], key: tuple[Any, ...]
) -> tuple[Any, ...] | None:
    """The one full BY group in ``groups`` with the ``(AVISITN, TRTPN)`` of a ``css_stats`` key,
    or None when there is none or more than one, so a ``css_stats`` row never stands for two."""
    matches = [group for group in groups if group[:2] == (key[2], key[3])]
    return matches[0] if len(matches) == 1 else None


class _StageInputs:
    """Recompute, from the SAS intermediates and the Python frames, whether a stage's inputs agree.

    Each check returns ``True`` (bit-identical inputs), ``False`` (they differ) or ``None`` (the
    admitted evidence cannot establish it). The Python side follows the program's default
    ``Config``; the SAS side follows the WHERE, CLASS and MODEL texts the capture recorded.
    """

    def __init__(self, evidence: AdmittedEvidence, frames: Mapping[str, pd.DataFrame]) -> None:
        self.evidence = evidence
        # A Python table with a column refused at the boundary (:func:`_python_refusals`, a row-7
        # or row-8 reason of the comparison) is no stage input: no stage converts its cells into
        # values they do not hold, and a stage that needs it cannot be established.
        self.frames = {
            name: frame
            for name, frame in frames.items()
            if not (
                name in _PYTHON_TABLES
                and isinstance(frame, pd.DataFrame)
                and _python_refusals(name, frame)
            )
        }
        self.config = wpct_f_07_02.Config()
        self.decoder = evidence.decoder
        self._cache: dict[tuple[Any, ...], Any] = {}

    # --- per-stratum data ----------------------------------------------------------------------

    def _python_stratum(self, label: str) -> pd.DataFrame | None:
        """The Python ``css_anadata`` rows of one stratum, or None when the table or one of the
        columns the stages read is absent (the comparison reports that under row 7)."""
        frame = self.frames.get("css_anadata")
        if not isinstance(frame, pd.DataFrame) or any(
            column not in frame.columns for column in _SPEC_ANADATA.columns
        ):
            return None
        paramcd, atptn = label.split("/")
        # A boolean array selects rows even when the frame has none; an empty list would select
        # columns instead.
        mask = np.array(
            [
                _trim(code) == paramcd and _number_text(float(point)) == atptn
                for code, point in zip(frame["PARAMCD"], frame["ATPTN"], strict=True)
            ],
            dtype=bool,
        )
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

    def _python_groups(self, label: str) -> dict[tuple[Any, ...], list[float]] | None:
        """The Python ``CHG`` values of each BY group of one stratum, keyed by the full BY list
        (:data:`_SUMMARY_BY`), or None when the table or one of its columns is absent."""
        if ("python_groups", label) in self._cache:
            return self._cache[("python_groups", label)]
        python = self._python_stratum(label)
        groups: dict[tuple[Any, ...], list[float]] | None = None
        if python is not None:
            groups = {}
            avisitn, trtpn, avisit, short = (python[name] for name in _SUMMARY_BY)
            for number, level, visit, text, change in zip(
                avisitn, trtpn, avisit, short, python[self.config.c_var], strict=True
            ):
                key = (
                    float_bits(float(number)),
                    float_bits(float(level)),
                    _trim(visit),
                    _trim(text),
                )
                groups.setdefault(key, []).append(float(change))
        self._cache[("python_groups", label)] = groups
        return groups

    def _sas_groups(self, label: str) -> dict[tuple[Any, ...], list[int]] | None:
        """The SAS ``CHG`` patterns of each BY group of one stratum's GLM input, keyed as
        :meth:`_python_groups` keys them, or None when the input or one of its columns is absent."""
        glm_input = self._glm_input(label)
        numbers, texts = _SUMMARY_BY[:2], _SUMMARY_BY[2:]
        if (
            glm_input is None
            or self.decoder is None
            or any(name.upper() not in glm_input.num for name in (*numbers, self.config.c_var))
            or any(name.upper() not in glm_input.char for name in texts)
        ):
            return None
        avisitn, trtpn = (glm_input.patterns(name) for name in numbers)
        avisit, short = (glm_input.texts(name) for name in texts)
        change = glm_input.patterns(self.config.c_var)
        groups: dict[tuple[Any, ...], list[int]] = {}
        for row in range(glm_input.rows):
            key = (avisitn[row], trtpn[row], avisit[row], short[row])
            groups.setdefault(key, []).append(change[row])
        return groups

    def stage3(self, label: str) -> bool | None:
        """Group membership and strata: ``_FREQ_`` per full BY group and the GLM input's key set."""
        sums = self.evidence.table("summary_sums")
        python_groups = self._python_groups(label)
        glm_input = self._glm_input(label)
        python = self._python_stratum(label)
        texts = _SUMMARY_BY[2:]
        if (
            sums is None
            or python_groups is None
            or glm_input is None
            or python is None
            or any(name.upper() not in sums.char for name in texts)
        ):
            return None
        avisit, short = (sums.texts(name) for name in texts)
        sas_counts = {}
        for row in self._sas_stratum_rows(sums, label):
            key = sums.keys[row]
            sas_counts[(key[2], key[3], avisit[row], short[row])] = _bits_float(
                sums.patterns("_FREQ_")[row]
            )
        python_counts = {key: float(len(values)) for key, values in python_groups.items()}
        if sas_counts != python_counts:
            return False
        return set(glm_input.keys) == set(self._python_keys(python))

    def operands(
        self, label: str, group: tuple[Any, ...]
    ) -> tuple[list[int], list[int]] | None:
        """The SUMMARY operands of one full BY group (a :meth:`_python_groups` key): SAS's and
        Python's non-missing CHG patterns, each sorted ascending."""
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
        """PROC SUMMARY inputs: each full BY group's operands are equal multisets of bit patterns.

        This shows input equality only; SAS's accumulation order is observed by no table and never
        inferred, and the sums and statistics are compared by :meth:`summary_outputs`. ``group``,
        the ``(AVISITN, TRTPN)`` patterns of a ``css_stats`` key, restricts the check to the BY
        groups that carry them, so a BY group with operands on one side only differs.
        """
        sas_groups = self._sas_groups(label)
        python_groups = self._python_groups(label)
        if sas_groups is None or python_groups is None:
            return None
        groups = sorted(set(sas_groups) | set(python_groups), key=_key_sort)
        if group is not None:
            groups = [key for key in groups if key[:2] == tuple(group)]
        for key in groups:
            pair = self.operands(label, key)
            if pair is None:
                return None
            if Counter(pair[0]) != Counter(pair[1]):
                return False
        return True

    def _python_stats_row(self, key: tuple[Any, ...]) -> int | None:
        """The position of the one Python ``css_stats`` row with a ``css_stats`` key, or None."""
        frame = self.frames.get("css_stats")
        if not isinstance(frame, pd.DataFrame) or any(
            column not in frame.columns for column in _SPEC_STATS.key
        ):
            return None
        if ("python_stats", None) not in self._cache:
            index: dict[tuple[Any, ...], list[int]] = {}
            columns = [frame[column] for column in _SPEC_STATS.key]
            for position, values in enumerate(zip(*columns, strict=True)):
                parts = []
                for column, value in zip(_SPEC_STATS.key, values, strict=True):
                    ok, part = _python_key_value(value, _python_kind(_SPEC_STATS, column))
                    parts.append(part if ok else None)
                index.setdefault(tuple(parts), []).append(position)
            self._cache[("python_stats", None)] = index
        positions = self._cache[("python_stats", None)].get(tuple(key), [])
        return positions[0] if len(positions) == 1 else None

    def summary_outputs(self, label: str, key: tuple[Any, ...]) -> tuple[str, ...] | None:
        """The stage-4 outputs of one ``css_stats`` key that differ from SAS's, bit for bit.

        Python's SUM, CSS and USS are formed from its own operands of the key's BY group as
        ``summary.proc_summary`` forms the statistics [python/wpct/wpct/summary.py:94-111]:
        ``np.mean`` sums the sorted non-missing values pairwise, ``np.std(ddof=1)`` sums their
        squared deviations from that SUM / N, and the USS sums their squares the same way; a group
        without operands has them missing, as SAS does. They are compared with ``summary_sums``
        ``sum``, ``css`` and ``uss``, and each Python ``css_stats`` statistic with SAS's. SAS's own
        accumulation order is never inferred. Returns the differing names (``SUM``, ``CSS`` and
        ``USS``, then the statistics), or None when the key's BY group, its ``summary_sums`` row
        or a ``css_stats`` row on either side is absent or not unique, or a column is absent.
        """
        sums = self.evidence.table("summary_sums")
        stats = self.evidence.table("css_stats")
        python_groups = self._python_groups(label)
        python_stats = self.frames.get("css_stats")
        if (
            sums is None
            or stats is None
            or python_groups is None
            or self.decoder is None
            or not isinstance(python_stats, pd.DataFrame)
            or any(name.upper() not in sums.num for name in _SUMMARY_SUMS)
            or any(
                name.upper() not in stats.num or name not in python_stats.columns
                for name in schemas.STATISTICS
            )
        ):
            return None
        group = _by_group(python_groups, key)
        sums_row = sums.index().get(key)
        stats_row = stats.index().get(key)
        python_row = self._python_stats_row(key)
        if group is None or sums_row is None or stats_row is None or python_row is None:
            return None
        values = np.sort(
            np.array([value for value in python_groups[group] if not math.isnan(value)])
        ).astype("float64")
        formed = dict.fromkeys(_SUMMARY_SUMS, math.nan)
        if values.size:
            total = np.add.reduce(values)
            deviation = values - total / values.size
            formed = {
                "sum": float(total),
                "css": float(np.add.reduce(deviation * deviation)),
                "uss": float(np.add.reduce(values * values)),
            }
        differing = [
            name.upper()
            for name in _SUMMARY_SUMS
            if not self._numeric_same(formed[name], sums.patterns(name)[sums_row])
        ]
        differing.extend(
            name
            for name in schemas.STATISTICS
            if not self._numeric_same(
                python_stats[name].iloc[python_row], stats.patterns(name)[stats_row]
            )
        )
        return tuple(differing)

    def css_in_domain(self, label: str, key: tuple[Any, ...]) -> bool | None:
        """Whether SAS's CSS of one ``css_stats`` key, the ``css`` of its ``summary_sums`` row,
        is a value PROC SUMMARY gives the BY group's SAS operands (:meth:`operands`).

        A sum of squared deviations is finite and never negative for a group with non-missing
        operands, and is SAS's missing value ``.`` for one without. Any other value (a negative
        CSS, a special missing code, or a missing CSS beside operands) lies outside that domain:
        False, and no arithmetic claim stands on it. None when the row, the BY group or the
        column is absent.
        """
        sums = self.evidence.table("summary_sums")
        sas_groups = self._sas_groups(label)
        if sums is None or sas_groups is None or self.decoder is None or "CSS" not in sums.num:
            return None
        row = sums.index().get(key)
        group = _by_group(sas_groups, key)
        pair = None if group is None else self.operands(label, group)
        if row is None or pair is None:
            return None
        pattern = sums.patterns("css")[row]
        state = classify(pattern, self.decoder)
        if not pair[0]:
            return state == _MISSING_DOT
        return state == _FINITE and _bits_float(pattern) >= 0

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

    def _python_estimates(self, label: str) -> pd.DataFrame | None:
        """The Python ``parameter_estimates`` rows of one stratum, or None when the table, a key
        column or ``ALIASED`` is absent."""
        frame = self.frames.get("parameter_estimates")
        if not isinstance(frame, pd.DataFrame) or any(
            column not in frame.columns for column in (*_PARAMETER_KEY, "ALIASED")
        ):
            return None
        paramcd, atptn = label.split("/")
        # A boolean array selects rows even when the frame has none (see _python_stratum).
        mask = np.array(
            [
                _trim(code) == paramcd and _number_text(float(point)) == atptn
                for code, point in zip(frame["PARAMCD"], frame["ATPTN"], strict=True)
            ],
            dtype=bool,
        )
        return frame[mask]

    def _sas_design(
        self, label: str
    ) -> tuple[tuple[str, ...], str, list[tuple[str, str]]] | None:
        """SAS's design for one stratum, built from the recorded texts and ``glm_classlevels``.

        Returns the MODEL variables (the response first), the CLASS variable and each design
        column's ``(EFFECT, LEVEL)`` in design order: the intercept, then each MODEL effect, the
        CLASS variable as one column per level in the order of its ClassLevels ``Values`` text,
        which PROC GLM writes in design order, the REF= level last (observed on SAS
        9.04.01M9P060525 with SAS/STAT 15.4). None when a text is not the pinned fit's or the
        stratum has no one ClassLevels row for the CLASS variable. ParameterEstimates rows never
        stand in for the CLASS order.
        """
        specs = self.evidence.glm_specs.get(label)
        levels = self.evidence.table("glm_classlevels")
        if specs is None or levels is None or not (levels.has("Class") and levels.has("Values")):
            return None
        parsed = _parse_glm_texts(specs["where"], specs["class"], specs["model"])
        if parsed is None:
            return None
        _where, class_variable, variables = parsed
        rows = [
            row
            for row in self._sas_stratum_rows(levels, label)
            if levels.texts("Class")[row].upper() == class_variable.upper()
        ]
        values = levels.texts("Values")[rows[0]].split() if len(rows) == 1 else []
        if not values or len(set(values)) != len(values):
            return None
        design = [sas_reference.split_parameter("Intercept")]
        for name in variables[1:]:
            if name.upper() == class_variable.upper():
                design.extend((name.upper(), value) for value in values)
            else:
                design.append((name.upper(), ""))
        return variables, class_variable, design

    @staticmethod
    def _design_values(
        key: tuple[str, str], variables: Sequence[str], rows: Sequence[Sequence[float]]
    ) -> list[float] | None:
        """One design column over ``rows`` (each holding the ``variables`` in order): ones for
        the intercept, a CLASS level's 0/1 indicator, or a covariate's values; None when the
        column names no MODEL variable or a level that reads as no number."""
        effect, level = key
        if key == sas_reference.split_parameter("Intercept"):
            return [1.0] * len(rows)
        position = next(
            (index for index, name in enumerate(variables) if name.upper() == effect), None
        )
        if position is None:
            return None
        if not level:
            return [row[position] for row in rows]
        try:
            value = float(level)
        except ValueError:
            return None
        return [1.0 if row[position] == value else 0.0 for row in rows]

    def _cross_products(
        self,
        label: str,
        variables: Sequence[str],
        design: Sequence[tuple[str, str]],
        python_design: Sequence[tuple[str, str]],
        python_rows: Sequence[Sequence[float]],
    ) -> bool | None:
        """Python's X'X against ``glm_xpx``, keyed by ``(EFFECT, LEVEL)``, bit for bit.

        Python's design (its columns ``python_design`` over its complete cases ``python_rows``,
        with the response as the last row and column) gives each cross product exactly, rounded
        once to float64, so no accumulation order is assumed. The XPX rows and columns bind by
        label (:func:`_bind_matrix`) to SAS's ``design`` and the response. A cell that differs is
        decisive when every float64 accumulation of that cross product is exact, its products
        and partial sums integer multiples of one power of two, at most 2**53 of them in
        magnitude; otherwise it may be SAS's rounding and leaves the check unestablished. SAS's
        XPX holds every design column, aliased ones included. Returns False on a decisive
        difference or a differing column set, None when the matrix does not bind or a difference
        is not decisive, True when every cell has the same bits.
        """
        xpx = self.evidence.table("glm_xpx")
        if xpx is None:
            return None
        binding, _problem = _bind_matrix(xpx, label, design, variables[0])
        if binding is None:
            return None
        if set(python_design) != set(binding.rows):
            return False
        response = (variables[0].upper(), "")
        columns: dict[tuple[str, str], list[float]] = {}
        for key in python_design:
            values = self._design_values(key, variables, python_rows)
            if values is None:
                return None
            columns[key] = values
        columns[response] = [row[0] for row in python_rows]
        sas_rows = {**binding.rows, response: binding.response_row}
        sas_columns = {**binding.columns, response: binding.response_column}
        keys = [*python_design, response]
        decided = True
        for first, left in enumerate(keys):
            for right in keys[first:]:
                products = [
                    Fraction(a) * Fraction(b)
                    for a, b in zip(columns[left], columns[right], strict=True)
                ]
                pattern = float_bits(float(sum(products, Fraction(0))))
                cells = (
                    xpx.num[sas_columns[right]][sas_rows[left]],
                    xpx.num[sas_columns[left]][sas_rows[right]],
                )
                if all(cell == pattern for cell in cells):
                    continue
                scale = max((product.denominator for product in products), default=1)
                if sum(abs(product) for product in products) * scale <= 2**53:
                    return False
                decided = False
        return True if decided else None

    def stage5(self, label: str) -> bool | None:
        """GLM input rows and complete cases, design and CLASS level order, X'X and aliasing.

        SAS's complete cases under the recorded WHERE text must be Python's, key by key and bit
        for bit; SAS's design, in the CLASS order of ``glm_classlevels`` (:meth:`_sas_design`),
        must be the order of Python's ParameterEstimates rows, which ``model.py`` emits in its
        design order with ``_class_levels``; Python's X'X must be ``glm_xpx``
        (:meth:`_cross_products`); and Python's ``ALIASED`` must be the established aliasing.
        False on any difference, None when the evidence cannot establish one of them.
        """
        if ("stage5", label) not in self._cache:
            self._cache[("stage5", label)] = self._stage5(label)
        return self._cache[("stage5", label)]

    def _stage5(self, label: str) -> bool | None:
        sas_rows = self._sas_model_rows(label)
        python_rows = self._python_model_rows(label)
        aliasing = self.evidence.aliasing.get(label)
        design = self._sas_design(label)
        python_frame = self._python_estimates(label)
        if (
            sas_rows is None
            or python_rows is None
            or aliasing is None
            or design is None
            or python_frame is None
        ):
            return None
        if sas_rows != python_rows:
            return False
        variables, _class_variable, sas_order = design
        python_order = [
            (_trim(effect), _trim(level))
            for effect, level in zip(python_frame["EFFECT"], python_frame["LEVEL"], strict=True)
        ]
        if sas_order != python_order:
            return False
        python_aliased = {
            (_trim(effect), _trim(level)): _aliased_flag(flag)
            for effect, level, flag in zip(
                python_frame["EFFECT"], python_frame["LEVEL"], python_frame["ALIASED"], strict=True
            )
        }
        if python_aliased != dict(aliasing):
            return False
        cases = [
            [_bits_float(pattern) for pattern in python_rows[key]]
            for key in sorted(python_rows, key=_key_sort)
        ]
        return self._cross_products(label, variables, sas_order, python_order, cases)

    def python_dfe(self, label: str) -> float | None:
        """Python's error DF as ``model.py`` forms it, ``DFE = NOBS - RANK``
        [python/wpct/wpct/model.py:182-184]: its complete cases less its non-aliased parameters.
        None when the frames cannot give them or an ``ALIASED`` value is no flag."""
        rows = self._python_model_rows(label)
        frame = self._python_estimates(label)
        if rows is None or frame is None or frame.empty:
            return None
        flags = [_aliased_flag(flag) for flag in frame["ALIASED"]]
        if None in flags:
            return None
        return float(len(rows) - flags.count(False))

    def stage6(self, label: str, cell: _Cell | _LogicCell) -> bool | None:
        """The stage-6 values a cell is computed from, Python's against SAS's, bit for bit.

        A standard error or t value is computed with the error DF (through MSE); a p-value, the
        PROBT of its parameter row or the merged ``pval`` of an endpoint ``css_stats`` row, from
        that TRTPN row's t value and the error DF (AAP 0.6.5, 6a p-value). Python's DFE is
        :meth:`python_dfe`, SAS's the Error DF of ``glm_overallanova``; an estimate, and a
        ``pval`` row the merge gives no p-value, depend on no other stage-6 value. None when a
        value or its parameter row cannot be read on either side.
        """
        needs = _STAGE6_INPUTS.get(cell.field, ())
        target: tuple[str, str] | None = None
        if cell.entry.table == "parameter_estimates" and len(cell.key) == len(_PARAMETER_KEY):
            target = (cell.key[2], cell.key[3])
        elif cell.field == "pval" and len(cell.key) == len(_SPEC_STATS.key):
            if cell.key[2] != float_bits(_GLM_FIT[0][1]):
                needs = ()
            target = (self.config.tn_var.upper(), _number_text(_bits_float(cell.key[3])))
        if "DFE" in needs:
            sas_dfe, python_dfe = self.error_df(label), self.python_dfe(label)
            if sas_dfe is None or python_dfe is None:
                return None
            if float_bits(sas_dfe) != float_bits(python_dfe):
                return False
        if "TVALUE" in needs:
            estimates = self.evidence.table("parameter_estimates")
            frame = self._python_estimates(label)
            sas_column = dict(
                zip(_ESTIMATES_ENTRY.fields, _ESTIMATES_ENTRY.sas_fields, strict=True)
            )
            sas_rows = None if estimates is None else _parameter_rows(estimates, label)
            if target is None or sas_rows is None or frame is None or "TVALUE" not in frame:
                return None
            positions = [
                position
                for position, (effect, level) in enumerate(
                    zip(frame["EFFECT"], frame["LEVEL"], strict=True)
                )
                if (_trim(effect), _trim(level)) == target
            ]
            if target not in sas_rows or len(positions) != 1 or not estimates.has(
                sas_column["TVALUE"]
            ):
                return None
            if not self._numeric_same(
                frame["TVALUE"].iloc[positions[0]],
                estimates.patterns(sas_column["TVALUE"])[sas_rows[target]],
            ):
                return False
        return True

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

    def merge_rows(
        self, label: str
    ) -> dict[tuple[int, int], tuple[bool | None, bool | None]] | None:
        """The merge relation at every merged ``css_stats`` row of a stratum, on SAS and on Python.

        The DATA steps at WPCT-F.07.02.sas:289-305 give each TRTPN parameter row the endpoint
        ``AVISITN``, its level as ``TRTPN`` and ``pval = Probt``, and MERGE BY ``AVISITN TRTPN``
        brings that p-value to the matching ``css_stats`` row and leaves every other row's
        ``pval`` missing. So every row of the stratum, not only the endpoint rows, has the value
        the merge gives it: the Probt (Python: PROBT) of the one TRTPN parameter row of its
        ``(AVISITN, TRTPN)``, or missing where none matches. The relation holds at a row when its
        ``pval`` is that value: the same bits on SAS (``.`` where none matches), the same bits or
        both NaN on Python. Two parameter rows of one level fail it at the row they target; a
        level that reads as no finite number targets no row, as ``input(..., best8.)`` reads it
        missing.

        Returns ``(AVISITN, TRTPN)`` patterns -> ``(SAS holds, Python holds)``, a side None where
        it has no such row or more than one; None when a table, a column or the decoder is
        absent, or the recorded WHERE text is not the pinned fit's.
        """
        if ("merge", label) not in self._cache:
            self._cache[("merge", label)] = self._merge_rows(label)
        return self._cache[("merge", label)]

    @staticmethod
    def _merge_level(level: str) -> int | None:
        """The ``TRTPN`` pattern a CLASS level reads as, or None when it is no finite number."""
        try:
            value = float(level)
        except ValueError:
            return None
        return float_bits(value) if math.isfinite(value) else None

    @staticmethod
    def _merge_keys(
        frame: pd.DataFrame, spec: schemas.ExportSpec, column: str, label: str
    ) -> Iterator[tuple[tuple[Any, ...], float]]:
        """Each Python row of the stratum whose key is valid, with its ``column`` as a float."""
        columns = (*spec.key, column)
        for values in zip(*(frame[name] for name in columns), strict=True):
            parts = []
            for name, value in zip(spec.key, values[:-1], strict=True):
                ok, part = _python_key_value(value, _python_kind(spec, name))
                parts.append(part if ok else None)
            key = tuple(parts)
            if None in key or _key_stratum(spec.key, key) != label:
                continue
            try:
                number = float(values[-1])
            except (TypeError, ValueError):
                number = math.nan
            yield key, number

    def _merge_rows(
        self, label: str
    ) -> dict[tuple[int, int], tuple[bool | None, bool | None]] | None:
        stats = self.evidence.table("css_stats")
        estimates = self.evidence.table("parameter_estimates")
        python_stats = self.frames.get("css_stats")
        python_pe = self.frames.get("parameter_estimates")
        specs = self.evidence.glm_specs.get(label)
        if (
            stats is None
            or estimates is None
            or specs is None
            or self.decoder is None
            or not stats.has("pval")
            or not estimates.has("Parameter")
            or not estimates.has("Probt")
            or not isinstance(python_stats, pd.DataFrame)
            or not isinstance(python_pe, pd.DataFrame)
            or any(column not in python_stats.columns for column in (*_SPEC_STATS.key, "pval"))
            or any(column not in python_pe.columns for column in (*_PARAMETER_KEY, "PROBT"))
        ):
            return None
        parsed = _parse_glm_texts(specs["where"], specs["class"], specs["model"])
        if parsed is None:
            return None
        sas_endpoint = float_bits(parsed[0][1])
        sas_targets: dict[tuple[int, int], list[int]] = {}
        for row in self._sas_stratum_rows(estimates, label):
            effect, level = sas_reference.split_parameter(estimates.texts("Parameter")[row])
            trtpn = self._merge_level(level)
            if effect == "TRTPN" and trtpn is not None:
                sas_targets.setdefault((sas_endpoint, trtpn), []).append(
                    estimates.patterns("Probt")[row]
                )
        sas_rows: dict[tuple[int, int], list[bool]] = {}
        for row in self._sas_stratum_rows(stats, label):
            group = (stats.keys[row][2], stats.keys[row][3])
            if None in group:
                continue
            pval = stats.patterns("pval")[row]
            target = sas_targets.get(group)
            sas_rows.setdefault(group, []).append(
                classify(pval, self.decoder) == _MISSING_DOT
                if target is None
                else len(target) == 1 and pval == target[0]
            )
        python_endpoint = float_bits(float(self.config.e_visn))
        python_targets: dict[tuple[int, int], list[float]] = {}
        for key, probt in self._merge_keys(python_pe, _SPEC_PE, "PROBT", label):
            trtpn = self._merge_level(key[3])
            if key[2] == "TRTPN" and trtpn is not None:
                python_targets.setdefault((python_endpoint, trtpn), []).append(probt)
        python_rows: dict[tuple[int, int], list[bool]] = {}
        for key, pval in self._merge_keys(python_stats, _SPEC_STATS, "pval", label):
            group = (key[2], key[3])
            values = python_targets.get(group)
            python_rows.setdefault(group, []).append(
                math.isnan(pval)
                if values is None
                else len(values) == 1
                and (
                    (math.isnan(pval) and math.isnan(values[0]))
                    or float_bits(pval) == float_bits(values[0])
                )
            )
        return {
            group: (
                sas_rows[group][0] if len(sas_rows.get(group, ())) == 1 else None,
                python_rows[group][0] if len(python_rows.get(group, ())) == 1 else None,
            )
            for group in set(sas_rows) | set(python_rows)
        }

    def merge_row(self, cell: _Cell | _LogicCell) -> tuple[bool, bool] | None:
        """The merge relation at a merged ``pval`` cell's row: ``(SAS holds, Python holds)``.

        None when the cell is not a ``css_stats`` ``pval`` cell, or when either side cannot
        establish the relation at its row (:meth:`merge_rows`).
        """
        if cell.field != "pval" or cell.entry.table != "css_stats" or len(cell.key) != 4:
            return None
        rows = self.merge_rows(cell.stratum)
        sides = None if rows is None else rows.get((cell.key[2], cell.key[3]))
        if sides is None or sides[0] is None or sides[1] is None:
            return None
        return sides[0], sides[1]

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
        if stage == 5:
            return self.stage5(label)
        if stage == 6:
            # Stage 6 computes on stage 5's inputs, and its own outputs feed the later fields.
            upstream = self.stage5(label)
            return upstream if upstream is not True else self.stage6(label, cell)
        if stage == 7:
            if cell.entry.table != "css_stats":
                return None
            return self.stage7(label, key[3])
        return None

    def reaches(self, stage: int, cell: _Cell) -> bool | None:
        """Whether a stage-``stage`` logic cause reaches one differing cell (row 9a).

        It does only when the cell's own inputs at that stage differ: at stage 7, the merge
        relation of the cell's row holds on one side and not the other (:meth:`merge_row`); at
        any other stage, :meth:`identical` is False for the cell, its BY group at stage 4 and its
        stratum elsewhere. A stage after the one that produces the cell's field never reaches
        it. None means the admitted evidence cannot establish it.
        """
        if stage > _FIELD_STAGE[cell.field]:
            return False
        if stage == 7:
            relation = self.merge_row(cell)
            return None if relation is None else relation[0] != relation[1]
        identical = self.identical(stage, cell)
        return None if identical is None else not identical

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
        """Whether the 6a recomputation from SAS's own values reproduces SAS's bits.

        The standard deviation is None when SAS's CSS is negative, outside the square root's
        domain. Quantiles and the extremes are taken from the SAS operands of the cell's full BY
        group (:data:`_SUMMARY_BY`). The GLM estimate, SE and t come from :meth:`refit`, None when
        its diagnostics do not reproduce SAS's. A PROBT is recomputed only once Python's t and DFE
        have SAS's bits (:meth:`stage6`), and is None otherwise.
        """
        field_name, key = cell.field, cell.key
        result: float | None = None
        if cell.entry.table == "css_stats":
            n = self._sas_number("css_stats", "n", key)
            if field_name == "mean":
                total = self._sas_number("summary_sums", "sum", key)
                result = None if total is None or not n else total / n
            elif field_name == "std":
                css = self._sas_number("summary_sums", "css", key)
                # A sum of squared deviations is never negative: outside that domain
                # sqrt(CSS / (N - 1)) is no float64, so 6a cannot reproduce SAS from it.
                result = (
                    None
                    if css is None or css < 0 or n is None or n < 2
                    else math.sqrt(css / (n - 1))
                )
            elif field_name in ("median", "q1", "q3", "datamin", "datamax"):
                sas_groups = self._sas_groups(cell.stratum)
                group = None if sas_groups is None else _by_group(sas_groups, key)
                pair = None if group is None else self.operands(cell.stratum, group)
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
                # SAS's own merge relation at the cell's row: its pval has the bits of the Probt
                # the merge gives that row (:meth:`merge_rows`).
                rows = self.merge_rows(cell.stratum)
                sides = None if rows is None else rows.get((key[2], key[3]))
                return None if sides is None else sides[0]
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
            # First, Python's t and DFE must have SAS's bits; where they differ, the difference
            # arises upstream at stage 6 and is never read as distribution arithmetic.
            if self.stage6(cell.stratum, cell) is not True:
                return None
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
        """The 6a refit: SAS's complete cases in SAS's record order, SAS's design in the CLASS
        order of ``glm_classlevels`` (:meth:`_sas_design`) less the established aliased columns,
        and Python's least squares in float64. It stands for SAS's fit only when its diagnostics
        reproduce SAS's (:meth:`_corroborated`); otherwise, or when the established aliasing does
        not cover exactly the design, it gives None, and no inferred column drop is used."""
        rows = self._sas_model_rows(label)
        aliasing = self.evidence.aliasing.get(label)
        design = self._sas_design(label)
        glm_input = self._glm_input(label)
        if not rows or aliasing is None or design is None or glm_input is None:
            return None
        variables, _class_variable, order = design
        if set(order) != set(aliasing):
            return None
        sequence = glm_input.patterns("_WPCT_SEQ") if glm_input.has("_WPCT_SEQ") else None
        keys = (
            sorted(rows, key=lambda key: _bits_float(sequence[glm_input.index()[key]]))
            if sequence
            else sorted(rows, key=_key_sort)
        )
        cases = [[_bits_float(pattern) for pattern in rows[key]] for key in keys]
        response = np.array([case[0] for case in cases], dtype="float64")
        columns: dict[tuple[str, str], np.ndarray] = {}
        for key in order:
            if aliasing[key]:
                continue
            values = self._design_values(key, variables, cases)
            if values is None:
                return None
            columns[key] = np.array(values, dtype="float64")
        dfe = len(cases) - len(columns)
        if not columns or dfe <= 0:
            return None
        import statsmodels.api as sm

        fit = sm.OLS(response, np.column_stack(list(columns.values()))).fit()
        if not self._corroborated(label, response, columns, variables, float(fit.ssr), dfe):
            return None
        params = np.asarray(fit.params, dtype="float64")
        errors = np.asarray(fit.bse, dtype="float64")
        tvalues = np.asarray(fit.tvalues, dtype="float64")
        return {
            key: (float(params[i]), float(errors[i]), float(tvalues[i]))
            for i, key in enumerate(columns)
        }

    def _corroborated(
        self,
        label: str,
        response: np.ndarray,
        columns: Mapping[tuple[str, str], np.ndarray],
        variables: Sequence[str],
        ssr: float,
        dfe: int,
    ) -> bool:
        """Whether the refit's diagnostics have SAS's bits (AAP 0.6.5, 6a GLM row).

        The refit's DFE (its cases less its columns), residual sum of squares and MSE (that sum
        over DFE) must be the DF, SS and MS of the Error row of ``glm_overallanova``, its RootMSE
        (the square root of MSE) the RootMSE of ``glm_fitstatistics``, and each
        ``glm_modelanova`` SS the refit's reduction in the residual sum of squares: Type I adds
        the effect after the intercept and the MODEL effects before it, Type III after every
        other effect, as for this main-effects MODEL. Every reduced fit is Python's least squares
        on the refit's columns.
        """
        import statsmodels.api as sm

        anova = self.evidence.table("glm_overallanova")
        statistics = self.evidence.table("glm_fitstatistics")
        effects_table = self.evidence.table("glm_modelanova")
        if anova is None or statistics is None or effects_table is None:
            return False
        if not all(anova.has(name) for name in ("Source", "DF", "SS", "MS")):
            return False
        errors = [
            row
            for row in self._sas_stratum_rows(anova, label)
            if anova.texts("Source")[row].upper() == "ERROR"
        ]
        mse = ssr / dfe
        if len(errors) != 1 or (
            anova.patterns("DF")[errors[0]],
            anova.patterns("SS")[errors[0]],
            anova.patterns("MS")[errors[0]],
        ) != (float_bits(float(dfe)), float_bits(ssr), float_bits(mse)):
            return False
        fits = self._sas_stratum_rows(statistics, label)
        if (
            len(fits) != 1
            or not statistics.has("RootMSE")
            or statistics.patterns("RootMSE")[fits[0]] != float_bits(math.sqrt(mse))
        ):
            return False
        if not all(effects_table.has(name) for name in ("HypothesisType", "Source", "SS")):
            return False
        effects = [name.upper() for name in variables[1:]]
        residuals: dict[frozenset[str], float] = {frozenset(effects): ssr}

        def residual(kept: frozenset[str]) -> float:
            if kept not in residuals:
                design = [
                    values
                    for (effect, _level), values in columns.items()
                    if effect not in effects or effect in kept
                ]
                residuals[kept] = (
                    float(sm.OLS(response, np.column_stack(design)).fit().ssr)
                    if design
                    else float(np.dot(response, response))
                )
            return residuals[kept]

        hypotheses = self._sas_stratum_rows(effects_table, label)
        if not hypotheses:
            return False
        for row in hypotheses:
            kind = effects_table.patterns("HypothesisType")[row]
            source = effects_table.texts("Source")[row].upper()
            if source not in effects:
                return False
            others = frozenset(effects) - {source}
            if kind == float_bits(1.0):
                before = frozenset(effects[: effects.index(source)])
                reduction = residual(before) - residual(before | {source})
            elif kind == float_bits(3.0):
                reduction = residual(others) - ssr
            else:
                return False
            if effects_table.patterns("SS")[row] != float_bits(reduction):
                return False
        return True


# --- Evidence records, row 9a and the verdict (AAP 0.6.4) -----------------------------------------


def _cell_identity(quantity_id: str, field_name: str, key: tuple[Any, ...]) -> tuple[Any, ...]:
    return (quantity_id, field_name, key)


def _record_key(entry: CoverageEntry, value: object) -> tuple[Any, ...] | None:
    """The normalized cell key of a record's ``key`` object, or None when it is malformed.

    A numeric key part must be an integer that a float64 holds exactly, as every numeric key is;
    a JSON integer beyond float64 range, a non-finite or fractional number, or an integer a
    float64 would round names no cell, so it makes the key malformed instead of raising.
    """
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
            try:
                number = float(item)
            except OverflowError:
                return None
            if not math.isfinite(number) or not number.is_integer() or number != item:
                return None
            parts.append(float_bits(number))
    return tuple(parts)


def _record_identity(record: object) -> tuple[Any, ...] | None:
    """The cell a record claims, from its ``quantity_id``, ``field`` and ``key`` alone, or None.

    The other keys are not consulted, so a record that breaks the schema elsewhere still claims
    the cell it names, and a second record for that cell makes both invalid.
    """
    if not isinstance(record, dict) or not {"quantity_id", "field", "key"} <= set(record):
        return None
    quantity_id, field_name = record["quantity_id"], record["field"]
    entry = _ENTRY_BY_ID.get(quantity_id) if isinstance(quantity_id, str) else None
    if entry is None or not isinstance(field_name, str) or field_name not in entry.fields:
        return None
    key = _record_key(entry, record["key"])
    return None if key is None else _cell_identity(entry.quantity_id, field_name, key)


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
    evidence: AdmittedEvidence, outcome: _ComparisonOutcome, inputs: _StageInputs
) -> tuple[set[tuple[Any, ...]], dict[tuple[Any, ...], str], list[Reason]]:
    """Validate the evidence records against the comparison's differing cells.

    A record is residue evidence only for the stage that produces its cell's difference: a
    ``recompute_6a`` record must name the stage that produces the quantity, whose 6a recomputation
    is repeated, with the follow-up that reads a matched mean or standard deviation only where
    Python's SUM or CSS differs from SAS's (:func:`_summary_follow_up`, as :func:`_locate_6a`
    reads it), and whose inputs must agree; a ``walk_6b`` record must name the stage where the
    6b walk, repeated here, ends, and the walk must find every stage's inputs in agreement. Two
    records naming one cell make both invalid, even when one of them breaks the schema elsewhere.
    A record naming a cell that is no finite numeric difference is ignored with a warning, which
    tells a cell that does not differ from one that differs other than numerically (rows 7 to 9).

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
    by_cell = {
        _cell_identity(cell.entry.quantity_id, cell.field, cell.key): cell
        for cell in outcome.cells
    }
    claimed: dict[tuple[Any, ...], list[tuple[dict[str, Any], str | None]]] = {}
    malformed: Counter[str] = Counter()
    for record in records:
        problem = _record_problem(record)
        if problem is not None:
            malformed[problem] += 1
        # Every record that names a cell claims it, malformed or not, so that a second record for
        # the same cell makes both invalid.
        identity = _record_identity(record)
        if identity is not None:
            claimed.setdefault(identity, []).append((record, problem))
    for problem, count in sorted(malformed.items()):
        records_text = count_phrase(
            count, "evidence record is invalid", "evidence records are invalid"
        )
        reasons.append(_warning(f"{records_text}: {problem}"))
    # A cell that differs other than numerically (rows 7 to 9) has no ULP distance, so no record
    # makes it residue: a count, code, flag, missingness or finiteness difference at the cell
    # itself, a missing, extra or duplicated key at its key, or a Python table or column its
    # quantity lacks, which leaves the quantity not evaluated. A record naming one is ignored
    # under its own warning; only a record for a cell that does not differ is told so.
    discrete = {
        _cell_identity(cell.entry.quantity_id, cell.field, cell.key) for cell in outcome.logic_cells
    }
    unevaluated = {quantity.quantity_id for quantity in outcome.quantities if not quantity.evaluated}

    def differs_otherwise(identity: tuple[Any, ...]) -> bool:
        quantity_id, _field_name, key = identity
        entry = _ENTRY_BY_ID[quantity_id]
        return (
            identity in discrete
            or (entry.table, entry.key, key) in outcome.key_differences
            or quantity_id in unevaluated
        )

    ignored = Counter(
        differs_otherwise(identity)
        for identity, items in claimed.items()
        if identity not in by_cell
        for _record, problem in items
        if problem is None
    )
    if ignored[False]:
        records_text = count_phrase(
            ignored[False],
            "evidence record names a cell that does not differ and is ignored",
            "evidence records name cells that do not differ and are ignored",
        )
        reasons.append(_warning(records_text))
    if ignored[True]:
        records_text = count_phrase(
            ignored[True],
            "evidence record names a cell that differs other than numerically (in keys or "
            "columns, counts, codes, flags, missingness or finiteness: rows 7 to 9), which no "
            "record can make residue, and is ignored",
            "evidence records name cells that differ other than numerically (in keys or "
            "columns, counts, codes, flags, missingness or finiteness: rows 7 to 9), which no "
            "record can make residue, and are ignored",
        )
        reasons.append(_warning(records_text))
    for identity, items in claimed.items():
        cell = by_cell.get(identity)
        if cell is None:
            continue
        if len(items) > 1:
            failed[identity] = "two records name the same cell, so both are invalid"
            continue
        record, problem = items[0]
        if problem is not None:
            # The rule it fails is reported above; its cell is left without a valid record.
            continue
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
        if record["method"] == "recompute_6a":
            # 6a recomputes the arithmetic of the stage that produces the quantity, so the record
            # is bound to that stage: an earlier stage's agreement never vouches for its inputs.
            if stage != quantity_stage:
                failed[identity] = (
                    "a recompute_6a record names a stage before the one that produces the quantity"
                )
                continue
            if inputs.recompute(cell) is not True:
                failed[identity] = (
                    "the 6a recomputation from SAS's own values does not reproduce SAS"
                )
                continue
            if cell.field == "pval":
                # The merge copies a p-value: 6a's SAS relation is checked above, and Python's
                # merged pval must equal its own PROBT too, or the merge itself differs.
                relation = inputs.merge_row(cell)
                if relation is None:
                    failed[identity] = (
                        "the merge relations cannot be established from the admitted evidence"
                    )
                    continue
                if not relation[1]:
                    failed[identity] = (
                        "Python's merged pval is not the PROBT the merge gives its row, so the "
                        "difference is in the merge and is not residue"
                    )
                    continue
            # A matched mean or standard deviation is read only once Python's SUM or CSS is
            # compared with SAS's, the same rule by which 6a locates a cause (_locate_6a).
            follow_up = _summary_follow_up(inputs, cell)
            if follow_up is not None and follow_up[1] is None:
                failed[identity] = (
                    f"the 6a follow-up, Python's {follow_up[0]} against SAS's, cannot be "
                    "established from the admitted evidence"
                )
                continue
            if follow_up is not None and not follow_up[1]:
                failed[identity] = (
                    f"Python's {follow_up[0]} equals SAS's, so the 6a match does not place the "
                    f"difference in the {follow_up[0]}; the cell is left to the 6b walk"
                )
                continue
            identical = inputs.identical(stage, cell)
        else:
            # A walk_6b record is bound to the stage the walk names, so the walk is repeated
            # here: the first stage whose inputs differ, or the producing stage when all agree.
            walked, outcome, _cause = _walk_cell(inputs, cell, quantity_stage)
            if outcome == "gap":
                failed[identity] = (
                    f"the repeated 6b walk cannot establish stage {walked} from the admitted "
                    "evidence"
                )
                continue
            if walked != stage:
                failed[identity] = (
                    f"it names stage {stage}, but the repeated 6b walk ends at stage {walked}"
                )
                continue
            identical = outcome != "logic"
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
    logic_cells: Sequence[_LogicCell] = (),
) -> tuple[dict[tuple[Any, ...], int], list[Reason]]:
    """The differing cells a verified logic finding classifies, by identity to its stage, and the
    reasons for the findings that classify none.

    A ``logic`` row counts only when its revision is the one under test, its quantity and stratum
    differ now, and this module reproduces the stage-input difference itself; a stage-6 claim is
    never verifiable, because stage 6's inputs are stage 5's. A verified cause classifies only the
    differing cells it reaches (:meth:`_StageInputs.reaches`), so every other differing cell of
    its quantity and stratum still needs its own evidence; a cell two causes reach takes the
    earlier stage. A finding whose quantity and stratum have no differing cell is stale: it is
    reported as a warning and fails no cell. One whose quantity and stratum differ only in counts,
    codes, flags, missingness or keys (``logic_cells``) classifies no numeric cell, and those
    differences stand under rows 7 to 9.
    """
    scoped: dict[tuple[str, str], list[_Cell]] = {}
    for cell in cells:
        scoped.setdefault((cell.entry.quantity_id, cell.stratum), []).append(cell)
    discrete = {(cell.entry.quantity_id, cell.stratum) for cell in logic_cells}
    verified: dict[tuple[Any, ...], int] = {}
    reasons: list[Reason] = []
    for finding in evidence.findings:
        if finding.outcome != "logic":
            continue
        label = f"{finding.paramcd}/{finding.atptn}"
        scope = (finding.quantity_id, label)
        where = (
            f"{_ENTRY_BY_ID[finding.quantity_id].report_id}: {label}: the stage-{finding.stage} "
            "logic finding"
        )
        differing = scoped.get(scope, [])
        if not differing:
            if scope not in discrete:
                reasons.append(
                    _warning(
                        f"{where} is stale and is ignored: its quantity and stratum have no "
                        "differing cell in this comparison"
                    )
                )
            continue
        gap = None
        reached: list[_Cell] = []
        if finding.revision != revision:
            gap = "it was recorded at another revision than the one under test"
        elif finding.stage == 6:
            gap = "a stage-6 logic claim cannot be verified, since stage 6's inputs are stage 5's"
        else:
            results = [inputs.reaches(finding.stage, cell) for cell in differing]
            reached = [cell for cell, result in zip(differing, results, strict=True) if result]
            if not reached:
                if all(finding.stage > _FIELD_STAGE[cell.field] for cell in differing):
                    gap = "its stage comes after the one that produces the quantity"
                elif None in results:
                    gap = "the admitted intermediates cannot establish the stage inputs"
                elif finding.stage == 7:
                    gap = (
                        "the merge relation holds or fails alike on both sides at every "
                        "differing cell, so no logic cause is reproduced"
                    )
                else:
                    gap = "the stage inputs are bit-identical, so no logic cause is reproduced"
        if gap is not None:
            reasons.append(row_reason("10", f"{where} is not verified: {gap}"))
            continue
        for cell in reached:
            identity = _cell_identity(cell.entry.quantity_id, cell.field, cell.key)
            verified[identity] = min(verified.get(identity, finding.stage), finding.stage)
    return verified, reasons


def _classify_cells(
    evidence: AdmittedEvidence,
    outcome: _ComparisonOutcome,
    frames: Mapping[str, pd.DataFrame],
) -> tuple[list[Reason], int]:
    """Rows 9a and 10 for every differing finite numeric cell; return the accepted-residue count.

    Each cell is classified on its own: row 9a only when a verified logic cause reaches it,
    accepted residue only under its own valid record, and row 10 otherwise. The comparison's
    count, code, flag, missingness and key differences (``outcome.logic_cells``) keep a logic
    finding on them from being taken as stale, and, with its other key differences and the
    quantities it could not evaluate, tell an evidence record naming one of them from a record
    for a cell that does not differ.
    """
    cells = outcome.cells
    inputs = _StageInputs(evidence, frames)
    revision = _head_commit()
    verified, reasons = _verified_logic(evidence, cells, inputs, revision, outcome.logic_cells)
    accepted, failed, warnings = _evaluate_records(evidence, outcome, inputs)
    reasons.extend(warnings)
    # Each count is keyed by its phrase after "cells" and, last, the phrase after "cell" for a
    # count of one, so the reasons sort by the plural phrase.
    counts: Counter[tuple[str, str, str, str, str, str]] = Counter()
    residue = 0
    for cell in cells:
        identity = _cell_identity(cell.entry.quantity_id, cell.field, cell.key)
        if identity in verified:
            stage = verified[identity]
            cause = f"a verified stage-{stage} logic cause ({STAGES[stage]})"
            counts[
                (
                    "9a",
                    cell.entry.report_id,
                    cell.stratum,
                    cell.field,
                    f"differ with {cause}",
                    f"differs with {cause}",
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
                    f"differs by more than {RESIDUE_THRESHOLD_ULPS} ULPs",
                )
            ] += 1
        elif identity in failed:
            counts[
                (
                    "10",
                    cell.entry.report_id,
                    cell.stratum,
                    cell.field,
                    f"differ and their evidence records are invalid: {failed[identity]}",
                    f"differs and its evidence record is invalid: {failed[identity]}",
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
                    "differs with no valid evidence record",
                )
            ] += 1
    for (row, report_id, stratum, field_name, plural, singular), count in sorted(counts.items()):
        cells_text = count_phrase(count, f"cell {singular}", f"cells {plural}")
        reasons.append(row_reason(row, f"{report_id}: {stratum}: {field_name}: {cells_text}"))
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


def _python_subjects(frames: Mapping[str, pd.DataFrame] | None) -> frozenset[str]:
    """The subject values of the in-memory Python outcome, which ``qualify`` holds before it opens
    any reference file (AAP 0.4.2): every ``STUDYID`` and ``USUBJID`` text value, trailing blanks
    removed (:func:`_trim`) and empty ones dropped, of its ``css_anadata`` frame and of any
    ``glm_input`` frame it carries; none when the run produced no frames."""
    values: set[str] = set()
    for name, frame in (frames or {}).items():
        if name != "css_anadata" and not str(name).startswith("glm_input"):
            continue
        if not isinstance(frame, pd.DataFrame):
            continue
        for position, column in enumerate(frame.columns):
            if str(column).upper() not in ("STUDYID", "USUBJID"):
                continue
            texts = (_trim(cell) for cell in frame.iloc[:, position].tolist() if isinstance(cell, str))
            values.update(text for text in texts if text)
    return frozenset(values)


def _not_evaluated(
    reason: str, cardinality: Cardinality | None, *, subject_reason: str | None = None
) -> tuple[QuantityResult, ...]:
    """Every coverage-map entry, not evaluated with ``reason``; the subject-level entries #1 and
    #2 carry ``subject_reason`` instead when it is given, the reason their evidence was not read."""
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
        why = subject_reason if entry.subject and subject_reason is not None else reason
        results.append(QuantityResult(entry.quantity_id, entry.report_id, False, why, expected))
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

    ``python_tables`` is the in-memory production outcome (:func:`run_python`): a mapping of the
    three frames, a ``PythonRunFailure``, or an ``AnalysisHalted``, which becomes a failure of
    kind ``halted``. A failure is row 6, and with no frames no comparison runs, even on admitted
    references. The outcome's ``STUDYID`` and ``USUBJID`` values (:func:`_python_subjects`) are
    protected from the start, whether or not a store is read.

    ``evidence`` is an explicit ``recomputation_evidence.json``, which must hold the same bytes as
    the file the evidence index binds and the manifest's ``evidence`` entry names, or row 3
    stands. ``None`` uses that bound file. The default ``DIR/recomputation_evidence.json`` is
    looked for only when the manifest has no ``evidence`` entry and no index row binds a file,
    and then, as any evidence file without that entry, it is ignored with a warning because
    nothing authenticates it.

    ``run_record`` is passed in report mode only: a gate or close-out decision ``blocked`` decides
    row 0, and ``--references`` is then never opened. The reasons and the criteria take the
    record's text as :func:`validate_run_record` returns it, every string redacted, whether the
    caller read it with :func:`read_run_record` or built it as ``RunRecord(data)``. A record that
    validation refuses, for its schema, a string's length, a secret value or a subject value of
    the Python outcome, is never read: row 0, admission and the criteria run as with no record.
    One holding a subject value only of a store admission read is found once that store is read,
    and the result is then the run's without the record. Either way ``run_record_problem`` says
    why, and neither :func:`main` nor :func:`write_qualification_report` writes anything from it.

    Full admission (:func:`admit_references`, ``scope="full"``) first binds the manifest to the
    digest delivered in :data:`TRUSTED_MANIFEST_ENV`, never to the folder's own hashes or its
    commit; without that digest, or on a mismatch, row 3 stands and no listed file is read.
    Admission rows 0-5 are evaluated first and every admission reason is
    reported; row 6 always; when admission passes every comparison of rows 7-13 runs and every
    reason is reported, and when it fails the comparisons are not run and each quantity says why.
    Unestablished aliasing, or aliasing evidence that was not admitted, alone
    (:attr:`Admission.comparable`) withholds only the affected strata's ``ALIASED`` comparison:
    the others run beside its reasons. The first of rows 0 to 10, row 9a among them, that a reason
    matches decides, and additions to the request's rows can only lower a verdict. Only with no
    such reason do the success rows decide, with no reason of their own: row 11 when a numeric
    cell differs and every differing cell is accepted residue, else row 12 when the admitted
    bridge is a mismatch, else row 13.

    Raises:
        TypeError: ``python_tables`` is none of the three supported outcomes.
        OSError: A sealed memory file for a native file or a bridge text cannot be made, the
            platform having none included (:func:`sealed_memory_file`).
        RuntimeError: A native reader failed otherwise than by refusing the bytes, a tool failure
            named by the file's binding, never by unvalidated text.
    """
    paths = RepoPaths.checkout() if paths is None else paths
    frames, failure = _normalize_outcome(python_tables)
    # The subject values the run holds in memory are protected from the start, on every path and
    # whether or not a store is read: in admission's output and in the run record (AAP 0.8.3).
    subjects = _python_subjects(frames)
    reasons: list[Reason] = []
    if failure is not None:
        # A failure a caller built is redacted as run_python's own message is.
        reasons.append(
            row_reason(
                "6",
                f"the Python run {'halted' if failure.kind == 'halted' else 'raised an error'}: "
                f"{_environment_redact(failure.message, paths)}",
            )
        )
    # The record is checked as given, before row 0, against the secrets and the subject values
    # known now, the Python outcome's, and its strings reach the reasons and the criteria as
    # validation returns them, redacted, whether or not the caller read it with read_run_record
    # (AAP 0.5.8, 0.8.3). A record validation refuses is never read: row 0, admission and the
    # criteria run as with no record, run_record_problem names why, and neither main nor the
    # report writer writes anything from it.
    given = run_record
    if given is not None:
        refused = _run_record_problem(given, ProtectedValues.of(_secret_values(), subjects))
        run_record = None if refused is not None else _redacted_record(given)
    if run_record is not None:
        blocked = _blocked_by_record(run_record)
        if blocked is not None:
            reasons.insert(0, row_reason("0", blocked))
            quantities = _not_evaluated(
                "the run record decided BLOCKED; no capture evidence was opened",
                _pinned_or_none(paths),
            )
            result = _result(
                reasons,
                quantities,
                None,
                "none admitted",
                0,
                0,
                run_record,
                failure,
                subjects=subjects,
            )
            # Row 0 opens no reference, yet its record meets the same check as on every other
            # path, against the secrets and the Python outcome's subject values.
            return dataclasses.replace(
                result, run_record_problem=_run_record_problem(given, result.protected)
            )
    admitter = _Admitter(
        references_dir,
        external_evidence,
        scope="full",
        evidence_path=evidence,
        run_record=run_record,
        paths=paths,
    )
    admitter.protect_subjects(subjects)
    admission = admitter.run()
    reasons[0:0] = admission.reasons
    cardinality = (
        admission.evidence.cardinality if admission.evidence is not None else _pinned_or_none(paths)
    )
    if not admission.comparable or admission.evidence is None:
        quantities = _not_evaluated(
            "the references were not admitted", cardinality, subject_reason=admission.store_reason
        )
        result = _result(
            reasons,
            quantities,
            admission,
            "none admitted",
            0,
            0,
            run_record,
            failure,
            subjects=subjects,
        )
    elif frames is None:
        quantities = _not_evaluated("the Python run produced no datasets", cardinality)
        result = _result(
            reasons,
            quantities,
            admission,
            str(references_dir),
            0,
            0,
            run_record,
            failure,
            subjects=subjects,
        )
    else:
        outcome = _Comparator(admission.evidence, frames).run()
        reasons.extend(outcome.reasons)
        cell_reasons, residue = _classify_cells(admission.evidence, outcome, frames)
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
            subjects=subjects,
        )
    # The record is held to the protections the result carries, the check the report writer
    # makes of the record it writes (_record_refusal): the secrets, the Python outcome's subject
    # values and those of a store that was read.
    record_problem = None if given is None else _run_record_problem(given, result.protected)
    if record_problem is not None and run_record is not None:
        # The record holds a subject value only of a store admission read, found once it was
        # read: the record may not stand behind the result, which is the run's without it.
        result = run_qualification(
            references_dir,
            python_tables,
            evidence,
            external_evidence=external_evidence,
            paths=paths,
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
    *,
    subjects: frozenset[str] = frozenset(),
) -> QualificationResult:
    # The bridge, the references path and the loader CSVs stand only for evidence the comparisons
    # ran on (AAP 0.6.4): a bridge recomputed from a log and listing of references that were not
    # admitted is unavailable. Unestablished aliasing, or aliasing evidence that was not admitted,
    # alone keeps them: the log, the listing and the compared tables were admitted.
    compared = admission if admission is not None and admission.comparable else None
    unestablished = compared.unestablished_aliasing if compared is not None else ()
    aliasing_evidence = compared.aliasing_evidence if compared is not None else ()
    bridge = compared.bridge if compared is not None else None
    row = _decide(reasons, differing_cells, residue, bridge)
    verdict, exit_code, _kind = _ROW_VERDICTS[row]
    evidence = admission.evidence if admission is not None else None
    # ``subjects`` are the Python outcome's subject values, protected whether or not a store was
    # read; the admitted evidence adds the store's.
    protected = ProtectedValues.of(
        _secret_values(), {*subjects, *(evidence.subject_values if evidence is not None else ())}
    )
    result = QualificationResult(
        verdict=verdict,
        exit_code=exit_code,
        row=row,
        reasons=tuple(reasons),
        quantities=quantities,
        totals=_totals(quantities),
        release=admission.release if admission is not None else None,
        bridge=bridge,
        references_label=_shown_references(references_label, protected)
        if _admitted_apart_from_aliasing(reasons, unestablished, aliasing_evidence)
        else "none admitted",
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
        warnings_classified=admission is not None and admission.warnings is not None,
        findings=evidence.findings if evidence is not None else (),
        capture_revision=admission.capture_revision if admission is not None else None,
        python_failure=failure,
        loader_csvs=evidence.loader_csvs if evidence is not None and compared is not None else None,
        protected=protected,
        unestablished_aliasing=unestablished,
        aliasing_evidence_reasons=aliasing_evidence,
    )
    return dataclasses.replace(result, criteria=_criteria(result, run_record, admission))


# --- Success criteria (AAP 0.7.1) -----------------------------------------------------------------

_MET, _NOT_MET, _NOT_RECORDED = "met", "not met", "not recorded"
_COMPUTED, _RECORDED = "computed", "recorded"
_EXPORT_MODULE = "tests/test_sas_exports.py"
_EXPORT_CASE = f"{_EXPORT_MODULE}::test_d01_02_05_to_09_sas_export_equivalence["
#: Each program's export cases by the parameter IDs ``tests/test_sas_exports.py`` gives them. Of
#: the 07.02 cases, the loader CSVs run in the aggregate pass and the others are the external
#: subject case (AAP 0.4.4).
_EXPORT_FILES = {
    program: tuple(
        name
        for name in schemas.SAS_EXPORT_FILES
        if schemas.sas_export_spec(name).program_id == program
    )
    for program in (PROGRAM, schemas.PROGRAM_07_07)
}
_SUBJECT_EXPORT_FILES = tuple(
    name for name in _EXPORT_FILES[PROGRAM] if name not in LOADER_CSV_NAMES
)
#: Each export pass's test selection, as its ``python -m pytest`` command names it from
#: ``python/wpct/``, and whether its summary must list every outcome as ``-rA`` does (AAP 0.4.4):
#: the whole export module for the aggregate pass, the subject case's own node alone for the
#: subject pass.
_PASS_SELECTIONS = {
    "aggregate pass": ((_EXPORT_MODULE,), True),
    "subject pass": (tuple(f"{_EXPORT_CASE}{name}]" for name in _SUBJECT_EXPORT_FILES), False),
}
#: The options an export pass may add, none of which selects, deselects or repeats a test.
_PASS_ADDED = "only -p no:cacheprovider, -q, -v, -r<chars> and --basetemp may be added"
_PYTEST_REPORT = re.compile(r"-r([aAfFEsSxXpPwN]+)")
_PYTHON = re.compile(r"(?:.*/)?python(?:\d+(?:\.\d+)?)?")
_GIT = re.compile(r"(?:.*/)?git")


def _pytest_selection(argv: Sequence[str]) -> tuple[list[str], str] | None:
    """The test selection of a recorded ``python -m pytest`` command and the ``-r`` characters in
    force, or None when it is no interpreter running pytest or it adds an option outside the
    export passes' allow-list. pytest keeps the last ``-r`` it is given."""
    if len(argv) < 3 or not _PYTHON.fullmatch(argv[0]) or list(argv[1:3]) != ["-m", "pytest"]:
        return None
    selection: list[str] = []
    report = ""
    arguments = iter(argv[3:])
    for argument in arguments:
        if argument in ("-q", "-v"):
            continue
        if (match := _PYTEST_REPORT.fullmatch(argument)) is not None:
            report = match.group(1)
        elif argument == "-p":
            if next(arguments, None) != "no:cacheprovider":
                return None
        elif argument == "--basetemp":
            value = next(arguments, None)
            if not value or value.startswith("-"):
                return None
        elif argument.startswith("--basetemp="):
            if argument == "--basetemp=":
                return None
        elif argument.startswith("-"):
            return None
        else:
            selection.append(argument)
    return selection, report


def _reports_all(chars: str) -> bool:
    """Whether pytest's ``-r`` characters ``chars`` list every outcome, as ``-rA`` does: ``A``
    lists all, and a later ``a`` or ``N`` narrows or clears the list again."""
    return [char for char in chars if char in "AaN"][-1:] == ["A"]


def _pass_problem(label: str, argv: Sequence[str]) -> str | None:
    """Why the recorded command of the export pass ``label`` is not its AAP 0.4.4 command, or
    None when it is."""
    selection, report_all = _PASS_SELECTIONS[label]
    parsed = _pytest_selection(argv)
    if (
        parsed is not None
        and sorted(parsed[0]) == sorted(selection)
        and (not report_all or _reports_all(parsed[1]))
    ):
        return None
    pinned = " ".join(("python -m pytest", *selection, *(("-rA",) if report_all else ())))
    return f"{label}: the recorded command is not {pinned} ({_PASS_ADDED})"


def _cleanup_problem(argv: Sequence[str]) -> str | None:
    """Why the recorded cleanup is not ``git worktree remove --force <worktree>`` (AAP 0.4.4,
    0.7.3), or None when it is."""
    if (
        len(argv) == 5
        and _GIT.fullmatch(argv[0])
        and list(argv[1:4]) == ["worktree", "remove", "--force"]
        and argv[4].strip()
        and not argv[4].startswith("-")
    ):
        return None
    return "cleanup: the recorded command is not git worktree remove --force <worktree>"


def _export_cases(command: Mapping[str, Any], expected: Mapping[str, str]) -> tuple[bool, str]:
    """Whether ``command`` records each export case of ``expected`` once, with its expected
    outcome, and the outcomes it records for each case, by parameter ID."""
    agree, parts = True, []
    for file_name, outcome in expected.items():
        node_id = f"{_EXPORT_CASE}{file_name}]"
        recorded = [node["outcome"] for node in command["nodes"] if node["node_id"] == node_id]
        agree = agree and recorded == [outcome]
        parts.append(f"{file_name} {' and '.join(recorded) or 'not recorded'}")
    return agree, ", ".join(parts)


def _nodes(run_record: RunRecord | None) -> list[tuple[str, str]]:
    if run_record is None:
        return []
    return [
        (node["node_id"], node["outcome"])
        for command in run_record.closeout_commands
        for node in command["nodes"]
    ]


#: The close-out suite's node IDs, as pytest reports them from ``python/wpct/``, that the recorded
#: criteria read (AAP 0.7.1): the launcher contract test's module, the source-integrity test, the
#: synthetic checker cases' module, and the committed-reference test, which stands in that module
#: but checks the committed references, so it is no synthetic case. Each criterion selects its
#: test's nodes by these IDs, never by a substring another test's name can contain.
_CONTRACT_MODULE = "reference/sas_capture/test_sas_capture_contract.py"
_INTEGRITY_TEST = "tests/test_sources_unchanged.py::test_s02_trn_01_read_only_input_unchanged"
_SYNTHETIC_MODULE = "tests/test_qualify.py"
_COMMITTED_REFERENCE_TEST = "tests/test_qualify.py::test_committed_reference_manifest_matches"


def _of_test(node_id: str, test_id: str) -> bool:
    """Whether ``node_id`` is a node of the one test function ``test_id``, a ``module::function``
    node ID: the node itself, or one of its parameterized cases ``test_id[...]``."""
    return node_id == test_id or node_id.startswith(f"{test_id}[")


def _of_module(node_id: str, module: str) -> bool:
    """Whether ``node_id`` is a node of the test module ``module``, a path as pytest reports it."""
    return node_id.startswith(f"{module}::")


def _recorded(run_record: RunRecord | None, name: str, test: Any) -> Criterion:
    if run_record is None or run_record.closeout is None:
        return Criterion(
            name, _NOT_RECORDED, _RECORDED, "no close-out is recorded in the run record"
        )
    met, detail = test()
    return Criterion(name, _MET if met else _NOT_MET, _RECORDED, detail)


#: The drift figures step 0 pins at the build base (AAP 0.2.1): ``python -m wpct reproduce``
#: prints these WPCT-F.07.02 PASS, FAIL and NOT COMPARED counts, and ``python -m pytest`` reports
#: these passed and skipped counts. Any other figure, or an exit other than 0, is drift.
_DRIFT_REPRODUCE = (61, 0, 14)
_DRIFT_SUITE = {"passed": 795, "skipped": 7}
_REPRODUCE_LINE = re.compile(
    rf"{re.escape(PROGRAM)}: PASS (\d+), FAIL (\d+), NOT COMPARED (\d+)(?:;.*)?"
)
_PYTEST_LINE = re.compile(r"=*\s*(\d+ [a-z]+(?:, \d+ [a-z]+)*)(?: in [^=]*)?\s*=*")


def _module_args(argv: Sequence[str], module: str) -> list[str] | None:
    """The arguments after the interpreter's ``-m <module>`` in a recorded command line, or None
    when the command runs no such module."""
    if "-m" not in argv:
        return None
    position = argv.index("-m")
    if position + 1 < len(argv) and argv[position + 1] == module:
        return list(argv[position + 2 :])
    return None


def _pytest_counts(line: str) -> dict[str, int] | None:
    """The outcome counts of a pytest summary line, warnings left out, or None for another line."""
    match = _PYTEST_LINE.fullmatch(line.strip())
    if match is None:
        return None
    counts: dict[str, int] = {}
    for part in match.group(1).split(", "):
        number, outcome = part.split(" ")
        if outcome not in ("warning", "warnings"):
            outcome = "errors" if outcome == "error" else outcome
            counts[outcome] = counts.get(outcome, 0) + int(number)
    return counts


def _drift_criterion(run_record: RunRecord | None) -> Criterion:
    """No drift before changes, recorded (AAP 0.2.1, 0.7.1).

    Met only when the run record's ``baseline`` holds ``python -m wpct reproduce`` and
    ``python -m pytest`` once each, both exiting 0 with exactly the pinned figures in their summary
    lines; otherwise not met, quoting the recorded summaries.
    """
    name = "No drift before changes"
    if run_record is None:
        return Criterion(name, _NOT_RECORDED, _RECORDED, "no run record was supplied")
    reproduce_text = (
        f"{PROGRAM}: PASS {_DRIFT_REPRODUCE[0]}, FAIL {_DRIFT_REPRODUCE[1]}, NOT COMPARED "
        f"{_DRIFT_REPRODUCE[2]}"
    )
    suite_text = ", ".join(f"{count} {outcome}" for outcome, count in _DRIFT_SUITE.items())
    checks = (
        (
            "python -m wpct reproduce",
            lambda argv: _module_args(argv, "wpct") == ["reproduce"],
            lambda line: (
                None
                if (match := _REPRODUCE_LINE.fullmatch(line)) is None
                else tuple(int(group) for group in match.groups())
            ),
            _DRIFT_REPRODUCE,
            reproduce_text,
        ),
        (
            "python -m pytest",
            lambda argv: _module_args(argv, "pytest") is not None,
            _pytest_counts,
            _DRIFT_SUITE,
            suite_text,
        ),
    )
    parts, drift = [], False
    for label, runs, figures, pinned, pinned_text in checks:
        found = [command for command in run_record.baseline if runs(command["argv"])]
        if len(found) != 1:
            drift = True
            parts.append(f"{label} is recorded {len(found)} times in the baseline, not once")
            continue
        command = found[0]
        observed = [value for value in map(figures, command["summary"]) if value is not None]
        same = command["exit_code"] == 0 and observed == [pinned]
        drift = drift or not same
        summary = "; ".join(command["summary"]) or "no summary line"
        parts.append(
            f"{label}: exit {command['exit_code']}; {summary}"
            + ("" if same else f" (drift: the pinned result is exit 0 with {pinned_text})")
        )
    return Criterion(name, _NOT_MET if drift else _MET, _RECORDED, "; ".join(parts))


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
    # Unestablished aliasing, or aliasing evidence that was not admitted, alone still compares
    # every quantity (Admission.comparable).
    compared = admission is not None and admission.comparable and result.python_failure is None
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
                else count_phrase(
                    len(differing_scopes),
                    f"of {len(COVERAGE_MAP)} quantities differs",
                    f"of {len(COVERAGE_MAP)} quantities differ",
                )
                + f", {len(unexplained)} without a triage finding naming its divergence stage"
            )
            if compared
            else "no comparison ran",
        )
    )
    # The result holds a bridge only when the log and listing it was recomputed from were admitted.
    bridge = result.bridge
    criteria.append(
        Criterion(
            "The bridge result for the 15 log counts and 46 listing cells",
            _MET if bridge is not None else _NOT_MET,
            _COMPUTED,
            f"{bridge.status}: {bridge.log_counts_matched} of 15 log counts, "
            f"{bridge.listing_cells_matched} of 46 listing cells"
            if bridge is not None
            else "unavailable",
        )
    )
    criteria.append(_verdict_criterion(result, run_record))

    def suite() -> tuple[bool, str]:
        commands = run_record.closeout_commands
        failing = sum(1 for command in commands if command["exit_code"] != 0)
        parts = [
            (
                f"{count_phrase(len(commands), 'close-out command')} recorded, {failing} with "
                "a non-zero exit"
            )
        ]
        suites = [
            command for command in commands if _module_args(command["argv"], "pytest") is not None
        ]
        if len(suites) != 1:
            parts.append(f"the pytest suite command is recorded {len(suites)} times, not once")
            return False, "; ".join(parts)
        command = suites[0]
        skipped, cases = _export_cases(
            command, dict.fromkeys(_EXPORT_FILES[schemas.PROGRAM_07_07], "skipped")
        )
        parts.append(
            f"suite {' '.join(command['argv'])}: exit {command['exit_code']}; "
            + ("; ".join(command["summary"]) or "no summary line")
        )
        parts.append(f"{schemas.PROGRAM_07_07} export cases: {cases}")
        return not failing and skipped, "; ".join(parts)

    criteria.append(
        _recorded(
            run_record,
            "The existing suite passes; the four 07.07 export cases keep their skips",
            suite,
        )
    )

    def exports() -> tuple[bool, str]:
        """The two export passes and their cleanup, each recorded apart and each by its own
        command (AAP 0.4.4): a recorded command other than the pinned one is not met."""
        aggregate, subject, cleanup = (
            run_record.closeout_entry(name) for name in ("aggregate_pass", "subject_pass", "cleanup")
        )
        blocked = _blocked_by_record(run_record) is not None
        parts, met = [], not blocked
        if blocked:
            parts.append(
                "0 of 3 run: the branch ended BLOCKED, so no accepted capture produced committed "
                "references and no external store holds the subject case, and neither the "
                "aggregate pass nor the subject pass ran"
            )
            if aggregate is not None or subject is not None:
                parts.append("an export pass recorded on a BLOCKED branch is disregarded")
        else:
            for label, command, expected, alone in (
                (
                    "aggregate pass",
                    aggregate,
                    {
                        **dict.fromkeys(LOADER_CSV_NAMES, "passed"),
                        **dict.fromkeys(_SUBJECT_EXPORT_FILES, "skipped"),
                    },
                    False,
                ),
                ("subject pass", subject, dict.fromkeys(_SUBJECT_EXPORT_FILES, "passed"), True),
            ):
                if command is None:
                    met = False
                    parts.append(f"{label}: not recorded")
                    continue
                agree, cases = _export_cases(command, expected)
                if alone and len(command["nodes"]) != len(expected):
                    agree = False
                    cases += (
                        f"; {count_phrase(len(command['nodes']), 'case')} recorded, not the "
                        "subject case alone"
                    )
                problem = _pass_problem(label, command["argv"])
                met = met and agree and command["exit_code"] == 0 and problem is None
                parts.append(
                    f"{label} {' '.join(command['argv'])}: exit {command['exit_code']}; {cases}"
                )
                if problem is not None:
                    parts.append(problem)
        if cleanup is not None:
            problem = _cleanup_problem(cleanup["argv"])
            met = met and cleanup["exit_code"] == 0 and problem is None
            parts.append(f"cleanup {' '.join(cleanup['argv'])}: exit {cleanup['exit_code']}")
            if problem is not None:
                parts.append(problem)
        elif not blocked:
            met = False
            parts.append("cleanup: not recorded")
        return met, "; ".join(parts)

    criteria.append(
        _recorded(
            run_record,
            "The three 07.02 export cases pass against the committed references",
            exports,
        )
    )

    def contract() -> tuple[bool, str]:
        nodes = _nodes(run_record)
        contract_nodes = [outcome for node, outcome in nodes if _of_module(node, _CONTRACT_MODULE)]
        integrity = [outcome for node, outcome in nodes if _of_test(node, _INTEGRITY_TEST)]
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
            if _of_module(node, _SYNTHETIC_MODULE) and not _of_test(node, _COMMITTED_REFERENCE_TEST)
        ]
        failed = [outcome for outcome in nodes if outcome not in ("passed", "skipped")]
        return (
            bool(nodes) and not failed,
            (
                f"{count_phrase(nodes.count('passed'), 'synthetic checker case')} passed "
                "(synthetic data proves the checker only)"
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
            if _of_test(node, _COMMITTED_REFERENCE_TEST)
        ]
        if not nodes:
            return False, "the committed-reference test is not recorded"
        passed = all(outcome == "passed" for outcome in nodes)
        detail = f"committed-reference test: {', '.join(nodes)}"
        if not passed and "skipped" in nodes:
            detail += (
                "; it skips because the accepted-capture criterion is not met: no accepted capture "
                "produced committed references"
                if _blocked_by_record(run_record) is not None
                else "; it skips for want of committed references, although the branch did not "
                "end BLOCKED"
            )
        return passed, detail

    criteria.append(
        _recorded(
            run_record,
            "The committed-reference test checks the manifest's hashes, row counts and keys",
            committed_reference,
        )
    )
    criteria.append(_drift_criterion(run_record))
    return tuple(criteria)


def _verdict_criterion(result: QualificationResult, run_record: RunRecord | None) -> Criterion:
    """The verdict criterion (AAP 0.7.1), computed: met only when the tolerance result stands
    beside the verdict and the run record's close-out ``report`` entry, the report command of AAP
    0.7.3 run at the tested revision, is a ``qualify`` run of the program with ``--report`` and
    ``--run-record`` in the form of the branch that ran, exited with the computed exit code,
    printed exactly the computed verdict line and no ``python -m wpct qualify: error:`` line, and
    records the report as written: its summary holds :data:`_REPORT_WRITTEN`, the artefact result
    the run-record writer adds after the printed lines. The command prints its result lines before
    it writes the report, and a write that then fails exits 2 (AAP 0.4.5), so a BLOCKED verdict's
    exit and verdict line never show by themselves that the report was written; a report command
    refused before its result lines prints no verdict line. Neither is met, even where its exit 2
    equals a BLOCKED verdict's.

    Without that entry the criterion is not recorded, or not met when another condition already
    fails; the verdict-only replay never stands in for the report command, whose validation and
    write it does not run. A missing observation is never taken as a match."""
    verdict_line = f"verdict: {result.verdict}{_release_label(result.release)}"
    problems = []
    if result.tolerance_result is None:
        problems.append("the tolerance result is unavailable")
    command = None if run_record is None else run_record.closeout_entry("report")
    if command is None:
        recorded = "no close-out report command is recorded in the run record"
    else:
        arguments = _module_args(command["argv"], "wpct") or []
        recorded = (
            f"recorded close-out report command {' '.join(command['argv'])}: exit "
            f"{command['exit_code']}; " + ("; ".join(command["summary"]) or "no summary line")
        )

        def given(option: str) -> bool:
            return any(
                argument == option or argument.startswith(f"{option}=") for argument in arguments
            )

        program = f"--program={PROGRAM}" in arguments or any(
            arguments[position : position + 2] == ["--program", PROGRAM]
            for position in range(len(arguments))
        )
        if (
            arguments[:1] != ["qualify"]
            or not program
            or "--report" not in arguments
            or not given("--run-record")
        ):
            problems.append(
                f"the recorded command is not a qualify run of {PROGRAM} with --report and "
                "--run-record"
            )
        blocked_branch = run_record is not None and _blocked_by_record(run_record) is not None
        if given("--external-evidence") == blocked_branch:
            problems.append(
                "it is not the "
                + ("BLOCKED" if blocked_branch else "full")
                + "-form report command of the branch that ran"
            )
        if command["exit_code"] != result.exit_code:
            problems.append(
                f"its exit {command['exit_code']} differs from the computed exit {result.exit_code}"
            )
        if [line for line in command["summary"] if line.startswith("verdict:")] != [verdict_line]:
            problems.append(f"it does not record exactly the computed line {verdict_line}")
        if any(line.startswith(f"{_PROG}: error:") for line in command["summary"]):
            problems.append(f"it records a {_PROG} error line")
        if _REPORT_WRITTEN not in command["summary"]:
            problems.append("the recorded report command does not record the report as written")
    if command is None:
        status = _NOT_MET if problems else _NOT_RECORDED
        problems.append("the exit code of the close-out report command is not recorded")
    else:
        status = _NOT_MET if problems else _MET
    detail = (
        f"{result.verdict}, exit {result.exit_code}; tolerance result "
        f"{_counts_text(result.tolerance_result)}; {recorded}"
        + (f"; {status}: {'; '.join(problems)}" if problems else "")
    )
    return Criterion(
        "One verdict, with the tolerance result beside it, and qualify exiting to match",
        status,
        _COMPUTED,
        detail,
    )


def _with_tolerance(
    result: QualificationResult, counts: Mapping[str, int] | None, run_record: RunRecord | None
) -> QualificationResult:
    """Attach the tolerance result, which never changes the verdict, and refresh its criterion
    against ``run_record``'s close-out observation."""
    updated = dataclasses.replace(
        result, tolerance_result=None if counts is None else MappingProxyType(dict(counts))
    )
    criteria = tuple(
        _verdict_criterion(updated, run_record)
        if criterion.name.startswith("One verdict")
        else criterion
        for criterion in updated.criteria
    )
    return dataclasses.replace(updated, criteria=criteria)


# --- The Python run and the tolerance result (AAP 0.4.2, 0.4.5) -----------------------------------

#: The production logger whose records name records by their keys: the LMM-FLT-02 warning of
#: ``wpct.derivation`` names each omitted record by ``STUDYID``, ``USUBJID``, ``PARAMCD`` and
#: ``ATPTN`` [wpct/derivation.py:407-423].
_RECORD_KEY_LOGGER = "wpct.derivation"


class _WithheldRecords(logging.Filter):
    """A logger filter that counts every record it sees and lets none through."""

    def __init__(self) -> None:
        super().__init__()
        self.count = 0

    def filter(self, record: logging.LogRecord) -> bool:
        self.count += 1
        return False


@contextlib.contextmanager
def _withholding_record_keys(program: str) -> Iterator[None]:
    """Run a production ``program`` with the records of :data:`_RECORD_KEY_LOGGER` withheld.

    No output of ``qualify`` carries a record key (AAP 0.6.4), so while the program runs each such
    record is counted and never emitted, whichever handler would receive it; ``reproduce``, which
    never enters this context, logs them as before. Afterwards one warning of ``qualify``'s own
    logger states how many were withheld, without any key.
    """
    logger = logging.getLogger(_RECORD_KEY_LOGGER)
    withheld = _WithheldRecords()
    logger.addFilter(withheld)
    try:
        yield
    finally:
        logger.removeFilter(withheld)
        if withheld.count:
            _LOG.warning(
                "%s: %s records by their keys",
                program,
                count_phrase(
                    withheld.count,
                    f"{_RECORD_KEY_LOGGER} message withheld, as it names",
                    f"{_RECORD_KEY_LOGGER} messages withheld, as they name",
                ),
            )


def run_python(paths: RepoPaths | None = None) -> tuple[PythonOutcome, ProgramResult | None]:
    """Run the production WPCT-F.07.02 driver once, in memory, with its default settings.

    Returns the three frames (``css_anadata``, ``css_stats``, ``parameter_estimates``) and the
    ``ProgramResult`` the report reuses. ``AnalysisHalted`` gives a ``halted`` failure with
    ``ProgramResult.from_halt``; any other exception an ``error`` failure, redacted with paths
    relative to the checkout, and no result. Nothing is exported:
    ``export.write_program_outputs`` is never called, and a log record that names records by their
    keys is withheld (:func:`_withholding_record_keys`).
    """
    paths = RepoPaths.checkout() if paths is None else paths
    try:
        with _withholding_record_keys(PROGRAM):
            result = wpct_f_07_02.run(wpct_f_07_02.Config(), paths)
    except AnalysisHalted as halt:
        return PythonRunFailure(
            "halted", _environment_redact(str(halt), paths)
        ), ProgramResult.from_halt(halt)
    except Exception as exc:  # noqa: BLE001 - every other failure of the run is failure-table row 6
        message = _environment_redact(f"{type(exc).__name__}: {exc}", paths)
        return PythonRunFailure("error", message), None
    frames = {name: result.datasets[name] for name in _PYTHON_TABLES if name in result.datasets}
    return MappingProxyType(frames), result


#: The default export directory as messages name it, wherever the checkout lies.
_DEFAULT_EXPORTS_SHOWN = "python/wpct/reference/sas_exports"
#: The private copies of admitted loader CSVs as a loader message names their directory: by role,
#: since the copies lie outside the checkout (AAP 0.4.5).
_ADMITTED_LOADER_SHOWN = "the admitted loader CSVs"


def _subject_level_export(name: str) -> bool:
    """Whether the SAS export ``name`` holds subject-level records: its spec keys them by, or
    carries, a ``STUDYID`` or ``USUBJID`` column."""
    spec = schemas.sas_export_spec(name)
    return bool({"STUDYID", "USUBJID"} & set(schemas.upper_columns((*spec.key, *spec.columns))))


#: The SAS exports qualify loads for its output, in ``schemas.SAS_EXPORT_FILES`` order. A
#: subject-level export is left out, as an absent file is, even where ``reproduce`` compares it:
#: its comparison names mismatched records by their keys and shows their ``STUDYID`` and
#: ``USUBJID`` cells, and no output of qualify carries a record key or a subject value.
_LOADED_EXPORTS: tuple[str, ...] = tuple(
    name for name in schemas.SAS_EXPORT_FILES if not _subject_level_export(name)
)


def _store_identities(
    stores: Iterable[str | os.PathLike[str] | None],
) -> frozenset[tuple[int, int]] | None:
    """The device and inode of each store, links in its path followed; a store that does not
    exist has none. None when a store's path cannot be examined for any other reason (access
    denied, a link loop), so that no directory can be shown to lie outside it."""
    identities = set()
    for store in stores:
        if store is None:
            continue
        try:
            info = os.stat(store)
        except (FileNotFoundError, NotADirectoryError):
            continue
        except OSError:
            return None
        identities.add((info.st_dev, info.st_ino))
    return frozenset(identities)


def _open_default_exports(directory: Path, stores: frozenset[tuple[int, int]]) -> int | None:
    """Open the default export ``directory``, or give None when none of its exports may be read.

    ``/`` and then each component of ``directory`` (made absolute without resolving links) is
    opened below the previous descriptor with ``O_DIRECTORY|O_NOFOLLOW``, as :func:`read_contained`
    walks, but each is first examined without following a link: one whose device and inode are
    those of a store in ``stores`` stops the walk before it is opened (``/``, once opened, before
    anything below it), and the directory opened must be the one examined. The walk therefore
    never enters a store, however the store is spelled or reached (a link in its path, a bind
    mount), and no ancestor of the directory returned is one. A missing component gives None, as
    the export loader treats a missing directory. The descriptor returned belongs to the caller.

    Raises:
        InputDataError: A component is a link or not a directory, or was replaced while it was
            opened; the message names the directory by its repository-relative name only.
        OSError: Any other failure to examine or open a component.
    """
    refused = f"{_DEFAULT_EXPORTS_SHOWN}: a component of the path is a link or not a directory"
    descriptor = os.open("/", os.O_RDONLY | os.O_DIRECTORY | os.O_CLOEXEC)
    try:
        root = os.fstat(descriptor)
        inside = (root.st_dev, root.st_ino) in stores
        for part in () if inside else _absolute_parts(directory):
            try:
                examined = os.stat(part, dir_fd=descriptor, follow_symlinks=False)
            except FileNotFoundError:
                break
            if not stat.S_ISDIR(examined.st_mode):
                raise InputDataError(refused)
            if (examined.st_dev, examined.st_ino) in stores:
                break
            try:
                child = os.open(part, _DIRECTORY_FLAGS, dir_fd=descriptor)
            except OSError as exc:
                if exc.errno in (errno.ELOOP, errno.ENOTDIR):
                    raise InputDataError(refused) from exc
                raise
            os.close(descriptor)
            descriptor = child
            opened = os.fstat(descriptor)
            if (opened.st_dev, opened.st_ino) != (examined.st_dev, examined.st_ino):
                raise InputDataError(
                    f"{_DEFAULT_EXPORTS_SHOWN}: a directory on the path changed while it was opened"
                )
        else:
            if not inside:
                return descriptor
    except BaseException:
        os.close(descriptor)
        raise
    os.close(descriptor)
    return None


def _default_export_snapshots(
    paths: RepoPaths, stores: Iterable[str | os.PathLike[str] | None]
) -> dict[str, bytes]:
    """The bytes of each export of :data:`_LOADED_EXPORTS` in the default export directory, by
    name; an absent one is left out.

    The directory is opened by :func:`_open_default_exports`, so nothing is read where it is or
    lies inside one of ``stores``, and each export is read once below that descriptor by
    :func:`read_contained_at`, never following a link. A subject-level export is never opened.

    Raises:
        InputDataError: The directory cannot be opened safely, or an export is a link, not a
            regular file or a file with more than one hard link; the message names the export by
            its repository-relative name only.
        OSError: Any other failure to open or read.
    """
    identities = _store_identities(stores)
    if identities is None:
        return {}
    directory = _open_default_exports(paths.sas_exports_dir, identities)
    if directory is None:
        return {}
    snapshots = {}
    try:
        for name in _LOADED_EXPORTS:
            try:
                snapshots[name] = read_contained_at(
                    directory, name, shown=f"{_DEFAULT_EXPORTS_SHOWN}/{name}"
                )
            except FileNotFoundError:
                continue
    finally:
        os.close(directory)
    return snapshots


def _protected_export(name: str) -> InputDataError:
    """The refusal of the default export ``name`` for holding a protected value; the message names
    the export by its repository-relative name only, never the value."""
    return InputDataError(f"{_DEFAULT_EXPORTS_SHOWN}/{name}: holds a protected value")


def _decoded_texts(frame: pd.DataFrame) -> set[str]:
    """Each distinct column name and text cell of a loaded export, as the loader decoded them."""
    texts = {str(column) for column in frame.columns}
    for position in range(frame.shape[1]):
        texts.update(cell for cell in frame.iloc[:, position].tolist() if isinstance(cell, str))
    return texts


def _load_exports(
    loader_csvs: Mapping[str, bytes] | None,
    paths: RepoPaths,
    scratch_outside: Iterable[str | os.PathLike[str] | None] = (),
    *,
    protected: ProtectedValues = ProtectedValues(),
) -> dict[str, pd.DataFrame | None]:
    """The SAS exports for the existing sections, keyed by every ``schemas.SAS_EXPORT_FILES``
    name: the verified loader CSVs, or, when no reference was admitted, the exports of the default
    export directory, read by :func:`_default_export_snapshots`.

    Only the exports of :data:`_LOADED_EXPORTS` are loaded; each subject-level export is ``None``,
    as an absent file is. The bytes are loaded by ``sas_reference.load_sas_exports`` from private
    copies, made outside the checkout and every directory of ``scratch_outside`` (the reference
    stores) by :class:`_PrivateCopies` and removed before returning, so no file is read again by
    name after it was read. The default directory is never read where it is or lies inside one
    of those stores: neither command reads the bytes of a store it did not admit (AAP 0.6.7), so
    those exports are unavailable, every entry ``None``, as absent files are.

    No admission scanned the default exports, yet the existing sections show their key and
    categorical cells, so each is held to ``protected`` (the result's secret values and subject
    values, the Python outcome's included) in every byte form (:meth:`ProtectedValues.held_by`):
    its bytes once read, before they are copied, and its column names and text cells as the loader
    decodes them (unquoted, trailing blanks removed, ``EFFECT`` and ``LEVEL`` derived). A hit makes
    it unusable, as an export that cannot be read safely is. The admitted loader CSVs passed
    admission's scans.

    Raises:
        InputDataError: A default export cannot be read safely (:func:`_default_export_snapshots`),
            holds a protected value, the message naming it by its repository-relative name only,
            or an export fails to load, the message naming its copy as its source: a default
            export by its repository-relative name, an admitted loader CSV below the role
            :data:`_ADMITTED_LOADER_SHOWN`.
        OutputPathError: The temporary directory lies inside the checkout or a store.
        OSError: An export cannot be read, or the copies cannot be made or removed.
    """
    stores = tuple(scratch_outside)
    snapshots = dict(loader_csvs) if loader_csvs else _default_export_snapshots(paths, stores)
    loaded = {name: data for name, data in snapshots.items() if name in _LOADED_EXPORTS}
    if not loaded:
        return dict.fromkeys(schemas.SAS_EXPORT_FILES)
    defaults = not loader_csvs
    if defaults:
        for name, data in loaded.items():
            if protected.held_by(data):
                raise _protected_export(name)
    with _private_copies((paths.repo_root, *stores)) as copies:
        for name, data in loaded.items():
            copies.write("loader", name, data)
        directory = copies.root / "loader"
        try:
            exports = sas_reference.load_sas_exports(directory)
        except InputDataError as exc:
            # The loader names a copy by its descriptor path, which differs between runs and lies
            # outside the checkout, so the message names the copies as their source (AAP 0.4.5).
            shown = _DEFAULT_EXPORTS_SHOWN if defaults else _ADMITTED_LOADER_SHOWN
            raise InputDataError(str(exc).replace(str(directory), shown)) from exc
    if defaults:
        for name, frame in exports.items():
            if frame is not None and any(map(protected.held_by, _decoded_texts(frame))):
                raise _protected_export(name)
    return exports


def tolerance_result(
    program_result: ProgramResult | None,
    loader_csvs: Mapping[str, bytes] | None,
    paths: RepoPaths | None = None,
    scratch_outside: Iterable[str | os.PathLike[str] | None] = (),
    *,
    protected: ProtectedValues = ProtectedValues(),
) -> Mapping[str, int] | None:
    """The 07.02 PASS, FAIL and NOT COMPARED counts under ``tolerances.json`` (AAP 0.4.5).

    It is computed by ``compare.compare_program`` as ``reproduce`` computes it, with the SAS
    exports of :func:`_load_exports`: the admitted loader CSVs, or the default directory's exports
    when none was admitted, a subject-level export counted as absent; ``None`` when the run
    produced no result, an input cannot be read safely, a default export holds a value of
    ``protected`` (the result's :attr:`QualificationResult.protected`, so the counts agree with
    the report's), or the comparison raises on what it reads. It never changes the verdict. The
    private copies of the exports lie outside the checkout and ``scratch_outside``.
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
        exports = _load_exports(loader_csvs, paths, scratch_outside, protected=protected)
        groups = compare.compare_program(program_result, listing, log, exports, tolerances)
    except (InputDataError, OSError, ValueError):
        return None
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
#: The gap of a ``css_stats`` cell's stage 4 when SAS's CSS of its BY group lies outside the domain
#: of a sum of squared deviations (:meth:`_StageInputs.css_in_domain`): no arithmetic claim
#: stands on it, so the walk names the column and its statement instead of an arithmetic outcome.
_CSS_DOMAIN_GAP = (
    "the admitted evidence cannot establish stage 4: summary_sums.css, from output "
    "out=work._wpct_sums sum=sum css=css uss=uss;, holds no CSS PROC SUMMARY gives the BY "
    "group's operands"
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
    """A cell's key as its evidence record writes it, naming the cell's own key bits.

    An integral float becomes a JSON integer, except negative zero: signed zero counts (AAP
    0.6.2), so ``-0.0`` stays ``-0.0``, which :func:`_record_key` reads back as the
    ``0x8000000000000000`` pattern of the cell's key, never as the positive-zero cell's.
    """
    out: dict[str, object] = {}
    for column, value in values.items():
        negative_zero = isinstance(value, float) and value == 0 and math.copysign(1.0, value) < 0
        if isinstance(value, float) and value.is_integer() and not negative_zero:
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
        detail = f"{count_phrase(len(items), 'cell')}; stage {stage}: {STAGES[stage]}"
        if outcome == "logic":
            # A logic cause is fixed in the module listed for its divergence stage (AAP 0.6.5 6c).
            detail += f"; a fix may touch {', '.join(STAGE_MODULES[stage])}"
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
                detail=detail,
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


def _merge_cause(sas_holds: bool, python_holds: bool) -> str:
    """The cause of a merged ``pval`` difference whose merge relation fails on a side."""
    if sas_holds:
        return (
            "the merge relation holds on SAS and not on Python: Python's merged pval is not the "
            "PROBT the merge gives its row"
        )
    if python_holds:
        return (
            "the merge relation holds on Python and not on SAS: SAS's merged pval is not the "
            "Probt the merge gives its row"
        )
    return (
        "the merge relation holds on neither side: neither merged pval is the p-value the merge "
        "gives its row"
    )


def _merge_stage(inputs: _StageInputs, cell: _Cell | _LogicCell) -> tuple[int, str, str]:
    """``(stage, outcome, cause)`` of a merged ``pval`` difference once stages 1 to 5 agree.

    The merge copies a p-value and does no arithmetic, so stage 7 is checked by its two
    relations (:meth:`_StageInputs.merge_row`), never by its input bits alone: a relation that
    fails on either side is a merge difference, stage-7 logic and never residue. When both hold,
    the merged pval carries the PROBT difference of the TRTPN row the merge gives it, which
    arises at stage 6, on the inputs stage 5 has found in agreement, and not in the merge.
    """
    relation = inputs.merge_row(cell)
    if relation is None:
        return 7, "gap", f"the admitted evidence cannot establish stage 7: {_GAP_TABLES[7]}"
    if not all(relation):
        return 7, "logic", _merge_cause(*relation)
    carried = "both merge relations hold, so the merged pval carries its row's PROBT difference"
    if isinstance(cell, _Cell):
        return 6, _arithmetic(cell), f"{carried}; arithmetic at stage 6 on bit-identical inputs"
    return 6, "none", f"{carried}; the walk found no divergence stage: every stage agrees"


def _summary_follow_up(inputs: _StageInputs, cell: _Cell) -> tuple[str, bool | None] | None:
    """The follow-up a 6a match of a ``css_stats`` mean or standard deviation is read after.

    A match of SUM / N or sqrt(CSS / (N - 1)) places the difference in Python's SUM or CSS only
    when that differs from SAS's (AAP 0.6.5, 6a); :meth:`_StageInputs.summary_outputs` forms it
    from Python's own operands and never infers SAS's accumulation order. :func:`_locate_6a` and
    the validation of a ``recompute_6a`` record both read the match through this one rule.

    Returns None for a cell whose 6a match needs no follow-up; otherwise the sum compared
    (``SUM`` or ``CSS``) and whether Python's differs from SAS's, None when the admitted evidence
    cannot form the comparison.
    """
    follow_up = _SUMMARY_FOLLOW_UP.get(cell.field) if cell.entry.table == "css_stats" else None
    if follow_up is None:
        return None
    outputs = inputs.summary_outputs(cell.stratum, cell.key)
    return follow_up, (None if outputs is None else follow_up in outputs)


def _locate_6a(inputs: _StageInputs, cell: _Cell) -> tuple[int, str, str] | None:
    """``(stage, outcome, cause)`` when the 6a recomputation locates the cell's cause, else None.

    6a locates it when the recomputation from SAS's own values reproduces SAS bit for bit and the
    admitted intermediates show the inputs of the producing stage in agreement; inputs that differ
    or cannot be established leave the cell to the 6b walk. A merged ``pval`` is the exception,
    since the merge is checked by its relation rather than by its input bits: once the
    recomputation shows SAS's merge relation holding, a relation that fails on Python locates
    stage-7 merge logic with no input check, and one that holds on Python, or that Python's side
    cannot establish, leaves the cell to the 6b walk. A matched mean or standard deviation is
    read only after Python's own SUM or CSS is compared with SAS's: the match places the
    difference in that sum only when the two differ, so equal sums leave the cell to the 6b walk.
    SAS's accumulation order is never inferred.
    """
    if cell.entry.subject or cell.key_values is None:
        return None
    stage = _FIELD_STAGE[cell.field]
    if inputs.recompute(cell) is not True:
        return None
    if cell.field == "pval":
        # SAS's merge relation holds (the recomputation above); Python's must hold too. When it
        # does, the merged pval carries its row's PROBT difference, and the 6b walk names the
        # upstream stage that produces it.
        relation = inputs.merge_row(cell)
        if relation is None or relation[1]:
            return None
        return stage, "logic", _merge_cause(*relation)
    follow_up = _summary_follow_up(inputs, cell)
    if follow_up is not None and follow_up[1] is not True:
        return None
    # The recomputation has run and matched above, but its match is not used as causal evidence
    # unless the producing stage's inputs are bit-identical. Inputs that differ or cannot be
    # established leave the cell to the 6b walk, which names the first stage whose inputs differ
    # or cannot be established, possibly one before the producing stage.
    if inputs.identical(stage, cell) is not True:
        return None
    matched = "" if follow_up is None else f", and Python's {follow_up[0]} differs from SAS's"
    return (
        stage,
        _arithmetic(cell),
        (
            f"arithmetic at stage {stage} on bit-identical inputs; the 6a recomputation from "
            f"SAS's own values reproduces SAS{matched}"
        ),
    )


def _walk_cell(inputs: _StageInputs, cell: _Cell | _LogicCell, last: int) -> tuple[int, str, str]:
    """``(stage, outcome, cause)`` of the 6b walk of one cell over stages 1 to ``last``.

    The first stage whose inputs differ is the divergence point (logic); a stage the evidence
    cannot establish is a gap naming the table and statement that would; when every stage agrees,
    a numeric difference is arithmetic at the last stage and any other difference is one the walk
    found no stage for. Stage 4 of a ``css_stats`` statistic compares the SUMMARY operands and then
    Python's SUM, CSS, USS and statistics with SAS's (:meth:`_StageInputs.summary_outputs`), so the
    cause tells arithmetic in the sums from arithmetic in a statistic; a SAS CSS outside its domain
    (:meth:`_StageInputs.css_in_domain`) supports no such comparison, and that stage is a gap naming
    ``summary_sums.css``. Stage 6 compares the stage-6 values the cell is computed from
    (:meth:`_StageInputs.stage6`): a p-value whose t or DFE differs is placed at stage 6 and never
    called distribution arithmetic, and that stage-6 logic claim stays unverifiable for row 9a.
    """
    outputs: tuple[str, ...] | None = None
    for stage in range(1, last + 1):
        if stage == 7 and cell.field == "pval":
            return _merge_stage(inputs, cell)
        identical = inputs.identical(stage, cell)
        if identical is True and stage == 4 == last and cell.entry.table == "css_stats":
            outputs = inputs.summary_outputs(cell.stratum, cell.key)
            domain = inputs.css_in_domain(cell.stratum, cell.key)
            if domain is False:
                return stage, "gap", _CSS_DOMAIN_GAP
            if outputs is None or domain is None:
                identical = None
        if identical is None:
            return (
                stage,
                "gap",
                f"the admitted evidence cannot establish stage {stage}: {_GAP_TABLES[stage]}",
            )
        if identical is False:
            if stage == 6:
                return stage, "logic", (
                    "Python's stage-6 values the cell is computed from (the error DF, and t for a "
                    "p-value) differ from SAS's, so the difference is upstream at stage 6 and not "
                    "distribution arithmetic"
                )
            return stage, "logic", f"the stage-{stage} inputs differ"
    summary_text = "" if outputs is None else _summary_text(outputs)
    if isinstance(cell, _Cell):
        return (
            last,
            _arithmetic(cell),
            f"every stage agrees on its inputs; arithmetic at stage {last}{summary_text}",
        )
    return last, "none", (
        f"the walk found no divergence stage: every stage agrees on its inputs{summary_text}"
    )


def _summary_text(outputs: tuple[str, ...]) -> str:
    """How Python's stage-4 outputs compare with SAS's once the SUMMARY operands agree."""
    sums = [name for name in outputs if name.lower() in _SUMMARY_SUMS]
    statistics = [name for name in outputs if name.lower() not in _SUMMARY_SUMS]
    if sums:
        verb = "differs" if len(sums) == 1 else "differ"
        told = f"Python's {' '.join(sums)} {verb} from summary_sums"
    else:
        told = f"Python's {' '.join(name.upper() for name in _SUMMARY_SUMS)} equal summary_sums"
    if statistics:
        verb = "differs" if len(statistics) == 1 else "differ"
        told += f", and its {' '.join(statistics)} {verb} from css_stats"
    return f"; on bit-identical operands {told}"


def recompute_6a(
    admitted: AdmittedEvidence, python: PythonOutcome | Mapping[str, pd.DataFrame]
) -> tuple[list[dict[str, Any]], tuple[TriageFinding, ...]]:
    """The candidate evidence records of differing aggregate numeric cells, and 6a's findings.

    Nothing is written. Each value is first recomputed in float64 from SAS's own numbers (mean as
    SUM / N, standard deviation as sqrt(CSS / (N - 1)), quantiles by
    ``summary.sas_quantile_def5`` on the SAS operands, the GLM estimate, SE and t by a refit with
    SAS's CLASS order and established aliasing, the p-value as ``2 * t.sf(|t|, DFE)``, the merged
    p-value as the Probt the merge gives its row) and compared bit for bit with SAS. A merged
    p-value is then held to Python's merge relation too: when Python's merged ``pval`` is not its
    own PROBT, the merge differs (stage-7 logic, never residue). Where 6a locates the cause
    the record's method is ``recompute_6a`` and the finding is 6a's; elsewhere the record carries
    the stage the 6b walk names (method ``walk_6b``) and :func:`walk_6b` gives the finding.

    ``python`` must be the successful run's in-memory frames. The cells are the comparison's
    differing finite numeric cells (:func:`differing_cells`), so a count, code, flag, missingness,
    finiteness or key difference gets no record. Two kinds of those cells get none either: a
    subject-level cell (entry #2), whose key may not be committed, so no valid record can exist for
    it; and a cell whose 6b walk ends at a gap, which counts as a gap and never as residue. Each
    record is a candidate stating the stage, ULP distance and stage-input claim triage found
    (``stage_inputs_bit_identical`` false for a logic cause), and ``qualify`` re-derives each claim
    from the admitted evidence before a record makes its cell residue. The records are sorted by
    their JSON text.

    Raises:
        TypeError: ``python`` is a failed run (:class:`PythonRunFailure`) or not a mapping of
            frames.
    """
    frames = _python_frames(python)
    inputs = _StageInputs(admitted, frames)
    revision = _head_commit()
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


def _cell_selector(cell: DifferingCell) -> tuple[Any, ...]:
    """The identity by which a :class:`DifferingCell` selects a cell for :func:`walk_6b`.

    It is the cell's quantity, field, stratum, aggregate key and bit pair. The key is normalized
    as keys pair (AAP 0.6.1): a numeric value by its float64 bit pattern, a character value with
    trailing blanks removed, so the selection is the same however a caller writes a value. A
    subject-level cell never exposes its key (``None``), so it is identified by the other parts
    alone: subject-level cells of one quantity, field and stratum that share a bit pair are
    selected together, and no aggregate cell is selected without its key.

    Raises:
        TypeError: A key value is neither text nor a real number; the message names its column.
        ValueError: A numeric key value lies outside the float64 range.
    """
    key: frozenset[tuple[str, tuple[str, Any]]] | None = None
    if cell.key is not None:
        parts = []
        for column, value in cell.key.items():
            if isinstance(value, str):
                parts.append((str(column), ("char", _trim(value))))
                continue
            if isinstance(value, (bool, np.bool_)) or not isinstance(
                value, (int, float, np.integer, np.floating)
            ):
                raise TypeError(f"the differing cell's {column} key value is not text or a number")
            try:
                parts.append((str(column), ("num", float_bits(float(value)))))
            except OverflowError:
                raise ValueError(
                    f"the differing cell's {column} key value lies outside the float64 range"
                ) from None
        key = frozenset(parts)
    return (cell.quantity_id, cell.field, cell.stratum, key, cell.sas_pattern, cell.python_pattern)


def _walked_frames(frames: Mapping[str, pd.DataFrame]) -> Mapping[str, pd.DataFrame]:
    """The Python frames the 6b walk reads: an absent Python table is the table without rows.

    An absent table stands as the header-only frame, typed by its export schema, that the
    production run gives a table without rows (``wpct_f_07_02._dataset``). So every pinned key of
    each stratum is a missing key of the quantity that compares the table's key set, walked to the
    stage and outcome it reaches exactly as when the table holds no rows (AAP 0.6.5: the search
    always finishes), and a stage needing the table reads Python's side as empty, never as an
    evidence gap. Only the walk reads these frames; the comparison ``run_qualification`` reports
    keeps the table absent (row 7).
    """
    absent = [name for name in _PYTHON_TABLES if not isinstance(frames.get(name), pd.DataFrame)]
    if not absent:
        return frames
    walked = dict(frames)
    for name in absent:
        spec = schemas.export_spec(PROGRAM, name)
        walked[name] = pd.DataFrame(
            {
                column: pd.Series(dtype=schemas.COLUMN_DTYPES[spec.column_types[column]])
                for column in spec.columns
            }
        )
    return walked


def walk_6b(
    admitted: AdmittedEvidence,
    python: PythonOutcome | Mapping[str, pd.DataFrame],
    differing: Iterable[DifferingCell] | None = None,
) -> tuple[TriageFinding, ...]:
    """Walk the seven stages for each difference 6a does not locate and name its first divergence.

    The stages run in order up to the one that produces the quantity; the first whose inputs
    differ is the divergence point and its cause is logic. Stage 7 holds a merged p-value to both
    merge relations at its row (:func:`_merge_stage`): one that fails on either side is logic, and
    with both holding the difference is the PROBT difference the merge carries, placed at stage 6.
    When every stage agrees, a numeric difference is arithmetic at the last stage checked (residue
    at most 4 ULPs, numeric above) and a count, code, flag or missingness difference ends with
    the statement that the walk found no stage (outcome ``none``). A stage the admitted evidence
    cannot establish is a gap naming the table and the SAS statement that would produce it, and so
    is stage 4 of a ``css_stats`` cell whose SAS CSS lies outside its domain (``summary_sums.css``,
    never arithmetic). By default the walk covers every numeric cell :func:`recompute_6a` does not locate, every
    discrete difference and every missing, extra or duplicated key of a pinned stratum (row 7),
    attributed to the quantity that compares its table's key set. An absent Python table is walked
    as a table without rows (:func:`_walked_frames`), so each of its pinned keys is such a missing
    key. ``differing`` instead walks only the comparison's differing numeric cells it selects
    (:func:`_cell_selector`), whether or not 6a locates them, and no discrete or key difference.
    An aggregate cell is selected by its quantity, field, stratum, aggregate key and bit pair, so
    another key that shares the bit pair is never walked with it. A subject-level cell exposes no
    key, so its selector is its quantity, field, stratum and bit pair alone: every subject-level
    cell of that quantity, field and stratum sharing the bit pair is walked with it, and no
    aggregate cell is selected without its key.

    Raises:
        TypeError: ``python`` is a failed run, or a ``differing`` key value is not text or a
            number.
        ValueError: A ``differing`` numeric key value lies outside the float64 range.
    """
    frames = _walked_frames(_python_frames(python))
    inputs = _StageInputs(admitted, frames)
    revision = _head_commit()
    outcome_of_comparison = _comparison(admitted, frames)
    cells: list[_Cell | _LogicCell]
    if differing is None:
        cells = [cell for cell in outcome_of_comparison.cells if _locate_6a(inputs, cell) is None]
        cells.extend(outcome_of_comparison.logic_cells)
    else:
        wanted = {_cell_selector(cell) for cell in differing}
        cells = [
            cell
            for cell in outcome_of_comparison.cells
            if _cell_selector(_public_cell(cell)) in wanted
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
    *,
    subject_values: Iterable[str] = (),
) -> tuple[Path, Path]:
    """Create ``recomputation_evidence.json`` and ``triage_findings.csv`` in ``directory``; return
    their paths in that order, the evidence file first, below the absolute form of ``directory``.

    Both are created exclusively, so an existing file is refused, never replaced. ``directory`` is
    walked as given under the walk of :func:`create_exclusive`, never normalised first, so a
    ``..`` component, after a link or not, is refused like a link. It must be private to this
    user: owned by the effective user and writable by no one else (``<attempt>/triage/`` is made
    with mode 0700). A directory inside the checkout is refused, judged on the path the kernel
    resolves and again on the directories walked. The two outputs form one pair, which
    ``--stage-only`` restages together: both names are vetted before either file is created, and
    when a create or a write still fails, the file this call created is removed again, by name,
    only while that name still holds it (:func:`_create_exclusive_together`). The rollback is best
    effort, never all-or-none: a file that cannot be removed, or whose name another writer took,
    survives, and the error names it. The JSON is a deterministic list with sorted keys, ASCII,
    and a trailing newline; the CSV is ASCII.

    Write time checks the form of what is written. Before anything is created, every record must
    pass the evidence-record schema (:func:`_record_problem`) with a key that names a pinned
    stratum, every finding the row schema of the findings (:func:`_parse_findings`), and the
    protected values, the secret values of the environment and ``subject_values``, the
    ``STUDYID`` and ``USUBJID`` values of the admitted external store
    (``AdmittedEvidence.subject_values``), are sought in both outputs: in the JSON bytes about to
    be written, in any byte form, as admission's subject scan reads the committed evidence file
    (:meth:`ProtectedValues.held_by`), and in the CSV's cause and detail. So no protected text is
    written, whichever record key or finding field would carry it. Whether a record is valid
    evidence is decided at qualification time, not here: that it is the only record of its cell,
    names a cell that differs, and states the stage, ULP distance and bit-identity evidence the
    admitted references bear out (AAP 0.6.4) is checked when ``qualify`` admits the restaged
    outputs, as are the findings a verdict row relies on.

    Raises:
        OutputPathError: The directory lies inside the checkout or is not private, its path steps
            through ``..`` or a link, or a file already exists or cannot be created safely, and
            then the message names both outputs.
        OSError: Any other failure to create or write either file; the message names both outputs.
        TypeError: A finding is not a :class:`TriageFinding`.
        ValueError: An evidence record or a finding breaks its schema, a record's key names no
            pinned stratum, the evidence JSON holds a protected value, or a finding's cause or
            detail holds one; the message names the rule, never the text.
    """
    # The path as given is what the walk opens; its resolved form serves the checkout refusal
    # alone, so a '..' after a link is resolved as the kernel would and then refused by the walk.
    target = Path(directory)
    checkout = RepoPaths.checkout().repo_root.resolve()
    try:
        resolved = target.resolve()
    except (OSError, RuntimeError) as exc:
        raise OutputPathError(
            target, os.path.abspath(target), f"the triage directory cannot be resolved: {exc}"
        ) from exc
    inside = "triage outputs are never written inside the checkout"
    if resolved == checkout or resolved.is_relative_to(checkout):
        raise OutputPathError(target, resolved, inside)
    placement = _protected_directory(checkout, inside)
    protected = ProtectedValues.of(_secret_values(), subject_values)
    for record in records:
        problem = _record_problem(dict(record))
        if problem is not None:
            raise ValueError(f"an evidence record is invalid: {problem}")
        # Every aggregate key leads with its stratum, and every admitted cell lies in a pinned one.
        entry = _ENTRY_BY_ID[record["quantity_id"]]
        columns = _PARAMETER_KEY if entry.table == "parameter_estimates" else entry.key
        key = _record_key(entry, record["key"])
        if key is None or _key_stratum(columns, key) not in _STRATUM_LABELS:
            raise ValueError("an evidence record is invalid: its key names no pinned stratum")
    ordered = sorted(
        (dict(record) for record in records), key=lambda record: json.dumps(record, sort_keys=True)
    )
    evidence = (json.dumps(ordered, sort_keys=True, ensure_ascii=True, indent=2) + "\n").encode(
        "ascii"
    )
    if protected.held_by(evidence):
        raise ValueError(
            "the evidence records are invalid: their JSON holds a secret or a subject value "
            "(text not shown)"
        )
    if not all(isinstance(finding, TriageFinding) for finding in findings):
        raise TypeError("every triage finding must be a TriageFinding")
    rows = [
        [finding.as_row()[column] for column in TRIAGE_FINDINGS_COLUMNS] for finding in findings
    ]
    try:
        table = _csv_text(TRIAGE_FINDINGS_COLUMNS, rows)
    except UnicodeEncodeError:
        raise ValueError(
            "the triage findings are invalid: a field holds a character outside ASCII"
        ) from None
    _, problems = _parse_findings(table, protected=protected)
    if problems:
        raise ValueError(f"the triage findings are invalid: {'; '.join(problems)}")
    evidence_path, findings_path = _create_exclusive_together(
        directory,
        (("recomputation_evidence.json", evidence), ("triage_findings.csv", table)),
        placement,
        private=True,
    )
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
#: The roles a driver attempt runs as: ``--mode probe``, and the control, final and baseline runs
#: the evidence index binds (AAP 0.5.5, 0.5.8).
_ATTEMPT_ROLES = ("probe", *_RUNS)
#: The driver's exit codes run from 0 to 2 (AAP 0.5.5); a recorded command's exit code is a process
#: exit status, from 0 to 255.
_DRIVER_EXIT_MAX = 2
_PROCESS_EXIT_MAX = 255
#: The close-out commands recorded apart from ``closeout.commands``, each optional, absent when it
#: did not run, and each mapped to whether it carries per-node outcomes: the aggregate and the
#: subject export passes and the worktree cleanup (AAP 0.4.4); the verdict-only replay of the
#: branch that ran, recorded before the report is generated; the report command (``report``), run
#: at the tested revision and recorded before the report is committed, whose exit, printed lines
#: and artefact result the verdict criterion reads; and the report replay (``report_replay``), the
#: byte-for-byte comparison at the tested revision with the report commit, recorded after that
#: commit (AAP 0.7.1, 0.7.3). The ``report`` entry's summary holds the lines the command printed,
#: followed by :data:`_REPORT_WRITTEN` only where the run-record writer observed the command write
#: the report; a write that fails after the result lines leaves the same exit and verdict line,
#: with a ``python -m wpct qualify: error:`` line in place of it (AAP 0.4.5).
#: ``report_replay`` is validated as every entry is, but nothing renders it, neither the report nor
#: stdout nor ``--json``, so a replay from the record that holds it reproduces the committed bytes.
_CLOSEOUT_ENTRIES = {
    "aggregate_pass": True,
    "subject_pass": True,
    "cleanup": False,
    "verdict_replay": False,
    "report": False,
    "report_replay": False,
}
#: The summary line of the close-out ``report`` entry that records the command's artefact result:
#: the report written at its checkout path. ``qualify`` never prints it, since its stdout lines are
#: fixed (AAP 0.6.4); the run-record writer adds it after the printed lines.
_REPORT_WRITTEN = f"report written: {_REPORT_RELATIVE}"
_MAX_RECORD_STRING = 4096


@dataclass(frozen=True, eq=False)
class RunRecord:
    """A validated run record: sanitized execution input, not authenticated capture evidence.

    It may force BLOCKED (failure-table row 0), supply the recorded criteria and the tested
    revision; it never establishes acceptance, raises a verdict or replaces a computed status.

    The accessors read ``data`` as validation left it. A record whose ``closeout`` is null has no
    close-out, and the close-out accessors then give their empty value rather than raising:
    ``None`` for the close-out itself, its decision, reason and tested revision and any named
    entry, ``()`` for its commands. The decision, reason and tested revision are also ``None``
    where a recorded close-out holds null for them.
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
        """``data["closeout"]`` as validation left it (:func:`validate_run_record`); ``None`` when
        the record has no close-out."""
        return self.data["closeout"]

    @property
    def closeout_decision(self) -> str | None:
        """The close-out's ``decision``, ``blocked`` or ``None``, the only values validation admits;
        ``blocked`` forces BLOCKED (failure-table row 0). ``None`` also when the record has no
        close-out."""
        return None if self.closeout is None else self.closeout["decision"]

    @property
    def closeout_reason(self) -> str | None:
        """The close-out's ``reason`` string, or ``None`` where the close-out holds null for it or
        the record has no close-out."""
        return None if self.closeout is None else self.closeout["reason"]

    @property
    def tested_sha(self) -> str | None:
        """The close-out's ``tested_sha``, the tested revision as a 40- or 64-digit lowercase hex
        object ID (:data:`_OBJECT_ID`), or ``None`` where the close-out holds null for it or the
        record has no close-out."""
        return None if self.closeout is None else self.closeout["tested_sha"]

    @property
    def closeout_commands(self) -> tuple[Mapping[str, Any], ...]:
        """The close-out's ``commands`` in recorded order, each with its ``argv``, ``exit_code``,
        ``summary`` and ``nodes``, its per-node outcomes; ``()`` when the record has no close-out.
        The named entries of :data:`_CLOSEOUT_ENTRIES` are not among them
        (:meth:`closeout_entry`)."""
        return () if self.closeout is None else tuple(self.closeout["commands"])

    def closeout_entry(self, name: str) -> Mapping[str, Any] | None:
        """The close-out's ``name`` command, one of :data:`_CLOSEOUT_ENTRIES`: ``aggregate_pass``,
        ``subject_pass``, ``cleanup``, ``verdict_replay``, ``report`` or ``report_replay``; None
        when it is not recorded or the record has no close-out. Each holds its ``argv``,
        ``exit_code`` and ``summary``, the two passes also their ``nodes``. The ``report`` entry's
        ``summary`` is the lines the command printed, followed by :data:`_REPORT_WRITTEN` where
        the report was observed written; a write failure records the command's
        ``python -m wpct qualify: error:`` line instead."""
        return None if self.closeout is None else self.closeout.get(name)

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
    schema.integer(value["exit_code"], f"{where}.exit_code", 0, _PROCESS_EXIT_MAX)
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


def _redacted_values(value: Any) -> Any:
    """``value``, a parsed JSON value of a run record, with each string value redacted for the
    outputs (:func:`_environment_redact`); object keys are the schema's own and are kept."""
    if isinstance(value, str):
        return _environment_redact(value)
    if isinstance(value, dict):
        return {key: _redacted_values(item) for key, item in value.items()}
    if isinstance(value, list):
        return [_redacted_values(item) for item in value]
    return value


def _holds_token(text: str, value: str) -> bool:
    """Whether ``value`` stands in ``text`` as a whole token, whatever its length.

    An occurrence counts unless the surrounding text continues it with a letter or digit at an end
    where ``value`` itself begins or ends with one, so ``ab`` stands in ``user ab``, ``ab-01`` and
    ``wpct_ab`` but not in ``about``: the same characters inside an ordinary word are not that
    value.
    """
    start = text.find(value)
    while start >= 0:
        end = start + len(value)
        joined_before = value[0].isalnum() and start > 0 and text[start - 1].isalnum()
        joined_after = value[-1].isalnum() and end < len(text) and text[end].isalnum()
        if not joined_before and not joined_after:
            return True
        start = text.find(value, start + 1)
    return False


def validate_run_record(
    obj: object, *, secrets: Iterable[str] = (), subject_values: Iterable[str] = ()
) -> RunRecord:
    """Validate a parsed run record against schema version 1 (AAP 0.5.1, 0.8.3).

    Unknown keys, wrong types and values outside their domains are refused: ``schema_version`` is
    the integer 1, an attempt's role is a driver role and its exit code a driver exit code (0 to
    2), and a recorded command's exit code is a process exit status (0 to 255). Every string is at
    most 4,096 characters, and no string may hold a secret value (``secrets``, the ``SODA_USER``
    and ``SODA_PASSWORD`` values) or a ``STUDYID`` or ``USUBJID`` value (``subject_values``: the
    Python outcome's and the external store's). A secret is refused at any length wherever it
    stands as a whole token (:func:`_holds_token`); a subject value wherever any of its byte forms
    stands in a string, inside a longer word included (:meth:`ProtectedValues.held_by`).

    The record returned holds every string value redacted for the outputs
    (:func:`_environment_redact`): a path of the checkout relative to it, and the password, the
    ``SODA_USER`` value, a SAS OnDemand home, the work root and the local home by their tokens.
    A string that redaction lengthens past 4,096 characters is refused as well, so the returned
    record validates again unchanged.

    Raises:
        ValueError: The record is invalid; the message names the field, never a value.
    """
    schema = _Schema()
    if not schema.object(obj, "the run record", _RUN_RECORD_KEYS):
        raise ValueError(f"invalid run record: {'; '.join(schema.problems)}")
    # 1.0 equals 1 and True equals 1 in Python, so the type must be exactly int.
    if type(obj["schema_version"]) is not int or obj["schema_version"] != 1:
        schema.problems.append("schema_version is not the integer 1")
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
        if item["role"] not in _ATTEMPT_ROLES:
            schema.problems.append(
                f"{label}.role is not {', '.join(_ATTEMPT_ROLES[:-1])} or {_ATTEMPT_ROLES[-1]}"
            )
        schema.integer(item["exit_code"], f"{label}.exit_code", 0, _DRIVER_EXIT_MAX)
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
        closeout,
        "closeout",
        ("decision", "reason", "tested_sha", "commands"),
        tuple(_CLOSEOUT_ENTRIES),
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
        for name, nodes in _CLOSEOUT_ENTRIES.items():
            if name in closeout:
                _check_command(schema, closeout[name], f"closeout.{name}", nodes=nodes)
    if schema.problems:
        raise ValueError(f"invalid run record: {'; '.join(schema.problems)}")
    strings = list(_strings_in(obj))
    if any(len(text) > _MAX_RECORD_STRING for text in strings):
        raise ValueError(
            f"invalid run record: a string is longer than {_MAX_RECORD_STRING} characters"
        )
    # Every protected value is checked, however short. A secret counts where it stands as a whole
    # token, and the joined text only skips the per-string search for a secret that occurs
    # nowhere; a subject value counts wherever any of its byte forms stands in a string.
    held_secrets = {value for value in secrets if value}
    subjects = ProtectedValues.of(subjects=subject_values)
    joined = "\n".join(strings)
    if any(
        value in joined and any(_holds_token(text, value) for text in strings)
        for value in held_secrets
    ) or any(subjects.held_by(text) for text in strings):
        raise ValueError("invalid run record: a string holds a secret or a subject value")
    # Every string value is then redacted as every message of the run is (_environment_redact),
    # so the outputs show a recorded path by its role token whatever the writer left; the redacted
    # strings keep within the limit too, so the record validates again unchanged.
    redacted = _redacted_values(json.loads(json.dumps(obj)))
    if any(len(text) > _MAX_RECORD_STRING for text in _strings_in(redacted)):
        raise ValueError(
            f"invalid run record: a string is longer than {_MAX_RECORD_STRING} characters once "
            "redacted"
        )
    return RunRecord(MappingProxyType(redacted))


def _secret_values() -> tuple[str, ...]:
    return tuple(
        value for value in (os.environ.get("SODA_USER"), os.environ.get("SODA_PASSWORD")) if value
    )


def read_run_record(path: str | os.PathLike[str], *, paths: RepoPaths | None = None) -> RunRecord:
    """Read and validate the run record at ``path``, which must lie outside the checkout.

    It is read through :func:`read_contained`, within the cap of a JSON document
    (:data:`_JSON_READ_LIMIT`), and checked for the ``SODA_USER`` and ``SODA_PASSWORD`` values the
    environment holds.

    Raises:
        ValueError: The path lies inside the checkout, the file cannot be read, or the record is
            not valid JSON or fails :func:`validate_run_record`.
    """
    paths = RepoPaths.checkout() if paths is None else paths
    absolute = Path(os.path.abspath(path))
    try:
        if absolute.resolve().is_relative_to(paths.repo_root.resolve()):
            raise ValueError("the run record must lie outside the checkout")
        data = read_contained(absolute.parent, absolute.name, limit=_JSON_READ_LIMIT)
    except (FileNotFoundError, InputDataError, OSError, RuntimeError) as exc:
        if _read_limit_of(exc) is not None:
            raise ValueError(
                "the run record cannot be read: it is larger than the "
                f"{_JSON_READ_LIMIT >> 20} MiB limit of a json file"
            ) from exc
        # Path.resolve raises RuntimeError for a symlink loop in the path.
        raise ValueError(f"the run record cannot be read: {type(exc).__name__}") from exc
    # Each parse failure names the run record; a decoder message names a position, never content.
    try:
        obj = _load_json(data)
    except UnicodeDecodeError as exc:
        raise ValueError(
            f"the run record is not valid JSON: it is not UTF-8 text at byte {exc.start}"
        ) from exc
    except json.JSONDecodeError as exc:
        raise ValueError(
            f"the run record is not valid JSON: {exc.msg}: line {exc.lineno} column {exc.colno}"
        ) from exc
    except RecursionError as exc:
        raise ValueError("the run record is not valid JSON: it nests too deeply") from exc
    except ValueError as exc:
        # The refusals of _load_json itself: a repeated key, a non-finite number or an over-long
        # integer.
        raise ValueError(f"the run record is not valid JSON: it {exc}") from exc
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


#: An underscore between two letters or digits, which can neither open nor close emphasis (GFM).
_INTRAWORD_UNDERSCORE = re.compile(r"(?<=[^\W_])_(?=[^\W_])")


def _quantity_text(text: str) -> str:
    """A Quantity ID byte for byte as the report's Not compared rows print it: literal when its
    only active characters are intraword underscores, otherwise literal Markdown through _md."""
    neutral = _INTRAWORD_UNDERSCORE.sub("x", text)
    return text if _md(neutral) == neutral else _md(text)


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


def _share(quantity: QuantityResult) -> float | None:
    """The share bit-identical, or None when undefined: no matched finite numeric cell, as for a
    discrete entry or one not evaluated (AAP 0.6.2)."""
    if quantity.finite_matched == 0:
        return None
    return quantity.bit_identical / quantity.finite_matched


def _share_text(quantity: QuantityResult) -> str:
    """The share bit-identical as text, ``<bit-identical>/<finite matched>``, or ``-``."""
    if _share(quantity) is None:
        return "-"
    return f"{quantity.bit_identical}/{quantity.finite_matched}"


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
        f"differing={quantity.differing} bit_identical_share={_share_text(quantity)} "
        f"max_ulp={_statistic(quantity.max_ulp)} "
        f"max_abs={_statistic(quantity.max_abs)} max_rel={_statistic(quantity.max_rel)} "
        f"matched_missing={quantity.matched_missing}"
    )


def _fields_compared(entry: CoverageEntry) -> str:
    """The coverage map's Fields compared text: the Python fields, as SAS against Python names
    where they differ, then each field compared exactly beside them against its SAS source."""
    if entry.sas_fields == entry.fields:
        compared = " ".join(entry.fields)
    else:
        compared = f"{' '.join(entry.sas_fields)} against {' '.join(entry.fields)}"
    exact = (f"{source} against {python}" for python, source in entry.discrete_fields)
    return "; ".join((compared, *exact))


def _sas_value_cell(
    entry: CoverageEntry, quantity: QuantityResult, result: QualificationResult
) -> str:
    if entry.subject:
        subject = result.subject_evidence
        if subject is None:
            return _md(quantity.not_evaluated_reason or "the external store was not admitted")
        if subject.status != "admitted":
            # Unread evidence has no per-stratum counts: the indexed figures, then the reason.
            return _md(
                f"{subject.role}, SHA-256 {subject.sha256}, {count_phrase(subject.rows, 'row')} as "
                "indexed; "
                f"per-stratum counts unavailable; {subject.status}: "
                f"{quantity.not_evaluated_reason or 'the external store was not admitted'}"
            )
        strata = ", ".join(f"{label}: {rows}" for label, rows in subject.strata_rows)
        return _md(
            f"{subject.role}, SHA-256 {subject.sha256}, {count_phrase(subject.rows, 'row')} "
            f"({strata}); {subject.status}"
        )
    if quantity.first_key_value is None:
        return _md(quantity.not_evaluated_reason or "no SAS value")
    # A key or a decoded value that holds a secret or a subject value in any byte form stands as a
    # note, never the value: admission scans the decoded native text, and the sample is checked
    # again where it is shown (ProtectedValues.held_by).
    protected = result.protected or ProtectedValues.of(_secret_values())
    parts = []
    for label, value in (
        ("first key", quantity.first_key_value),
        ("first differing", quantity.first_differing_value),
    ):
        if value is None:
            continue
        key, text, hex_digits = value
        if protected.held_by(key):
            key = _NOT_SHOWN_PROTECTED
        if protected.held_by(text):
            text = _NOT_SHOWN_PROTECTED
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
    return (
        _quantity_text(quantity.report_id),
        str(quantity.expected),
        str(quantity.matched) if evaluated else "not evaluated",
        str(quantity.differing) if evaluated else "-",
        _share_text(quantity),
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


#: The Project Guide's licensing note on SAS OnDemand for Academics, which the report repeats.
_LICENSING_NOTE = (
    "Licensing note (Project Guide): SAS OnDemand for Academics excludes commercial use without "
    "permission, so a licensed partner or customer session, or an approved trial, is the safer "
    "route."
)


def _run_record_lines(run_record: RunRecord | None, result: QualificationResult) -> list[str]:
    lines = ["### Branch and step 0 (recorded)", ""]
    if run_record is None:
        lines.extend(
            [
                (
                    "No run record was supplied, so the branch, the probe and the drift check are "
                    "not recorded."
                ),
                "",
                _LICENSING_NOTE,
            ]
        )
        return lines
    lines.append(
        f"- Branch: gate decision {_code(run_record.gate_decision)}: "
        f"{_md(run_record.gate_reason)} (recorded)"
    )
    lines.append(
        f"- Authorization: {_code(run_record.data['authorization'])}, the request's authorization "
        "of SAS execution on the account whose secrets it supplies, including the upload of the "
        f"repository's ADVS input (recorded). {_LICENSING_NOTE}"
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


def _introduction(result: QualificationResult) -> str:
    """The section's opening paragraph: how ``qualify`` works, then what this run did with it."""
    how = (
        "Generated by `python -m wpct qualify` in report mode (the full command is under Replay), "
        f"which runs the production {PROGRAM} driver once in memory before it opens any reference "
        "file."
    )
    compared = sum(quantity.evaluated for quantity in result.quantities)
    # Aliasing evidence that was not admitted leaves the rest of the evidence admitted.
    apart = (
        ", apart from aliasing evidence the findings below name,"
        if result.aliasing_evidence_reasons
        else ""
    )
    if result.row == "0":
        # Row 0 opens neither store, yet reads the shipped historical inputs; carried sections,
        # which leave the tolerance result unavailable, were not rendered from them.
        historical = (
            "the shipped 2016 log for the expected cell counts, and the shipped listings and logs "
            "with the default export directory for the tolerance result and the sections above"
            if result.tolerance_result is not None
            else "the shipped 2016 log, for the expected cell counts"
        )
        done = (
            "In this run the run record decided BLOCKED, so no capture evidence was opened or "
            "admitted (neither `--references` nor `--external-evidence` was opened) and no "
            f"quantity was compared. The historical SAS inputs were still read: {historical}."
        )
    elif not result.references_admitted:
        done = (
            "In this run no SAS evidence was admitted, so no quantity was compared; the findings "
            "below say why."
        )
    elif compared == 0:
        done = (
            f"In this run the SAS evidence was admitted{apart or ','} but no quantity was "
            "compared; the coverage map says why for each entry."
        )
    else:
        rest = (
            "."
            if compared == len(result.quantities)
            else "; the coverage map says why for each entry that was not."
        )
        quantities = count_phrase(
            compared,
            f"of {len(result.quantities)} in-scope quantities was compared",
            f"of {len(result.quantities)} in-scope quantities were compared",
        )
        done = (
            f"In this run the SAS evidence was admitted{apart} and {quantities} keyed, in both "
            f"directions and bit for bit{rest}"
        )
    if result.references_admitted and result.unestablished_aliasing:
        strata = ", ".join(label for label, _reason in result.unestablished_aliasing)
        done += (
            f" The SAS aliasing of {strata} is unestablished, so ALIASED was not compared there "
            f"and the verdict is BLOCKED (row {result.row})."
        )
    return f"{how} {done}"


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
        _introduction(result),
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
                _quantity_text(entry.report_id),
                _md(_fields_compared(entry)),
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
                f"{count_phrase(finding.cells, 'cell')}, maximum ULP "
                f"{_statistic(finding.ulp_max)}: {_md(finding.cause)}"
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
    if result.warnings_classified:
        lines.append(f"- Expected: {_md('; '.join(result.warnings_expected) or 'none')}")
        lines.append(f"- Unexpected: {_md('; '.join(result.warnings_unexpected) or 'none')}")
    else:
        unread = (
            "the run record decided BLOCKED, so no capture log was opened"
            if result.row == "0"
            else "the final session, program and HEX16 logs were not all admitted, so no warning "
            "was classified"
        )
        lines.extend(f"- {group}: not evaluated: {unread}" for group in ("Expected", "Unexpected"))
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
    lines.extend(f"- {_quantity_text(text)}" for text in not_in_scope)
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
    lines.extend(_replay_lines(result, run_record))
    return "\n".join(lines)


#: The committed golden folder, relative to ``python/wpct/`` where the replay commands run.
_GOLDEN_RELATIVE = f"reference/sas_exports/golden/{PROGRAM}"


def _replay_lines(result: QualificationResult, run_record: RunRecord | None) -> list[str]:
    """The replay commands of the branch that ran (AAP 0.6.7, 0.7.3), run from ``python/wpct/``.

    A run record whose gate or close-out decided blocked gives the BLOCKED form, any other the full
    form; without a run record the admission decides. The full form names the committed golden
    folder, wherever this run admitted it from, because the replay is of the committed references,
    and :data:`TRUSTED_MANIFEST_ENV`, the digest that folder is admitted under.
    The close-out outcomes of the verdict-only replay and of the report command are quoted from the
    run record where they are recorded. The report replay is the reader's check; the close-out's
    own replay records its byte comparison after the report commit, in the ``report_replay`` entry,
    which is never read here, so a replay from the record that holds it gives the same lines.
    """
    base = f"python -m wpct qualify --program {PROGRAM}"
    if run_record is None:
        blocked_form = not result.admitted
    else:
        blocked_form = _blocked_by_record(run_record) is not None
    if blocked_form:
        command = f'{base} --references "$WPCT_EMPTY_REFERENCES"'
        variables = "`WPCT_EMPTY_REFERENCES` set to a new, empty directory outside the checkout"
        expected = "is expected to print `verdict: BLOCKED` and exit 2 (row 1)"
    else:
        command = (
            f'{base} --references {_GOLDEN_RELATIVE} --external-evidence "$WPCT_EXTERNAL_EVIDENCE"'
        )
        # The committed folder is admitted only under the digest delivered from outside it.
        variables = (
            "`WPCT_EXTERNAL_EVIDENCE` set to the external evidence store, "
            f"`{TRUSTED_MANIFEST_ENV}` set to the SHA-256 of the committed `manifest.json` that "
            "the ODA driver recorded for the promoted stage, or that the user delivered for a "
            "supplied folder"
        )
        verdict_line = f"verdict: {result.verdict}{_release_label(result.release)}"
        expected = f"is expected to print {_code(verdict_line)} and exit {result.exit_code}"
    lines = [
        (
            f"- Verdict-only replay, offline: from `python/wpct/` at the tested revision, with "
            f"{variables}, run `{command}`. It needs no run record, opens no SAS session and "
            f"{expected}."
        )
    ]
    replay = None if run_record is None else run_record.closeout_entry("verdict_replay")
    if replay is None:
        lines.append(
            "- Its close-out run is not recorded in the run record, so no outcome of it is "
            "observed here."
        )
    else:
        printed = "; ".join(_code(line) for line in replay["summary"]) or "no summary line"
        lines.append(
            f"- Its close-out run, recorded before this report was generated: "
            f"{_code(' '.join(replay['argv']))} exited {replay['exit_code']} and printed "
            f"{printed} (recorded)."
        )
    if blocked_form:
        lines.append(
            "- No full-form replay is listed: this branch committed no golden references, and in "
            "a checkout without the golden folder's `manifest.json` the full form stops at row 1."
        )
    else:
        lines.append(
            "- Wherever the external evidence store is not available, this full-form replay of the "
            "committed references gives BLOCKED (row 5)."
        )
    lines.append(
        f"- Report replay, the reader's check of this report: in a worktree at the tested "
        f"revision, from `python/wpct/`, with {variables} and `WPCT_RUN_RECORD` set to the run "
        "record this report was generated from, kept outside the checkout, whose "
        "`closeout.tested_sha` is that revision, run "
        f'`{command} --run-record "$WPCT_RUN_RECORD" --report`, then compare the rewritten report '
        "byte for byte with the committed one. Unlike the verdict-only replay it needs that run "
        "record."
    )
    report_run = None if run_record is None else run_record.closeout_entry("report")
    if report_run is None:
        lines.append(
            "- The report command's close-out run is not recorded in the run record, so its exit "
            "is not observed here."
        )
    else:
        # The written line is the run-record writer's artefact result, never a line the command
        # printed, so it is quoted apart from the printed lines.
        summary = report_run["summary"]
        printed = (
            "; ".join(_code(line) for line in summary if line != _REPORT_WRITTEN)
            or "no summary line"
        )
        written = (
            f"the report is recorded as written to {_code(_REPORT_RELATIVE)}"
            if _REPORT_WRITTEN in summary
            else "the report is not recorded as written"
        )
        lines.append(
            "- The report command's close-out run at the tested revision, recorded before this "
            f"report was generated: {_code(' '.join(report_run['argv']))} exited "
            f"{report_run['exit_code']} and printed {printed}; {written} (recorded)."
        )
    lines.append(
        "- The close-out's report replay records its byte comparison after the report commit, in "
        "the run record's close-out (`report_replay`). This report never renders that entry, so "
        "adding it leaves the bytes a replay from the run record renders unchanged."
    )
    return lines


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
    scratch_outside: Iterable[str | os.PathLike[str] | None] = (),
    *,
    protected: ProtectedValues = ProtectedValues(),
) -> tuple[str | None, Mapping[str, Sequence[compare.ComparisonGroup]] | None, str | None]:
    """Render the existing sections as ``reproduce`` renders them, with the SAS exports of
    :func:`_load_exports`, or say why they cannot be: the run failed, or an input, a default
    export that cannot be read safely or holds a value of ``protected`` included, raised. A
    subject-level export is never loaded, so its sections say it was not supplied and no record
    key reaches them. The private copies of the exports lie outside the checkout and
    ``scratch_outside``."""
    failure, program_result = outcome
    if program_result is None:
        message = (
            failure.message
            if isinstance(failure, PythonRunFailure)
            else "the run produced no result"
        )
        return None, None, _environment_redact(f"the {PROGRAM} run failed: {message}", paths)
    try:
        tolerances = compare.load_tolerances(paths.tolerances_file)
        results: dict[str, ProgramResult] = {PROGRAM: program_result}
        try:
            with _withholding_record_keys(schemas.PROGRAM_07_07):
                results[schemas.PROGRAM_07_07] = wpct_f_07_07.run(wpct_f_07_07.Config(), paths)
        except AnalysisHalted as halt:
            results[schemas.PROGRAM_07_07] = ProgramResult.from_halt(halt)
        exports = _load_exports(loader_csvs, paths, scratch_outside, protected=protected)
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
        text = report.render_report(results, comparisons, _provenance_collect(paths), tolerances)
    except (InputDataError, OSError, ValueError) as exc:
        return None, None, _environment_redact(f"{type(exc).__name__}: {exc}", paths)
    return text, comparisons, None


def write_qualification_report(
    result: QualificationResult,
    run_record: RunRecord | None,
    outcome: tuple[PythonOutcome, ProgramResult | None],
    *,
    paths: RepoPaths | None = None,
    references: str | None = None,
    external_evidence: str | None = None,
) -> Path:
    """Write ``python/wpct/reports/equivalence_report.md``: the existing sections, then the
    qualification section (AAP 0.4.5, 0.7.3).

    ``outcome`` is :func:`run_python`'s pair. The existing sections are ``report.render_report``
    of both default runs, the 07.02 run reused, with the admitted loader CSVs (private copies of
    verified bytes) or the default export directory; a halted run renders as ``reproduce``
    renders it. They are carried byte for byte from
    ``git show HEAD:python/wpct/reports/equivalence_report.md``, minus any earlier qualification
    section, when ``outcome`` holds no ``ProgramResult``, as :func:`run_python` gives for a
    failure of kind ``error``, or when any ``InputDataError``, ``OSError`` or ``ValueError`` is
    raised while they are rendered fresh: loading the tolerances, running 07.07, loading the
    exports (a default export holding a value of ``result.protected`` included), parsing the
    shipped listings and logs, comparing, collecting the provenance or rendering. The section then
    says so, and that the current tolerance result is unavailable and why: the failure's class and
    its message, redacted (:func:`_environment_redact`), whatever tolerance result ``result``
    carries. ``references`` is the ``--references`` path as given; the private copies of the
    loader CSVs lie outside it, the ``external_evidence`` store and the checkout.

    The writer adds no wall-clock time, and the labels it makes itself are normalised: the
    ``references`` label is ``none admitted`` unless the comparisons ran on admitted references,
    else the path relative to the checkout or the role ``the --references directory (outside the
    checkout)``, and a note in place of a path holding a protected value; committed files are
    named by their index paths and external files by role and digest. Recorded text, the run
    record's reasons, commands and summary lines, is rendered Markdown escaped from the record as
    :func:`validate_run_record` returns it, every string redacted (:func:`_environment_redact`):
    a path of the checkout relative to it, and the ``SODA_USER`` value, a SAS OnDemand home, the
    work root and the local home by their tokens. That holds whoever built the record, so one
    made as ``RunRecord(data)`` is rendered as the same data read by :func:`read_run_record`
    would be. Identical inputs give identical bytes.

    The preconditions of ``--report`` hold for every caller and are checked first, before anything
    is rendered, copied or opened (AAP 0.4.5, 0.6.4): the report file is neither inside
    ``references`` nor inside ``external_evidence``; ``run_record`` is present, valid and holds no
    secret value and no subject value of ``result.protected`` (the Python outcome's and any
    store's), whatever record the run was given; and its tested revision is ``HEAD``.

    Raises:
        OutputPathError: The report path is or lies inside ``references`` or
            ``external_evidence``; ``run_record`` is missing, fails validation or holds a secret
            or subject value; it names no tested revision, git cannot give ``HEAD`` or
            ``HEAD`` differs from it; the write guard (``vet_fixed_destination``) or the report's
            opener (:func:`_open_report`) refuses the report path, before an existing file is
            truncated; or the temporary directory for the private copies lies inside the
            checkout or a store.
        OSError: The report cannot be written, or the carried report cannot be read from git.
    """
    paths = RepoPaths.checkout() if paths is None else paths
    refusal = _report_refusal(references, external_evidence, paths)
    if refusal is None:
        refusal = _record_refusal(run_record, result)
    if refusal is None and run_record is not None:
        # The record is rendered as validation returns it, redacted, whoever built it (AAP 0.5.8).
        # _record_refusal has just validated it under the same secrets, so this cannot fail.
        run_record = _redacted_record(run_record)
        refusal = _revision_refusal(run_record, paths)
    if refusal is not None:
        raise OutputPathError(paths.report_file, os.path.realpath(paths.report_file), refusal)
    # The stores as the preconditions saw them: one moved into the report's place while the report
    # is rendered is still known by its device and inode when the report is written.
    stores = _report_protected(references, external_evidence)
    existing, comparisons, carried = _existing_sections(
        outcome,
        result.loader_csvs,
        paths,
        (references, external_evidence),
        protected=result.protected or ProtectedValues.of(_secret_values()),
    )
    if existing is None:
        blob = show_head_report(paths.repo_root)
        if blob is None:
            raise OSError("the committed report cannot be read from HEAD for the carried sections")
        existing = _strip_section(blob.decode("utf-8"))
        # Carried sections are no fresh result, so the section says why the current tolerance
        # result is unavailable: counts a caller attached for --json are not shown beside them,
        # and the verdict criterion is refreshed without them (AAP 0.4.5).
        result = _with_tolerance(result, None, run_record)
    else:
        result = _with_tolerance(result, compare.count_statuses(comparisons[PROGRAM]), run_record)
    if references is None or not result.references_admitted:
        shown = "none admitted"
    else:
        role = "the --references directory (outside the checkout)"
        shown = _shown_path(references, paths, role)
        if shown != role:
            # The path relative to the checkout is checked itself, so where the checkout lies
            # never changes the report's bytes (AAP 0.4.5).
            protected = result.protected or ProtectedValues.of(_secret_values())
            shown = _shown_references(shown, protected)
    section = _qualification_section(
        result, run_record, carried, _not_in_scope(comparisons), paths, shown
    )
    payload = (existing.rstrip("\n") + "\n\n" + section + "\n").encode("utf-8")
    target = paths.report_file
    resolved = vet_fixed_destination(target, paths)
    stores = (*stores, *_report_protected(references, external_evidence))
    _write_new_file(_open_report(paths, stores, (references, external_evidence)), payload)
    return resolved


# --- Command line: python -m wpct qualify (AAP 0.6.4) ---------------------------------------------

_PROG = "python -m wpct qualify"
_LOG_FORMAT = "%(levelname)s: %(name)s: %(message)s"


#: The diagnostics argparse gives after ``argument NAME: `` that quote no command-line value.
_ARGUMENT_COUNT_PROBLEM = re.compile(r"expected (?:one|at most one|at least one|\d+) arguments?")
_NOT_ALLOWED_WITH = "not allowed with argument "


class UsageParser(argparse.ArgumentParser):
    """An argument parser whose usage diagnostics never show a value given on the command line.

    argparse quotes the values it rejects: an invalid choice or type, the explicit argument of an
    option that takes none, an ambiguous or unexpected option and unrecognized arguments. Such a
    value can be a credential typed by mistake, and once argparse has quoted and escaped it, it
    takes forms that no masking of its literal text finds. Each diagnostic therefore names the
    option and the kind of error and leaves the value out (:func:`_usage_without_values`), and
    unrecognized arguments are counted, never shown. ``qualify`` and the ODA driver share this
    rule (AAP 0.5.5, 0.6.4). :meth:`usage_error` writes the line: here argparse's ``PROG: error:``
    line with exit status 2; each program's parser writes its own.
    """

    def parse_args(  # type: ignore[override]
        self, args: Sequence[str] | None = None, namespace: argparse.Namespace | None = None
    ) -> argparse.Namespace:
        parsed, unrecognized = self.parse_known_args(args, namespace)
        if unrecognized:
            self.usage_error(f"unrecognized arguments: {len(unrecognized)} not shown")
        return parsed

    def error(self, message: str) -> NoReturn:
        self.usage_error(_usage_without_values(self, message))

    def usage_error(self, problem: str) -> NoReturn:
        """Write ``problem``, which holds no argument value, as the usage-error line; exit 2."""
        self.exit(2, f"{self.prog}: error: {problem}\n")


def _usage_without_values(parser: argparse.ArgumentParser, message: str) -> str:
    """argparse's usage ``message`` with every value given on the command line left out.

    A message of a form argparse writes keeps the option it names and the kind of error, without
    the quoted value: ``argument --mode: invalid choice (choose from probe, control,
    instrumented)``, ``argument --timeout-seconds: invalid int value``, ``argument --report:
    ignored explicit argument (it takes no value)``, ``ambiguous option (could match --help,
    --mode)``. A message that quotes no value, such as a missing required option, is kept as it
    is. Option names and choices are the parser's, never read from the message, and a message of
    any other form is replaced whole, so no unforeseen wording can echo a value.
    """
    actions = {
        "/".join(action.option_strings): action
        for action in parser._actions
        if action.option_strings
    }
    options = {option for action in actions.values() for option in action.option_strings}
    head, separator, rest = message.partition(": ")
    if not separator:
        return "invalid arguments"
    if head.startswith("argument "):
        action = actions.get(head.removeprefix("argument "))
        if action is None:
            return "invalid arguments"
        if action.choices is not None and rest.startswith("invalid choice: "):
            return f"{head}: invalid choice (choose from {', '.join(map(str, action.choices))})"
        type_name = getattr(action.type, "__name__", None)
        if type_name is not None and rest.startswith(f"invalid {type_name} value: "):
            return f"{head}: invalid {type_name} value"
        if rest.startswith("ignored explicit argument "):
            return f"{head}: ignored explicit argument (it takes no value)"
        if _ARGUMENT_COUNT_PROBLEM.fullmatch(rest) or (
            rest.startswith(_NOT_ALLOWED_WITH) and rest[len(_NOT_ALLOWED_WITH) :] in actions
        ):
            return message
        return f"{head}: invalid value"
    if head == "the following arguments are required":
        if all(name in actions for name in rest.split(", ")):
            return message
        return "a required argument is missing"
    if head == "ambiguous option":
        _given, could, matches = rest.rpartition(" could match ")
        if could and all(match in options for match in matches.split(", ")):
            return f"ambiguous option (could match {matches})"
        return "ambiguous option"
    if head in ("unexpected option string", "unrecognized arguments"):
        return f"{head}: not shown"
    return "invalid arguments"


class _Parser(UsageParser):
    """``qualify``'s parser: a usage error is one redacted stderr line, written by :func:`_fail`,
    with exit status 2, and it never shows an argument value (:class:`UsageParser`)."""

    def usage_error(self, problem: str) -> NoReturn:
        raise SystemExit(_fail(problem))


def _build_parser() -> _Parser:
    parser = _Parser(
        prog=_PROG,
        usage=(
            f"%(prog)s [-h] --program {PROGRAM} --references DIR [--evidence PATH] "
            "[--external-evidence DIR] [--json PATH] [--report --run-record PATH]"
        ),
        allow_abbrev=False,
        description=(
            f"Qualify the Python {PROGRAM} port against SAS at full 8-byte precision: run the "
            "production driver in memory, admit the reference evidence and issue one verdict."
        ),
        epilog=(
            f"exit status: {EXIT_PASS} for {EXACT_PASS} or {RESIDUE_PASS}; {EXIT_FAIL} for "
            f"{FAIL_LOGIC} or {FAIL_NUMERIC}; {EXIT_BLOCKED} for {BLOCKED}, a usage error (one "
            "stderr line) or an I/O error."
        ),
    )
    parser.add_argument("--program", required=True, metavar="PROGRAM", help=f"only {PROGRAM}")
    parser.add_argument(
        "--references",
        required=True,
        metavar="DIR",
        help=(
            "the golden references folder. Its manifest.json is admitted only when its SHA-256 "
            f"equals ${TRUSTED_MANIFEST_ENV}: the digest the ODA driver printed for the stage "
            "promoted into DIR, or the one the user delivered for a supplied folder. Without it, "
            f"or on a mismatch, the verdict is {BLOCKED}, however DIR is committed"
        ),
    )
    parser.add_argument(
        "--evidence",
        metavar="PATH",
        help=(
            "recomputation_evidence.json (default: the file DIR's evidence index binds, "
            "DIR/recomputation_evidence.json as the driver stages it); an explicit PATH must "
            "hold the same bytes"
        ),
    )
    parser.add_argument(
        "--external-evidence",
        metavar="DIR",
        default=os.environ.get("WPCT_EXTERNAL_EVIDENCE") or None,
        help=(
            "the external evidence store of the subject-level files (default: "
            "$WPCT_EXTERNAL_EVIDENCE; an empty value of either supplies no store). Without a "
            f"store full admission is {BLOCKED}: the golden folder alone cannot qualify the "
            "program"
        ),
    )
    parser.add_argument(
        "--json",
        metavar="PATH",
        dest="json_path",
        help=(
            "also write the result as one JSON object to PATH, a new file created exclusively: an "
            "existing name is refused, never replaced. PATH may not lie inside --references or "
            "--external-evidence, be the report or the run-record file, or lie inside the "
            "checkout outside python/wpct/outputs/; a '..' component or a link on its way is "
            "refused. Every refusal is made before the run"
        ),
    )
    report_mode = parser.add_argument_group(
        "report mode",
        "--report and --run-record require each other. Together they regenerate "
        f"{_REPORT_RELATIVE}, which may not lie inside --references or --external-evidence.",
    )
    report_mode.add_argument(
        "--report", action="store_true", help="regenerate the equivalence report"
    )
    report_mode.add_argument(
        "--run-record",
        metavar="PATH",
        help=(
            "the run record, a file outside the checkout, validated before the run, where its "
            "closeout.tested_sha must also equal HEAD, or nothing is written"
        ),
    )
    return parser


#: The characters that can break an output line or rewrite it: the C0 and C1 controls, line
#: breaks among them, and the Unicode line and paragraph separators.
_LINE_BREAKING = re.compile(r"[\x00-\x1f\x7f-\x9f\u2028\u2029]")


def _one_line(text: str) -> str:
    """``text`` as one output line: each character that can break or rewrite a line becomes a
    space and every other character is kept, so no value can forge another line (AAP 0.6.4)."""
    return _LINE_BREAKING.sub(" ", text)


def _fail(message: str) -> int:
    shown = " ".join(_one_line(_environment_redact(message)).split())
    print(f"{_PROG}: error: {shown}", file=sys.stderr)
    return EXIT_BLOCKED


def _inside(path: Path, root: str | os.PathLike[str] | None) -> bool:
    """Whether the resolved ``path`` is or lies below ``root``, links in ``root`` resolved.

    ``os.path.realpath`` resolves as ``Path.resolve`` does but leaves a symlink loop unresolved
    instead of raising, so a looping store path, which admission refuses with its reason, is
    never an exception here.
    """
    if root is None:
        return False
    container = Path(os.path.realpath(root))
    return path == container or path.is_relative_to(container)


def _report_refusal(
    references: str | os.PathLike[str] | None,
    external_evidence: str | os.PathLike[str] | None,
    paths: RepoPaths,
) -> str | None:
    """Why the report destination is refused, or None (AAP 0.6.4).

    ``qualify`` never writes into either reference store, so the fixed report file may neither be
    nor lie inside ``references`` (``--references``) or ``external_evidence``
    (``--external-evidence``), compared once links are resolved. The command line asks before any
    work, and :func:`write_qualification_report` asks again before it renders or opens anything.
    """
    try:
        resolved = Path(os.path.abspath(paths.report_file)).resolve()
        for option, root in (
            ("--references", references),
            ("--external-evidence", external_evidence),
        ):
            if _inside(resolved, root):
                return f"the report destination lies inside {option}"
    except (OSError, RuntimeError):
        return "the report destination or a reference store cannot be resolved"
    return None


def _record_refusal(run_record: RunRecord | None, result: QualificationResult) -> str | None:
    """Why ``run_record`` cannot stand behind a report, or None (AAP 0.4.5, 0.8.3).

    A report needs a run record that passes :func:`_run_record_problem` against the protections of
    ``result`` (``result.protected``, the secrets and the subject values of the Python outcome and
    of any store read): the check :func:`run_qualification` makes of the record it ran with, on
    every path row 0 included, made here of the record the report is written from, which the run
    may never have seen. A record built without validation is validated here. A run whose own
    record was refused (``result.run_record_problem``) gives no report either.
    """
    if not isinstance(run_record, RunRecord):
        return "the report needs a validated run record (--run-record), and none was given"
    return _run_record_problem(run_record, result.protected) or result.run_record_problem


def _run_record_problem(run_record: RunRecord, protected: ProtectedValues | None) -> str | None:
    """Why ``run_record`` is invalid, or None (AAP 0.8.3): it fails :func:`validate_run_record`
    with the secret values the environment holds and the subject values of ``protected``: the
    ``STUDYID`` and ``USUBJID`` values of the Python outcome and of an external store that was
    read (:attr:`QualificationResult.protected`).

    Each byte form ``protected`` keeps of a subject value (:func:`protected_value_forms`) is
    sought as the text it reads as in UTF-8, ``surrogateescape`` kept: the value itself, or its
    JSON-escaped or Latin-1 form, each wherever it stands in a string, as
    :func:`validate_run_record` seeks a subject value. With ``protected`` None, or with neither a
    Python outcome nor a store read, the subject part is vacuous.
    """
    subjects = (
        ()
        if protected is None
        else tuple(form.decode("utf-8", "surrogateescape") for form in protected.subject_forms)
    )
    data = run_record.data
    try:
        validate_run_record(
            dict(data) if isinstance(data, Mapping) else data,
            secrets=_secret_values(),
            subject_values=subjects,
        )
    except ValueError as exc:
        return str(exc)
    return None


def _redacted_record(run_record: RunRecord) -> RunRecord:
    """``run_record`` as :func:`validate_run_record` returns it, with the secret values the
    environment holds: every string redacted for the outputs (:func:`_environment_redact`), so a
    record built as ``RunRecord(data)`` shows a path of the checkout relative to it and the
    password, the ``SODA_USER`` value, a SAS OnDemand home, the work root and the local home by
    their tokens, as one from :func:`read_run_record` does. Redaction leaves a redacted record as
    it is, so a record :func:`read_run_record` returned comes back with equal data.

    Raises:
        ValueError: The record is invalid (:func:`validate_run_record`).
    """
    data = run_record.data
    return validate_run_record(
        dict(data) if isinstance(data, Mapping) else data, secrets=_secret_values()
    )


def _revision_refusal(run_record: RunRecord, paths: RepoPaths) -> str | None:
    """Why a report from ``run_record`` cannot be bound to ``HEAD``, or None (AAP 0.4.5, 0.7.3):
    the record names no tested revision (``closeout.tested_sha``), git cannot give ``HEAD``, or
    ``HEAD`` differs from it. The command line asks once the record is read, before the run, and
    :func:`write_qualification_report` asks again before it renders or opens anything."""
    if run_record.tested_sha is None:
        return (
            "the run record names no tested revision (closeout.tested_sha), so the report "
            "cannot be bound to HEAD"
        )
    head, problem = resolve_head(paths.repo_root)
    if head is None:
        return (
            "HEAD cannot be determined, so it cannot be checked against the run record's "
            f"tested revision: {problem}"
        )
    if run_record.tested_sha != head:
        return "HEAD differs from the run record's tested revision"
    return None


def _json_protected(args: argparse.Namespace, paths: RepoPaths) -> tuple[_Protected, ...]:
    """The directories a ``--json`` destination may not lie in, as they are now (AAP 0.4.3): both
    reference stores, and the checkout everywhere but below ``python/wpct/outputs/``. The report
    file and the run record are existing files the exclusive create never replaces."""
    stores = "the --json destination lies inside --references or --external-evidence"
    return (
        *_protected_directory(args.references, stores),
        *_protected_directory(args.external_evidence, stores),
        *_protected_directory(
            paths.repo_root,
            "the --json destination lies inside the checkout outside python/wpct/outputs/",
            paths.outputs_dir,
        ),
    )


def _json_refusal(
    target: str,
    args: argparse.Namespace,
    paths: RepoPaths,
    protected: Sequence[_Protected] = (),
) -> str | None:
    """Why the ``--json`` destination is refused, or None (AAP 0.4.3).

    Every refusal detectable before the run is made here, so none follows a printed verdict: the
    placement rules on the resolved path, then the descriptor walk to the parent under the
    ``protected`` directories (:func:`_json_protected`) and the absence of the name
    (:func:`_vet_exclusive`). The exclusive create still decides at write time, under these
    directories and those the stores and the checkout name then (:func:`_create_placed`).
    """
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
    try:
        _vet_exclusive(target, protected)
    except (OutputPathError, OSError) as exc:
        return f"cannot write --json: {exc}"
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
                "bit_identical_share": _share(quantity),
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
    # Strict JSON: every statistic is finite or null, and allow_nan=False refuses any other.
    text = json.dumps(payload, sort_keys=True, ensure_ascii=True, indent=2, allow_nan=False)
    return (text + "\n").encode("ascii")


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
        *(
            f"reason: {reason.kind}: {' '.join(_one_line(reason.text).split())}"
            for reason in result.reasons
        ),
    ]
    # One key: value line each: a value such as the --references path as given cannot break its
    # line or forge another (AAP 0.6.4).
    print("\n".join(_one_line(line) for line in lines))


def main(argv: Sequence[str] | None = None) -> int:
    """Run ``python -m wpct qualify`` on ``argv`` (``sys.argv[1:]`` when None), without the word
    ``qualify``, and return its exit code.

    ``--help`` prints the usage and returns 0 before any run, so 0 alone is no PASS. After a run,
    0 is EXACT PASS or RESIDUE PASS, 1 is FAIL (logic) or FAIL (numeric) and 2 is BLOCKED; a
    usage error, a refused check and an I/O error also return 2.

    Callers may rely on this order:

    - No result line reaches stdout, and neither ``--json`` nor the report is written, until the
      arguments, the report destination, the run record (its schema, its tested revision against
      ``HEAD`` and its subject values) and the ``--json`` destination have passed their checks.
    - The result lines are printed before ``--json`` is created, and ``--json`` before the report
      is written; a destination that cannot then be written leaves the printed lines standing.
    - Evidence faults are reasons of the failure table, never errors. A refusal, and an I/O, path,
      parser or memory error that no step turns into a reason, ends the run with one redacted
      stderr line and exit 2, never a traceback (AAP 0.6.4).
    """
    try:
        return _main(argv)
    except MemoryError as exc:
        # Only the message is kept: the traceback holds the frames, and so the buffers, that
        # exhausted memory, and they are released before the line is written.
        exhausted = str(exc) or "out of memory"
    except (
        OSError, ValueError, OverflowError, RuntimeError, InputDataError, OutputPathError
    ) as exc:
        return _fail(f"qualification stopped: {type(exc).__name__}: {exc}")
    return _fail(f"qualification stopped: MemoryError: {exhausted}")


def _main(argv: Sequence[str] | None) -> int:
    """The steps of :func:`main`, in its fixed order."""
    try:
        args = _build_parser().parse_args(list(sys.argv[1:] if argv is None else argv))
    except SystemExit as exc:
        return exc.code if isinstance(exc.code, int) else EXIT_BLOCKED
    if args.program != PROGRAM:
        return _fail(f"--program accepts only {PROGRAM}")
    if not args.references.strip():
        return _fail("--references must not be empty")
    for option, value in (
        ("--evidence", args.evidence),
        ("--json", args.json_path),
        ("--run-record", args.run_record),
    ):
        if value is not None and not value.strip():
            return _fail(f"{option} must not be empty")
    if args.report != (args.run_record is not None):
        return _fail("--report and --run-record require each other")
    if args.external_evidence is not None and not args.external_evidence.strip():
        # An empty value supplies no store, as an empty $WPCT_EXTERNAL_EVIDENCE does, and is never
        # the working directory: the full-form replay passes --external-evidence
        # "$WPCT_EXTERNAL_EVIDENCE", which gives BLOCKED (row 5) where that store is unavailable.
        args.external_evidence = None
    logging.basicConfig(level=logging.WARNING, format=_LOG_FORMAT, stream=sys.stderr)
    paths = RepoPaths.checkout()
    run_record = None
    if args.report:
        refusal = _report_refusal(args.references, args.external_evidence, paths)
        if refusal is not None:
            return _fail(refusal)
        try:
            run_record = read_run_record(args.run_record, paths=paths)
        except ValueError as exc:
            return _fail(str(exc))
        # The tested revision needs only the run record and git, so a report that cannot be bound
        # to HEAD is refused here, before any verdict is printed (AAP 0.4.5, 0.7.3).
        refusal = _revision_refusal(run_record, paths)
        if refusal is not None:
            return _fail(refusal)
    json_protected: tuple[_Protected, ...] = ()
    if args.json_path is not None:
        json_protected = _json_protected(args, paths)
        refusal = _json_refusal(args.json_path, args, paths, json_protected)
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
    if result.run_record_problem is not None:
        # The run record holds a subject value of the Python outcome or of a store that was read,
        # on any path row 0 included, so it is invalid: neither the stdout lines, nor --json with
        # its recorded criteria, nor the report is written (AAP 0.8.3).
        return _fail(result.run_record_problem)
    if args.json_path is not None:
        stores = (args.references, args.external_evidence)
        result = _with_tolerance(
            result,
            tolerance_result(
                outcome[1],
                result.loader_csvs,
                paths,
                stores,
                protected=result.protected or ProtectedValues.of(_secret_values()),
            ),
            run_record,
        )
    _print_result(result)
    if args.json_path is not None:
        # The stores and the checkout as they were before the run and as they are now: a directory
        # moved into the destination's place meanwhile is still known by what it is.
        placement = (*json_protected, *_json_protected(args, paths))
        try:
            _create_placed(args.json_path, _json_payload(result), placement)
        except (OutputPathError, OSError) as exc:
            return _fail(f"cannot write --json: {exc}")
    if args.report:
        try:
            write_qualification_report(
                result,
                run_record,
                outcome,
                paths=paths,
                references=args.references,
                external_evidence=args.external_evidence,
            )
        except (OutputPathError, OSError) as exc:
            return _fail(f"cannot write the report: {exc}")
    return result.exit_code
