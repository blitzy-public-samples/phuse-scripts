"""Tests of ``python -m wpct qualify``, the full-precision WPCT-F.07.02 checker (AAP 0.6, 0.7.2).

Unit under test: ``wpct.qualify`` (``run_qualification``, ``validate_references``, ``main``,
``ulp_distance`` and ``write_qualification_report``), reached directly and through the
``qualify`` pre-dispatch of ``wpct.__main__.main``.

Synthetic data tests the checker only and never counts as SAS evidence (AAP 0.1.2). Every
SAS-side table, intermediate, HEX16 pattern, log, listing and diff of the reference fixture is
generated from one base: the default run's own in-memory frames, the shipped 2016 log and listing,
and the repository's program, launcher and RUNBOOK at ``HEAD``. Its git runs in a fixture
repository under pytest's temporary storage: the checkout's history plus a baseline commit with the
launcher RUNBOOK section 11 starts from and a capture commit with the checkout's ``HEAD`` tree,
the fixture's ``git_sha_tested``. The missing-value patterns of
``decoder_check`` are synthetic NaN patterns the fixture defines, and the release labels are
synthetic labels. No value is a claimed SAS value, so a passing verdict here shows only that the
verdict and exit-code rules hold, as the synthetic export controls of ``test_sas_exports.py`` show
only that the loader and comparator work.

Contract checked:

- The nominal fixture, bit-identical to the Python outcome on every compared cell, gives EXACT
  PASS with exit 0, the 14 coverage-map quantities in report order and the release label beside
  the verdict; ``residue_threshold_ulps: 4`` is printed and ``RESIDUE_THRESHOLD_ULPS`` stays 4.
- Each case of the failure table (AAP 0.6.4) mutates one thing in a fresh copy of that fixture
  and asserts the verdict, the exit code and the failure-table row that decided it, so no case
  passes through an earlier row by accident. One differing bit in an in-scope numeric prevents
  EXACT PASS even inside ``tolerances.json`` (request case 1).
- Key coverage is checked in both directions, each direction on its own, and rows pair by key
  only: the Python, HEX16, native and baseline rows, reordered apart, still give EXACT PASS, and a
  difference among reordered rows is found at its own key (AAP 0.6.1).
- Conditions of several rows at once are decided by the first matching row, and the reasons of
  the others are reported beside it (AAP 0.6.4).
- A run record whose gate or close-out decided ``blocked`` gives BLOCKED without opening
  ``--references`` or ``--external-evidence``.
- Also checked: the committed-scope validation subset, the CLI reachability, the unchanged
  ``reproduce`` command, the deterministic report with its fallback and BLOCKED forms, the
  exclusive ``--json`` writer and its refusals, the SAS boundary of the production entry point
  and of the checker, and the one teardown deadline of the ODA driver's worker tree.
- When ``python/wpct/reference/sas_exports/golden/WPCT-F.07.02/manifest.json`` is committed, its
  hashes, row counts and keys match and committed-scope validation returns no reason; otherwise
  that test skips, naming the accepted-capture criterion.

Write policy (AAP 0.8.3): nothing is written into the checkout. Fixtures and outputs go under
pytest's ``tmp_path``, reports only through the ``write_paths`` fixture, and the checkout report is
proved unchanged with ``file_state`` wherever a refused write could have reached it. The session
frames of ``conftest.py`` are copied before any mutation. No test imports saspy or imports the ODA
driver into the test process (its worker-tree teardown runs in a fresh interpreter, against a
stand-in clock and tree), opens a network connection or reads a credential: the SAS OnDemand and
evidence variables are removed from the environment of every test and subprocess.
"""

from __future__ import annotations

import argparse
import builtins
import contextlib
import copy
import csv
import errno
import fcntl
import hashlib
import io
import json
import logging
import math
import os
import re
import shlex
import shutil
import signal
import subprocess
import sys
from collections.abc import Callable, Iterator, Mapping, Sequence
from dataclasses import dataclass, field, replace
from pathlib import Path
from types import MappingProxyType, SimpleNamespace
from typing import Any

import numpy as np
import pandas as pd
import pytest
import statsmodels.api as sm
from scipy import stats as distributions

import wpct.__main__ as cli
from wpct import compare, provenance, qualify, sas_reference, schemas
from wpct.errors import AnalysisHalted
from wpct.paths import REPORT_RELATIVE, RepoPaths
from wpct.programs import ProgramResult, wpct_f_07_02
from wpct.schemas import PROGRAM_07_02

#: Variables the tests never read: the SAS OnDemand login and host, and the evidence locations
#: whose values would otherwise become ``--external-evidence`` and run-record defaults.
_HERMETIC_ENV = (
    "SODA_USER",
    "SODA_PASSWORD",
    "SODA_IOM_HOST",
    "WPCT_EXTERNAL_EVIDENCE",
    "WPCT_RUN_RECORD",
    "WPCT_ODA_WORK",
    "WPCT_EMPTY_REFERENCES",
)
_SUBPROCESS_TIMEOUT = 900

_GOLDEN = "golden"
_EXTERNAL = "external"
_ATTEMPTS = MappingProxyType(
    {"final": "capture-01", "control": "control-01", "baseline": "baseline-01"}
)
#: The redaction tokens and the one synthetic string each stands for in every raw copy.
_RAW_VALUES = MappingProxyType(
    {
        "<ODA_HOME>": "/home/u0000000",
        "<SODA_USER>": "synthetic-user",
        "<WORK_ROOT>": "/srv/wpct-oda-synthetic",
        "<HOME>": "/home/synthetic",
    }
)
_ODA_ROOT = "<ODA_HOME>/wpct-oda-synthetic"
#: Synthetic release labels of the fixture's environment records and manifest; not a SAS release.
_SYSVLONG = "9.04.01M8P022223"
_SAS_STAT = "15.3"
_HOST = "synthetic-host"
_NUMFMT = "BEST16."
_STARTED = "2026-12-01T00:00:00Z"

_PROGRAM_RELATIVE = f"whitepapers/WPCT/{PROGRAM_07_02}.sas"
_LAUNCHER_RELATIVE = f"python/wpct/reference/sas_capture/{PROGRAM_07_02}_capture.sas"
_RUNBOOK_RELATIVE = "python/wpct/reference/sas_capture/RUNBOOK.md"
_ADVS_RELATIVE = "data/adam/cdisc/advs.xpt"
_QUALIFICATION_TITLE = f"## {PROGRAM_07_02} qualification"
#: Why the reference fixture cannot be built without git; it fails setup, never skips, because
#: the committed-reference test's is the only skip the suite permits (AAP 0.7.2).
_GIT_REQUIRED = (
    "the reference fixture binds git_sha_tested to a commit its own git repository builds on the "
    "checkout's HEAD, so it needs git on PATH and a checkout with a HEAD commit"
)
_NO_COMMITTED_REFERENCES = "accepted-capture criterion not met: no committed references"
#: The verdicts and exit codes of the request's verdict table and failure table (AAP 0.1.2,
#: 0.6.4), written as literals so every case holds ``qualify`` to the contract rather than to its
#: own constants.
_EXACT, _RESIDUE = "EXACT PASS", "RESIDUE PASS"
_LOGIC, _NUMERIC, _BLOCKED = "FAIL (logic)", "FAIL (numeric)", "BLOCKED"
_PASS, _FAIL, _STOP = 0, 1, 2


@pytest.fixture(autouse=True)
def _hermetic_environment(monkeypatch: pytest.MonkeyPatch) -> None:
    """Remove the SAS OnDemand and evidence variables, so no test reads a credential and
    ``--external-evidence`` has no environment default."""
    for name in _HERMETIC_ENV:
        monkeypatch.delenv(name, raising=False)


def _subprocess_env() -> dict[str, str]:
    return {name: value for name, value in os.environ.items() if name not in _HERMETIC_ENV}


# --- Bit patterns and the independent ULP oracle --------------------------------------------------


def _bits(value: object) -> int:
    return int(np.float64(value).view(np.uint64))


def _from_bits(pattern: int) -> float:
    return float(np.uint64(pattern).view(np.float64))


def _hex16(pattern: int) -> str:
    return f"{pattern:016x}"


def _oracle_key(pattern: int) -> int:
    """The ordered key of AAP 0.6.2, written out here so ``qualify.ulp_distance`` is checked
    against it rather than against itself."""
    return pattern if pattern >> 63 == 0 else -(pattern & 0x7FFF_FFFF_FFFF_FFFF)


def _oracle_ulp(a: int, b: int) -> int:
    return abs(_oracle_key(a) - _oracle_key(b))


def _moved(value: float, steps: int) -> float:
    """``value`` moved ``steps`` adjacent binary64 values away from zero (a nonzero ``value``)."""
    assert value != 0 and math.isfinite(value)
    return _from_bits(_bits(value) + steps)


def _sha256(data: bytes) -> str:
    return hashlib.sha256(data).hexdigest()


def _int_text(value: object) -> str:
    number = float(value)
    assert number.is_integer(), "a key or setting expected integer-valued is not"
    return str(int(number))


# --- Synthetic decoder patterns ------------------------------------------------------------------

#: The 28 SAS missing codes in the order ``decoder_check`` labels them.
_MISSING_CODES = (".", "._", *(f".{letter}" for letter in "ABCDEFGHIJKLMNOPQRSTUVWXYZ"))
#: The fixture's own NaN pattern of each missing code: sign 1, exponent all ones and a nonzero,
#: code-specific top mantissa byte. They are synthetic; a real capture's patterns come from its
#: own decoder check.
_MISSING_PATTERNS: Mapping[str, int] = MappingProxyType(
    {
        code: 0xFFF0_0000_0000_0000 | ((0x80 + number) << 44)
        for number, code in enumerate(_MISSING_CODES)
    }
)
#: A NaN pattern the decoder table does not hold.
_UNVERIFIED_NAN = 0x7FF8_0000_0000_0001


# --- CSV text -------------------------------------------------------------------------------------


def _csv_bytes(header: Sequence[str], rows: Sequence[Sequence[str]]) -> bytes:
    """One header row, comma separators, LF line ends and no index column, as ASCII."""
    buffer = io.StringIO()
    writer = csv.writer(buffer, lineterminator="\n")
    writer.writerow(header)
    writer.writerows(rows)
    return buffer.getvalue().encode("ascii")


def _read_csv(path: Path) -> tuple[list[str], list[list[str]]]:
    rows = [row for row in csv.reader(io.StringIO(path.read_bytes().decode("latin-1"))) if row]
    return rows[0], rows[1:]


def _write_csv(path: Path, header: Sequence[str], rows: Sequence[Sequence[str]]) -> None:
    path.write_bytes(_csv_bytes(header, rows))


def _number_text(value: float, code: str | None) -> str:
    """A numeric CSV cell as ``BEST16.`` would bound it: at most 15 significant digits here, the
    missing code for a missing value."""
    if code is not None:
        return code
    return format(float(value), ".15g")


# --- Synthetic SAS tables, each generated from the base -------------------------------------------


@dataclass
class _Native:
    """What the replaced ``qualify._read_native`` returns for one native file's bytes."""

    frame: pd.DataFrame
    markers: dict[str, list[str | None]]
    columns: list[qualify.NativeColumn]

    def table(self) -> qualify.NativeTable:
        return qualify.NativeTable(
            self.frame.copy(deep=True),
            MappingProxyType({name: tuple(values) for name, values in self.markers.items()}),
            tuple(self.columns),
        )

    def copy(self) -> _Native:
        return _Native(
            self.frame.copy(deep=True),
            {name: list(values) for name, values in self.markers.items()},
            list(self.columns),
        )


@dataclass
class _Table:
    """One synthetic SAS table: SAS-typed columns, values, and each numeric cell's missing code."""

    spec: qualify.ReferenceTable
    columns: tuple[tuple[str, str], ...]
    frame: pd.DataFrame
    codes: dict[str, list[str | None]]

    def pattern(self, column: str, row: int) -> int:
        code = self.codes[column][row]
        return _MISSING_PATTERNS[code] if code is not None else _bits(self.frame[column].iat[row])

    def hex16(self) -> bytes:
        """The HEX16 file: key columns as text, ``<KEY>_hex16`` of each numeric key, then every
        other numeric column as 16 lowercase digits, most significant byte first."""
        kinds = dict(self.columns)
        key = self.spec.key
        numeric_keys = [name for name in key if kinds[name] == "num"]
        values = [name for name, kind in self.columns if kind == "num" and name not in key]
        header = [*key, *(f"{name}_hex16" for name in numeric_keys), *values]
        rows = []
        for row in range(len(self.frame)):
            texts = [
                _int_text(self.frame[name].iat[row])
                if kinds[name] == "num"
                else str(self.frame[name].iat[row]).rstrip(" ")
                for name in key
            ]
            rows.append(
                texts + [_hex16(self.pattern(name, row)) for name in (*numeric_keys, *values)]
            )
        return _csv_bytes(header, rows)

    def csv(self) -> bytes:
        """The CSV ``%wpct_export_csv`` writes: a launcher export's ``vars=`` columns, every
        other table's columns in storage order."""
        kinds = dict(self.columns)
        header = list(
            qualify.LAUNCHER_CSV_COLUMNS.get(self.spec.name, [name for name, _ in self.columns])
        )
        rows = [
            [
                _number_text(self.frame[name].iat[row], self.codes[name][row])
                if kinds[name] == "num"
                else str(self.frame[name].iat[row])
                for name in header
            ]
            for row in range(len(self.frame))
        ]
        return _csv_bytes(header, rows)

    def native(self) -> _Native:
        """Numeric columns 8 bytes wide, character columns as wide as their longest value."""
        columns = []
        for name, kind in self.columns:
            width = 8
            if kind == "char":
                width = max(
                    (len(str(value).encode("latin-1")) for value in self.frame[name]), default=0
                )
            columns.append(qualify.NativeColumn(name, kind, max(width, 1)))
        markers = {name: list(self.codes[name]) for name, kind in self.columns if kind == "num"}
        return _Native(self.frame.copy(deep=True), markers, columns)


def _table(spec_name: str, frame: pd.DataFrame, extra_numeric: Sequence[str] = ()) -> _Table:
    """``frame`` in the column order and SAS types of ``qualify.REFERENCE_TABLES[spec_name]``; a
    missing number is the code ``.``."""
    spec = qualify.REFERENCE_TABLES[spec_name]
    columns = tuple((column.name, column.type) for column in spec.columns)
    columns += tuple((name, "num") for name in extra_numeric)
    data: dict[str, object] = {}
    codes: dict[str, list[str | None]] = {}
    for name, kind in columns:
        if kind == "num":
            numbers = frame[name].to_numpy(dtype="float64")
            data[name] = numbers
            codes[name] = ["." if math.isnan(number) else None for number in numbers]
        else:
            data[name] = [str(value) for value in frame[name]]
    return _Table(spec, columns, pd.DataFrame(data), codes)


def _stratum_mask(frame: pd.DataFrame, paramcd: str, atptn: float) -> np.ndarray:
    return ((frame["PARAMCD"] == paramcd) & (frame["ATPTN"] == atptn)).to_numpy(dtype=bool)


def _stratum_label(paramcd: str, atptn: float) -> str:
    return f"{paramcd}/{_int_text(atptn)}"


def _glm_input_name(paramcd: str, atptn: float) -> str:
    return f"glm_input_{paramcd}_{_int_text(atptn)}"


def _sas_estimates(estimates: pd.DataFrame, response: str) -> pd.DataFrame:
    """The ODS ParameterEstimates shape of the base estimates.

    ``Biased`` follows its documented meaning: with a singular design, the intercept and every
    level of an effect that has an aliased level are not uniquely estimable.
    """
    biased = []
    for position in range(len(estimates)):
        stratum = _stratum_mask(
            estimates, estimates["PARAMCD"].iat[position], estimates["ATPTN"].iat[position]
        )
        aliased = set(estimates.loc[stratum & estimates["ALIASED"].to_numpy(dtype=bool), "EFFECT"])
        effect = estimates["EFFECT"].iat[position]
        biased.append(1.0 if aliased and (effect == "INTERCEPT" or effect in aliased) else 0.0)
    return pd.DataFrame(
        {
            "PARAMCD": estimates["PARAMCD"],
            "ATPTN": estimates["ATPTN"],
            "Dependent": response,
            "Parameter": estimates["PARAMETER"],
            "Estimate": estimates["ESTIMATE"],
            "Biased": biased,
            "StdErr": estimates["STDERR"],
            "tValue": estimates["TVALUE"],
            "Probt": estimates["PROBT"],
        }
    )


def _summary_sums(anadata: pd.DataFrame, stats: pd.DataFrame, response: str) -> pd.DataFrame:
    """SUM, CSS and USS per BY group over its sorted non-missing values, and ``_FREQ_`` as the
    group's record count, the operands ``summary.proc_summary`` builds."""
    rows = []
    change = anadata[response].to_numpy(dtype="float64")
    for position in range(len(stats)):
        key = stats.iloc[position]
        group = (
            _stratum_mask(anadata, key["PARAMCD"], key["ATPTN"])
            & (anadata["AVISITN"] == key["AVISITN"]).to_numpy(dtype=bool)
            & (anadata["TRTPN"] == key["TRTPN"]).to_numpy(dtype=bool)
        )
        values = np.sort(change[group][~np.isnan(change[group])])
        total = css = uss = math.nan
        if values.size:
            total = np.add.reduce(values)
            deviation = values - total / values.size
            css = np.add.reduce(deviation * deviation)
            uss = np.add.reduce(values * values)
        rows.append(
            {
                "PARAMCD": key["PARAMCD"],
                "ATPTN": key["ATPTN"],
                "AVISITN": key["AVISITN"],
                "TRTPN": key["TRTPN"],
                "AVISIT": key["AVISIT"],
                "trtp_short": key["trtp_short"],
                "_TYPE_": 0.0,
                "_FREQ_": float(group.sum()),
                "sum": float(total),
                "css": float(css),
                "uss": float(uss),
            }
        )
    return pd.DataFrame(rows)


def _glm_inputs(anadata: pd.DataFrame) -> dict[tuple[str, float], pd.DataFrame]:
    """Each stratum's analysis records in the order PROC SUMMARY and PROC GLM read them, sorted
    stably by ``AVISITN TRTPN`` as the program sorts them, numbered by ``_WPCT_SEQ``."""
    inputs = {}
    for paramcd, atptn in qualify.STRATA:
        stratum = anadata[_stratum_mask(anadata, paramcd, atptn)]
        ordered = stratum.sort_values(["AVISITN", "TRTPN"], kind="mergesort").reset_index(drop=True)
        ordered["_WPCT_SEQ"] = np.arange(1, len(ordered) + 1, dtype="float64")
        inputs[(paramcd, atptn)] = ordered
    return inputs


def _sse(response: np.ndarray, columns: Sequence[np.ndarray]) -> float:
    """The residual sum of squares of a least-squares fit of ``response`` on ``columns``."""
    matrix = np.column_stack(columns)
    coefficients = np.linalg.lstsq(matrix, response, rcond=None)[0]
    residual = response - matrix @ coefficients
    return float(residual @ residual)


def _probf(value: float, numerator: float, denominator: float) -> float:
    return float(distributions.f.sf(value, numerator, denominator))


def _glm_tables(
    inputs: Mapping[tuple[str, float], pd.DataFrame],
    estimates: pd.DataFrame,
    config: wpct_f_07_02.Config,
) -> dict[str, tuple[pd.DataFrame, tuple[str, ...]]]:
    """The GLM intermediates of each stratum, from its endpoint complete cases and the base fit.

    Returns each table's frame and its extra numeric columns (the ``XPX`` and ``InvXPX`` matrix
    columns). The InvXPX row and column of an aliased parameter are zero bits, as SAS's
    generalized inverse leaves them, so the replica fit establishes the base's aliasing. The
    WHERE, CLASS and MODEL texts are those the launcher records from the program's statements.
    """
    response, covariate, treatment = config.c_var, config.b_var, config.tn_var
    texts = {
        "WPCT_WHERE": f"avisitn = {_int_text(config.e_visn)}",
        "WPCT_CLASS": f'{treatment} (ref="{_int_text(config.ref_trtn)}")',
        "WPCT_MODEL": f"{response} = {covariate} {treatment} / solution",
    }
    names = ("glm_overallanova", "glm_fitstatistics", "glm_modelanova", "glm_classlevels")
    rows: dict[str, list[dict[str, object]]] = {
        name: [] for name in (*names, "glm_nobs", "glm_xpx", "glm_invxpx")
    }
    matrix_names: tuple[str, ...] = ()
    for (paramcd, atptn), frame in inputs.items():
        stratum = {"PARAMCD": paramcd, "ATPTN": atptn}
        read = (frame["AVISITN"] == float(config.e_visn)).to_numpy(dtype=bool)
        used = read.copy()
        for name in (response, covariate, treatment):
            used &= ~np.isnan(frame[name].to_numpy(dtype="float64"))
        data = frame[used]
        y = data[response].to_numpy(dtype="float64")
        fit = estimates[_stratum_mask(estimates, paramcd, atptn)]
        design = []
        for effect, level in zip(fit["EFFECT"], fit["LEVEL"], strict=True):
            if effect == "INTERCEPT":
                design.append(np.ones(len(data)))
            elif level:
                levels = data[treatment].to_numpy(dtype="float64")
                design.append((levels == float(level)).astype("float64"))
            else:
                design.append(data[covariate].to_numpy(dtype="float64"))
        x = np.column_stack(design)
        retained = ~fit["ALIASED"].to_numpy(dtype=bool)
        estimate = fit["ESTIMATE"].to_numpy(dtype="float64")
        residual = y - x @ estimate
        sse = float(residual @ residual)
        n, rank = len(y), int(retained.sum())
        sst = float(((y - y.mean()) ** 2).sum())
        treatment_columns = [
            column
            for column, level, kept in zip(design, fit["LEVEL"], retained, strict=True)
            if level and kept
        ]
        sse_covariate = _sse(y, [np.ones(n), data[covariate].to_numpy(dtype="float64")])
        sse_treatment = _sse(y, [np.ones(n), *treatment_columns])
        dfm, dfe = rank - 1, n - rank
        mse, ssm = sse / dfe, sst - sse
        rows["glm_overallanova"].extend(
            [
                {
                    **stratum,
                    "Dependent": response,
                    "Source": "Model",
                    "DF": dfm,
                    "SS": ssm,
                    "MS": ssm / dfm,
                    "FValue": ssm / dfm / mse,
                    "ProbF": _probf(ssm / dfm / mse, dfm, dfe),
                },
                {
                    **stratum,
                    "Dependent": response,
                    "Source": "Error",
                    "DF": dfe,
                    "SS": sse,
                    "MS": mse,
                    "FValue": math.nan,
                    "ProbF": math.nan,
                },
                {
                    **stratum,
                    "Dependent": response,
                    "Source": "Corrected Total",
                    "DF": n - 1,
                    "SS": sst,
                    "MS": math.nan,
                    "FValue": math.nan,
                    "ProbF": math.nan,
                },
            ]
        )
        rows["glm_fitstatistics"].append(
            {
                **stratum,
                "Dependent": response,
                "RSquare": ssm / sst,
                "CV": 100 * math.sqrt(mse) / float(y.mean()),
                "RootMSE": math.sqrt(mse),
                "DepMean": float(y.mean()),
            }
        )
        terms = len(treatment_columns)
        for hypothesis, source, ss, df in (
            (1, covariate, sst - sse_covariate, 1),
            (1, treatment, sse_covariate - sse, terms),
            (3, covariate, sse_treatment - sse, 1),
            (3, treatment, sse_covariate - sse, terms),
        ):
            rows["glm_modelanova"].append(
                {
                    **stratum,
                    "Dependent": response,
                    "HypothesisType": float(hypothesis),
                    "Source": source,
                    "DF": df,
                    "SS": ss,
                    "MS": ss / df,
                    "FValue": ss / df / mse,
                    "ProbF": _probf(ss / df / mse, df, dfe),
                }
            )
        # ClassLevels lists the levels in design order, the REF= level last, as PROC GLM wrote it on
        # SAS 9.04.01M9P060525 with SAS/STAT 15.4 for `class trtpn (ref="0")` ("54 81 0").
        others = sorted(set(data[treatment].to_numpy(dtype="float64")) - {float(config.ref_trtn)})
        levels = [*others, float(config.ref_trtn)]
        rows["glm_classlevels"].append(
            {
                **stratum,
                "Class": treatment,
                "Levels": float(len(levels)),
                "Values": " ".join(_int_text(level) for level in levels),
            }
        )
        for label, count in (
            ("Number of Observations Read", int(read.sum())),
            ("Number of Observations Used", int(used.sum())),
        ):
            rows["glm_nobs"].append(
                {
                    **stratum,
                    "Label": label,
                    "N": count,
                    "NObsUsed": int(used.sum()),
                    "NObsRead": int(read.sum()),
                    "SumFreqsUsed": int(used.sum()),
                    "SumFreqsRead": int(read.sum()),
                    "Label1": label,
                    "nvalue1": count,
                    "DependentVariables": response,
                    **texts,
                }
            )
        parameters = [*fit["PARAMETER"], response]
        matrix_names = tuple(parameter.replace(" ", "_") for parameter in parameters)
        augmented = np.column_stack([x, y])
        cross = augmented.T @ augmented
        kept = np.flatnonzero(retained)
        size = len(fit)
        inverse = np.zeros((size + 1, size + 1))
        inverse[np.ix_(kept, kept)] = np.linalg.inv(x[:, kept].T @ x[:, kept])
        inverse[:size, size] = estimate
        inverse[size, :size] = estimate
        inverse[size, size] = sse
        for position, parameter in enumerate(parameters):
            rows["glm_xpx"].append(
                {**stratum, "Parameter": parameter, **dict(zip(matrix_names, cross[position]))}
            )
            rows["glm_invxpx"].append(
                {**stratum, "Parameter": parameter, **dict(zip(matrix_names, inverse[position]))}
            )
    tables = {name: (pd.DataFrame(rows[name]), ()) for name in (*names, "glm_nobs")}
    for name in ("glm_xpx", "glm_invxpx"):
        tables[name] = (pd.DataFrame(rows[name]), matrix_names)
    return tables


def _decoder_check() -> _Table:
    """``decoder_check``: the five finite values and the 28 missing codes, labelled by value."""
    labels = list(qualify.DECODER_LABELS)
    values = [math.nan if label in _MISSING_CODES else float(label) for label in labels]
    table = _table("decoder_check", pd.DataFrame({"LABEL": labels, "VALUE": values}))
    table.codes["VALUE"] = [label if label in _MISSING_CODES else None for label in labels]
    return table


# --- Text artefacts: logs, listings and diffs ----------------------------------------------------


def _substitute(text: str) -> str:
    """The raw copy of a redacted text: each token replaced by its one synthetic string."""
    for token, value in _RAW_VALUES.items():
        text = text.replace(token, value)
    return text


def _git_blob(repo_root: Path, relative: str) -> bytes:
    """``git cat-file blob HEAD:<relative>``, read-only, run in the checkout without the SAS
    OnDemand and evidence variables, as every child process of this module is. While a test holds
    the fixture repository, git runs in it, and its ``HEAD`` has the checkout's ``HEAD`` tree."""
    git = shutil.which("git")
    assert git is not None, _GIT_REQUIRED
    completed = subprocess.run(
        [git, "-C", str(repo_root), "cat-file", "blob", f"HEAD:{relative}"],
        cwd=repo_root,
        env=_subprocess_env(),
        stdin=subprocess.DEVNULL,
        capture_output=True,
        check=True,
        timeout=60,
    )
    return completed.stdout


def _lines(text: str) -> list[str]:
    lines = text.split("\n")
    if lines and lines[-1] == "":
        lines.pop()
    return lines


def _lf_text(lines: Sequence[str]) -> str:
    return "".join(f"{line}\n" for line in lines)


def _append_block(name: str, base: str, source: str, extra: Sequence[str] = ()) -> list[str]:
    """One capture append of the staged copy, as the launcher's writer emits it."""
    length = "  length PARAMCD $8 ATPTN 8;"
    if extra:
        length = "  length PARAMCD $8 ATPTN 8 WPCT_WHERE WPCT_CLASS WPCT_MODEL $200;"
    return [
        f"data work._wpct_{name};",
        length,
        '  PARAMCD = "&&paramcd_val&pdx";',
        "  ATPTN = &&atptn_val&tdx;",
        *extra,
        f"  set {source};",
        "run;",
        f"%wpct_append(base=wpctcap.{base}, data=work._wpct_{name}, rc=&syserr)",
    ]


#: The statements the instrumented staged copy inserts after each anchor line of the program, as
#: the launcher's staged-copy writer writes them [WPCT-F.07.02_capture.sas:1441-1520].
_INSERTS: Mapping[int, tuple[str, ...]] = MappingProxyType(
    {
        262: ("output out=work._wpct_sums sum=sum css=css uss=uss;",),
        274: (
            (
                "ods output overallanova=work._wpct_oa fitstatistics=work._wpct_fs "
                "modelanova=work._wpct_ma classlevels=work._wpct_cl nobs=work._wpct_nobs;"
            ),
        ),
        280: (
            *_append_block("pe", "parameter_estimates", "&css_pval_ds"),
            *_append_block("oa", "glm_overallanova", "work._wpct_oa"),
            *_append_block("fs", "glm_fitstatistics", "work._wpct_fs"),
            *_append_block("ma", "glm_modelanova", "work._wpct_ma"),
            *_append_block("cl", "glm_classlevels", "work._wpct_cl"),
            *_append_block(
                "nobs",
                "glm_nobs",
                "work._wpct_nobs",
                (
                    '  WPCT_WHERE = "&endpoint_definition";',
                    '  WPCT_CLASS = "&tn_var (ref=""&ref_trtn"")";',
                    '  WPCT_MODEL = "&c_var = &b_var &tn_var / solution";',
                ),
            ),
            "data wpctcap.glm_input_&&paramcd_val&pdx.._&&atptn_val&tdx;",
            "  set css_nexttimept;",
            "  _WPCT_SEQ = _n_;",
            "run;",
        ),
        308: (
            *_append_block("stats", "css_stats", "css_stats"),
            *_append_block("sums", "summary_sums", "work._wpct_sums"),
        ),
    }
)


def _staged_copy(
    program: Sequence[str], attempt: str, folder: str, inserts: Mapping[int, Sequence[str]]
) -> list[str]:
    """The program with its path settings at lines 85 and 126 filled, plus ``inserts``."""
    staged = []
    for number, line in enumerate(program, 1):
        indent = line[: len(line) - len(line.lstrip(" "))]
        if number == 85:
            staged.append(
                f"{indent}%util_access_test_data(advs, local={_ODA_ROOT}/{attempt}/repo/data/adam/"
                "cdisc/) ;"
            )
        elif number == 126:
            staged.append(f"{indent}%let outputs_folder = {_ODA_ROOT}/{attempt}/{folder}/pdf;")
        else:
            staged.append(line)
        staged.extend(f"{indent}{text}" for text in inserts.get(number, ()))
    return staged


def _settings_copy(launcher: bytes, attempt: str) -> bytes:
    """The committed launcher with ``wpct_repo``, ``wpct_workdir`` and ``wpct_numfmt`` filled, as
    the driver uploads it; every other byte is the committed one."""
    text = launcher.decode("latin-1")
    root = f"{_substitute(_ODA_ROOT)}/{attempt}"
    settings = (
        (r"^(%let wpct_repo\s*=)\s*;", rf"\g<1> {root}/repo;"),
        (r"^(%let wpct_workdir\s*=)\s*;", rf"\g<1> {root}/work;"),
        (r"^(%let wpct_numfmt\s*=\s*)[^;\s]+;", rf"\g<1>{_NUMFMT};"),
    )
    for pattern, replacement in settings:
        text, count = re.subn(pattern, replacement, text, flags=re.MULTILINE)
        assert count == 1, f"the launcher has no setting line matching {pattern}"
    return text.encode("latin-1")


def _runbook_diff(runbook: bytes) -> bytes:
    """The baseline-to-capture launcher diff the RUNBOOK records: every fenced ``diff`` block of
    its section 11, as ``qualify`` compares it; empty when the section has none."""
    text = runbook.decode("latin-1")
    flags = re.MULTILINE | re.DOTALL
    section = re.search(r"^### 11\..*?(?=^### |\Z)", text, flags=flags)
    blocks = []
    if section is not None:
        blocks = re.findall(r"^```diff\n(.*?)^```", section.group(), flags=flags)
    if not blocks:
        return b""
    header = f"--- a/{_LAUNCHER_RELATIVE}\n+++ b/{_LAUNCHER_RELATIVE}\n"
    return (header + "".join(blocks)).encode("latin-1")


# --- The fixture repository: the checkout's history plus a baseline and a capture commit -------

#: Variables that point git at another repository, work tree, index or object store. None reaches
#: a git the fixture starts in the checkout, and the fixture repository's git gets its own.
_GIT_LOCATION_ENV = (
    "GIT_DIR",
    "GIT_WORK_TREE",
    "GIT_INDEX_FILE",
    "GIT_COMMON_DIR",
    "GIT_OBJECT_DIRECTORY",
    "GIT_ALTERNATE_OBJECT_DIRECTORIES",
)
#: A fixed identity and date for the synthetic commits, so one checkout HEAD always gives the same
#: commit ids, whatever the user's git configuration.
_FIXTURE_COMMITTER = MappingProxyType(
    {
        "GIT_AUTHOR_NAME": "WPCT synthetic fixture",
        "GIT_AUTHOR_EMAIL": "wpct-fixture@example.invalid",
        "GIT_AUTHOR_DATE": "2026-12-01T00:00:00Z",
        "GIT_COMMITTER_NAME": "WPCT synthetic fixture",
        "GIT_COMMITTER_EMAIL": "wpct-fixture@example.invalid",
        "GIT_COMMITTER_DATE": "2026-12-01T00:00:00Z",
    }
)
#: The launcher diff between two commits, as ``git diff`` writes it with every setting that could
#: change its bytes given on the command line, which is how the driver commits it and admission
#: recomputes it (AAP 0.5.8).
_LAUNCHER_DIFF_ARGS = (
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
)


@dataclass(frozen=True)
class FixtureRepository:
    """A git repository under pytest's temporary storage whose history is the checkout's history
    plus synthetic commits on top of its ``HEAD``; the checkout's own repository is never written.

    It borrows the checkout's objects through ``objects/info/alternates`` and stores only what it
    adds. ``baseline``, when present, is the checkout's ``HEAD`` tree with the launcher RUNBOOK
    section 11 starts from: the committed section 11 hunks reverse-applied by ``git apply`` to the
    ``HEAD`` launcher. ``head``, the fixture's ``git_sha_tested`` and the repository's ``HEAD``,
    has the checkout's ``HEAD`` tree and ``baseline`` (or the checkout's ``HEAD``) as its parent.
    The checkout's ``HEAD`` cannot serve: no commit of its history has the launcher section 11
    starts from, so the diff it records has no baseline revision there (AAP 0.5.5, 0.5.8).
    """

    git_dir: Path
    work_tree: Path
    head: str
    baseline: str | None

    def install(self, monkeypatch: pytest.MonkeyPatch) -> None:
        """Make every git started until ``monkeypatch`` is undone run in this repository."""
        monkeypatch.setenv("GIT_DIR", str(self.git_dir))
        monkeypatch.setenv("GIT_WORK_TREE", str(self.work_tree))

    def launcher_diff(self, old: str, new: str) -> bytes:
        """The launcher diff from ``old`` to ``new`` as git writes it in this repository."""
        return _fixture_git(
            self.git_dir, self.work_tree, *_LAUNCHER_DIFF_ARGS, old, new, "--", _LAUNCHER_RELATIVE
        )


def _fixture_git(
    git_dir: Path | None,
    work_tree: Path,
    *args: str,
    stdin: bytes | None = None,
    index: Path | None = None,
) -> bytes:
    """``git <args>`` in the repository ``git_dir`` over ``work_tree``, or in the checkout at
    ``work_tree`` for None, with the fixture's committer and, if given, its own index; its stdout.
    A git that fails names the command and what git said."""
    git = shutil.which("git")
    assert git is not None, _GIT_REQUIRED
    env = {name: value for name, value in _subprocess_env().items() if name not in _GIT_LOCATION_ENV}
    env.update(_FIXTURE_COMMITTER)
    if git_dir is not None:
        env.update(GIT_DIR=str(git_dir), GIT_WORK_TREE=str(work_tree))
    if index is not None:
        env["GIT_INDEX_FILE"] = str(index)
    feed: dict[str, Any] = {"stdin": subprocess.DEVNULL} if stdin is None else {"input": stdin}
    completed = subprocess.run(
        [git, *args],
        cwd=work_tree,
        env=env,
        capture_output=True,
        check=False,
        timeout=120,
        **feed,
    )
    assert completed.returncode == 0, (
        f"{_GIT_REQUIRED}: git {shlex.join(args)} exited with status {completed.returncode}: "
        f"{completed.stderr.decode('utf-8', 'replace').strip()}"
    )
    return completed.stdout


def _fixture_object(git_dir: Path | None, work_tree: Path, *args: str, **options: Any) -> str:
    """The one object id ``git <args>`` prints (:func:`_fixture_git`)."""
    printed = _fixture_git(git_dir, work_tree, *args, **options).decode("ascii").strip()
    assert re.fullmatch(r"[0-9a-f]{40}|[0-9a-f]{64}", printed), (args, printed)
    return printed


def build_fixture_repository(
    directory: Path, repo_root: Path, *, baseline: bool
) -> FixtureRepository:
    """Build a :class:`FixtureRepository` under the empty ``directory`` for the checkout at
    ``repo_root``, with the RUNBOOK section 11 baseline commit when ``baseline`` is true.

    Writes happen only under ``directory``: the checkout is read through ``rev-parse`` and
    ``cat-file`` with no repository variable inherited, and the alternates file only lets the new
    repository read its objects.
    """
    checkout_head = _fixture_object(None, repo_root, "rev-parse", "--verify", "HEAD^{commit}")
    objects = _fixture_git(
        None, repo_root, "rev-parse", "--path-format=absolute", "--git-path", "objects"
    )
    _fixture_git(None, directory, "init", "--quiet", str(directory / "repository"))
    git_dir = directory / "repository" / ".git"
    (git_dir / "objects" / "info" / "alternates").write_bytes(objects.strip() + b"\n")
    parent, found = checkout_head, None
    if baseline:
        runbook = _fixture_git(
            None, repo_root, "cat-file", "blob", f"{checkout_head}:{_RUNBOOK_RELATIVE}"
        )
        patch = _runbook_diff(runbook)
        assert patch, "RUNBOOK section 11 records no launcher diff to build the baseline from"
        index = directory / "baseline.index"
        _fixture_git(git_dir, repo_root, "read-tree", checkout_head, index=index)
        _fixture_git(
            git_dir,
            repo_root,
            "apply",
            "--cached",
            "--reverse",
            "--unidiff-zero",
            "--whitespace=nowarn",
            stdin=patch,
            index=index,
        )
        tree = _fixture_object(git_dir, repo_root, "write-tree", index=index)
        parent = found = _fixture_object(
            git_dir,
            repo_root,
            "commit-tree",
            "--no-gpg-sign",
            "-p",
            checkout_head,
            "-m",
            "WPCT synthetic fixture: the baseline launcher RUNBOOK section 11 starts from",
            tree,
        )
    head = _fixture_object(
        git_dir,
        repo_root,
        "commit-tree",
        "--no-gpg-sign",
        "-p",
        parent,
        "-m",
        "WPCT synthetic fixture: the capture revision, with the checkout's HEAD tree",
        f"{checkout_head}^{{tree}}",
    )
    _fixture_git(git_dir, repo_root, "update-ref", "--no-deref", "HEAD", head)
    _fixture_git(git_dir, repo_root, "read-tree", head)
    return FixtureRepository(git_dir=git_dir, work_tree=repo_root, head=head, baseline=found)


def _included_body(log_lines: Sequence[str]) -> tuple[int, list[str]]:
    """The 2016 log from its first echoed source line, each echo in the ``%include / source2``
    form (``<n>  +<source>``) that opens the program region; and the 0-based start line."""
    start = next(
        (number for number, line in enumerate(log_lines) if re.match(r"\d+ ", line)), None
    )
    assert start is not None, (
        "log contract: the shipped 2016 log echoes no source line (`<n> <source>`), so the "
        "fixture cannot open the program region of its capture logs"
    )
    body = []
    for line in log_lines[start:]:
        echo = re.fullmatch(r"(\d+)( +)(.*)", line)
        if echo and not echo[3].startswith("!"):
            body.append(f"{echo[1]}{echo[2]}+{echo[3]}")
        elif re.fullmatch(r"\d+", line):
            body.append(f"{line}          +")
        else:
            body.append(line)
    return start, body


#: The record that ends a step of the 2016 log, ``NOTE: DATA statement used`` or ``NOTE:
#: PROCEDURE <name> used``, before its timing lines; group 1 is the procedure's name.
_STEP_END = re.compile(r"NOTE: (?:DATA statement|PROCEDURE (\w+)) used \(Total process time\):")


def _with_instrumentation(
    body: list[str], start: int, stats: pd.DataFrame, checkpoint: tuple[str, int]
) -> list[str]:
    """``body`` with one capture append step after the PROC DATASETS step that directly follows
    the step of the 2016 log checkpoint ``checkpoint`` (data set, occurrence); its records name
    only reserved objects, so they are excluded.

    The shipped log must state the checkpoint's data-set note at its pinned line, end that step,
    then run and end one PROC DATASETS step. Anything else fails, naming the record sought,
    rather than raising a bare error or placing the append after a later step.
    """
    dataset, occurrence = checkpoint
    label = f"log checkpoint {dataset}#{occurrence}"
    spec = next(
        (
            spec
            for spec in sas_reference.LOG_CHECKPOINT_MAP[PROGRAM_07_02]
            if (spec.SAS_DATASET, spec.OCCURRENCE) == checkpoint
        ),
        None,
    )
    assert spec is not None, f"log contract: LOG_CHECKPOINT_MAP names no {label}"
    anchor = f"NOTE: The data set WORK.{dataset} has "
    position = spec.line - 1 - start
    assert 0 <= position < len(body) and body[position].startswith(anchor), (
        f"log contract: 2016 log line {spec.line} of {label} is not the note '{anchor}...'"
    )
    ends = [number for number in range(position, len(body)) if _STEP_END.match(body[number])]
    assert ends, f"log contract: the step of {label} (2016 log line {spec.line}) never ends"
    following = _STEP_END.match(body[ends[1]]) if len(ends) > 1 else None
    assert following is not None and following[1] == "DATASETS", (
        f"log contract: the step after that of {label} (2016 log line {spec.line}) is not one "
        "ending 'NOTE: PROCEDURE DATASETS used (Total process time):'"
    )
    position = ends[1] + 1
    while position < len(body) and body[position].startswith(("      real time", "      cpu time")):
        position += 1
    rows = int(_stratum_mask(stats, *qualify.STRATA[0]).sum())
    block = [
        "MPRINT(WPCT_APPEND):   proc append base=wpctcap.css_stats data=work._wpct_stats;",
        "MPRINT(WPCT_APPEND):   run;",
        "",
        "NOTE: Appending WORK._WPCT_STATS to WPCTCAP.CSS_STATS.",
        f"NOTE: There were {rows} observations read from the data set WORK._WPCT_STATS.",
        f"NOTE: {rows} observations added.",
        (
            f"NOTE: The data set WPCTCAP.CSS_STATS has {rows} observations and "
            f"{len(stats.columns)} variables."
        ),
        "NOTE: PROCEDURE APPEND used (Total process time):",
        "      real time           0.00 seconds",
        "      cpu time            0.00 seconds",
        "",
    ]
    return [*body[:position], *block, *body[position:]]


def _preflight_warning() -> str:
    """The launcher's format pre-flight warning for a value ``BEST16.`` cannot carry, generated by
    writing that value with 15 significant digits and reading it back."""
    probe = math.pi
    written = format(probe, ".15g")
    back = float(written)
    assert back != probe
    return (
        f"WARNING: (WPCT CAPTURE) WPCT_NUMFMT pre-flight: _wpct_x={_bits(probe):016X} is written "
        f"as {written} and reads back as _wpct_back={_bits(back):016X}"
    )


def _product_status(prefix: str, *between: str) -> list[str]:
    """The environment record ``prefix`` tags, ``between`` and then PROC PRODUCT_STATUS: the
    control preamble's form (AAP 0.5.3) and, with the SASAUTOS record between, the launcher's
    [WPCT-F.07.02_capture.sas:1169-1173]."""
    return [
        f"NOTE: ({prefix}) SYSVLONG={_SYSVLONG} SYSSCP=LIN X64 SYSSCPL=Linux SYSENCODING=utf-8",
        f"NOTE: ({prefix}) ENCODING=UTF-8 LOCALE=EN_US",
        *between,
        "For Base SAS Software ...",
        f"   Image version information: {_SYSVLONG}",
        "For SAS/STAT ...",
        f"   Custom version information: {_SAS_STAT}",
        "",
    ]


def _launcher_environment(run: str) -> list[str]:
    """The launcher's records once its log is redirected to the program log, in its order, and
    PROC PRODUCT_STATUS [WPCT-F.07.02_capture.sas:1164-1173]. PROC OPTIONS follows with SAS's own
    option listing, which no check reads."""
    attempt = _ATTEMPTS[run]
    work = f"{_ODA_ROOT}/{attempt}/work"
    return [
        "NOTE: (WPCT CAPTURE) UNVERIFIED IN SAS until run in a licensed session.",
        f"NOTE: (WPCT CAPTURE) WPCT_REPO={_ODA_ROOT}/{attempt}/repo",
        f"NOTE: (WPCT CAPTURE) WPCT_WORKDIR={work}",
        f"NOTE: (WPCT CAPTURE) WPCT_CSVDIR={work}/csv",
        f"NOTE: (WPCT CAPTURE) WPCT_ENCODING=latin1 WPCT_NUMFMT={_NUMFMT}",
        *_product_status(
            "WPCT CAPTURE",
            "NOTE: (WPCT CAPTURE) SASAUTOS before the launcher: "
            "('/pbr/sfw/sas/940/SASFoundation/9.4/sasautos')",
        ),
    ]


def _session_log(run: str, anchors: int, lines_staged: int, warning: str) -> list[str]:
    """A launcher session log: the attempt record, the staged-copy record, the pre-flight warning
    and one completion record. The launcher's settings and environment records go to the program
    log (:func:`_launcher_environment`)."""
    attempt = _ATTEMPTS[run]
    work = f"{_ODA_ROOT}/{attempt}/work"
    return [
        _attempt_record(attempt),
        (
            f"NOTE: (WPCT CAPTURE) Wrote the staged copy from {lines_staged} lines of "
            f"{PROGRAM_07_02}.sas, with {anchors} anchors matched."
        ),
        warning,
        (
            f"NOTE: (WPCT CAPTURE) Capture finished with SYSCC=0: native copies in {work}/capture, "
            f"CSVs in {work}/csv, log in {work}/{PROGRAM_07_02}_capture.log. Review every WARNING "
            "there."
        ),
    ]


#: What follows the staged copy in a launcher program log, as SAS OnDemand prints it: SAS's
#: %INCLUDE records (the launcher includes the copy at level 2), then the first statements and the
#: first launcher record of ``%wpct_finish`` [WPCT-F.07.02_capture.sas:1605-1648].
_LAUNCHER_FINISH = (
    "NOTE: %INCLUDE (level 2) ending.",
    "NOTE: %INCLUDE (level 1) resuming.",
    "MPRINT(WPCT_FINISH):   options NOSYNTAXCHECK;",
    "MPRINT(WPCT_FINISH):   ods path (remove) work.templat;",
    "NOTE: (WPCT CAPTURE) The capture checks passed. The staged program ended with SYSCC=0.",
)


def _control_epilogue(job_line: int) -> list[str]:
    """What follows the control copy in a control program log: SAS's %INCLUDE record (the control
    job includes the copy at level 1), the echoed epilogue call at ``job_line`` of the job, and the
    epilogue's first statements and record, as the driver's control job writes them."""
    return [
        "NOTE: %INCLUDE (level 1) ending.",
        f"{job_line}       %wpct_oda_control_finish",
        "MPRINT(WPCT_ODA_CONTROL_FINISH):   options NOSYNTAXCHECK;",
        "MPRINT(WPCT_ODA_CONTROL_FINISH):   ods path (remove) work.templat;",
        "NOTE: (WPCT ODA) The control copy returned. The control checks follow in the session log.",
    ]


def _attempt_record(attempt: str) -> str:
    """The driver's record of an attempt; it carries every redaction token."""
    return (
        f"NOTE: (WPCT ODA) Attempt {attempt} of <SODA_USER>: downloads go to "
        f"<WORK_ROOT>/{attempt}/download; the driver runs from <HOME>."
    )


# --- The reference fixture -----------------------------------------------------------------------

_INDEX_NAME = "evidence_index.csv"
_CATALOG_NAME = "external_columns.csv"
_EVIDENCE_NAME = "recomputation_evidence.json"
_FINDINGS_NAME = "triage_findings.csv"

#: Where each redacted text artefact is committed, under the names of AAP 0.9.1.
_TEXT_PATHS: Mapping[tuple[str, str], str] = MappingProxyType(
    {
        ("final", "session_log"): f"logs/{PROGRAM_07_02}_session.log",
        ("final", "program_log"): f"logs/{PROGRAM_07_02}_capture.log",
        ("final", "program_listing"): f"logs/{PROGRAM_07_02}_capture.lst",
        ("final", "hex16_log"): f"logs/{PROGRAM_07_02}_hex16.log",
        ("final", "staged_diff"): f"logs/{PROGRAM_07_02}_staged.diff",
        ("final", "launcher_settings_diff"): f"logs/{PROGRAM_07_02}_launcher_settings.diff",
        ("final", "launcher_instrumentation_diff"): (
            f"logs/{PROGRAM_07_02}_launcher_instrumentation.diff"
        ),
        ("control", "control_session_log"): f"control/{PROGRAM_07_02}_control_session.log",
        ("control", "control_program_log"): f"control/{PROGRAM_07_02}_control.log",
        ("control", "control_listing"): f"control/{PROGRAM_07_02}_control.lst",
        ("control", "control_staged_diff"): f"control/{PROGRAM_07_02}_control_staged.diff",
        ("baseline", "baseline_session_log"): f"baseline/{PROGRAM_07_02}_baseline_session.log",
        ("baseline", "baseline_program_log"): f"baseline/{PROGRAM_07_02}_baseline.log",
        ("baseline", "baseline_listing"): f"baseline/{PROGRAM_07_02}_baseline.lst",
    }
)


def _index_row(
    run: str, role: str, table: str, file_format: str, stratum: str, path: str, committed: bool
) -> dict[str, str]:
    row = dict.fromkeys(qualify.EVIDENCE_INDEX_COLUMNS, "")
    row.update(
        role=role,
        run=run,
        attempt_id=_ATTEMPTS[run],
        table=table,
        format=file_format,
        stratum=stratum,
        path=path,
        committed="true" if committed else "false",
        subject_scan="pass",
    )
    return row


@dataclass
class ReferenceFixture:
    """A synthetic golden folder and external store, and the in-memory Python outcome they echo.

    Synthetic data tests the checker only and never counts as SAS evidence: every SAS-side value
    is generated from the default run's frames and the repository's shipped files. ``index`` and
    ``file_meta`` describe the evidence index and the committed manifest entries; :meth:`reseal`
    recomputes every size, digest and row count from the files and writes the index, then the
    manifest. A case that tests a digest failure mutates a file and does not reseal.
    """

    references: Path
    external: Path
    run_dir: Path
    python_tables: dict[str, pd.DataFrame]
    native_registry: dict[str, _Native]
    index: list[dict[str, str]] = field(default_factory=list)
    file_meta: dict[str, dict[str, Any]] = field(default_factory=dict)
    manifest: dict[str, Any] = field(default_factory=dict)
    head: str = ""

    # --- lookup ---------------------------------------------------------------------------------

    def row(
        self, run: str, role: str, file_format: str, *, table: str | None = None, stratum: str = ""
    ) -> dict[str, str]:
        """The one index row of ``(run, role, table, format, stratum)``; a table role's table
        defaults to the role."""
        if table is None:
            table = role if file_format in qualify.TABLE_FORMATS else ""
        identity = (role, run, table, file_format, stratum)
        found = [
            row for row in self.index if tuple(row[key] for key in qualify.INDEX_KEYS) == identity
        ]
        assert len(found) == 1, f"{identity}: {len(found)} index rows"
        return found[0]

    def has_row(self, run: str, role: str, file_format: str, *, table: str) -> bool:
        identity = (role, run, table, file_format, "")
        return any(tuple(row[key] for key in qualify.INDEX_KEYS) == identity for row in self.index)

    def path(self, row: Mapping[str, str]) -> Path:
        return (self.references if row["committed"] == "true" else self.external) / row["path"]

    def raw_path(self, row: Mapping[str, str]) -> Path:
        """The raw copy of a committed text: its whole golden-relative path below ``raw/``."""
        return self.external / "raw" / row["path"]

    def native(self, row: Mapping[str, str]) -> _Native:
        return self.native_registry[_sha256(self.path(row).read_bytes())]

    # --- writing --------------------------------------------------------------------------------

    def add_table(
        self,
        run: str,
        role: str,
        table_name: str,
        table: _Table,
        *,
        committed: bool,
        stratum: str = "",
        formats: Sequence[str] = qualify.TABLE_FORMATS,
    ) -> None:
        """Write ``table`` in each format, register its native frame and index every file."""
        prefix = "baseline/" if run == "baseline" and committed else ""
        if run == "baseline" and not committed:
            prefix = "baseline_"
        names = {
            "sas7bdat": f"{prefix}{table_name}.sas7bdat",
            "csv": f"{prefix}{PROGRAM_07_02}_{table_name}.csv",
            "hex16": f"{prefix}{PROGRAM_07_02}_{table_name}.hex16.csv",
        }
        root = self.references if committed else self.external
        for file_format in formats:
            relative = names[file_format]
            if file_format == "sas7bdat":
                data = (
                    f"WPCT synthetic native placeholder: {run}/{role}/{table_name}/{stratum}\n"
                ).encode("ascii")
                self.native_registry[_sha256(data)] = table.native()
            else:
                data = table.csv() if file_format == "csv" else table.hex16()
            (root / relative).write_bytes(data)
            self.index.append(
                _index_row(run, role, table_name, file_format, stratum, relative, committed)
            )
            if committed:
                # A run without its own native file is described by the final run's, as the
                # driver describes it.
                native = names["sas7bdat"] if "sas7bdat" in formats else f"{table_name}.sas7bdat"
                self.file_meta[relative] = {
                    "format": file_format,
                    "keys": list(table.spec.key),
                    "native": native,
                    "key_columns": list(table.spec.key),
                }

    def add_text(self, run: str, role: str, text: str) -> None:
        """Commit a redacted text artefact and keep its raw copy in the external store."""
        relative = _TEXT_PATHS[(run, role)]
        (self.references / relative).write_bytes(text.encode("latin-1"))
        raw = self.external / "raw" / relative
        raw.parent.mkdir(parents=True, exist_ok=True)
        raw.write_bytes(_substitute(text).encode("latin-1"))
        self.index.append(_index_row(run, role, "", "text", "", relative, True))

    def write_manifest(self) -> None:
        payload = json.dumps(self.manifest, indent=2, sort_keys=True) + "\n"
        (self.references / "manifest.json").write_bytes(payload.encode("utf-8"))

    def _rows(self, file_format: str, data: bytes) -> int:
        if file_format == "sas7bdat":
            return len(self.native_registry[_sha256(data)].frame)
        records = [row for row in csv.reader(io.StringIO(data.decode("latin-1"))) if row]
        return len(records) - 1

    def _columns(self, relative: str, meta: Mapping[str, Any], data: bytes) -> list[dict[str, Any]]:
        """The columns the driver declares for a committed file: a native file's SAS columns; a
        table CSV's or HEX16 file's header, each name with its native column's SAS type and
        storage length and a HEX16 pattern column as text 16 wide; any other CSV's columns as
        :func:`qualify.metadata_csv_columns` declares them from its bytes."""
        native_path = None if meta["native"] is None else self.references / meta["native"]
        if native_path is not None and native_path.is_file():
            native = self.native_registry[_sha256(native_path.read_bytes())]
            if meta["format"] == "sas7bdat":
                return [
                    {"name": column.name, "type": column.type, "length": column.length}
                    for column in native.columns
                ]
            described = {column.name.upper(): column for column in native.columns}
            # The table's own key, which a case editing the declared keys leaves in place.
            keys = {name.upper() for name in meta.get("key_columns", meta["keys"])}
            columns = []
            for name in _read_csv(self.references / relative)[0]:
                column = described.get(name.upper())
                if meta["format"] == "hex16" and name.upper() not in keys:
                    columns.append({"name": name, "type": "char", "length": 16})
                elif column is not None:
                    columns.append({"name": name, "type": column.type, "length": column.length})
                else:
                    columns.append({"name": name, "type": "char", "length": max(1, len(name))})
            return columns
        return qualify.metadata_csv_columns(data)

    def reseal(self) -> None:
        """Recompute every index row and manifest entry from the files; write the index, then
        the manifest."""
        for row in self.index:
            data = self.path(row).read_bytes()
            row["bytes"] = str(len(data))
            row["sha256"] = _sha256(data)
            in_table = row["format"] in qualify.TABLE_FORMATS
            row["rows"] = str(self._rows(row["format"], data)) if in_table else ""
            raw = row["committed"] == "true" and row["format"] == "text"
            row["raw_sha256"] = _sha256(self.raw_path(row).read_bytes()) if raw else ""
        records = [[row[column] for column in qualify.EVIDENCE_INDEX_COLUMNS] for row in self.index]
        _write_csv(self.references / _INDEX_NAME, qualify.EVIDENCE_INDEX_COLUMNS, records)
        files: list[dict[str, Any]] = []
        for relative, meta in sorted(self.file_meta.items()):
            data = (self.references / relative).read_bytes()
            files.append(
                {
                    "path": relative,
                    "bytes": len(data),
                    "sha256": _sha256(data),
                    "rows": self._rows(meta["format"], data),
                    "format": meta["format"],
                    "keys": list(meta["keys"]),
                    "columns": self._columns(relative, meta, data),
                    "committed": True,
                }
            )
        files.extend(
            {
                "committed": False,
                "bytes": int(row["bytes"]),
                "sha256": row["sha256"],
                "rows": int(row["rows"]),
            }
            for row in self.index
            if row["committed"] == "false" and row["format"] in qualify.TABLE_FORMATS
        )
        self.manifest["files"] = files
        self.manifest["log"]["sha256"] = self.row("final", "session_log", "text")["sha256"]
        evidence = [row for row in self.index if row["role"] == "recomputation_evidence"]
        if evidence:
            self.manifest["evidence"] = {
                "path": evidence[0]["path"],
                "sha256": evidence[0]["sha256"],
            }
        self.write_manifest()

    # --- mutations ------------------------------------------------------------------------------

    def edit_text(self, run: str, role: str, transform: Callable[[str], str]) -> None:
        """Apply ``transform`` to a committed text artefact and to its raw copy alike."""
        row = self.row(run, role, "text")
        for path in (self.path(row), self.raw_path(row)):
            before = path.read_bytes().decode("latin-1")
            after = transform(before)
            assert after != before, f"the edit leaves {row['path']} unchanged"
            path.write_bytes(after.encode("latin-1"))

    def edit_hex16(
        self,
        run: str,
        table: str,
        mutate: Callable[[list[str], list[list[str]]], None],
        *,
        role: str | None = None,
        stratum: str = "",
        baseline: bool = True,
    ) -> None:
        """Apply ``mutate`` to a HEX16 file's header and records; a final table's baseline
        counterpart gets the same edit unless ``baseline`` is false, so baseline agreement holds."""
        rows = [self.row(run, role or table, "hex16", table=table, stratum=stratum)]
        if baseline and run == "final" and self.has_row("baseline", table, "hex16", table=table):
            rows.append(self.row("baseline", table, "hex16"))
        for row in rows:
            path = self.path(row)
            header, records = _read_csv(path)
            mutate(header, records)
            _write_csv(path, header, records)

    def set_hex_cell(
        self,
        run: str,
        table: str,
        key: Mapping[str, str],
        column: str,
        pattern: int | str,
        **options: Any,
    ) -> None:
        """Set ``column`` of the one HEX16 record whose key texts equal ``key``."""

        def mutate(header: list[str], records: list[list[str]]) -> None:
            positions = {name: header.index(name) for name in key}
            hits = [
                record
                for record in records
                if all(record[positions[name]] == text for name, text in key.items())
            ]
            assert len(hits) == 1, f"{table}: {len(hits)} records with the key {dict(key)}"
            hits[0][header.index(column)] = pattern if isinstance(pattern, str) else _hex16(pattern)

        self.edit_hex16(run, table, mutate, **options)

    def set_native(
        self,
        run: str,
        table: str,
        mutate: Callable[[_Native], None],
        *,
        role: str | None = None,
        stratum: str = "",
    ) -> None:
        """Replace the frame the seam returns for one native file; its bytes stay the same."""
        row = self.row(run, role or table, "sas7bdat", table=table, stratum=stratum)
        digest = _sha256(self.path(row).read_bytes())
        entry = self.native_registry[digest].copy()
        mutate(entry)
        self.native_registry[digest] = entry

    def add_evidence(self, records: Sequence[Mapping[str, Any]]) -> None:
        """Commit ``recomputation_evidence.json`` with its manifest entry and index row."""
        for record in records:
            assert set(record) == set(qualify.EVIDENCE_RECORD_KEYS)
        self._triage(records=records)

    def add_triage_findings(self, rows: Sequence[Mapping[str, str]]) -> None:
        """Commit ``triage_findings.csv`` with its manifest and index entries."""
        self._triage(findings=rows)

    def _triage(
        self,
        *,
        records: Sequence[Mapping[str, Any]] | None = None,
        findings: Sequence[Mapping[str, str]] | None = None,
    ) -> None:
        """The two triage outputs are bound together; the one not given is written empty."""
        evidence = self.references / _EVIDENCE_NAME
        if records is not None or not evidence.exists():
            text = json.dumps([dict(record) for record in records or ()], indent=2, sort_keys=True)
            evidence.write_bytes(f"{text}\n".encode("ascii"))
        table = self.references / _FINDINGS_NAME
        if findings is not None or not table.exists():
            columns = qualify.TRIAGE_FINDINGS_COLUMNS
            _write_csv(
                table, columns, [[row[column] for column in columns] for row in findings or ()]
            )
        for role, file_format, name in (
            ("recomputation_evidence", "json", _EVIDENCE_NAME),
            ("triage_findings", "csv", _FINDINGS_NAME),
        ):
            if not self.has_row("final", role, file_format, table=""):
                self.index.append(_index_row("final", role, "", file_format, "", name, True))
        self.file_meta[_FINDINGS_NAME] = {
            "format": "csv",
            "keys": ["quantity_id", "paramcd", "atptn", "stage", "outcome"],
            "native": None,
        }
        self.reseal()

    def finding(self, quantity_id: str, stratum: str, stage: int, outcome: str) -> dict[str, str]:
        """One ``triage_findings.csv`` row recorded at the revision under test."""
        paramcd, atptn = stratum.split("/")
        return {
            "quantity_id": quantity_id,
            "paramcd": paramcd,
            "atptn": atptn,
            "stage": str(stage),
            "outcome": outcome,
            "cause": f"synthetic stage-{stage} finding",
            "revision": self.head,
            "fix_commit": "",
            "attempts": "0",
            "ulp_max": "",
            "cells": "1",
            "detail": f"1 cell; stage {stage}",
        }

    def run_record(
        self, gate: str = "capture", *, closeout: str | None = None, name: str = "run_record.json"
    ) -> Path:
        """Write a run record (schema version 1) outside the checkout and return its path."""
        repo = RepoPaths.checkout().repo_root
        build_base = (
            "python/wpct",
            "python/wpct/wpct/schemas.py",
            "python/wpct/tolerances.json",
            "python/wpct/reference/sas_exports/README.md",
            _LAUNCHER_RELATIVE,
            _RUNBOOK_RELATIVE,
            "python/wpct/tests/test_sas_exports.py",
        )
        record = {
            "schema_version": 1,
            "build_sha": self.head,
            "build_base": [
                {"path": path, "present": (repo / path).exists()} for path in build_base
            ],
            "baseline": [
                {
                    "argv": ["python", "-m", "wpct", "reproduce"],
                    "exit_code": 0,
                    "summary": ["synthetic run record: no drift command ran"],
                }
            ],
            "probe": {
                "status": "ok",
                "error": None,
                "sysvlong": _SYSVLONG,
                "sysencoding": "utf-8",
                "sas_stat_release": _SAS_STAT,
                "syshostname": _HOST,
                "java_version": None,
                "saspy_version": None,
            },
            "preconditions": [
                {"name": "synthetic fixture", "met": True, "detail": "no SAS session was opened"}
            ],
            "authorization": "request",
            "supplied_folder": {"present": False, "verified": False, "reasons": []},
            "gate": {"decision": gate, "reason": f"synthetic run record: the gate decided {gate}"},
            "attempts": [],
            "closeout": {
                "decision": closeout,
                "reason": None if closeout is None else "synthetic run record: close-out blocked",
                "tested_sha": self.head,
                "commands": [],
            },
        }
        path = self.run_dir / name
        path.write_text(json.dumps(record, indent=2, sort_keys=True) + "\n", encoding="utf-8")
        return path

    def install_seam(self, monkeypatch: pytest.MonkeyPatch) -> None:
        """Replace ``qualify._read_native``, the only seam tests replace, by a lookup of the file's
        bytes in ``native_registry``; bytes it does not hold raise ``InputDataError``, the real
        reader's failure for bytes that do not parse, so no native read goes unnoticed."""
        registry = self.native_registry

        def read_native(path: str | os.PathLike[str]) -> qualify.NativeTable:
            entry = registry.get(_sha256(Path(path).read_bytes()))
            if entry is None:
                raise qualify.InputDataError(
                    "the synthetic seam holds no native frame for these bytes"
                )
            return entry.table()

        monkeypatch.setattr(qualify, "_read_native", read_native)


def _requirement_versions(project_dir: Path) -> dict[str, str]:
    """Each package pinned in the project's pin files with its pinned version (AAP 0.3.1).

    The files are ``requirements.txt`` and, where the checkout has it,
    ``reference/sas_capture/requirements-sas.txt``; every requirement line is an exact pin
    ``name==version``. The version is the pin's own, so no fixture needs saspy installed.
    """
    versions = {}
    for relative in ("requirements.txt", "reference/sas_capture/requirements-sas.txt"):
        path = project_dir / relative
        if relative != "requirements.txt" and not path.exists():
            continue
        for line in path.read_text(encoding="utf-8").splitlines():
            pin = line.split("#", 1)[0].strip()
            if pin:
                assert "==" in pin, f"{relative}: {pin} is not an exact pin"
                name, version = pin.split("==", 1)
                versions[name.strip()] = version.strip()
    return versions


def _build_template(
    root: Path,
    result: ProgramResult,
    repo_paths: RepoPaths,
    head: str,
    repository: FixtureRepository,
) -> ReferenceFixture:
    """Generate the nominal reference folder and external store under ``root``.

    Every SAS-side value is generated from ``result``'s frames and the repository's files, so the
    fixture is bit-identical to the Python outcome on every compared cell. The launcher
    instrumentation diff is git's, from ``repository``'s baseline commit to ``head``. Synthetic
    data tests the checker only and never counts as SAS evidence.
    """
    repo = repo_paths.repo_root
    config = wpct_f_07_02.Config()
    anadata = result.datasets["css_anadata"].copy(deep=True)
    stats = result.datasets["css_stats"].copy(deep=True)
    estimates = result.datasets["parameter_estimates"].copy(deep=True)
    references = root / _GOLDEN / PROGRAM_07_02
    external = root / _EXTERNAL
    for directory in ("logs", "control", "baseline"):
        (references / directory).mkdir(parents=True)
    (external / "raw").mkdir(parents=True)
    fixture = ReferenceFixture(
        references=references,
        external=external,
        run_dir=root / "run",
        python_tables={
            "css_anadata": anadata,
            "css_stats": stats,
            "parameter_estimates": estimates,
        },
        native_registry={},
        head=head,
    )

    for code, pattern in _MISSING_PATTERNS.items():
        assert math.isnan(_from_bits(pattern)), f"the pattern of {code} is not a NaN"
    assert len(set(_MISSING_PATTERNS.values())) == len(_MISSING_CODES) == 28
    for label, pattern in qualify.FINITE_PATTERNS.items():
        assert _bits(float(label)) == pattern, f"decoder label {label} gives another pattern"

    sums = _summary_sums(anadata, stats, config.c_var)
    # The 6a cases recompute the first statistics row from SAS's own sums: SUM / N and
    # sqrt(CSS / (N - 1)) must reproduce the echoed mean and std bit for bit there.
    n = float(stats["n"].iat[0])
    assert _bits(sums["sum"].iat[0] / n) == _bits(stats["mean"].iat[0])
    assert _bits(math.sqrt(sums["css"].iat[0] / (n - 1))) == _bits(stats["std"].iat[0])
    sas_estimates = _sas_estimates(estimates, config.c_var)
    inputs = _glm_inputs(anadata)
    tables = {
        "css_stats": _table("css_stats", stats),
        "parameter_estimates": _table("parameter_estimates", sas_estimates),
        "summary_sums": _table("summary_sums", sums),
        "glm_replica_estimates": _table("glm_replica_estimates", sas_estimates),
        "decoder_check": _decoder_check(),
    }
    for name, (frame, extra) in _glm_tables(inputs, estimates, config).items():
        tables[name] = _table(name, frame, extra)
    committed_tables = {
        binding.table
        for binding in qualify.REQUIRED_EVIDENCE
        if binding.run == "final" and binding.committed and binding.format == "hex16"
    }
    assert set(tables) == committed_tables
    for name, table in tables.items():
        fixture.add_table("final", name, name, table, committed=True)
    for name in ("css_stats", "parameter_estimates"):
        fixture.add_table("baseline", name, name, tables[name], committed=True, formats=("hex16",))
    anadata_table = _table("css_anadata", anadata)
    fixture.add_table("final", "css_anadata", "css_anadata", anadata_table, committed=False)
    fixture.add_table(
        "baseline", "css_anadata", "css_anadata", anadata_table, committed=False, formats=("hex16",)
    )
    for (paramcd, atptn), frame in inputs.items():
        fixture.add_table(
            "final",
            "glm_input",
            _glm_input_name(paramcd, atptn),
            _table("glm_input", frame),
            committed=False,
            stratum=_stratum_label(paramcd, atptn),
            formats=("sas7bdat", "hex16"),
        )
    catalog = [
        [
            row["role"],
            row["run"],
            row["table"],
            row["stratum"],
            column.name,
            column.type,
            str(column.length),
        ]
        for row in fixture.index
        if row["committed"] == "false" and row["format"] == "sas7bdat"
        for column in fixture.native(row).columns
    ]
    _write_csv(references / _CATALOG_NAME, qualify.EXTERNAL_COLUMNS_COLUMNS, catalog)
    fixture.index.append(
        _index_row("final", "external_columns", "", "csv", "", _CATALOG_NAME, True)
    )
    for name, keys in (
        (_CATALOG_NAME, ["role", "run", "table", "stratum", "column"]),
        (_INDEX_NAME, list(qualify.INDEX_KEYS)),
    ):
        fixture.file_meta[name] = {"format": "csv", "keys": keys, "native": None}

    program_text = (repo / _PROGRAM_RELATIVE).read_bytes().decode("latin-1")
    program = [line.rstrip("\r") for line in _lines(program_text)]
    original = _lf_text(program)
    control_copy = _staged_copy(program, _ATTEMPTS["control"], "control", {})
    staged = _staged_copy(program, _ATTEMPTS["final"], "work", _INSERTS)
    control_diff = qualify.unified_diff(
        original, _lf_text(control_copy), f"a/{_PROGRAM_RELATIVE}", f"b/{PROGRAM_07_02}_control.sas"
    )
    staged_diff = qualify.unified_diff(
        original, _lf_text(staged), f"a/{_PROGRAM_RELATIVE}", f"b/{PROGRAM_07_02}_staged.sas"
    )
    assert qualify.check_staged_diff(control_diff, "control") == ()
    assert qualify.check_staged_diff(staged_diff, "instrumented") == ()
    launcher = _git_blob(repo, _LAUNCHER_RELATIVE)
    uploaded = _settings_copy(launcher, _ATTEMPTS["final"])
    raw_settings = qualify.launcher_settings_diff(launcher, uploaded).decode("latin-1")
    settings_diff = raw_settings.replace(_RAW_VALUES["<ODA_HOME>"], "<ODA_HOME>")
    assert _substitute(settings_diff) == raw_settings
    assert repository.baseline is not None, "the template's repository has no baseline commit"
    instrumentation_diff = repository.launcher_diff(repository.baseline, head).decode("latin-1")

    log_lines = _lines(repo_paths.log_file(PROGRAM_07_02).read_bytes().decode("latin-1"))
    start, body = _included_body(log_lines)
    capture_log = [
        *_launcher_environment("final"),
        *_with_instrumentation(body, start, stats, ("CSS_STATS", 2)),
        *_LAUNCHER_FINISH,
    ]
    baseline_log = [*_launcher_environment("baseline"), *body, *_LAUNCHER_FINISH]
    control_root = f"{_ODA_ROOT}/{_ATTEMPTS['control']}"
    last_echo = next(echo[1] for line in reversed(body) if (echo := re.match(r"(\d+) +\+", line)))
    control_log = [
        *_product_status("WPCT ODA"),
        (
            f"NOTE: (WPCT ODA) SASAUTOS=WPCTAUTO: {control_root}/repo/whitepapers/utilities, "
            "then the session's autocall directories."
        ),
        "",
        *body,
        *_control_epilogue(int(last_echo) + 1),
    ]
    warning = _preflight_warning()
    control_session = [
        _attempt_record(_ATTEMPTS["control"]),
        (
            f"NOTE: (WPCT ODA) Control copy written from {control_root}/repo/{_PROGRAM_RELATIVE}, "
            "lines 85 and 126 set."
        ),
        "NOTE: (WPCT ODA) Control finished with SYSCC=0.",
    ]
    hex16_log = [
        (
            f"NOTE: (WPCT ODA) HEX16 job of attempt {_ATTEMPTS['final']} writes into "
            f"{_ODA_ROOT}/{_ATTEMPTS['final']}/hex16."
        ),
        f"NOTE: (WPCT ODA) SYSHOSTNAME={_HOST}",
        "NOTE: (WPCT ODA) HEX16 job finished with SYSCC=0",
    ]
    listing = repo_paths.listing_file(PROGRAM_07_02).read_bytes().decode("latin-1")
    texts = {
        ("final", "session_log"): _lf_text(_session_log("final", 6, len(program), warning)),
        ("final", "program_log"): _lf_text(capture_log),
        ("final", "program_listing"): listing,
        ("final", "hex16_log"): _lf_text(hex16_log),
        ("final", "staged_diff"): staged_diff,
        ("final", "launcher_settings_diff"): settings_diff,
        ("final", "launcher_instrumentation_diff"): instrumentation_diff,
        ("control", "control_session_log"): _lf_text(control_session),
        ("control", "control_program_log"): _lf_text(control_log),
        ("control", "control_listing"): listing,
        ("control", "control_staged_diff"): control_diff,
        ("baseline", "baseline_session_log"): _lf_text(
            _session_log("baseline", 4, len(program), warning)
        ),
        ("baseline", "baseline_program_log"): _lf_text(baseline_log),
        ("baseline", "baseline_listing"): listing,
    }
    for (run, role), text in texts.items():
        fixture.add_text(run, role, text)
    (external / f"{PROGRAM_07_02}_capture.sas").write_bytes(uploaded)
    fixture.index.append(
        _index_row(
            "final", "launcher_uploaded", "", "text", "", f"{PROGRAM_07_02}_capture.sas", False
        )
    )

    listing_cells = sum(
        len(spec.parameters) * 4 + sum(1 for effect, _ in spec.parameters if effect == "TRTPN")
        for spec in sas_reference.GLM_TABLE_MAP[PROGRAM_07_02]
    )
    dependencies = _requirement_versions(repo_paths.project_dir)
    fixture.manifest = {
        "schema_version": 1,
        "program": PROGRAM_07_02,
        "run": {
            "run_id": f"{PROGRAM_07_02}-{_STARTED}",
            "attempt": _ATTEMPTS["final"],
            "started_utc": _STARTED,
            "finished_utc": "2026-12-01T00:30:00Z",
            "git_sha_tested": head,
        },
        "sas": {
            "sysvlong": _SYSVLONG,
            "sas_stat_release": _SAS_STAT,
            "encoding": "utf-8",
            "host": _HOST,
            "options": {
                "wpct_numfmt": _NUMFMT,
                "wpct_encoding": "latin1",
                "ENCODING": "UTF-8",
                "LOCALE": "EN_US",
                "java_version": "synthetic fixture: no Java runtime ran",
                # The SAS tooling pin, as the driver records it beside python.dependencies.
                "saspy_version": dependencies.get(
                    "saspy", "synthetic fixture: no saspy session was opened"
                ),
                "iom_host_configured": "synthetic fixture: no IOM host",
            },
        },
        "python": {
            "version": "Python " + ".".join(str(part) for part in sys.version_info[:3]),
            "dependencies": dependencies,
        },
        "inputs": {
            "advs_xpt_sha256": _sha256((repo / _ADVS_RELATIVE).read_bytes()),
            "program_sha256": _sha256((repo / _PROGRAM_RELATIVE).read_bytes()),
            "launcher_sha256": _sha256(launcher),
            "macros": {
                name: _sha256((repo / "whitepapers" / "utilities" / f"{name}.sas").read_bytes())
                for name in qualify.LAUNCHER_MACROS
            },
        },
        "commands": ["synthetic fixture: no driver or promotion command ran"],
        "log": {
            "path": _TEXT_PATHS[("final", "session_log")],
            "sha256": "",
            "syscc": 0,
            "error_count": 0,
            "warnings": [warning],
        },
        "files": [],
        "bridge": {
            "status": "match",
            "log_counts_matched": len(sas_reference.LOG_CHECKPOINT_MAP[PROGRAM_07_02]),
            "listing_cells_matched": listing_cells,
            "mismatches": [],
        },
    }
    fixture.reseal()
    return fixture


def build_reference_folder(tmp_path: Path, *, template: ReferenceFixture) -> ReferenceFixture:
    """A fresh copy of the nominal reference fixture under ``tmp_path`` (AAP 0.7.2).

    The golden folder goes to ``tmp_path/golden/WPCT-F.07.02`` and the external store to
    ``tmp_path/external``; the Python outcome is a deep copy of the default run's frames, and each
    native entry the seam returns is the copy's own, frame, markers and columns alike, so no
    mutation of one copy reaches the template or a later test. The synthetic data tests the checker
    only and never counts as SAS evidence.
    """
    references = tmp_path / _GOLDEN / PROGRAM_07_02
    external = tmp_path / _EXTERNAL
    shutil.copytree(template.references, references)
    shutil.copytree(template.external, external)
    run_dir = tmp_path / "run"
    run_dir.mkdir()
    return ReferenceFixture(
        references=references,
        external=external,
        run_dir=run_dir,
        python_tables={
            name: frame.copy(deep=True) for name, frame in template.python_tables.items()
        },
        native_registry={
            digest: entry.copy() for digest, entry in template.native_registry.items()
        },
        index=copy.deepcopy(template.index),
        file_meta=copy.deepcopy(template.file_meta),
        manifest=copy.deepcopy(template.manifest),
        head=template.head,
    )


@pytest.fixture(scope="session")
def fixture_repository(
    tmp_path_factory: pytest.TempPathFactory, repo_paths: RepoPaths
) -> FixtureRepository:
    """The reference fixture's git repository, with its RUNBOOK section 11 baseline commit.

    Session scope; returns a :class:`FixtureRepository` under pytest's temporary storage. When git
    is not on ``PATH`` or the checkout has no ``HEAD``, its setup fails, naming what is missing, so
    the synthetic cases never pass unseen as skips.
    """
    root = repo_paths.repo_root
    with pytest.MonkeyPatch.context() as patch:
        for name in _HERMETIC_ENV:
            patch.delenv(name, raising=False)
        if not provenance.git_available(root):
            pytest.fail(f"{_GIT_REQUIRED}: git is not on PATH, or {root} is not a git repository")
        if provenance.head_commit(root) == provenance.UNAVAILABLE:
            pytest.fail(f"{_GIT_REQUIRED}: `git rev-parse --verify HEAD` gives no commit in {root}")
        return build_fixture_repository(
            tmp_path_factory.mktemp("qualify_git"), root, baseline=True
        )


@pytest.fixture(scope="session")
def reference_template(
    tmp_path_factory: pytest.TempPathFactory,
    result_07_02: ProgramResult,
    repo_paths: RepoPaths,
    fixture_repository: FixtureRepository,
) -> ReferenceFixture:
    """The nominal fixture, generated once per session; tests use copies of it.

    Session scope; returns a ``ReferenceFixture`` under pytest's temporary storage. Its
    ``git_sha_tested`` is the fixture repository's ``HEAD``, in which every git it starts runs.
    When git cannot give that ``HEAD``, its setup fails, naming what is missing, so the synthetic
    cases never pass unseen as skips. It runs before the function-scoped
    ``_hermetic_environment``, so it removes the same variables itself while it builds, and no git
    it starts sees them.
    """
    root = repo_paths.repo_root
    with pytest.MonkeyPatch.context() as patch:
        for name in _HERMETIC_ENV:
            patch.delenv(name, raising=False)
        fixture_repository.install(patch)
        head = provenance.head_commit(root)
        if head != fixture_repository.head:
            pytest.fail(
                f"{_GIT_REQUIRED}: `git rev-parse --verify HEAD` gives {head}, not the fixture "
                f"repository's {fixture_repository.head}"
            )
        return _build_template(
            tmp_path_factory.mktemp("qualify_template"),
            result_07_02,
            repo_paths,
            head,
            fixture_repository,
        )


@pytest.fixture
def reference(
    tmp_path: Path,
    reference_template: ReferenceFixture,
    fixture_repository: FixtureRepository,
    monkeypatch: pytest.MonkeyPatch,
) -> ReferenceFixture:
    """A private copy of the nominal fixture under ``tmp_path``, free to mutate. Every git the
    test starts runs in the fixture repository, whose ``HEAD`` is the copy's ``git_sha_tested``."""
    fixture_repository.install(monkeypatch)
    return build_reference_folder(tmp_path, template=reference_template)


# --- Running the checker -------------------------------------------------------------------------


def _run(
    fixture: ReferenceFixture,
    *,
    python_tables: qualify.PythonOutcome | AnalysisHalted | None = None,
    evidence: Path | None = None,
    external: bool = True,
    run_record: Path | None = None,
    references: Path | None = None,
) -> qualify.QualificationResult:
    """``qualify.run_qualification`` of the fixture, its Python outcome unless one is given."""
    record = None if run_record is None else qualify.read_run_record(run_record)
    return qualify.run_qualification(
        fixture.references if references is None else references,
        fixture.python_tables if python_tables is None else python_tables,
        evidence,
        external_evidence=fixture.external if external else None,
        run_record=record,
    )


def _cli(
    argv: Sequence[str], capsys: pytest.CaptureFixture[str]
) -> tuple[int, list[str], list[str]]:
    """``python -m wpct qualify <argv>`` in process: the exit code, stdout and stderr lines."""
    code = cli.main(["qualify", *argv])
    captured = capsys.readouterr()
    return code, captured.out.splitlines(), captured.err.splitlines()


def _reference_argv(fixture: ReferenceFixture) -> list[str]:
    return [
        "--program",
        PROGRAM_07_02,
        "--references",
        str(fixture.references),
        "--external-evidence",
        str(fixture.external),
    ]


def _assert_outcome(
    result: qualify.QualificationResult,
    verdict: str,
    exit_code: int,
    *,
    row: str | Sequence[str] | None = None,
    phrase: str | None = None,
) -> None:
    """Assert the verdict, the exit code and the failure-table row that decided them.

    A row from 0 to 10 must also stand on one of the reasons; rows 11 to 13 decide with none.
    ``phrase`` must occur in one reason. The reasons are shown when the assertion fails.
    """
    shown = "\n".join(
        f"  row {reason.row} {reason.kind}: {reason.text}" for reason in result.reasons
    )
    message = (
        f"verdict {result.verdict!r}, exit {result.exit_code}, row {result.row}; reasons:\n"
        f"{shown or '  (none)'}"
    )
    assert (result.verdict, result.exit_code) == (verdict, exit_code), message
    if row is not None:
        rows = (row,) if isinstance(row, str) else tuple(row)
        assert result.row in rows, message
        if result.row not in ("11", "12", "13"):
            assert any(reason.row == result.row for reason in result.reasons), message
    if phrase is not None:
        assert any(phrase in reason.text for reason in result.reasons), message


def _subject_values(fixture: ReferenceFixture) -> set[str]:
    frame = fixture.python_tables["css_anadata"]
    return {str(value) for column in ("STUDYID", "USUBJID") for value in frame[column]}


# --- The nominal fixture -------------------------------------------------------------------------


def test_nominal_folder_is_exact_pass(
    reference: ReferenceFixture,
    monkeypatch: pytest.MonkeyPatch,
    result_07_02: ProgramResult,
    listing_tables: Mapping[str, tuple[sas_reference.ListingTable, ...]],
    sas_checkpoints: Mapping[str, tuple[sas_reference.SasCheckpoint, ...]],
    tolerances: compare.Tolerances,
) -> None:
    """The nominal fixture is admitted and bit-identical on every cell: EXACT PASS, exit 0.

    Every later case mutates a copy of this fixture, so each starts from a passing inventory. The
    per-quantity rows are the 14 coverage-map entries in report order, whose texts are the
    WPCT-F.07.02 NOT COMPARED quantities of a comparison without SAS exports.
    """
    reference.install_seam(monkeypatch)
    result = _run(reference)

    _assert_outcome(result, _EXACT, _PASS, row="13")
    assert not [reason for reason in result.reasons if reason.kind != "warning"]
    clean = compare.compare_program(
        result_07_02,
        listing_tables[PROGRAM_07_02],
        sas_checkpoints[PROGRAM_07_02],
        dict.fromkeys(schemas.SAS_EXPORT_FILES),
        tolerances,
    )
    not_compared = [
        row.quantity
        for group in clean
        if group.key == compare.GROUP_NOT_COMPARED
        for row in group.rows
        if row.status == compare.NOT_COMPARED
    ]
    assert [quantity.quantity_id for quantity in result.quantities] == [
        entry.quantity_id for entry in qualify.COVERAGE_MAP
    ]
    assert [quantity.report_id for quantity in result.quantities] == not_compared
    assert all(quantity.evaluated for quantity in result.quantities)
    assert all(quantity.matched == quantity.expected for quantity in result.quantities)
    assert result.totals.differing == 0
    assert result.totals.matched == result.totals.expected > 0
    assert result.release == (_SYSVLONG, _SAS_STAT)
    assert result.bridge is not None and result.bridge.status == "match"
    assert qualify.RESIDUE_THRESHOLD_ULPS == 4


def test_nominal_cli_exact_pass(
    reference: ReferenceFixture, monkeypatch: pytest.MonkeyPatch, capsys: pytest.CaptureFixture[str]
) -> None:
    """``python -m wpct qualify`` runs the production driver in memory, which the fixture echoes,
    and prints the lines of AAP 0.6.4 in order, without a subject value."""
    reference.install_seam(monkeypatch)
    code, out, err = _cli(_reference_argv(reference), capsys)

    assert code == _PASS, "\n".join(out + err)
    assert out[:5] == [
        f"program: {PROGRAM_07_02}",
        f"verdict: {_EXACT} [SAS {_SYSVLONG}; SAS/STAT {_SAS_STAT}]",
        "residue_threshold_ulps: 4",
        "bridge: match",
        f"references: {reference.references}",
    ]
    assert [line.split(": ", 1)[0] for line in out[5:10]] == [
        "expected_cells",
        "matched_cells",
        "differing_cells",
        "matched_missing_cells",
        "max_ulp_distance",
    ]
    quantities = [line for line in out if line.startswith("quantity: ")]
    assert out[10:24] == quantities and len(quantities) == len(qualify.COVERAGE_MAP)
    text = "\n".join(out)
    assert not any(value in text for value in _subject_values(reference))


def test_public_verdicts_and_exit_codes_are_the_contract() -> None:
    """``qualify``'s public verdict strings and exit codes are those of AAP 0.6.4, which every
    case asserts as literals, so a change to either contract fails here by name as well."""
    assert (
        qualify.EXACT_PASS,
        qualify.RESIDUE_PASS,
        qualify.FAIL_LOGIC,
        qualify.FAIL_NUMERIC,
        qualify.BLOCKED,
    ) == (_EXACT, _RESIDUE, _LOGIC, _NUMERIC, _BLOCKED)
    assert (qualify.EXIT_PASS, qualify.EXIT_FAIL, qualify.EXIT_BLOCKED) == (_PASS, _FAIL, _STOP)


def test_fixture_copies_share_no_native_state(
    reference_template: ReferenceFixture, tmp_path: Path
) -> None:
    """Each copy of the nominal fixture owns the native entries its seam returns: a frame, marker
    or column changed in place in one copy leaves the session template and every other copy as
    built, so no case depends on the order in which the cases run."""
    first = build_reference_folder(tmp_path / "first", template=reference_template)
    second = build_reference_folder(tmp_path / "second", template=reference_template)
    row = first.row("final", "css_stats", "sas7bdat")
    built = first.native(row).copy()

    changed = first.native(row)
    changed.frame.loc[0, "mean"] = -float(changed.frame["mean"].iat[0])
    changed.markers["mean"][0] = ".Z"
    changed.columns.append(qualify.NativeColumn("WPCT_EXTRA", "num", 8))

    for other in (reference_template, second):
        kept = other.native(other.row("final", "css_stats", "sas7bdat"))
        assert kept.frame.equals(built.frame)
        assert kept.markers == built.markers
        assert kept.columns == built.columns


def _without_next_datasets_end(lines: list[str], line: int) -> list[str]:
    """``lines`` without the first PROC DATASETS step end after 1-based ``line``."""
    found = [n for n in range(line, len(lines)) if lines[n].startswith("NOTE: PROCEDURE DATASETS")]
    assert found, f"the shipped 2016 log runs no PROC DATASETS step after line {line}"
    return [*lines[: found[0]], *lines[found[0] + 1 :]]


@pytest.mark.parametrize(
    ("edit", "message"),
    [
        pytest.param(
            lambda lines, _line: [text for text in lines if not re.match(r"\d+ ", text)],
            "echoes no source line",
            id="no_echoed_source",
        ),
        pytest.param(
            lambda lines, line: [*lines[: line - 1], *lines[line:]],
            r"2016 log line \d+ of log checkpoint CSS_STATS#2 is not the note",
            id="checkpoint_note_absent",
        ),
        pytest.param(
            lambda lines, line: lines[:line],
            r"the step of log checkpoint CSS_STATS#2 \(2016 log line \d+\) never ends",
            id="checkpoint_step_unended",
        ),
        pytest.param(
            lambda lines, line: lines[: line + 1],
            "is not one ending 'NOTE: PROCEDURE DATASETS used",
            id="log_ends_after_the_checkpoint_step",
        ),
        pytest.param(
            _without_next_datasets_end,
            "is not one ending 'NOTE: PROCEDURE DATASETS used",
            id="next_step_is_not_datasets",
        ),
    ],
)
def test_fixture_log_helpers_name_the_broken_log_contract(
    edit: Callable[[list[str], int], list[str]],
    message: str,
    repo_paths: RepoPaths,
    result_07_02: ProgramResult,
) -> None:
    """The capture-log builders fail on a shipped log that breaks their contract, naming the
    record they sought, rather than raising a bare ``StopIteration`` or ``IndexError`` or placing
    the capture append after a later DATASETS step."""
    shipped = _lines(repo_paths.log_file(PROGRAM_07_02).read_bytes().decode("latin-1"))
    lines = [
        spec.line
        for spec in sas_reference.LOG_CHECKPOINT_MAP[PROGRAM_07_02]
        if (spec.SAS_DATASET, spec.OCCURRENCE) == ("CSS_STATS", 2)
    ]
    assert len(lines) == 1, lines
    with pytest.raises(AssertionError, match=f"^log contract: .*{message}"):
        start, body = _included_body(edit(shipped, lines[0]))
        _with_instrumentation(body, start, result_07_02.datasets["css_stats"], ("CSS_STATS", 2))


@pytest.mark.parametrize(
    ("a", "b", "distance"),
    [
        pytest.param(1.0, float(np.nextafter(1.0, 2.0)), 1, id="one_and_its_successor"),
        pytest.param(0.0, -0.0, 0, id="signed_zeros"),
        pytest.param(5e-324, -5e-324, 2, id="smallest_subnormals"),
        pytest.param(-1.1807228915662651, _moved(-1.1807228915662651, 5), 5, id="five_steps"),
        pytest.param(33.338920, _moved(33.338920, 3), 3, id="three_steps"),
    ],
)
def test_ulp_distance_matches_the_ordered_key_oracle(a: float, b: float, distance: int) -> None:
    """``qualify.ulp_distance`` is the distance of the ordered keys of AAP 0.6.2, computed here
    independently; both zeros map to 0, so a sign-of-zero difference is a distance of 0."""
    assert _oracle_ulp(_bits(a), _bits(b)) == distance
    assert qualify.ulp_distance(_bits(a), _bits(b)) == distance
    assert qualify.ulp_distance(_bits(b), _bits(a)) == distance


# --- The failure table (AAP 0.6.4) ---------------------------------------------------------------


@dataclass(frozen=True)
class _Context:
    """The session fixtures a case's mutation reads."""

    tolerances: compare.Tolerances
    listing_tables: Mapping[str, tuple[sas_reference.ListingTable, ...]]


@dataclass(frozen=True)
class _Case:
    """One mutation of the nominal fixture and the outcome the failure table gives it.

    ``mutate`` edits the fixture copy and returns extra ``_run`` arguments; ``check`` asserts more
    on the result; ``stdout`` lists lines the command line must also print, for cases whose Python
    outcome is the production run's.
    """

    mutate: Callable[[ReferenceFixture, _Context], dict[str, Any] | None]
    verdict: str
    exit_code: int
    row: str | tuple[str, ...]
    phrase: str | None = None
    check: Callable[[qualify.QualificationResult], None] | None = None
    stdout: tuple[str, ...] = ()


def _stats_key(fixture: ReferenceFixture, position: int = 0) -> dict[str, str]:
    """The key texts of one ``css_stats`` row, as its HEX16 file leads with them."""
    row = fixture.python_tables["css_stats"].iloc[position]
    return {
        "PARAMCD": row["PARAMCD"],
        "ATPTN": _int_text(row["ATPTN"]),
        "AVISITN": _int_text(row["AVISITN"]),
        "TRTPN": _int_text(row["TRTPN"]),
    }


def _record(
    quantity_id: str,
    field_name: str,
    key: Mapping[str, str],
    ulp: int,
    *,
    method: str = "recompute_6a",
    stage: int | None = 4,
    inputs_identical: bool = True,
    recomputed: bool = True,
) -> dict[str, Any]:
    """One evidence record keyed by an aggregate cell's own key."""
    return {
        "quantity_id": quantity_id,
        "field": field_name,
        "key": {name: text if name == "PARAMCD" else int(text) for name, text in key.items()},
        "method": method,
        "stage": stage,
        "ulp_distance": ulp,
        "stage_inputs_bit_identical": inputs_identical,
        "recomputed_from_sas_values_bit_identical": recomputed,
    }


def _move_mean(fixture: ReferenceFixture, steps: int, *, in_sum: bool = True) -> None:
    """Make the first ``css_stats`` mean differ from SAS's by ``steps`` ULPs.

    With ``in_sum`` the difference is one the 6a match places in the SUM: SAS's SUM of that row
    moves, as another accumulation order gives it, and SAS's mean is that SUM / N, ``steps`` ULPs
    from Python's mean, while Python's SUM, which its operands still give, keeps its value.
    Otherwise only Python's mean moves, and Python's SUM equals SAS's.
    """
    stats = fixture.python_tables["css_stats"]
    mean = float(stats["mean"].iat[0])
    if not in_sum:
        stats.loc[0, "mean"] = _moved(mean, steps)
        return
    key = {name: stats[name].iat[0] for name in ("PARAMCD", "ATPTN", "AVISITN", "TRTPN")}
    sums_row = _sas_row(fixture, "summary_sums", **key)
    sums = fixture.native(fixture.row("final", "summary_sums", "sas7bdat")).frame
    total, n = float(sums["sum"].iat[sums_row]), float(stats["n"].iat[0])
    found = next(
        (
            (candidate, target)
            for target in (_moved(mean, steps), _moved(mean, -steps))
            for offset in sorted(range(-8, 9), key=abs)
            for candidate in (_moved(target * n, offset),)
            if _bits(candidate / n) == _bits(target) and _bits(candidate) != _bits(total)
        ),
        None,
    )
    assert found is not None, f"no SAS SUM other than Python's gives a mean {steps} ULPs away"
    _set_sas_values(fixture, "summary_sums", {(sums_row, "sum"): found[0]})
    stats_row = _sas_row(fixture, "css_stats", **key)
    _set_sas_values(fixture, "css_stats", {(stats_row, "mean"): found[1]})


def _with_mean_record(
    steps: int, *, in_sum: bool = True, **record: Any
) -> Callable[[ReferenceFixture, _Context], None]:
    """Move the first ``mean`` by ``steps`` ULPs (:func:`_move_mean`, its difference in SAS's SUM
    unless ``in_sum`` is false) and commit one record for it."""

    def mutate(fixture: ReferenceFixture, _context: _Context) -> None:
        _move_mean(fixture, steps, in_sum=in_sum)
        options = dict(record)
        key = _stats_key(fixture, options.pop("key_row", 0))
        ulp = options.pop("ulp", steps)
        fixture.add_evidence([_record("css_stats.mean", "mean", key, ulp, **options)])

    return mutate


def _one_bit(fixture: ReferenceFixture, context: _Context) -> None:
    frame = fixture.python_tables["css_stats"]
    before = float(frame["mean"].iat[0])
    after = _from_bits(_bits(before) ^ 1)
    assert before != 0 and abs(after - before) <= context.tolerances.limit("summary_statistics")
    frame.loc[0, "mean"] = after


def _check_one_bit(result: qualify.QualificationResult) -> None:
    mean = next(q for q in result.quantities if q.quantity_id == "css_stats.mean")
    assert (mean.differing, mean.max_ulp) == (1, 1)


def _missing_and_extra_key(fixture: ReferenceFixture, _context: _Context) -> None:
    frame = fixture.python_tables["css_stats"]
    added = frame.iloc[[0]].copy()
    added["AVISITN"] = float(frame["AVISITN"].max()) + 1
    fixture.python_tables["css_stats"] = pd.concat([frame.iloc[1:], added], ignore_index=True)


def _hex16_byte(fixture: ReferenceFixture, _context: _Context) -> None:
    path = fixture.path(fixture.row("final", "summary_sums", "hex16"))
    data = bytearray(path.read_bytes())
    position = len(data) - 2
    data[position] = ord("1") if data[position] != ord("1") else ord("2")
    path.write_bytes(bytes(data))


def _absent_references(fixture: ReferenceFixture, _context: _Context) -> dict[str, Any]:
    return {"references": fixture.references.parent / "absent"}


def _file_references(fixture: ReferenceFixture, _context: _Context) -> dict[str, Any]:
    path = fixture.references.parent / "a_file"
    path.write_bytes(b"a regular file, not a references folder\n")
    return {"references": path}


def _no_manifest(fixture: ReferenceFixture, _context: _Context) -> None:
    (fixture.references / "manifest.json").unlink()


def _invalid_json(fixture: ReferenceFixture, _context: _Context) -> None:
    (fixture.references / "manifest.json").write_bytes(b"{ this is not JSON\n")


def _manifest_edit(edit: Callable[[dict[str, Any]], None]) -> Callable[..., None]:
    def mutate(fixture: ReferenceFixture, _context: _Context) -> None:
        edit(fixture.manifest)
        fixture.write_manifest()

    return mutate


def _bump_rows(manifest: dict[str, Any]) -> None:
    entry = next(
        entry
        for entry in manifest["files"]
        if entry.get("path") == f"{PROGRAM_07_02}_summary_sums.csv"
    )
    entry["rows"] += 1


_SUMS_CSV = f"{PROGRAM_07_02}_summary_sums.csv"


def _check_no_reason_holds(text: str) -> Callable[[qualify.QualificationResult], None]:
    """A check that no reason repeats ``text``, unvalidated manifest text reasons never echo."""

    def check(result: qualify.QualificationResult) -> None:
        echoed = [reason.text for reason in result.reasons if text in reason.text]
        assert not echoed, echoed

    return check


def _listed_path(path: Callable[[ReferenceFixture], str]) -> Callable[..., None]:
    """List the committed ``summary_sums`` CSV entry under ``path(fixture)``, the file in place."""

    def mutate(fixture: ReferenceFixture, _context: _Context) -> None:
        entry = next(entry for entry in fixture.manifest["files"] if entry.get("path") == _SUMS_CSV)
        entry["path"] = path(fixture)
        fixture.write_manifest()

    return mutate


def _linked_sums(hard: bool) -> Callable[..., None]:
    """Make the committed ``summary_sums`` CSV a symbolic link to a copy outside the folder, or
    give it a second hard link there; its bytes, and so every digest, are unchanged."""

    def mutate(fixture: ReferenceFixture, _context: _Context) -> None:
        listed = fixture.references / _SUMS_CSV
        outside = fixture.references.parent / f"outside_{_SUMS_CSV}"
        if hard:
            os.link(listed, outside)
        else:
            listed.rename(outside)
            listed.symlink_to(outside)

    return mutate


def _listed_twice(manifest: dict[str, Any]) -> None:
    entry = next(entry for entry in manifest["files"] if entry.get("path") == _SUMS_CSV)
    manifest["files"].append(dict(entry))


def _shared_file(
    row: tuple[str, str, str], onto: tuple[str, str, str]
) -> Callable[[ReferenceFixture, _Context], None]:
    """Point the index row ``(run, role, format)`` at the file of the binding ``onto`` in the same
    store and remove its own file; the fixture is resealed, so only the binding is wrong."""

    def mutate(fixture: ReferenceFixture, _context: _Context) -> None:
        moved = fixture.row(*row)
        fixture.path(moved).unlink()
        moved["path"] = fixture.row(*onto)["path"]
        fixture.reseal()

    return mutate


def _text_edit(
    run: str, role: str, transform: Callable[[str], str]
) -> Callable[[ReferenceFixture, _Context], None]:
    def mutate(fixture: ReferenceFixture, _context: _Context) -> None:
        fixture.edit_text(run, role, transform)
        fixture.reseal()

    return mutate


def _drop_completion(text: str) -> str:
    return "".join(line for line in text.splitlines(True) if "Capture finished with" not in line)


def _error_before_return(text: str) -> str:
    lines = text.splitlines(True)
    lines.insert(len(lines) - 1, "ERROR: synthetic error line in the included program.\n")
    return "".join(lines)


def _one_observation_fewer(text: str) -> str:
    """The first ``css_anadata`` observation count a program log prints, lowered by one."""
    return re.sub(
        r"(NOTE: The data set WORK\.CSS_ANADATA has )(\d+)( observations)",
        lambda match: f"{match[1]}{int(match[2]) - 1}{match[3]}",
        text,
        count=1,
    )


#: A launcher row-count warning [WPCT-F.07.02_capture.sas:288] in the form it prints.
_ROW_COUNT_WARNING_LINE = (
    "WARNING: (WPCT CAPTURE) WORK.CSS_STATS has 59 rows, but the shipped SAS log reports 60 for "
    "css_stats.csv."
)


def _control_count(fixture: ReferenceFixture, _context: _Context) -> None:
    records = len(fixture.python_tables["css_anadata"])
    before = f"NOTE: The data set WORK.CSS_ANADATA has {records} observations"
    after = f"NOTE: The data set WORK.CSS_ANADATA has {records - 1} observations"
    fixture.edit_text("control", "control_program_log", lambda text: text.replace(before, after, 1))
    fixture.reseal()


def _hex16_records(
    table: str, edit: Callable[[list[str], list[list[str]]], None]
) -> Callable[[ReferenceFixture, _Context], None]:
    def mutate(fixture: ReferenceFixture, _context: _Context) -> None:
        fixture.edit_hex16("final", table, edit)
        fixture.reseal()

    return mutate


def _not_hex(header: list[str], records: list[list[str]]) -> None:
    records[0][header.index("sum")] = "zzzzzzzzzzzzzzzz"


def _duplicate_key(header: list[str], records: list[list[str]]) -> None:
    for name in ("PARAMCD", "ATPTN", "AVISITN", "TRTPN"):
        for column in (name, f"{name}_hex16"):
            if column in header:
                records[1][header.index(column)] = records[0][header.index(column)]


def _drop_hex_column(header: list[str], records: list[list[str]]) -> None:
    position = header.index("css")
    del header[position]
    for record in records:
        del record[position]


def _native_one_ulp(fixture: ReferenceFixture, _context: _Context) -> None:
    def mutate(native: _Native) -> None:
        native.frame.loc[0, "sum"] = _moved(float(native.frame["sum"].iat[0]), 1)

    fixture.set_native("final", "summary_sums", mutate)


def _no_external(_fixture: ReferenceFixture, _context: _Context) -> dict[str, Any]:
    return {"external": False}


def _unverified_nan(fixture: ReferenceFixture, _context: _Context) -> None:
    paramcd, atptn = qualify.STRATA[0]
    key = {"PARAMCD": paramcd, "ATPTN": _int_text(atptn), "Source": "Error"}
    fixture.set_hex_cell("final", "glm_overallanova", key, "FValue", _UNVERIFIED_NAN)
    fixture.reseal()


def _seventeen_digits(fixture: ReferenceFixture, _context: _Context) -> None:
    path = fixture.path(fixture.row("final", "css_stats", "csv"))
    header, records = _read_csv(path)
    value = float(fixture.python_tables["css_stats"]["mean"].iat[0])
    records[0][header.index("mean")] = format(value, ".16e")
    _write_csv(path, header, records)
    fixture.reseal()


_CsvEdit = Callable[[list[str], list[list[str]]], None]


def _csv_rewrite(table: str, edit: _CsvEdit) -> Callable[[ReferenceFixture, _Context], None]:
    """Rewrite the final ``table`` CSV's header and records through ``edit``, and reseal the index
    and manifest, so only the file's form departs from what ``%wpct_export_csv`` writes."""

    def mutate(fixture: ReferenceFixture, _context: _Context) -> None:
        path = fixture.path(fixture.row("final", table, "csv"))
        header, records = _read_csv(path)
        edit(header, records)
        _write_csv(path, header, records)
        fixture.reseal()

    return mutate


def _without(name: str) -> _CsvEdit:
    def edit(header: list[str], records: list[list[str]]) -> None:
        position = header.index(name)
        for line in (header, *records):
            del line[position]

    return edit


def _renamed(name: str, new_name: str) -> _CsvEdit:
    def edit(header: list[str], _records: list[list[str]]) -> None:
        header[header.index(name)] = new_name

    return edit


def _index_column(name: str) -> _CsvEdit:
    """Lead with an index column, as ``DataFrame.to_csv`` writes one: unnamed by default."""

    def edit(header: list[str], records: list[list[str]]) -> None:
        header.insert(0, name)
        for number, record in enumerate(records):
            record.insert(0, str(number))

    return edit


def _non_ascii(table: str, file_format: str) -> Callable[[ReferenceFixture, _Context], None]:
    """End the header line of the final ``table`` file in ``file_format`` with one byte above
    0x7F and reseal the index and manifest, so the file is hash-consistent and only its bytes
    break the CSV ASCII rule (AAP 0.4.4)."""

    def mutate(fixture: ReferenceFixture, _context: _Context) -> None:
        path = fixture.path(fixture.row("final", table, file_format))
        path.write_bytes(path.read_bytes().replace(b"\n", b"\xe9\n", 1))
        fixture.reseal()

    return mutate


def _swapped(first: str, second: str) -> _CsvEdit:
    def edit(header: list[str], records: list[list[str]]) -> None:
        one, other = header.index(first), header.index(second)
        for line in (header, *records):
            line[one], line[other] = line[other], line[one]

    return edit


def _duplicated_key(_header: list[str], records: list[list[str]]) -> None:
    records[1] = list(records[0])


def _fractional(name: str) -> _CsvEdit:
    def edit(header: list[str], records: list[list[str]]) -> None:
        records[0][header.index(name)] += ".5"

    return edit


def _last_row_dropped(_header: list[str], records: list[list[str]]) -> None:
    del records[-1]


def _last_column_dropped(header: list[str], records: list[list[str]]) -> None:
    for line in (header, *records):
        del line[-1]


def _cell(name: str, text: str) -> _CsvEdit:
    def edit(header: list[str], records: list[list[str]]) -> None:
        records[0][header.index(name)] = text

    return edit


def _label_words(header: list[str], records: list[list[str]]) -> None:
    records[0][header.index("Parameter")] += " X Y"


def _declared_length(file_format: str) -> Callable[[ReferenceFixture, _Context], None]:
    """Widen the last column the manifest declares for the final ``css_stats`` file."""

    def mutate(fixture: ReferenceFixture, _context: _Context) -> None:
        path = fixture.row("final", "css_stats", file_format)["path"]
        entry = next(entry for entry in fixture.manifest["files"] if entry.get("path") == path)
        entry["columns"][-1]["length"] += 1
        fixture.write_manifest()

    return mutate


def _other_bridge(manifest: dict[str, Any]) -> None:
    bridge = manifest["bridge"]
    manifest["bridge"] = {
        "status": "mismatch",
        "log_counts_matched": bridge["log_counts_matched"] - 1,
        "listing_cells_matched": bridge["listing_cells_matched"],
        "mismatches": ["log:CSS_ANADATA#1"],
    }


def _empty_tables(fixture: ReferenceFixture, _context: _Context) -> None:
    def empty(native: _Native) -> None:
        native.frame = native.frame.iloc[0:0].reset_index(drop=True)
        native.markers = {name: [] for name in native.markers}

    for table in ("css_stats", "parameter_estimates", "summary_sums", "css_anadata"):
        fixture.edit_hex16("final", table, lambda _header, records: records.clear())
        path = fixture.path(fixture.row("final", table, "csv"))
        _write_csv(path, _read_csv(path)[0], [])
        fixture.set_native("final", table, empty)
    fixture.reseal()


def _python_outcome(outcome: object) -> Callable[[ReferenceFixture, _Context], dict[str, Any]]:
    def mutate(_fixture: ReferenceFixture, _context: _Context) -> dict[str, Any]:
        return {"python_tables": outcome}

    return mutate


def _python_edit(
    table: str, edit: Callable[[pd.DataFrame], None]
) -> Callable[[ReferenceFixture, _Context], None]:
    def mutate(fixture: ReferenceFixture, _context: _Context) -> None:
        edit(fixture.python_tables[table])

    return mutate


def _duplicate_python_key(frame: pd.DataFrame) -> None:
    for column in ("AVISITN", "TRTPN"):
        frame.loc[1, column] = frame.loc[0, column]


def _first_row_stratum(fixture: ReferenceFixture, table: str) -> str:
    """The stratum label of a Python table's first row, asserted to be the first pinned one."""
    first = fixture.python_tables[table].iloc[0]
    label = _stratum_label(first["PARAMCD"], first["ATPTN"])
    assert label == _stratum_label(*qualify.STRATA[0])
    return label


def _repeat_first_row(table: str, **changes: Any) -> Callable[[ReferenceFixture, _Context], None]:
    """Append a copy of a Python table's first row, with ``changes`` applied to the copy."""

    def mutate(fixture: ReferenceFixture, _context: _Context) -> None:
        _first_row_stratum(fixture, table)
        frame = fixture.python_tables[table]
        added = frame.iloc[[0]].copy()
        for column, value in changes.items():
            added[column] = value
        fixture.python_tables[table] = pd.concat([frame, added], ignore_index=True)

    return mutate


def _drop_first_row(table: str) -> Callable[[ReferenceFixture, _Context], None]:
    def mutate(fixture: ReferenceFixture, _context: _Context) -> None:
        _first_row_stratum(fixture, table)
        frame = fixture.python_tables[table]
        fixture.python_tables[table] = frame.iloc[1:].reset_index(drop=True)

    return mutate


def _drop_python_table(table: str) -> Callable[[ReferenceFixture, _Context], None]:
    def mutate(fixture: ReferenceFixture, _context: _Context) -> None:
        del fixture.python_tables[table]

    return mutate


def _drop_python_column(table: str, column: str) -> Callable[[ReferenceFixture, _Context], None]:
    def mutate(fixture: ReferenceFixture, _context: _Context) -> None:
        fixture.python_tables[table] = fixture.python_tables[table].drop(columns=[column])

    return mutate


def _shift_atptn(*tables: str) -> Callable[[ReferenceFixture, _Context], None]:
    """Move every ATPTN of the Python ``tables`` off the pinned time points, so none of their keys
    pairs with a SAS key while every SAS table keeps its rows."""

    def mutate(fixture: ReferenceFixture, _context: _Context) -> None:
        for table in tables:
            frame = fixture.python_tables[table]
            frame["ATPTN"] = frame["ATPTN"] + 1000.0

    return mutate


def _aliased_as(flag: Callable[[bool], object]) -> Callable[[pd.DataFrame], None]:
    """Rewrite the Python ``ALIASED`` column, each flag ``f`` as ``flag(f)``."""

    def edit(frame: pd.DataFrame) -> None:
        frame["ALIASED"] = pd.Series(
            [flag(bool(value)) for value in frame["ALIASED"]], index=frame.index, dtype=object
        )
        if all(type(value) is int for value in frame["ALIASED"]):
            frame["ALIASED"] = frame["ALIASED"].astype("int64")

    return edit


def _freq_off_by_one(
    python: object = None,
) -> Callable[[ReferenceFixture, _Context], dict[str, Any]]:
    """Raise the first ``summary_sums`` ``_FREQ_`` by one in its HEX16, native and CSV forms, so
    the SAS evidence disagrees only with the external ``css_anadata`` counts; ``python``, when
    given, is the Python outcome instead of the run's."""

    def mutate(fixture: ReferenceFixture, _context: _Context) -> dict[str, Any]:
        first = fixture.native(fixture.row("final", "summary_sums", "sas7bdat")).frame.iloc[0]
        value = float(first["_FREQ_"]) + 1
        key = {
            "PARAMCD": str(first["PARAMCD"]).rstrip(" "),
            **{name: _int_text(first[name]) for name in ("ATPTN", "AVISITN", "TRTPN")},
        }
        fixture.set_hex_cell("final", "summary_sums", key, "_FREQ_", _bits(value))

        def alter(native: _Native) -> None:
            native.frame.loc[0, "_FREQ_"] = value

        fixture.set_native("final", "summary_sums", alter)
        path = fixture.path(fixture.row("final", "summary_sums", "csv"))
        header, records = _read_csv(path)
        if "_FREQ_" in header:
            records[0][header.index("_FREQ_")] = _number_text(value, None)
            _write_csv(path, header, records)
        fixture.reseal()
        return {} if python is None else {"python_tables": python}

    return mutate


def _checks(
    *checks: Callable[[qualify.QualificationResult], None],
) -> Callable[[qualify.QualificationResult], None]:
    def check(result: qualify.QualificationResult) -> None:
        for one in checks:
            one(result)

    return check


def _check_not_evaluated(
    numbers: Sequence[int] | None, phrase: str = ""
) -> Callable[[qualify.QualificationResult], None]:
    """The coverage-map entries ``numbers`` (every entry when None) are not evaluated, each with
    ``phrase`` in its reason; every other entry is evaluated."""

    def check(result: qualify.QualificationResult) -> None:
        for entry, quantity in zip(qualify.COVERAGE_MAP, result.quantities, strict=True):
            assert quantity.quantity_id == entry.quantity_id
            if numbers is None or entry.number in numbers:
                assert not quantity.evaluated, entry.quantity_id
                assert phrase in (quantity.not_evaluated_reason or ""), quantity
            else:
                assert quantity.evaluated, quantity

    return check


def _check_no_reason_in_row(row: str) -> Callable[[qualify.QualificationResult], None]:
    def check(result: qualify.QualificationResult) -> None:
        held = [reason.text for reason in result.reasons if reason.row == row]
        assert not held, held

    return check


def _check_reason_in_row(row: str, phrase: str) -> Callable[[qualify.QualificationResult], None]:
    def check(result: qualify.QualificationResult) -> None:
        assert any(r.row == row and phrase in r.text for r in result.reasons), result.reasons

    return check


def _check_key_set(
    *expected: tuple[int, str], absent: Sequence[int] = ()
) -> Callable[[qualify.QualificationResult], None]:
    """Each ``(number, what)`` stands as one row-7 reason of that coverage-map entry naming its
    report ID, the first pinned stratum, ``key set`` and one key; ``absent`` entries hold none,
    and no reason names a table in place of its quantity."""

    def check(result: qualify.QualificationResult) -> None:
        label = _stratum_label(*qualify.STRATA[0])
        texts = [reason.text for reason in result.reasons if reason.row == "7"]
        for number, what in expected:
            report_id = qualify.COVERAGE_MAP[number - 1].report_id
            wanted = f"{report_id}: {label}: key set: 1 key: {what}"
            assert texts.count(wanted) == 1, texts
        for number in absent:
            report_id = qualify.COVERAGE_MAP[number - 1].report_id
            assert not [text for text in texts if text.startswith(f"{report_id}: ")], texts
        assert not [text for text in texts if text.startswith(f"{label}: ")], texts

    return check


def _sas_missing_code(fixture: ReferenceFixture, _context: _Context) -> None:
    frame = fixture.python_tables["css_stats"]
    position = int(np.flatnonzero(frame["pval"].isna().to_numpy())[0])
    fixture.set_hex_cell(
        "final", "css_stats", _stats_key(fixture, position), "pval", _MISSING_PATTERNS[".A"]
    )

    def mark(native: _Native) -> None:
        native.markers["pval"][position] = ".A"

    fixture.set_native("final", "css_stats", mark)
    fixture.reseal()


def _estimate_row(frame: pd.DataFrame, effect: str, level: str = "") -> int:
    """The position of the first stratum's ParameterEstimates row of ``effect`` and ``level``."""
    paramcd, atptn = qualify.STRATA[0]
    hits = np.flatnonzero(
        _stratum_mask(frame, paramcd, atptn)
        & (frame["EFFECT"] == effect).to_numpy(dtype=bool)
        & (frame["LEVEL"] == level).to_numpy(dtype=bool)
    )
    assert len(hits) == 1
    return int(hits[0])


def _aliased_position(frame: pd.DataFrame) -> int:
    paramcd, atptn = qualify.STRATA[0]
    hits = np.flatnonzero(
        _stratum_mask(frame, paramcd, atptn) & frame["ALIASED"].to_numpy(dtype=bool)
    )
    assert len(hits) == 1
    return int(hits[0])


def _relabel_parameter(frame: pd.DataFrame) -> None:
    position = _estimate_row(frame, "BASE")
    frame.loc[position, "PARAMETER"] = f"{frame['PARAMETER'].iat[position]} X"


def _flip_aliased(frame: pd.DataFrame) -> None:
    position = _aliased_position(frame)
    frame.loc[position, "ALIASED"] = not bool(frame["ALIASED"].iat[position])


def _matrix_columns(fixture: ReferenceFixture, table: str) -> list[str]:
    """The matrix columns of ``glm_xpx`` or ``glm_invxpx`` in storage order: every native column
    its reference table does not fix."""
    fixed = {column.name for column in qualify.REFERENCE_TABLES[table].columns}
    native = fixture.native(fixture.row("final", table, "sas7bdat"))
    return [column.name for column in native.columns if column.name not in fixed]


def _label_name(text: str) -> str:
    """A parameter label or matrix column name upper-cased, without its other characters than
    letters and digits: the form by which the V7 column ``TRTPN_54`` names the row ``TRTPN 54``."""
    return re.sub(r"[^A-Z0-9]", "", text.upper())


def _matrix_layout(
    table: str, layout: Callable[[list[str]], list[tuple[str, str]]]
) -> Callable[[ReferenceFixture, _Context], None]:
    """Lay out the matrix columns of ``table`` anew, alike in its HEX16, CSV and native forms.

    ``layout`` maps the matrix column names in storage order to ``(old, new)`` pairs in the new
    storage order: each matrix slot takes the cells of ``old`` under the name ``new``, so a rename
    keeps every cell in place and a permutation moves each column with its cells.
    """

    def mutate(fixture: ReferenceFixture, _context: _Context) -> None:
        pairs = layout(_matrix_columns(fixture, table))
        moved = {old for old, _ in pairs}

        def plan(names: Sequence[str]) -> list[tuple[int, str]]:
            """Each slot's source position and new name."""
            source = {name: position for position, name in enumerate(names)}
            slots = iter(pairs)
            planned = []
            for position, name in enumerate(names):
                if name in moved:
                    old, new = next(slots)
                    planned.append((source[old], new))
                else:
                    planned.append((position, name))
            return planned

        def arrange(header: list[str], records: list[list[str]]) -> None:
            planned = plan(header)
            header[:] = [new for _, new in planned]
            for record in records:
                record[:] = [record[old] for old, _ in planned]

        fixture.edit_hex16("final", table, arrange)
        path = fixture.path(fixture.row("final", table, "csv"))
        header, records = _read_csv(path)
        arrange(header, records)
        _write_csv(path, header, records)

        def native(entry: _Native) -> None:
            names = [column.name for column in entry.columns]
            planned = plan(names)
            entry.columns = [
                qualify.NativeColumn(new, entry.columns[old].type, entry.columns[old].length)
                for old, new in planned
            ]
            entry.frame = pd.DataFrame(
                {new: entry.frame[names[old]].to_numpy() for old, new in planned}
            )
            entry.markers = {
                new: entry.markers[names[old]]
                for old, new in planned
                if names[old] in entry.markers
            }

        fixture.set_native("final", table, native)
        fixture.reseal()

    return mutate


def _collapsed_columns(names: list[str]) -> list[tuple[str, str]]:
    """Rename the ``BASE`` matrix column after a CLASS-level column without its underscore, so the
    two column names collapse to one label name (``TRTPN_0`` and ``TRTPN0``)."""
    target = next(name.replace("_", "") for name in names if "_" in name)
    return [(name, target if name == "BASE" else name) for name in names]


def _matrix_cells(
    fixture: ReferenceFixture, table: str, row_label: str, cells: Mapping[str, float | str]
) -> None:
    """Set ``cells`` of the first stratum's ``row_label`` row of ``table`` alike in its HEX16, CSV
    and native forms; a ``Parameter`` entry relabels the row."""
    paramcd, atptn = qualify.STRATA[0]
    key = {"PARAMCD": paramcd, "ATPTN": _int_text(atptn), "Parameter": row_label}

    def edit(header: list[str], records: list[list[str]], number: Callable[[float], str]) -> None:
        hits = [
            record
            for record in records
            if all(record[header.index(name)] == value for name, value in key.items())
        ]
        assert len(hits) == 1, f"{table}: {len(hits)} records with the key {key}"
        for column, value in cells.items():
            hits[0][header.index(column)] = value if isinstance(value, str) else number(value)

    fixture.edit_hex16(
        "final",
        table,
        lambda header, records: edit(header, records, lambda value: _hex16(_bits(value))),
    )
    path = fixture.path(fixture.row("final", table, "csv"))
    header, records = _read_csv(path)
    edit(header, records, lambda value: _number_text(value, None))
    _write_csv(path, header, records)

    def native(entry: _Native) -> None:
        frame = entry.frame
        mask = _stratum_mask(frame, paramcd, atptn) & (frame["Parameter"] == row_label).to_numpy(
            dtype=bool
        )
        assert int(mask.sum()) == 1
        for column, value in cells.items():
            frame.loc[mask, column] = value

    fixture.set_native("final", table, native)
    fixture.reseal()


def _relabel_matrix_row(
    table: str, old: str, new: str
) -> Callable[[ReferenceFixture, _Context], None]:
    """Relabel the first stratum's ``old`` row of ``table`` to ``new``, its cells unchanged."""

    def mutate(fixture: ReferenceFixture, _context: _Context) -> None:
        _matrix_cells(fixture, table, old, {"Parameter": new})

    return mutate


def _aliased_response_cell(axis: str) -> Callable[[ReferenceFixture, _Context], None]:
    """Give the first stratum's aliased parameter a nonzero InvXPX cell at the response ``CHG``:
    in its own row (``axis="row"``) or in its column, from the response row. Every parameter cell
    of its row and column stays zero bits, so only the response cell shows that SAS did not alias
    it, and Python's ``ALIASED`` then differs from the established SAS aliasing."""

    def mutate(fixture: ReferenceFixture, _context: _Context) -> None:
        estimates = fixture.python_tables["parameter_estimates"]
        label = str(estimates["PARAMETER"].iat[_aliased_position(estimates)])
        own = next(
            name
            for name in _matrix_columns(fixture, "glm_invxpx")
            if _label_name(name) == _label_name(label)
        )
        row_label, column = (label, "CHG") if axis == "row" else ("CHG", own)
        _matrix_cells(fixture, "glm_invxpx", row_label, {column: 1.0})

    return mutate


def _check_unestablished(phrase: str) -> Callable[[qualify.QualificationResult], None]:
    """The first stratum's aliasing is unestablished under row 5, for the reason ``phrase``."""

    def check(result: qualify.QualificationResult) -> None:
        prefix = f"aliasing unestablished for {_stratum_label(*qualify.STRATA[0])}: "
        texts = [reason.text for reason in result.reasons if reason.row == "5"]
        assert any(text.startswith(prefix) and phrase in text for text in texts), texts

    return check


def _check_aliasing_established(result: qualify.QualificationResult) -> None:
    """No stratum's aliasing is unestablished."""
    texts = [reason.text for reason in result.reasons]
    assert not any("aliasing unestablished" in text for text in texts), texts


def _verified_logic(fixture: ReferenceFixture, _context: _Context) -> None:
    frame = fixture.python_tables["css_stats"]
    paramcd, atptn = qualify.STRATA[0]
    position = int(
        np.flatnonzero(_stratum_mask(frame, paramcd, atptn) & frame["pval"].notna().to_numpy())[0]
    )
    frame.loc[position, "pval"] = _moved(float(frame["pval"].iat[position]), 1)
    fixture.add_triage_findings(
        [fixture.finding("css_stats.pval", _stratum_label(paramcd, atptn), 7, "logic")]
    )


def _unverifiable_logic(fixture: ReferenceFixture, _context: _Context) -> None:
    frame = fixture.python_tables["parameter_estimates"]
    position = _estimate_row(frame, "BASE")
    frame.loc[position, "ESTIMATE"] = _moved(float(frame["ESTIMATE"].iat[position]), 2)
    paramcd, atptn = qualify.STRATA[0]
    fixture.add_triage_findings(
        [fixture.finding("parameter_estimates.values", _stratum_label(paramcd, atptn), 6, "logic")]
    )


def _merged_rows(fixture: ReferenceFixture) -> list[int]:
    """The first stratum's Python ``css_stats`` rows that carry a merged p-value."""
    frame = fixture.python_tables["css_stats"]
    paramcd, atptn = qualify.STRATA[0]
    rows = np.flatnonzero(_stratum_mask(frame, paramcd, atptn) & frame["pval"].notna().to_numpy())
    assert len(rows) >= 2
    return [int(row) for row in rows]


def _merge_defect(fixture: ReferenceFixture, _context: _Context) -> None:
    """Move Python's first merged p-value 1 ULP while its PROBT keeps SAS's bits: the merge
    relation holds on SAS and not on Python."""
    frame = fixture.python_tables["css_stats"]
    position = _merged_rows(fixture)[0]
    frame.loc[position, "pval"] = _moved(float(frame["pval"].iat[position]), 1)


def _carried_drift(fixture: ReferenceFixture, _context: _Context) -> None:
    """Move the PROBT of the second merged row's TRTPN level 1 ULP and merge it as Python does:
    both merge relations hold, so that row's p-value differs from upstream, not in the merge."""
    stats = fixture.python_tables["css_stats"]
    position = _merged_rows(fixture)[1]
    estimates = fixture.python_tables["parameter_estimates"]
    row = _estimate_row(estimates, "TRTPN", _int_text(stats["TRTPN"].iat[position]))
    assert _bits(stats["pval"].iat[position]) == _bits(estimates["PROBT"].iat[row])
    moved = _moved(float(estimates["PROBT"].iat[row]), 1)
    estimates.loc[row, "PROBT"] = moved
    stats.loc[position, "pval"] = moved


def _misplaced_pval(fixture: ReferenceFixture, _context: _Context) -> None:
    """Give Python a p-value at a first-stratum row off the endpoint visit, where the merge leaves
    ``pval`` missing and SAS holds ``.``."""
    frame = fixture.python_tables["css_stats"]
    paramcd, atptn = qualify.STRATA[0]
    endpoint = float(wpct_f_07_02.Config().e_visn)
    target = int(
        np.flatnonzero(
            _stratum_mask(frame, paramcd, atptn)
            & frame["pval"].isna().to_numpy()
            & (frame["AVISITN"] != endpoint).to_numpy(dtype=bool)
        )[0]
    )
    frame.loc[target, "pval"] = frame["pval"].iat[_merged_rows(fixture)[0]]


def _two_merged_cells(fixture: ReferenceFixture, context: _Context) -> None:
    """Two merged p-values differ in the first stratum under one stage-7 logic finding: the merge
    defect it verifies, and a difference the merge carries from PROBT, which it does not reach."""
    _merge_defect(fixture, context)
    _carried_drift(fixture, context)
    fixture.add_triage_findings(
        [fixture.finding("css_stats.pval", _stratum_label(*qualify.STRATA[0]), 7, "logic")]
    )


def _two_means_one_cause(fixture: ReferenceFixture, context: _Context) -> None:
    """Two means differ in the first stratum under one stage-4 logic finding: the first, whose BY
    group's SAS operand :func:`_contradicted_claim` alters, which the finding reaches, and the
    second, in a BY group whose operands agree, which it does not."""
    _contradicted_claim(fixture, context)
    fixture.add_evidence([])
    frame = fixture.python_tables["css_stats"]
    assert _stratum_mask(frame, *qualify.STRATA[0])[1]
    frame.loc[1, "mean"] = _moved(float(frame["mean"].iat[1]), 1)
    fixture.add_triage_findings(
        [fixture.finding("css_stats.mean", _stratum_label(*qualify.STRATA[0]), 4, "logic")]
    )


def _check_cells_reached(field_name: str) -> Callable[[qualify.QualificationResult], None]:
    """Row 9a holds the one ``field_name`` cell the verified cause reaches; the other differing
    cell of its quantity and stratum stays under row 10 for want of its own evidence."""

    def check(result: qualify.QualificationResult) -> None:
        where = f"{_stratum_label(*qualify.STRATA[0])}: {field_name}: "
        nine_a = [reason.text for reason in result.reasons if reason.row == "9a"]
        ten = [
            reason.text for reason in result.reasons if reason.row == "10" and where in reason.text
        ]
        assert len(nine_a) == 1 and f"{where}1 cell " in nine_a[0], nine_a
        assert len(ten) == 1 and f"{where}1 cell " in ten[0], ten
        assert "no valid evidence record" in ten[0], ten

    return check


def _stale_logic(revision: str | None) -> Callable[[ReferenceFixture, _Context], None]:
    """Commit a stage-4 logic finding for a quantity and stratum where no cell differs, at the
    revision under test or at ``revision``."""

    def mutate(fixture: ReferenceFixture, _context: _Context) -> None:
        finding = fixture.finding("css_stats.mean", _stratum_label(*qualify.STRATA[0]), 4, "logic")
        if revision is not None:
            finding["revision"] = revision
        fixture.add_triage_findings([finding])

    return mutate


def _discrete_logic(fixture: ReferenceFixture, _context: _Context) -> None:
    """``trtp_short`` differs in the first ``css_stats`` row, under a stage-3 logic finding."""
    fixture.python_tables["css_stats"].loc[0, "trtp_short"] = "other"
    fixture.add_triage_findings(
        [fixture.finding("css_stats.rows", _first_row_stratum(fixture, "css_stats"), 3, "logic")]
    )


def _check_no_row_10(result: qualify.QualificationResult) -> None:
    """No reason stands under row 10."""
    assert not [reason.text for reason in result.reasons if reason.row == "10"]


def _merge_defect_record(method: str) -> Callable[[ReferenceFixture, _Context], None]:
    """A Python merge defect with a ``method`` record claiming stage-7 residue on bit-identical
    inputs."""

    def mutate(fixture: ReferenceFixture, context: _Context) -> None:
        _merge_defect(fixture, context)
        key = _stats_key(fixture, _merged_rows(fixture)[0])
        record = _record(
            "css_stats.pval",
            "pval",
            key,
            1,
            method=method,
            stage=7,
            recomputed=method == "recompute_6a",
        )
        fixture.add_evidence([record])

    return mutate


def _signed_zero(fixture: ReferenceFixture, _context: _Context) -> None:
    frame = fixture.python_tables["parameter_estimates"]
    position = _aliased_position(frame)
    assert _bits(frame["ESTIMATE"].iat[position]) == 0
    frame.loc[position, "ESTIMATE"] = -0.0


def _check_signed_zero(result: qualify.QualificationResult) -> None:
    values = next(q for q in result.quantities if q.quantity_id == "parameter_estimates.values")
    assert (values.differing, values.max_ulp) == (1, 0)


def _contradicted_claim(fixture: ReferenceFixture, _context: _Context) -> None:
    """Move the first mean 3 ULPs with a valid record, then alter one SAS operand of its BY group
    in ``glm_input``, so the record's bit-identical stage-input claim is contradicted."""
    _move_mean(fixture, 3)
    key = _stats_key(fixture)
    fixture.add_evidence([_record("css_stats.mean", "mean", key, 3)])
    paramcd, atptn = qualify.STRATA[0]
    name = _glm_input_name(paramcd, atptn)
    stratum = _stratum_label(paramcd, atptn)
    row = fixture.row("final", "glm_input", "sas7bdat", table=name, stratum=stratum)
    frame = fixture.native(row).frame
    group = np.flatnonzero(
        (frame["AVISITN"] == float(key["AVISITN"])).to_numpy(dtype=bool)
        & (frame["TRTPN"] == float(key["TRTPN"])).to_numpy(dtype=bool)
        & frame["CHG"].notna().to_numpy()
    )
    position = int(group[0])
    altered = float(frame["CHG"].iat[position]) + 1.0
    kinds = {column.name: column.type for column in qualify.REFERENCE_TABLES["glm_input"].columns}
    record_key = {
        column: (
            _int_text(frame[column].iat[position])
            if kinds[column] == "num"
            else str(frame[column].iat[position])
        )
        for column in qualify.REFERENCE_TABLES["glm_input"].key
    }
    options = {"role": "glm_input", "stratum": stratum}
    fixture.set_hex_cell(
        "final", name, record_key, "CHG", _bits(altered), baseline=False, **options
    )

    def alter(native: _Native) -> None:
        native.frame.loc[position, "CHG"] = altered

    fixture.set_native("final", name, alter, **options)
    fixture.reseal()


def _identical_cell_record(fixture: ReferenceFixture, _context: _Context) -> None:
    fixture.add_evidence([_record("css_stats.mean", "mean", _stats_key(fixture, 1), 0)])


def _with_altered_operand(**record: Any) -> Callable[[ReferenceFixture, _Context], None]:
    """:func:`_contradicted_claim`'s SAS operand change, so the first mean's stage-4 inputs
    differ while stages 1 to 3 agree, with its record replaced by one built from ``record``."""

    def mutate(fixture: ReferenceFixture, context: _Context) -> None:
        _contradicted_claim(fixture, context)
        key = _stats_key(fixture)
        fixture.add_evidence([_record("css_stats.mean", "mean", key, 3, **record)])

    return mutate


def _malformed_twin(fixture: ReferenceFixture, _context: _Context) -> None:
    """Move the first mean 3 ULPs with a valid record and a twin for the same cell whose
    ``ulp_distance`` is text: the malformed twin still makes both records invalid."""
    _move_mean(fixture, 3)
    record = _record("css_stats.mean", "mean", _stats_key(fixture), 3)
    fixture.add_evidence([record, {**record, "ulp_distance": "3"}])


def _with_mean_key(avisitn: object) -> Callable[[ReferenceFixture, _Context], None]:
    """Move the first mean 3 ULPs with one record whose ``AVISITN`` key is ``avisitn``."""

    def mutate(fixture: ReferenceFixture, _context: _Context) -> None:
        _move_mean(fixture, 3)
        record = _record("css_stats.mean", "mean", _stats_key(fixture), 3)
        record["key"]["AVISITN"] = avisitn
        fixture.add_evidence([record])

    return mutate


def _std_record_on_sas_css(fixture: ReferenceFixture, context: _Context) -> None:
    """Move Python's first finite nonzero ``std`` 1 ULP, its operands and CSS still SAS's, with a
    recompute_6a record for it: 6a reproduces SAS, but Python's CSS equals SAS's."""
    position = _first_stats_row(fixture, "std")
    _moved_statistic("std")(fixture, context)
    fixture.add_evidence([_record("css_stats.std", "std", _stats_key(fixture, position), 1)])


def _mean_split_by_group(fixture: ReferenceFixture, context: _Context) -> None:
    """The first mean 3 ULPs off in SAS's SUM with a recompute_6a record, and one non-missing CHG
    record of Python's BY group given another AVISIT text: Python's operands of that row's
    ``(AVISITN, TRTPN)`` fall in two BY groups, so its SUM cannot be formed for the follow-up."""
    _with_mean_record(3)(fixture, context)
    stats = fixture.python_tables["css_stats"]
    anadata = fixture.python_tables["css_anadata"]
    mask = anadata["CHG"].notna().to_numpy()
    for name in ("PARAMCD", "ATPTN", "AVISITN", "TRTPN"):
        mask &= (anadata[name] == stats[name].iat[0]).to_numpy(dtype=bool)
    record = int(np.flatnonzero(mask)[0])
    anadata.loc[record, "AVISIT"] = f"{anadata['AVISIT'].iat[record]} (moved)"


def _listing_token(fixture: ReferenceFixture, context: _Context) -> None:
    """Change one printed estimate in the capture, control and baseline listings, which control
    agreement compares line for line, and record the bridge the checker must recompute."""
    spec = sas_reference.GLM_TABLE_MAP[PROGRAM_07_02][0]
    row = next(row for row in context.listing_tables[PROGRAM_07_02][0].rows if row.EFFECT == "BASE")
    token = row.ESTIMATE
    changed = f"{token[:-1]}{(int(token[-1]) + 1) % 10}"

    def transform(text: str) -> str:
        lines = text.split("\n")
        position = next(
            number
            for number, line in enumerate(lines)
            if line.startswith("BASE ") and token in line
        )
        lines[position] = lines[position].replace(token, changed, 1)
        return "\n".join(lines)

    fixture.edit_text("final", "program_listing", transform)
    fixture.edit_text("control", "control_listing", transform)
    fixture.edit_text("baseline", "baseline_listing", transform)
    bridge = fixture.manifest["bridge"]
    fixture.manifest["bridge"] = {
        "status": "mismatch",
        "log_counts_matched": bridge["log_counts_matched"],
        "listing_cells_matched": bridge["listing_cells_matched"] - 1,
        "mismatches": [f"lst:{spec.PARAMCD}/{_int_text(spec.ATPTN)}/{row.PARAMETER}/ESTIMATE"],
    }
    fixture.reseal()


_DATASET_NOTE_COUNTS = re.compile(
    r"^(?P<head>NOTE: The data set WORK\.(?P<name>[A-Za-z_][A-Za-z0-9_]*) has \d+ observations "
    r"and )(?P<nvars>\d+)(?P<tail> variables\.)$"
)


def _variable_count_edit(
    spec: sas_reference.LogCheckpointSpec, shipped: Sequence[str]
) -> Callable[[str], str]:
    """Raise by one the variable count printed on ``spec``'s checkpoint of a program log. The NOTE
    is found by its ordinal among its dataset's NOTEs, counted in the shipped 2016 log."""

    def names(line: str) -> bool:
        match = _DATASET_NOTE_COUNTS.match(line)
        return match is not None and match["name"].upper() == spec.SAS_DATASET

    ordinal = sum(1 for line in shipped[: spec.line - 1] if names(line))

    def transform(text: str) -> str:
        lines = text.split("\n")
        position = [number for number, line in enumerate(lines) if names(line)][ordinal]
        match = _DATASET_NOTE_COUNTS.match(lines[position])
        assert match is not None
        lines[position] = f"{match['head']}{int(match['nvars']) + 1}{match['tail']}"
        return "\n".join(lines)

    return transform


def _log_variable_count(fixture: ReferenceFixture, _context: _Context) -> None:
    """Raise the printed variable count of the first checkpoint whose tolerance entry compares
    none, in the capture, control and baseline program logs, which agreement compares record by
    record, and record the bridge the checker must recompute."""
    spec = next(
        spec for spec in sas_reference.LOG_CHECKPOINT_MAP[PROGRAM_07_02] if not spec.has_nvars
    )
    shipped = RepoPaths.checkout().log_file(PROGRAM_07_02).read_bytes().decode("latin-1")
    transform = _variable_count_edit(spec, shipped.splitlines())
    fixture.edit_text("final", "program_log", transform)
    fixture.edit_text("control", "control_program_log", transform)
    fixture.edit_text("baseline", "baseline_program_log", transform)
    bridge = fixture.manifest["bridge"]
    fixture.manifest["bridge"] = {
        "status": "mismatch",
        "log_counts_matched": bridge["log_counts_matched"] - 1,
        "listing_cells_matched": bridge["listing_cells_matched"],
        "mismatches": [f"log:{spec.SAS_DATASET}#{spec.OCCURRENCE}"],
    }
    fixture.reseal()


_CASES = [
    pytest.param(
        _Case(_one_bit, _NUMERIC, _FAIL, "10", "no valid evidence record", _check_one_bit),
        id="request_1_one_bit",
    ),
    pytest.param(
        _Case(_with_mean_record(5), _NUMERIC, _FAIL, "10", "more than 4 ULPs"),
        id="request_2_five_ulps",
    ),
    pytest.param(_Case(_with_mean_record(3), _RESIDUE, _PASS, "11"), id="request_3_three_ulps"),
    pytest.param(
        _Case(_missing_and_extra_key, _LOGIC, _FAIL, "7", "extra key (Python only)"),
        id="request_4_missing_and_extra_key",
    ),
    pytest.param(
        _Case(_hex16_byte, _BLOCKED, _STOP, "3", "SHA-256 or size differs"),
        id="request_5_hex16_byte",
    ),
    pytest.param(
        _Case(_absent_references, _BLOCKED, _STOP, "1", "does not exist"),
        id="missing_references_absent",
    ),
    pytest.param(
        _Case(_file_references, _BLOCKED, _STOP, "1", "not a directory"),
        id="missing_references_file",
    ),
    pytest.param(
        _Case(_no_manifest, _BLOCKED, _STOP, "1", "no manifest.json"),
        id="missing_references_no_manifest",
    ),
    pytest.param(
        _Case(_invalid_json, _BLOCKED, _STOP, "2", "not valid JSON"),
        id="malformed_manifest_json",
    ),
    pytest.param(
        _Case(
            _manifest_edit(lambda manifest: manifest.pop("bridge")),
            _BLOCKED,
            _STOP,
            "2",
            "lacks bridge",
        ),
        id="malformed_manifest_no_bridge",
    ),
    pytest.param(
        _Case(
            _manifest_edit(lambda manifest: manifest.update(notes="synthetic")),
            _BLOCKED,
            _STOP,
            "2",
            "the manifest has 1 unknown key",
            _check_no_reason_holds("notes"),
        ),
        id="malformed_manifest_unknown_key",
    ),
    pytest.param(
        _Case(
            _manifest_edit(lambda manifest: manifest.update(schema_version=1.0)),
            _BLOCKED,
            _STOP,
            "2",
            "schema_version is not the integer 1",
        ),
        id="malformed_manifest_float_version",
    ),
    # A key-set fault hides no value fault: every row-2 reason is reported together (AAP 0.6.4).
    pytest.param(
        _Case(
            _manifest_edit(
                lambda manifest: (manifest.update(program=7, extra_key=1), manifest.pop("bridge"))
            ),
            _BLOCKED,
            _STOP,
            "2",
            f"program is not {PROGRAM_07_02}",
            _checks(
                _check_reason_in_row("2", "the manifest has 1 unknown key"),
                _check_reason_in_row("2", "the manifest lacks bridge"),
                _check_no_reason_holds("extra_key"),
            ),
        ),
        id="malformed_manifest_several_faults",
    ),
    # python.dependencies is held to the pins of requirements.txt and requirements-sas.txt, and
    # restates saspy as sas.options does (AAP 0.3.1, 0.5.8); no manifest version is echoed.
    *(
        pytest.param(
            _Case(
                _manifest_edit(edit),
                _BLOCKED,
                _STOP,
                "2",
                phrase,
                None if echo is None else _check_no_reason_holds(echo),
            ),
            id=f"malformed_manifest_{name}",
        )
        for name, edit, phrase, echo in (
            (
                "missing_transitive_pin",
                lambda manifest: manifest["python"]["dependencies"].pop("python-dateutil"),
                "python.dependencies does not name python-dateutil",
                None,
            ),
            (
                "misstated_pin",
                lambda manifest: manifest["python"]["dependencies"].update(numpy="2.2.5"),
                (
                    "python.dependencies.numpy does not meet its pin ==2.2.6 in "
                    "python/wpct/requirements.txt"
                ),
                "2.2.5",
            ),
            (
                "misstated_saspy_pin",
                lambda manifest: (
                    manifest["python"]["dependencies"].update(saspy="5.109.0"),
                    manifest["sas"]["options"].update(saspy_version="5.109.0"),
                ),
                (
                    "python.dependencies.saspy does not meet its pin ==5.110.0 in "
                    "python/wpct/reference/sas_capture/requirements-sas.txt"
                ),
                "5.109.0",
            ),
            (
                "unpinned_dependency",
                lambda manifest: manifest["python"]["dependencies"].update(unpinned_tool="1.0"),
                "python.dependencies has 1 unpinned package",
                "unpinned_tool",
            ),
            (
                "saspy_version_differs",
                lambda manifest: manifest["sas"]["options"].update(saspy_version="5.109.0"),
                "sas.options.saspy_version differs from python.dependencies.saspy",
                "5.109.0",
            ),
        )
    ),
    pytest.param(
        _Case(
            _manifest_edit(_bump_rows),
            _BLOCKED,
            _STOP,
            "3",
            "(final summary_sums csv): its row count differs from the manifest",
        ),
        id="row_count",
    ),
    *(
        pytest.param(
            _Case(mutate, _BLOCKED, _STOP, "3", phrase, _check_no_reason_holds(_SUMS_CSV)),
            id=f"committed_file_{name}",
        )
        for name, mutate, phrase in (
            (
                "parent_path",
                _listed_path(lambda _fixture: f"../{_SUMS_CSV}"),
                "lists a path that is not golden-relative",
            ),
            (
                "absolute_path",
                _listed_path(lambda fixture: str(fixture.references / _SUMS_CSV)),
                "lists a path that is not golden-relative",
            ),
            (
                "symbolic_link",
                _linked_sums(hard=False),
                "is not a contained regular file with one hard link",
            ),
            (
                "hard_link",
                _linked_sums(hard=True),
                "is not a contained regular file with one hard link",
            ),
            ("listed_twice", _manifest_edit(_listed_twice), "lists the same path as files["),
        )
    ),
    *(
        pytest.param(
            _Case(
                _shared_file(row, onto),
                _BLOCKED,
                _STOP,
                ("4", "5"),
                "1 file is named by evidence-index rows of more than one binding",
            ),
            id=f"shared_{name}_file",
        )
        for name, row, onto in (
            (
                "committed",
                ("control", "control_listing", "text"),
                ("final", "program_listing", "text"),
            ),
            (
                "external",
                ("baseline", "css_anadata", "hex16"),
                ("final", "css_anadata", "hex16"),
            ),
        )
    ),
    pytest.param(
        _Case(
            _text_edit("final", "session_log", _drop_completion),
            _BLOCKED,
            _STOP,
            "4",
            "lacks 'Capture finished with SYSCC=0'",
        ),
        id="partial_capture_no_completion",
    ),
    pytest.param(
        _Case(
            _text_edit(
                "final",
                "session_log",
                lambda text: f"{text}ERROR: (WPCT CAPTURE) Capture failed with SYSCC=8.\n",
            ),
            _BLOCKED,
            _STOP,
            "4",
            "'Capture failed' records",
        ),
        id="partial_capture_failed_after_success",
    ),
    pytest.param(
        _Case(
            _manifest_edit(lambda manifest: manifest["log"].update(error_count=1)),
            _BLOCKED,
            _STOP,
            "4",
            "error_count is not 0",
        ),
        id="partial_capture_error_count",
    ),
    pytest.param(
        _Case(
            _text_edit("final", "program_log", _error_before_return),
            _BLOCKED,
            _STOP,
            "4",
            "the program log holds 1 line beginning ERROR, at line ",
        ),
        id="partial_capture_program_error",
    ),
    pytest.param(
        _Case(_control_count, _BLOCKED, _STOP, "4", "1 program record differs from the control's"),
        id="control_disagreement",
    ),
    *(
        pytest.param(_Case(_text_edit(run, role, transform), _BLOCKED, _STOP, "4", phrase), id=name)
        for name, run, role, transform, phrase in (
            (
                "baseline_listing_disagreement",
                "baseline",
                "baseline_listing",
                lambda text: text.replace("The GLM Procedure", "The GLM procedure", 1),
                "baseline control agreement: the listings differ from body line 2 on",
            ),
            (
                "baseline_program_disagreement",
                "baseline",
                "baseline_program_log",
                _one_observation_fewer,
                "baseline control agreement: 1 program record",
            ),
            (
                "baseline_row_count_warning",
                "baseline",
                "baseline_session_log",
                lambda text: f"{text}{_ROW_COUNT_WARNING_LINE}\n",
                "baseline: the session log holds 1 launcher row-count warning",
            ),
            (
                "baseline_program_error",
                "baseline",
                "baseline_program_log",
                _error_before_return,
                "baseline: the program log holds 1 line beginning ERROR, at line ",
            ),
            (
                "control_session_error",
                "control",
                "control_session_log",
                _error_before_return,
                "control: the control session log holds 1 line beginning ERROR, at line 3",
            ),
            (
                "hex16_log_error",
                "final",
                "hex16_log",
                _error_before_return,
                "the HEX16 log holds 1 line beginning ERROR, at line 3",
            ),
        )
    ),
    pytest.param(
        _Case(_hex16_records("summary_sums", _not_hex), _BLOCKED, _STOP, "5", "not 16 hex digits"),
        id="evidence_non_hex_value",
    ),
    pytest.param(
        _Case(
            _hex16_records("summary_sums", _duplicate_key),
            _BLOCKED,
            _STOP,
            "5",
            "HEX16 file: 1 key is duplicated",
        ),
        id="evidence_duplicated_key",
    ),
    pytest.param(
        _Case(
            _hex16_records("summary_sums", _drop_hex_column),
            _BLOCKED,
            _STOP,
            "5",
            "no HEX16 counterpart",
        ),
        id="evidence_no_hex16_counterpart",
    ),
    pytest.param(
        _Case(_native_one_ulp, _BLOCKED, _STOP, "5", "HEX16 and sas7bdat values disagree"),
        id="evidence_native_disagreement",
    ),
    pytest.param(
        _Case(_no_external, _BLOCKED, _STOP, "5", "no external evidence store"),
        id="evidence_external_store_absent",
    ),
    pytest.param(
        _Case(_unverified_nan, _BLOCKED, _STOP, "5", "unverified missing pattern"),
        id="evidence_unverified_nan",
    ),
    pytest.param(
        _Case(_seventeen_digits, _BLOCKED, _STOP, "5", "more than 16 significant digits"),
        id="evidence_seventeen_digits",
    ),
    *(
        pytest.param(
            _Case(_csv_rewrite(table, edit), _BLOCKED, _STOP, "5", f"final {table} CSV: {phrase}"),
            id=f"evidence_csv_{name}",
        )
        for name, table, edit, phrase in (
            (
                "missing_column",
                "css_stats",
                _without("mean"),
                "the header lacks the export columns mean",
            ),
            (
                "renamed_column",
                "css_stats",
                _renamed("mean", "average"),
                "the header lacks the export columns mean",
            ),
            (
                "named_index_column",
                "css_stats",
                _index_column("index"),
                "header columns the export does not write: 1",
            ),
            (
                "launcher_order",
                "parameter_estimates",
                _swapped("Estimate", "StdErr"),
                "the header holds the export columns in another order",
            ),
            (
                "storage_order",
                "summary_sums",
                _swapped("sum", "css"),
                "the header is not the native table's columns in storage order",
            ),
            (
                "dynamic_column_missing",
                "glm_xpx",
                _last_column_dropped,
                "dynamic header columns: 5, not the 6 design and response columns",
            ),
            ("duplicated_key", "css_stats", _duplicated_key, "duplicated keys: 1"),
            (
                "non_integer_key",
                "css_stats",
                _fractional("AVISITN"),
                "numeric key cells that are not integers: 1",
            ),
            ("row_count", "css_stats", _last_row_dropped, "data rows: "),
            (
                "out_of_range",
                "css_stats",
                _cell("mean", "1e999"),
                "column mean: cells outside double precision: 1",
            ),
            (
                "unsplit_label",
                "parameter_estimates",
                _label_words,
                "Parameter labels that name no effect and level: 1",
            ),
        )
    ),
    *(
        pytest.param(
            _Case(
                _declared_length(file_format),
                _BLOCKED,
                _STOP,
                "5",
                f"final css_stats {file_format}: the manifest's columns are not the file's header "
                "with its SAS types and storage lengths",
            ),
            id=f"evidence_declared_{file_format}_columns",
        )
        for file_format in ("csv", "hex16")
    ),
    pytest.param(
        # A hash-consistent file the strict CSV parser refuses has no row count to differ from
        # its manifest entry: the empty header name is a CSV format failure, row 5, never row 3.
        _Case(
            _csv_rewrite("css_stats", _index_column("")),
            _BLOCKED,
            _STOP,
            "5",
            "(final css_stats csv): the CSV format check fails: has a header column without a name",
        ),
        id="evidence_csv_unnamed_index_column",
    ),
    *(
        pytest.param(
            _Case(
                _non_ascii(table, file_format),
                _BLOCKED,
                _STOP,
                "5",
                f"(final {table} {file_format}): the CSV format check fails: 1 byte lies outside "
                "ASCII",
            ),
            id=f"evidence_{file_format}_non_ascii",
        )
        for table, file_format in (("css_stats", "csv"), ("summary_sums", "hex16"))
    ),
    pytest.param(
        _Case(
            _manifest_edit(_other_bridge),
            _BLOCKED,
            _STOP,
            "5",
            "bridge differs from the bridge recomputed",
        ),
        id="evidence_bridge_differs",
    ),
    pytest.param(
        _Case(_empty_tables, _BLOCKED, _STOP, ("4", "5"), "empty comparison"),
        id="empty_comparison",
    ),
    pytest.param(
        _Case(
            _python_outcome(qualify.PythonRunFailure("error", "RuntimeError: synthetic failure")),
            _LOGIC,
            _FAIL,
            "6",
            "raised an error",
        ),
        id="python_failure_error",
    ),
    pytest.param(
        _Case(
            _python_outcome(
                AnalysisHalted(
                    f"{PROGRAM_07_02}: synthetic halt",
                    program_id=PROGRAM_07_02,
                    check="assert_unique_keys",
                )
            ),
            _LOGIC,
            _FAIL,
            "6",
            "halted",
        ),
        id="python_failure_halted",
    ),
    pytest.param(
        _Case(
            _python_edit("css_stats", _duplicate_python_key),
            _LOGIC,
            _FAIL,
            "7",
            "the Python css_stats has 1 duplicated key",
        ),
        id="python_duplicate_key",
    ),
    pytest.param(
        _Case(
            _freq_off_by_one(),
            _BLOCKED,
            _STOP,
            "5",
            "summary_sums._FREQ_ differs from the per-stratum counts of the external css_anadata",
            _check_not_evaluated(None, "not admitted"),
            stdout=(
                (
                    "reason: blocked: summary_sums._FREQ_ differs from the per-stratum counts of "
                    "the external css_anadata"
                ),
            ),
        ),
        id="freq_differs_from_external_counts",
    ),
    pytest.param(
        _Case(
            _freq_off_by_one(qualify.PythonRunFailure("error", "RuntimeError: synthetic failure")),
            _BLOCKED,
            _STOP,
            "5",
            "summary_sums._FREQ_ differs from the per-stratum counts of the external css_anadata",
            _check_reason_in_row("6", "raised an error"),
        ),
        id="freq_differs_from_external_counts_python_failed",
    ),
    *(
        pytest.param(
            _Case(
                _drop_python_column(table, column),
                _LOGIC,
                _FAIL,
                "7",
                f"the Python {table} lacks the compared columns {column}",
                _checks(
                    _check_not_evaluated(numbers, f"lacks the compared columns {column}"),
                    _check_no_reason_in_row("5"),
                    _check_no_reason_holds("missing key (SAS only)"),
                ),
            ),
            id=f"python_{table}_lacks_{column}",
        )
        for table, column, numbers in (
            ("css_anadata", "TRTPN", (1, 3)),
            ("css_stats", "TRTPN", tuple(range(4, 14))),
            ("parameter_estimates", "PARAMETER", ()),
            ("parameter_estimates", "ALIASED", ()),
        )
    ),
    pytest.param(
        _Case(
            _drop_python_table("parameter_estimates"),
            _LOGIC,
            _FAIL,
            "7",
            "the Python output lacks the parameter_estimates table",
            _checks(
                _check_not_evaluated((14,), "lacks the parameter_estimates table"),
                _check_no_reason_holds("missing key (SAS only)"),
            ),
        ),
        id="python_lacks_parameter_estimates_table",
    ),
    *(
        pytest.param(
            _Case(
                _python_edit("parameter_estimates", _aliased_as(flag)),
                _LOGIC,
                _FAIL,
                "8",
                "ALIASED is not a flag (a boolean, or the integer 0 or 1)",
            ),
            id=f"aliased_not_a_flag_{name}",
        )
        for name, flag in (
            ("text", lambda aliased: "yes" if aliased else ""),
            ("integer_2", lambda aliased: 2 if aliased else 0),
            ("float", float),
        )
    ),
    pytest.param(
        _Case(_python_edit("parameter_estimates", _aliased_as(int)), _EXACT, _PASS, "13"),
        id="aliased_integer_flags",
    ),
    *(
        pytest.param(
            _Case(
                _shift_atptn(*tables),
                _LOGIC,
                _FAIL,
                "7",
                "missing key (SAS only)",
                _checks(
                    _check_not_evaluated(numbers, "no Python key pairs with a SAS key"),
                    _check_no_reason_in_row("5"),
                ),
            ),
            id=f"no_python_key_pairs_{name}",
        )
        for name, tables, numbers in (
            ("any_table", ("css_anadata", "css_stats", "parameter_estimates"), None),
            ("css_stats", ("css_stats",), tuple(range(4, 14))),
        )
    ),
    pytest.param(
        _Case(
            _repeat_first_row("css_anadata", AVISITN=777.0),
            _LOGIC,
            _FAIL,
            "7",
            "key set: 1 key: extra key (Python only)",
            _check_key_set((1, "extra key (Python only)"), (3, "extra key (Python only)")),
        ),
        id="key_coverage_per_quantity_extra_record",
    ),
    pytest.param(
        _Case(
            _drop_first_row("css_anadata"),
            _LOGIC,
            _FAIL,
            "7",
            "key set: 1 key: missing key (SAS only)",
            _checks(
                _check_key_set((1, "missing key (SAS only)"), absent=(3,)),
                _check_reason_in_row("8", "a per-stratum record count differs"),
            ),
        ),
        id="key_coverage_per_quantity_missing_record",
    ),
    pytest.param(
        _Case(
            _python_edit(
                "css_stats", lambda frame: frame.loc.__setitem__((0, "trtp_short"), "other")
            ),
            _LOGIC,
            _FAIL,
            "8",
            "a code or label differs",
        ),
        id="discrete_trtp_short",
    ),
    pytest.param(
        _Case(_sas_missing_code, _LOGIC, _FAIL, "8", "missing code differs"),
        id="discrete_missing_code",
    ),
    pytest.param(
        _Case(
            _python_edit("parameter_estimates", _relabel_parameter),
            _LOGIC,
            _FAIL,
            "8",
            "raw Parameter text differs",
        ),
        id="discrete_parameter_text",
    ),
    pytest.param(
        _Case(
            _python_edit("parameter_estimates", _flip_aliased),
            _LOGIC,
            _FAIL,
            "8",
            "ALIASED differs",
        ),
        id="discrete_aliased",
    ),
    *(
        pytest.param(
            _Case(_aliased_response_cell(axis), _LOGIC, _FAIL, "8", "ALIASED differs"),
            id=f"aliased_response_cell_in_{axis}",
        )
        for axis in ("row", "column")
    ),
    pytest.param(
        _Case(
            _matrix_layout("glm_invxpx", lambda names: [(name, name) for name in reversed(names)]),
            _EXACT,
            _PASS,
            "13",
            check=_check_aliasing_established,
        ),
        id="matrix_columns_bound_by_label_not_position",
    ),
    pytest.param(
        _Case(
            _matrix_layout(
                "glm_invxpx",
                lambda names: [(name, f"COL{number}") for number, name in enumerate(names, 1)],
            ),
            _BLOCKED,
            _STOP,
            "4",
            "glm_invxpx (DIABP/815): its matrix columns do not bind one-to-one to its rows by "
            "label (columns naming no row: 6; rows naming no column: 6)",
            _check_unestablished("glm_invxpx (DIABP/815): its matrix columns do not bind"),
        ),
        id="matrix_columns_unbound_no_positional_fallback",
    ),
    pytest.param(
        _Case(
            _matrix_layout(
                "glm_xpx",
                lambda names: [(name, "AGE" if name == "BASE" else name) for name in names],
            ),
            _BLOCKED,
            _STOP,
            "4",
            "glm_xpx (DIABP/815): its matrix columns do not bind one-to-one to its rows by label "
            "(columns naming no row: 1; rows naming no column: 1)",
            _check_aliasing_established,
        ),
        id="matrix_unrelated_column",
    ),
    pytest.param(
        _Case(
            _matrix_layout("glm_invxpx", _collapsed_columns),
            _BLOCKED,
            _STOP,
            "4",
            "glm_invxpx (DIABP/815): two matrix columns collapse to one name",
            _check_unestablished("two matrix columns collapse to one name"),
        ),
        id="matrix_columns_collapse",
    ),
    pytest.param(
        _Case(
            _relabel_matrix_row("glm_invxpx", "CHG", "base"),
            _BLOCKED,
            _STOP,
            "4",
            "glm_invxpx (DIABP/815): two Parameter labels name one parameter",
            _check_unestablished("two Parameter labels name one parameter"),
        ),
        id="matrix_labels_collapse",
    ),
    pytest.param(
        _Case(
            _relabel_matrix_row("glm_xpx", "CHG", "AVAL"),
            _BLOCKED,
            _STOP,
            "4",
            "glm_xpx (DIABP/815): its rows are not the stratum's ParameterEstimates parameters and "
            "the response CHG, once each",
        ),
        id="matrix_no_response_row",
    ),
    pytest.param(
        _Case(
            _python_edit("css_stats", lambda frame: frame.loc.__setitem__((0, "mean"), math.inf)),
            _LOGIC,
            _FAIL,
            "9",
            "non-finite against finite",
        ),
        id="non_finite",
    ),
    pytest.param(
        _Case(_verified_logic, _LOGIC, _FAIL, "9a", "verified stage-7 logic cause"),
        id="verified_logic_cause",
    ),
    pytest.param(
        _Case(
            _two_merged_cells,
            _LOGIC,
            _FAIL,
            "9a",
            "verified stage-7 logic cause",
            _check_cells_reached("pval"),
        ),
        id="verified_merge_cause_reaches_its_cell_only",
    ),
    pytest.param(
        _Case(
            _two_means_one_cause,
            _LOGIC,
            _FAIL,
            "9a",
            "verified stage-4 logic cause",
            _check_cells_reached("mean"),
        ),
        id="verified_operand_cause_reaches_its_by_group_only",
    ),
    pytest.param(
        _Case(_stale_logic(None), _EXACT, _PASS, "13", "is stale and is ignored", _check_no_row_10),
        id="stale_logic_finding",
    ),
    pytest.param(
        _Case(
            _stale_logic("0" * 40),
            _EXACT,
            _PASS,
            "13",
            "is stale and is ignored",
            _check_no_row_10,
        ),
        id="stale_logic_finding_other_revision",
    ),
    pytest.param(
        _Case(_discrete_logic, _LOGIC, _FAIL, "8", "trtp_short", _check_no_row_10),
        id="logic_finding_on_a_discrete_difference",
    ),
    pytest.param(
        _Case(
            _merge_defect_record("recompute_6a"),
            _NUMERIC,
            _FAIL,
            "10",
            "Python's merged pval is not the PROBT the merge gives its row",
        ),
        id="merge_defect_recompute_6a_record_not_residue",
    ),
    pytest.param(
        _Case(
            _merge_defect_record("walk_6b"),
            _NUMERIC,
            _FAIL,
            "10",
            "stage-input claim disagrees",
        ),
        id="merge_defect_walk_6b_record_not_residue",
    ),
    pytest.param(
        _Case(_unverifiable_logic, _NUMERIC, _FAIL, "10", "stage-6 logic claim cannot be"),
        id="unverifiable_logic_claim",
    ),
    pytest.param(
        _Case(_signed_zero, _NUMERIC, _FAIL, "10", "no valid evidence record", _check_signed_zero),
        id="signed_zero",
    ),
    pytest.param(
        _Case(_with_mean_record(3, key_row=1), _NUMERIC, _FAIL, "10", "no valid evidence record"),
        id="invalid_record_other_key",
    ),
    pytest.param(
        _Case(_with_mean_record(3, ulp=2), _NUMERIC, _FAIL, "10", "ulp_distance differs"),
        id="invalid_record_ulp_distance",
    ),
    pytest.param(
        _Case(
            _with_mean_record(3, recomputed=False),
            _NUMERIC,
            _FAIL,
            "10",
            "no valid evidence record",
        ),
        id="invalid_record_recompute_flag",
    ),
    pytest.param(
        _Case(
            _with_mean_record(3, method="walk_6b", stage=None),
            _NUMERIC,
            _FAIL,
            "10",
            "no valid evidence record",
        ),
        id="invalid_record_walk_without_stage",
    ),
    pytest.param(
        _Case(_contradicted_claim, _NUMERIC, _FAIL, "10", "stage-input claim disagrees"),
        id="invalid_record_contradicted_claim",
    ),
    pytest.param(
        _Case(
            _with_altered_operand(stage=1),
            _NUMERIC,
            _FAIL,
            "10",
            "a recompute_6a record names a stage before the one that produces the quantity",
        ),
        id="invalid_record_6a_names_an_agreeing_earlier_stage",
    ),
    pytest.param(
        _Case(
            _with_altered_operand(method="walk_6b", stage=1, recomputed=False),
            _NUMERIC,
            _FAIL,
            "10",
            "it names stage 1, but the repeated 6b walk ends at stage 4",
        ),
        id="invalid_record_walk_names_an_agreeing_earlier_stage",
    ),
    pytest.param(
        _Case(
            _with_mean_record(3, method="walk_6b", stage=2, recomputed=False),
            _NUMERIC,
            _FAIL,
            "10",
            "it names stage 2, but the repeated 6b walk ends at stage 4",
        ),
        id="invalid_record_walk_stage_not_the_walks",
    ),
    pytest.param(
        _Case(
            _with_mean_record(3, in_sum=False, method="walk_6b", stage=4, recomputed=False),
            _RESIDUE,
            _PASS,
            "11",
        ),
        id="walk_record_the_repeated_walk_confirms",
    ),
    pytest.param(
        _Case(
            _with_mean_record(3, in_sum=False),
            _NUMERIC,
            _FAIL,
            "10",
            "Python's SUM equals SAS's, so the 6a match does not place the difference in the SUM",
        ),
        id="invalid_record_6a_mean_with_sas_sum",
    ),
    pytest.param(
        _Case(
            _std_record_on_sas_css,
            _NUMERIC,
            _FAIL,
            "10",
            "Python's CSS equals SAS's, so the 6a match does not place the difference in the CSS",
        ),
        id="invalid_record_6a_std_with_sas_css",
    ),
    pytest.param(
        _Case(
            _mean_split_by_group,
            _LOGIC,
            _FAIL,
            "8",
            (
                "the 6a follow-up, Python's SUM against SAS's, cannot be established from the "
                "admitted evidence"
            ),
        ),
        id="invalid_record_6a_follow_up_unformable",
    ),
    pytest.param(
        _Case(_malformed_twin, _NUMERIC, _FAIL, "10", "two records name the same cell"),
        id="invalid_record_malformed_twin",
    ),
    *(
        pytest.param(
            _Case(
                _with_mean_key(avisitn),
                _NUMERIC,
                _FAIL,
                "10",
                "its key is not the quantity's own aggregate key",
            ),
            id=f"invalid_record_key_{name}",
        )
        for name, avisitn in (
            ("beyond_float64", 10**400),
            ("rounded_by_float64", 2**53 + 1),
            ("fractional", 4.5),
        )
    ),
    pytest.param(
        _Case(
            _identical_cell_record,
            _EXACT,
            _PASS,
            "13",
            "does not differ",
            stdout=(
                (
                    "reason: warning: 1 evidence record names a cell that does not differ and is "
                    "ignored"
                ),
            ),
        ),
        id="record_for_identical_cell",
    ),
    pytest.param(
        _Case(_listing_token, _RESIDUE, _PASS, "12", stdout=("bridge: mismatch",)),
        id="bridge_mismatch",
    ),
    pytest.param(
        _Case(_log_variable_count, _RESIDUE, _PASS, "12", stdout=("bridge: mismatch",)),
        id="bridge_mismatch_log_variable_count",
    ),
]


@pytest.mark.parametrize("case", _CASES)
def test_failure_table(
    case: _Case,
    reference: ReferenceFixture,
    monkeypatch: pytest.MonkeyPatch,
    capsys: pytest.CaptureFixture[str],
    tolerances: compare.Tolerances,
    listing_tables: Mapping[str, tuple[sas_reference.ListingTable, ...]],
) -> None:
    """One mutation of the nominal fixture gives the verdict, exit code and failure-table row of
    AAP 0.6.4: the first row a finding matches decides, and every finding is reported."""
    reference.install_seam(monkeypatch)
    arguments = case.mutate(reference, _Context(tolerances, listing_tables)) or {}
    result = _run(reference, **arguments)

    _assert_outcome(result, case.verdict, case.exit_code, row=case.row, phrase=case.phrase)
    if case.check is not None:
        case.check(result)
    if case.stdout:
        code, out, err = _cli(_reference_argv(reference), capsys)
        assert code == case.exit_code, "\n".join(out + err)
        assert f"verdict: {case.verdict} [SAS {_SYSVLONG}; SAS/STAT {_SAS_STAT}]" in out
        assert "residue_threshold_ulps: 4" in out
        for line in case.stdout:
            assert line in out, "\n".join(out)


# --- Key coverage in both directions, and pairing by key only (AAP 0.6.1) ------------------------

_MISSING_KEY, _EXTRA_KEY = "missing key (SAS only)", "extra key (Python only)"
#: The report ID of coverage-map entry #5, as reasons about its cells begin.
_MEAN_REPORT_ID = "css_stats: PROC SUMMARY statistic mean"
#: The final SAS tables whose rows pair with Python rows by key: the three committed aggregates
#: and the external record-level ``css_anadata``.
_PAIRED_SAS_TABLES = ("css_stats", "summary_sums", "parameter_estimates", "css_anadata")
#: The final tables with a baseline HEX16 counterpart.
_BASELINE_HEX16_TABLES = ("css_stats", "parameter_estimates", "css_anadata")
_PYTHON_TABLES = ("css_anadata", "css_stats", "parameter_estimates")


def _order(kind: str, size: int) -> list[int]:
    """The positions of ``size`` rows in a new order: ``reversed``, or ``rotated`` by one."""
    if kind == "reversed":
        return list(range(size - 1, -1, -1))
    assert kind == "rotated", kind
    return [*range(1, size), 0][:size]


def _reordered_python(kind: str) -> Callable[[ReferenceFixture, _Context], None]:
    """Reorder the rows of every Python table and renumber its index, so a Python row keeps
    neither the position nor the index label of its SAS pair."""

    def mutate(fixture: ReferenceFixture, _context: _Context) -> None:
        for table in _PYTHON_TABLES:
            frame = fixture.python_tables[table]
            reordered = frame.iloc[_order(kind, len(frame))].reset_index(drop=True)
            fixture.python_tables[table] = reordered

    return mutate


def _reordered_records(kind: str) -> _CsvEdit:
    def edit(_header: list[str], records: list[list[str]]) -> None:
        records[:] = [records[position] for position in _order(kind, len(records))]

    return edit


def _reordered_native(kind: str) -> Callable[[_Native], None]:
    """Reorder a native frame's rows with their missing-value markers."""

    def edit(native: _Native) -> None:
        order = _order(kind, len(native.frame))
        native.frame = native.frame.iloc[order].reset_index(drop=True)
        native.markers = {
            name: [values[position] for position in order]
            for name, values in native.markers.items()
        }

    return edit


def _reordered_sas(
    *,
    hex16: str | None = None,
    native: str | None = None,
    baseline: str | None = None,
    glm_input: tuple[str, str] | None = None,
) -> Callable[[ReferenceFixture, _Context], None]:
    """Reorder, each side by its own kind, the final HEX16 records and the native rows of the
    paired SAS tables, the baseline HEX16 records, and both strata's ``glm_input`` HEX16 records
    and native rows (``glm_input`` gives their two kinds), whose ``_WPCT_SEQ`` moves with its row;
    every CSV keeps its order. The fixture is resealed, so only row order differs from the nominal
    inventory."""

    def mutate(fixture: ReferenceFixture, _context: _Context) -> None:
        for table in _PAIRED_SAS_TABLES:
            if hex16 is not None:
                fixture.edit_hex16("final", table, _reordered_records(hex16), baseline=False)
            if native is not None:
                fixture.set_native("final", table, _reordered_native(native))
        if baseline is not None:
            for table in _BASELINE_HEX16_TABLES:
                fixture.edit_hex16("baseline", table, _reordered_records(baseline))
        if glm_input is not None:
            glm_hex16, glm_native = glm_input
            for paramcd, atptn in qualify.STRATA:
                name = _glm_input_name(paramcd, atptn)
                where = {"role": "glm_input", "stratum": _stratum_label(paramcd, atptn)}
                fixture.edit_hex16("final", name, _reordered_records(glm_hex16), **where)
                fixture.set_native("final", name, _reordered_native(glm_native), **where)
        fixture.reseal()

    return mutate


def _combined(
    *mutations: Callable[[ReferenceFixture, _Context], dict[str, Any] | None],
) -> Callable[[ReferenceFixture, _Context], dict[str, Any]]:
    """Apply ``mutations`` in order and merge the ``_run`` arguments they return."""

    def mutate(fixture: ReferenceFixture, context: _Context) -> dict[str, Any]:
        arguments: dict[str, Any] = {}
        for mutation in mutations:
            arguments.update(mutation(fixture, context) or {})
        return arguments

    return mutate


def _check_paired_by_key(result: qualify.QualificationResult) -> None:
    """Every quantity is evaluated, every expected cell is matched and none differs."""
    assert not [reason.text for reason in result.reasons if reason.kind != "warning"]
    for quantity in result.quantities:
        assert quantity.evaluated, quantity
        assert quantity.matched == quantity.expected > 0 and quantity.differing == 0, quantity
    assert result.totals.differing == 0


def _check_only_key_coverage(
    table: str, unpaired: int
) -> Callable[[qualify.QualificationResult], None]:
    """Key coverage is the only difference: no count, code, value or missingness reason (rows 8
    to 10) stands, and each quantity of ``table`` matches the cells of every pinned row but the
    ``unpaired`` SAS keys no Python key pairs with, none differing, as a comparison by key gives
    and a comparison by position of the shifted Python rows would not."""

    def check(result: qualify.QualificationResult) -> None:
        held = [reason.text for reason in result.reasons if reason.row in ("8", "9", "9a", "10")]
        assert not held, held
        for entry, quantity in zip(qualify.COVERAGE_MAP, result.quantities, strict=True):
            if entry.table != table:
                continue
            assert quantity.evaluated and quantity.differing == 0, quantity
            pinned = quantity.expected // len(entry.fields)
            assert quantity.matched == (pinned - unpaired) * len(entry.fields), quantity

    return check


def _check_one_direction(
    *expected: tuple[int, str],
) -> Callable[[qualify.QualificationResult], None]:
    """Each ``(number, what)`` stands as that entry's one row-7 key-set reason, and no reason
    names the other direction."""
    directions = {what for _number, what in expected}
    assert len(directions) == 1, directions
    other = _EXTRA_KEY if directions == {_MISSING_KEY} else _MISSING_KEY
    return _checks(_check_key_set(*expected), _check_no_reason_holds(other))


_DIRECTION_CASES = [
    pytest.param(
        _Case(
            _missing_and_extra_key,
            _LOGIC,
            _FAIL,
            "7",
            _MISSING_KEY,
            _checks(
                _check_key_set((13, _MISSING_KEY), (13, _EXTRA_KEY)),
                _check_only_key_coverage("css_stats", 1),
            ),
        ),
        id="request_4_both_directions",
    ),
    *(
        pytest.param(
            _Case(
                mutate,
                _LOGIC,
                _FAIL,
                "7",
                f"key set: 1 key: {what}",
                _checks(
                    _check_one_direction((number, what)),
                    _check_only_key_coverage(table, 1 if what == _MISSING_KEY else 0),
                ),
            ),
            id=f"only_{name}",
        )
        for name, mutate, number, table, what in (
            ("missing_css_stats_key", _drop_first_row("css_stats"), 13, "css_stats", _MISSING_KEY),
            (
                "extra_css_stats_key",
                _repeat_first_row("css_stats", AVISITN=777.0),
                13,
                "css_stats",
                _EXTRA_KEY,
            ),
            (
                "missing_parameter_estimates_key",
                _drop_first_row("parameter_estimates"),
                14,
                "parameter_estimates",
                _MISSING_KEY,
            ),
            (
                "extra_parameter_estimates_key",
                _repeat_first_row("parameter_estimates", LEVEL="999"),
                14,
                "parameter_estimates",
                _EXTRA_KEY,
            ),
        )
    ),
    pytest.param(
        _Case(
            _drop_first_row("css_anadata"),
            _LOGIC,
            _FAIL,
            "7",
            f"key set: 1 key: {_MISSING_KEY}",
            _check_one_direction((1, _MISSING_KEY)),
        ),
        id="only_missing_css_anadata_key",
    ),
    pytest.param(
        _Case(
            _repeat_first_row("css_anadata", AVISITN=777.0),
            _LOGIC,
            _FAIL,
            "7",
            f"key set: 1 key: {_EXTRA_KEY}",
            _check_one_direction((1, _EXTRA_KEY), (3, _EXTRA_KEY)),
        ),
        id="only_extra_css_anadata_key",
    ),
    *(
        pytest.param(_Case(mutate, _EXACT, _PASS, "13", None, _check_paired_by_key, stdout), id=name)
        for name, mutate, stdout in (
            ("python_rows_reversed", _reordered_python("reversed"), ()),
            ("python_rows_rotated", _reordered_python("rotated"), ()),
            ("sas_hex16_rows_reversed", _reordered_sas(hex16="reversed"), ("differing_cells: 0",)),
            ("sas_native_rows_reversed", _reordered_sas(native="reversed"), ("differing_cells: 0",)),
            (
                "sas_hex16_and_native_rows_reordered_apart",
                _reordered_sas(hex16="reversed", native="rotated", baseline="rotated"),
                ("differing_cells: 0",),
            ),
            (
                "baseline_hex16_rows_reversed",
                _reordered_sas(baseline="reversed"),
                ("differing_cells: 0",),
            ),
            (
                "glm_input_rows_reordered_apart",
                _reordered_sas(glm_input=("reversed", "rotated")),
                ("differing_cells: 0",),
            ),
            (
                "python_and_sas_rows_reordered_apart",
                _combined(
                    _reordered_python("rotated"),
                    _reordered_sas(hex16="reversed", native="rotated", baseline="reversed"),
                ),
                (),
            ),
        )
    ),
]


@pytest.mark.parametrize("case", _DIRECTION_CASES)
def test_keys_are_covered_in_both_directions_and_rows_pair_by_key(
    case: _Case,
    reference: ReferenceFixture,
    monkeypatch: pytest.MonkeyPatch,
    capsys: pytest.CaptureFixture[str],
    tolerances: compare.Tolerances,
    listing_tables: Mapping[str, tuple[sas_reference.ListingTable, ...]],
) -> None:
    """A SAS-only key is a missing key and a Python-only key an extra key, each reported on its
    own (row 7), and rows pair by key only: reordering the Python rows, the SAS HEX16 records,
    their native rows or the baseline HEX16 records, each on its own or apart from one another,
    leaves the nominal EXACT PASS with every cell matched (AAP 0.6.1). The cases run through the
    failure-table runner."""
    test_failure_table(case, reference, monkeypatch, capsys, tolerances, listing_tables)


# --- The Python tables' declared shape, checked before any pairing (AAP 0.4.3, 0.6.1) -------------


def _python_frame(
    table: str, build: Callable[[pd.DataFrame], pd.DataFrame]
) -> Callable[[ReferenceFixture, _Context], None]:
    """Replace the Python ``table`` with ``build`` of it."""

    def mutate(fixture: ReferenceFixture, _context: _Context) -> None:
        fixture.python_tables[table] = build(fixture.python_tables[table])

    return mutate


def _repeated_column(column: str) -> Callable[[pd.DataFrame], pd.DataFrame]:
    """The frame with a second column named ``column``, holding the same values."""

    def build(frame: pd.DataFrame) -> pd.DataFrame:
        return pd.concat([frame, frame[[column]]], axis=1)

    return build


def _as_text(column: str, dtype: str) -> Callable[[pd.DataFrame], pd.DataFrame]:
    """The frame with each number of ``column`` written as the text that reads back to it
    exactly, in a column of ``dtype``: a float coerced from that text has the original bits."""

    def build(frame: pd.DataFrame) -> pd.DataFrame:
        texts = [repr(value) for value in frame[column].tolist()]
        return frame.assign(**{column: pd.Series(texts, index=frame.index, dtype=dtype)})

    return build


def _fractional_count(frame: pd.DataFrame) -> pd.DataFrame:
    counts = frame["n"].astype("float64")
    counts.iat[0] += 0.5
    return frame.assign(n=counts)


def _numeric_label(frame: pd.DataFrame) -> pd.DataFrame:
    labels = frame["AVISIT"].astype(object)
    labels.iat[0] = 1
    return frame.assign(AVISIT=labels)


def _check_sole_reason(row: str, text: str) -> Callable[[qualify.QualificationResult], None]:
    """The one reason that is not a warning is ``text``, under ``row``."""

    def check(result: qualify.QualificationResult) -> None:
        found = [(r.row, r.text) for r in result.reasons if r.kind != "warning"]
        assert found == [(row, text)], found

    return check


def _shape_case(
    mutate: Callable[[ReferenceFixture, _Context], None],
    row: str,
    text: str,
    numbers: Sequence[int],
) -> _Case:
    """A Python table that departs from its declared shape: FAIL (logic), exit 1, with ``text``
    the sole reason under ``row``, and the entries ``numbers`` not evaluated for it."""
    return _Case(
        mutate,
        _LOGIC,
        _FAIL,
        row,
        text,
        _checks(_check_not_evaluated(numbers, text), _check_sole_reason(row, text)),
    )


_SHAPE_CASES = [
    pytest.param(
        _shape_case(
            _python_frame("css_stats", _repeated_column("mean")),
            "7",
            "the Python css_stats has 2 columns named mean",
            (5,),
        ),
        id="python_duplicated_column_name",
    ),
    pytest.param(
        _shape_case(
            _python_frame("parameter_estimates", _repeated_column("PARAMETER")),
            "7",
            "the Python parameter_estimates has 2 columns named PARAMETER",
            (),
        ),
        id="python_duplicated_discrete_field",
    ),
    pytest.param(
        _shape_case(
            _python_frame("css_stats", _as_text("mean", "string")),
            "7",
            "the Python css_stats mean is not numeric: 60 cells of dtype string",
            (5,),
        ),
        id="python_string_numeric_column",
    ),
    pytest.param(
        _shape_case(
            _python_frame("css_stats", _fractional_count),
            "8",
            "the Python css_stats n has 1 cell that is not an integer count",
            (4,),
        ),
        id="python_non_integer_n",
    ),
    pytest.param(
        _shape_case(
            _python_frame("css_stats", _as_text("n", "object")),
            "8",
            "the Python css_stats n is not numeric: 60 cells of dtype object",
            (4,),
        ),
        id="python_object_count_as_text",
    ),
    pytest.param(
        _shape_case(
            _python_frame("css_stats", _as_text("ATPTN", "object")),
            "7",
            "the Python css_stats ATPTN is not numeric: 60 cells of dtype object",
            tuple(range(4, 14)),
        ),
        id="python_object_key_as_text",
    ),
    pytest.param(
        _shape_case(
            _python_frame("css_anadata", _as_text("TRTPN", "object")),
            "8",
            "the Python css_anadata TRTPN is not numeric: 3548 cells of dtype object",
            (1, 3),
        ),
        id="python_object_code_as_text",
    ),
    pytest.param(
        _shape_case(
            _python_frame("css_stats", _numeric_label),
            "8",
            "the Python css_stats AVISIT has 1 cell that is neither text nor missing",
            (13,),
        ),
        id="python_number_in_character_column",
    ),
    pytest.param(
        _Case(
            _python_frame("css_stats", lambda frame: frame.assign(n=frame["n"].astype("float64"))),
            _EXACT,
            _PASS,
            "13",
        ),
        id="python_integer_valued_float_n",
    ),
]


@pytest.mark.parametrize("case", _SHAPE_CASES)
def test_python_tables_are_held_to_their_declared_shape_before_pairing(
    case: _Case,
    reference: ReferenceFixture,
    monkeypatch: pytest.MonkeyPatch,
    capsys: pytest.CaptureFixture[str],
    tolerances: compare.Tolerances,
    listing_tables: Mapping[str, tuple[sas_reference.ListingTable, ...]],
) -> None:
    """Each Python table is held to ``schemas.EXPORTS`` before any key is paired: unique column
    names, a numeric dtype for a numeric column, an integer count ``n`` and text or missing
    values in a character column. A departure is a reason naming the table, the column and its
    cells: row 7 for a repeated name and for a key or bit-compared value column, row 8 for a
    count or a code, never a value converted into comparison data (text that reads back to the
    original numbers fails all the same); the entries that read the column say not evaluated.
    An integer-valued float64 ``n`` is a count, and stays EXACT PASS. The cases run through the
    failure-table runner."""
    test_failure_table(case, reference, monkeypatch, capsys, tolerances, listing_tables)


@pytest.mark.parametrize(
    ("python", "sas"),
    [
        pytest.param("reversed", {}, id="python_reversed"),
        pytest.param(None, {"hex16": "reversed", "native": "rotated"}, id="sas_reordered"),
        pytest.param(
            "rotated",
            {"hex16": "reversed", "native": "rotated", "baseline": "reversed"},
            id="both_reordered",
        ),
    ],
)
def test_a_difference_in_reordered_rows_is_found_at_its_key(
    python: str | None,
    sas: Mapping[str, str],
    reference: ReferenceFixture,
    monkeypatch: pytest.MonkeyPatch,
    tolerances: compare.Tolerances,
    listing_tables: Mapping[str, tuple[sas_reference.ListingTable, ...]],
) -> None:
    """One bit of one Python ``css_stats`` mean, changed before the rows are reordered, is the one
    differing cell, found at its own key and against SAS's value there; no other cell differs, as
    no row pairs by position (AAP 0.6.1)."""
    reference.install_seam(monkeypatch)
    context = _Context(tolerances, listing_tables)
    frame = reference.python_tables["css_stats"]
    position = len(frame) - 2
    key = _stats_key(reference, position)
    before = float(frame["mean"].iat[position])
    frame.loc[position, "mean"] = _from_bits(_bits(before) ^ 1)
    if python is not None:
        _reordered_python(python)(reference, context)
    if sas:
        _reordered_sas(**sas)(reference, context)
    result = _run(reference)

    stratum = f"{key['PARAMCD']}/{key['ATPTN']}"
    expected = f"{_MEAN_REPORT_ID}: {stratum}: mean: 1 cell differs with no valid evidence record"
    _assert_outcome(result, _NUMERIC, _FAIL, row="10", phrase=expected)
    assert [reason.text for reason in result.reasons if reason.kind != "warning"] == [expected]
    for quantity in result.quantities:
        assert quantity.evaluated and quantity.matched == quantity.expected, quantity
        if quantity.quantity_id != "css_stats.mean":
            assert quantity.differing == 0, quantity
            continue
        assert (quantity.differing, quantity.max_ulp) == (1, 1), quantity
        assert quantity.first_differing_value is not None, quantity
        shown, _sas_value, pattern = quantity.first_differing_value
        assert shown == " ".join(f"{name}={text}" for name, text in key.items())
        assert pattern == _hex16(_bits(before))


# --- First-match precedence and reason aggregation (AAP 0.6.4) -----------------------------------

_PYTHON_ERROR = qualify.PythonRunFailure("error", "RuntimeError: synthetic failure")
_ROW_6_ERROR = "the Python run raised an error: RuntimeError: synthetic failure"
_ROW_6_HALTED = "the Python run halted: "
_NOT_ADMITTED = "the references were not admitted"
_NOTHING_OPENED = "the run record decided BLOCKED; no reference was opened"
_GATE_BLOCKED = (
    "the run record's gate decided blocked: synthetic run record: the gate decided blocked"
)
_CLOSEOUT_BLOCKED = (
    "the run record's close-out decided blocked: synthetic run record: close-out blocked"
)
_NO_STORE = "no external evidence store was supplied"
_UNRECORDED_MEAN = (
    f"{_MEAN_REPORT_ID}: DIABP/815: mean: 1 cell differs with no valid evidence record"
)


def _one_mean_bit(position: int) -> Callable[[ReferenceFixture, _Context], None]:
    """Flip the lowest bit of the Python ``css_stats`` mean of row ``position``: one numeric
    difference without an evidence record (row 10)."""

    def mutate(fixture: ReferenceFixture, _context: _Context) -> None:
        frame = fixture.python_tables["css_stats"]
        frame.loc[position, "mean"] = _from_bits(_bits(float(frame["mean"].iat[position])) ^ 1)

    return mutate


def _python_stats_cell(
    field_name: str, value: object, position: int = 1
) -> Callable[[ReferenceFixture, _Context], None]:
    def edit(frame: pd.DataFrame) -> None:
        frame.loc[position, field_name] = value

    return _python_edit("css_stats", edit)


def _blocked_record(
    gate: str, closeout: str | None
) -> Callable[[ReferenceFixture, _Context], dict[str, Any]]:
    """Pass a run record with these gate and close-out decisions, as report mode reads it."""

    def mutate(fixture: ReferenceFixture, _context: _Context) -> dict[str, Any]:
        return {"run_record": fixture.run_record(gate, closeout=closeout)}

    return mutate


def _check_reasons(*expected: tuple[str, str]) -> Callable[[qualify.QualificationResult], None]:
    """Each ``(row, text)`` stands as a reason of that row holding ``text``."""
    return _checks(*(_check_reason_in_row(row, text) for row, text in expected))


def _check_nothing_evaluated(
    phrase: str, subject_phrase: str | None = None
) -> Callable[[qualify.QualificationResult], None]:
    """No comparison ran: every quantity says not evaluated with ``phrase``, the subject-level
    entries #1 and #2 with ``subject_phrase`` when it is given; no cell is matched, no reason of
    rows 7 to 10 stands and no references are admitted."""

    def check(result: qualify.QualificationResult) -> None:
        for entry, quantity in zip(qualify.COVERAGE_MAP, result.quantities, strict=True):
            wanted = subject_phrase if entry.subject and subject_phrase is not None else phrase
            assert quantity.quantity_id == entry.quantity_id
            assert not quantity.evaluated and quantity.matched == 0, quantity
            assert wanted in (quantity.not_evaluated_reason or ""), quantity
        held = [reason.text for reason in result.reasons if reason.row in ("7", "8", "9", "10")]
        assert not held, held
        assert result.references_label == "none admitted"

    return check


def _check_bridge_mismatch(result: qualify.QualificationResult) -> None:
    assert result.bridge is not None and result.bridge.status == "mismatch", result.bridge


def _check_mean_differing(cells: int) -> Callable[[qualify.QualificationResult], None]:
    def check(result: qualify.QualificationResult) -> None:
        mean = next(q for q in result.quantities if q.quantity_id == "css_stats.mean")
        assert mean.evaluated and mean.differing == cells, mean

    return check


_NEVER_ADMITTED = tuple(_check_no_reason_in_row(row) for row in ("1", "2", "3", "4", "5"))

_PRECEDENCE_CASES = [
    pytest.param(
        _Case(
            _combined(_blocked_record("blocked", None), _python_outcome(_PYTHON_ERROR)),
            _BLOCKED,
            _STOP,
            "0",
            _GATE_BLOCKED,
            _checks(
                _check_reasons(("6", _ROW_6_ERROR)),
                _check_nothing_evaluated(_NOTHING_OPENED),
                *_NEVER_ADMITTED,
            ),
        ),
        id="row_0_gate_over_row_6",
    ),
    pytest.param(
        _Case(
            _combined(_blocked_record("capture", "blocked"), _absent_references),
            _BLOCKED,
            _STOP,
            "0",
            _CLOSEOUT_BLOCKED,
            _checks(_check_nothing_evaluated(_NOTHING_OPENED), *_NEVER_ADMITTED),
        ),
        id="row_0_closeout_over_row_1",
    ),
    pytest.param(
        _Case(
            _combined(_absent_references, _python_outcome(_PYTHON_ERROR)),
            _BLOCKED,
            _STOP,
            "1",
            "does not exist",
            _checks(_check_reasons(("6", _ROW_6_ERROR)), _check_nothing_evaluated(_NOT_ADMITTED)),
        ),
        id="row_1_over_row_6",
    ),
    pytest.param(
        _Case(
            _combined(
                _text_edit("final", "session_log", _drop_completion),
                _seventeen_digits,
                _hex16_byte,
            ),
            _BLOCKED,
            _STOP,
            "3",
            "SHA-256 or size differs",
            _checks(
                _check_reasons(
                    ("4", "lacks 'Capture finished with SYSCC=0'"),
                    ("5", "more than 16 significant digits"),
                ),
                _check_nothing_evaluated(_NOT_ADMITTED),
            ),
        ),
        id="row_3_over_rows_4_and_5",
    ),
    pytest.param(
        _Case(
            _combined(
                _text_edit("final", "session_log", _drop_completion),
                _python_outcome(_PYTHON_ERROR),
            ),
            _BLOCKED,
            _STOP,
            "4",
            "lacks 'Capture finished with SYSCC=0'",
            _checks(_check_reasons(("6", _ROW_6_ERROR)), _check_nothing_evaluated(_NOT_ADMITTED)),
        ),
        id="row_4_over_row_6",
    ),
    pytest.param(
        _Case(
            _combined(
                _hex16_records("summary_sums", _not_hex),
                _python_outcome(
                    AnalysisHalted(
                        f"{PROGRAM_07_02}: synthetic halt",
                        program_id=PROGRAM_07_02,
                        check="assert_unique_keys",
                    )
                ),
            ),
            _BLOCKED,
            _STOP,
            "5",
            "not 16 hex digits",
            _checks(
                _check_reasons(("6", _ROW_6_HALTED)), _check_nothing_evaluated(_NOT_ADMITTED)
            ),
        ),
        id="row_5_over_row_6_halted",
    ),
    pytest.param(
        _Case(
            _combined(_no_external, _python_outcome(_PYTHON_ERROR)),
            _BLOCKED,
            _STOP,
            "5",
            _NO_STORE,
            _checks(
                _check_reasons(("6", _ROW_6_ERROR)),
                _check_nothing_evaluated(_NOT_ADMITTED, _NO_STORE),
            ),
        ),
        id="row_5_store_absent_over_row_6",
    ),
    *(
        pytest.param(
            _Case(
                _combined(mutate, _one_mean_bit(0)),
                _LOGIC,
                _FAIL,
                row,
                phrase,
                _check_reasons(("10", _UNRECORDED_MEAN)),
            ),
            id=f"row_{row}_over_row_10",
        )
        for row, mutate, phrase in (
            (
                "7",
                _repeat_first_row("css_anadata", AVISITN=777.0),
                f"DIABP/815: key set: 1 key: {_EXTRA_KEY}",
            ),
            (
                "8",
                _python_stats_cell("trtp_short", "other"),
                "DIABP/815: trtp_short: 1 cell: a code or label differs",
            ),
            (
                "9",
                _python_stats_cell("mean", math.inf),
                f"{_MEAN_REPORT_ID}: DIABP/815: mean: 1 cell: non-finite against finite",
            ),
        )
    ),
    pytest.param(
        _Case(
            _combined(_with_mean_record(3), _one_mean_bit(1)),
            _NUMERIC,
            _FAIL,
            "10",
            _UNRECORDED_MEAN,
            _check_mean_differing(2),
        ),
        id="row_10_over_row_11",
    ),
    pytest.param(
        _Case(
            _combined(_listing_token, _one_mean_bit(0)),
            _NUMERIC,
            _FAIL,
            "10",
            _UNRECORDED_MEAN,
            _check_bridge_mismatch,
        ),
        id="row_10_over_row_12",
    ),
    pytest.param(
        _Case(
            _combined(_listing_token, _python_stats_cell("trtp_short", "other")),
            _LOGIC,
            _FAIL,
            "8",
            "DIABP/815: trtp_short: 1 cell: a code or label differs",
            _check_bridge_mismatch,
        ),
        id="row_8_over_row_12",
    ),
    pytest.param(
        _Case(
            _combined(_listing_token, _with_mean_record(3)),
            _RESIDUE,
            _PASS,
            "11",
            None,
            _checks(_check_bridge_mismatch, _check_mean_differing(1)),
        ),
        id="row_11_over_row_12",
    ),
]


@pytest.mark.parametrize("case", _PRECEDENCE_CASES)
def test_the_first_matching_row_decides_and_every_reason_is_reported(
    case: _Case,
    reference: ReferenceFixture,
    monkeypatch: pytest.MonkeyPatch,
    capsys: pytest.CaptureFixture[str],
    tolerances: compare.Tolerances,
    listing_tables: Mapping[str, tuple[sas_reference.ListingTable, ...]],
) -> None:
    """Conditions of several failure-table rows at once: the first matching row decides, with the
    request's verdict and exit code, and the reason of every other row found stands beside it.
    Admission rows 0 to 5 come first; the row-6 Python failure is reported beside a BLOCKED
    verdict; quantities whose evidence was not admitted say not evaluated with the reason; and a
    logic, numeric or residue verdict outranks a historical bridge mismatch (AAP 0.6.4). The cases
    run through the failure-table runner."""
    test_failure_table(case, reference, monkeypatch, capsys, tolerances, listing_tables)


@pytest.mark.parametrize(
    "spec",
    [spec for spec in sas_reference.LOG_CHECKPOINT_MAP[PROGRAM_07_02] if not spec.has_nvars],
    ids=lambda spec: f"{spec.SAS_DATASET}#{spec.OCCURRENCE}",
)
def test_bridge_compares_every_printed_variable_count(
    spec: sas_reference.LogCheckpointSpec,
    reference_template: ReferenceFixture,
    repo_paths: RepoPaths,
) -> None:
    """A checkpoint whose tolerance entry compares no variable count still prints one, and the
    bridge holds it to the 2016 log as printed: raising it by one is that checkpoint's mismatch,
    and only that one (AAP 0.6.6)."""

    def text(role: str) -> str:
        row = reference_template.row("final", role, "text")
        return reference_template.path(row).read_bytes().decode("latin-1")

    log, listing = text("program_log"), text("program_listing")
    nominal, problems = qualify.compute_bridge(log, listing, paths=repo_paths)
    assert problems == () and nominal is not None and nominal.status == "match", nominal
    shipped = repo_paths.log_file(PROGRAM_07_02).read_bytes().decode("latin-1").splitlines()
    edited, problems = qualify.compute_bridge(
        _variable_count_edit(spec, shipped)(log), listing, paths=repo_paths
    )
    assert problems == ()
    assert edited == qualify.BridgeResult(
        "mismatch", 14, 46, (f"log:{spec.SAS_DATASET}#{spec.OCCURRENCE}",)
    )


# --- Listing structure: control acceptance and the bridge (AAP 0.5.6, 0.6.6) ---------------------


def _listing_edit(edit: Callable[[list[str]], None]) -> Callable[[str], str]:
    """A listing transform applying ``edit`` to the LF-split lines, numbered from 1 as in the
    shipped 2016 listing, which the fixture's listings are: the two column headers at lines 8 and
    23, each followed by one blank line and five parameter rows (10-14 and 25-29)."""

    def transform(text: str) -> str:
        lines = text.split("\n")
        edit(lines)
        return "\n".join(lines)

    return transform


def _without_lines(*numbers: int) -> Callable[[str], str]:
    def edit(lines: list[str]) -> None:
        for number in sorted(numbers, reverse=True):
            del lines[number - 1]

    return _listing_edit(edit)


def _without_last_token(number: int) -> Callable[[str], str]:
    def edit(lines: list[str]) -> None:
        lines[number - 1] = lines[number - 1].rsplit(None, 1)[0]

    return _listing_edit(edit)


def _swapped_lines(first: int, second: int) -> Callable[[str], str]:
    def edit(lines: list[str]) -> None:
        lines[first - 1], lines[second - 1] = lines[second - 1], lines[first - 1]

    return _listing_edit(edit)


def _inserted_lines(after: int, source: tuple[int, int] | str) -> Callable[[str], str]:
    """Insert, after line ``after``, the listing's own lines ``source`` (first, last) or a line."""

    def edit(lines: list[str]) -> None:
        added = [source] if isinstance(source, str) else lines[source[0] - 1 : source[1]]
        lines[after:after] = added

    return _listing_edit(edit)


def _first_table_only(text: str) -> str:
    return "\n".join(text.split("\n")[:15])


def _base_as_dependent(text: str) -> str:
    """Both tables under ``Dependent Variable: BASE``, every printed token of their rows kept."""
    assert text.count("Dependent Variable: CHG ") == 2, "listing contract: two CHG tables"
    return text.replace("Dependent Variable: CHG ", "Dependent Variable: BASE")


def _table_fault(index: int, stratum: str, line: int, fault: str) -> str:
    """A structural fault of the ParameterEstimates table ``index``, whose column header is at
    ``line``, as control acceptance and the bridge word it; ``{listing}`` names the listing."""
    return f"the {{listing}}'s ParameterEstimates table {index} ({stratum}) at line {line}: {fault}"


#: Every row of both ParameterEstimates tables removed, each column header and its blank line
#: kept, and the structural fault each table then has.
_HEADER_ONLY = _without_lines(*range(10, 15), *range(25, 30))
_HEADER_ONLY_FAULTS = (
    _table_fault(0, "DIABP/815", 8, "it holds no parameter rows"),
    _table_fault(1, "SYSBP/816", 18, "it holds no parameter rows"),
)
_WRONG_DEPENDENT_FAULTS = (
    _table_fault(0, "DIABP/815", 8, "its dependent variable is not CHG"),
    _table_fault(1, "SYSBP/816", 23, "its dependent variable is not CHG"),
)
_NOT_THE_EXPECTED_ROWS = _table_fault(
    0,
    "DIABP/815",
    8,
    "its parameter rows are not the expected INTERCEPT, BASE, TRTPN 54, TRTPN 81, TRTPN 0",
)
_EXTRA_TABLE = (
    "the {listing} holds 1 ParameterEstimates table beyond the 2 expected, the first at line"
)


@pytest.mark.parametrize(
    ("transform", "faults", "bridge"),
    [
        pytest.param(_HEADER_ONLY, _HEADER_ONLY_FAULTS, None, id="header_only"),
        pytest.param(_base_as_dependent, _WRONG_DEPENDENT_FAULTS, None, id="wrong_dependent"),
        pytest.param(
            _without_lines(9),
            (_table_fault(0, "DIABP/815", 8, "no blank line follows its column header"),),
            None,
            id="no_blank_line_after_the_header",
        ),
        pytest.param(
            _without_last_token(11),
            (
                _table_fault(0, "DIABP/815", 8, "1 row does not parse, the first at line 11"),
                _NOT_THE_EXPECTED_ROWS,
            ),
            None,
            id="unparseable_row",
        ),
        pytest.param(
            _swapped_lines(12, 13), (_NOT_THE_EXPECTED_ROWS,), None, id="rows_out_of_order"
        ),
        pytest.param(
            _inserted_lines(6, "studynum=1"),
            (_table_fault(0, "DIABP/815", 9, "a BY line precedes it"),),
            None,
            id="by_line",
        ),
        pytest.param(
            _first_table_only,
            ("the {listing} does not hold both ParameterEstimates tables",),
            None,
            id="one_table",
        ),
        pytest.param(
            _inserted_lines(29, (3, 14)),
            (f"{_EXTRA_TABLE} 35",),
            None,
            id="extra_table",
        ),
        pytest.param(
            lambda text: text.replace("Change from Baseline", "Change from Baseline \u0100", 1),
            ("the {listing} holds a character outside Latin-1",),
            ("the program log or listing holds a character outside Latin-1",),
            id="outside_latin_1",
        ),
    ],
)
def test_control_acceptance_and_the_bridge_require_structurally_valid_tables(
    transform: Callable[[str], str],
    faults: tuple[str, ...],
    bridge: tuple[str, ...] | None,
    reference_template: ReferenceFixture,
    repo_paths: RepoPaths,
) -> None:
    """Control acceptance and the bridge apply one rule to a listing: exactly the two mapped
    ParameterEstimates tables, each parsed without a problem, under ``Dependent Variable: CHG`` and
    no BY line, a blank line after its column header and exactly its five parameter rows in order.
    A column header without rows is no table, and a table under another dependent variable or
    with an unparseable row is not verified evidence: control acceptance names each fault, and the
    bridge gives no result, never 46 of 46 or a count of mismatched cells (AAP 0.5.6, 0.6.6)."""

    def text(run: str, role: str) -> str:
        row = reference_template.row(run, role, "text")
        return reference_template.path(row).read_bytes().decode("latin-1")

    session = text("control", "control_session_log")
    program = text("control", "control_program_log")
    control_listing = text("control", "control_listing")
    assert qualify.control_accepted(session, program, control_listing, paths=repo_paths) == ()

    assert qualify.control_accepted(
        session, program, transform(control_listing), paths=repo_paths
    ) == tuple(fault.format(listing="control listing") for fault in faults)
    assert qualify.compute_bridge(
        text("final", "program_log"), transform(text("final", "program_listing")), paths=repo_paths
    ) == (
        None,
        tuple(fault.format(listing="program listing") for fault in faults)
        if bridge is None
        else bridge,
    )


def test_control_acceptance_without_memory_files_writes_no_named_copy(
    reference_template: ReferenceFixture,
    repo_paths: RepoPaths,
    tmp_path: Path,
    monkeypatch: pytest.MonkeyPatch,
) -> None:
    """Control acceptance parses the listing from a sealed memory file, writing nothing. Where the
    platform has no ``memfd_create``, it refuses, as the ODA driver and admission call it alike,
    rather than write the listing to a named file: the temporary directory stays empty (AAP 0.5.6,
    0.8.3)."""

    def text(role: str) -> str:
        row = reference_template.row("control", role, "text")
        return reference_template.path(row).read_bytes().decode("latin-1")

    texts = (text("control_session_log"), text("control_program_log"), text("control_listing"))
    scratch = tmp_path / "scratch"
    scratch.mkdir()
    monkeypatch.setattr(qualify.tempfile, "tempdir", str(scratch))
    monkeypatch.setenv("TMPDIR", str(scratch))

    assert qualify.control_accepted(*texts, paths=repo_paths) == ()
    _without_memory_files(monkeypatch)
    with pytest.raises(OSError, match=f"^{re.escape(_NO_MEMORY_FILES)}$"):
        qualify.control_accepted(*texts, paths=repo_paths)
    assert _entries(scratch) == []


# --- Historical bridge: matched counts and mismatch IDs (AAP 0.6.6) ------------------------------

#: A dataset NOTE of a program log, its printed observation count apart.
_DATASET_NOTE_OBSERVATIONS = re.compile(
    r"^(?P<head>NOTE: The data set WORK\.(?P<name>[A-Za-z_][A-Za-z0-9_]*) has )(?P<nobs>\d+)"
    r"(?P<tail> observations and \d+ variables\.)$"
)
_PROGRAM_LOG_ROLES = (
    ("final", "program_log"),
    ("control", "control_program_log"),
    ("baseline", "baseline_program_log"),
)
_LISTING_ROLES = (
    ("final", "program_listing"),
    ("control", "control_listing"),
    ("baseline", "baseline_listing"),
)
_BRIDGE_CRITERION = "The bridge result for the 15 log counts and 46 listing cells"
_BRIDGE_RECOMPUTED = (
    "the manifest's bridge differs from the bridge recomputed from the bound log and listing"
)


def _log_observation_count(fixture: ReferenceFixture, _context: _Context) -> None:
    """Raise by one the observation count printed on checkpoint ``CSS_STATS`` 3, the SYSBP/816
    PROC SUMMARY statistics, in the capture, control and baseline program logs alike, which
    agreement compares record by record. The NOTE is found by its ordinal among its dataset's
    NOTEs, counted in the shipped 2016 log."""
    spec = next(
        spec
        for spec in sas_reference.LOG_CHECKPOINT_MAP[PROGRAM_07_02]
        if (spec.SAS_DATASET, spec.OCCURRENCE) == ("CSS_STATS", 3)
    )

    def names(line: str) -> bool:
        match = _DATASET_NOTE_OBSERVATIONS.match(line)
        return match is not None and match["name"].upper() == spec.SAS_DATASET

    shipped = RepoPaths.checkout().log_file(PROGRAM_07_02).read_bytes().decode("latin-1")
    ordinal = sum(1 for line in shipped.splitlines()[: spec.line - 1] if names(line))

    def transform(text: str) -> str:
        lines = text.split("\n")
        found = [number for number, line in enumerate(lines) if names(line)]
        assert len(found) > ordinal, f"the program log prints no CSS_STATS NOTE {ordinal + 1}"
        match = _DATASET_NOTE_OBSERVATIONS.match(lines[found[ordinal]])
        assert match is not None
        lines[found[ordinal]] = f"{match['head']}{int(match['nobs']) + 1}{match['tail']}"
        return "\n".join(lines)

    for run, role in _PROGRAM_LOG_ROLES:
        fixture.edit_text(run, role, transform)


def _listing_row_edit(
    table: int, parameter: str, edit: Callable[[str, sas_reference.ListingRow], str]
) -> Callable[[ReferenceFixture, _Context], None]:
    """Apply ``edit`` to the ``parameter`` row of the ParameterEstimates table ``table`` (0 for
    DIABP/815, 1 for SYSBP/816) in the capture, control and baseline listings alike, which
    control agreement compares line for line. The row is located in the shipped 2016 listing,
    which the fixture's listings reproduce."""

    def mutate(fixture: ReferenceFixture, context: _Context) -> None:
        row = next(
            row
            for row in context.listing_tables[PROGRAM_07_02][table].rows
            if row.PARAMETER == parameter
        )

        def transform(text: str) -> str:
            lines = text.split("\n")
            lines[row.line - 1] = edit(lines[row.line - 1], row)
            return "\n".join(lines)

        for run, role in _LISTING_ROLES:
            fixture.edit_text(run, role, transform)

    return mutate


def _dots_for_blanks(line: str, row: sas_reference.ListingRow) -> str:
    """Print ``.`` where the row shows nothing: a row parses with three values after its estimate
    or none, so StdErr, t Value and Pr > |t| all change from blank to ``.``."""
    assert (row.STDERR, row.TVALUE, row.PROBT) == ("", "", ""), row
    return f"{line}       .                .         ."


def _next_probt(line: str, row: sas_reference.ListingRow) -> str:
    """Raise the last digit of the row's printed Pr > |t|, the line's last token."""
    token = row.PROBT
    assert line.endswith(token) and token[-1].isdigit(), row
    return f"{line[: -len(token)]}{token[:-1]}{(int(token[-1]) + 1) % 10}"


_BLANK_TO_DOT = _listing_row_edit(1, "TRTPN 0", _dots_for_blanks)
_TRTPN_PROBT = _listing_row_edit(0, "TRTPN 54", _next_probt)


@pytest.mark.parametrize(
    ("mutate", "logs", "cells", "mismatches", "shown"),
    [
        pytest.param(
            _log_observation_count,
            14,
            46,
            ("log:CSS_STATS#3",),
            "log:CSS\\_STATS\\#3",
            id="log_observation_count",
        ),
        pytest.param(
            _BLANK_TO_DOT,
            15,
            42,
            (
                "lst:SYSBP/816/TRTPN 0/STDERR",
                "lst:SYSBP/816/TRTPN 0/TVALUE",
                "lst:SYSBP/816/TRTPN 0/PROBT",
                "lst:SYSBP/816/TRTPN 0/PVAL",
            ),
            (
                "lst:SYSBP/816/TRTPN 0/STDERR, lst:SYSBP/816/TRTPN 0/TVALUE, "
                "lst:SYSBP/816/TRTPN 0/PROBT, lst:SYSBP/816/TRTPN 0/PVAL"
            ),
            id="listing_blank_to_dot",
        ),
        pytest.param(
            _TRTPN_PROBT,
            15,
            44,
            ("lst:DIABP/815/TRTPN 54/PROBT", "lst:DIABP/815/TRTPN 54/PVAL"),
            "lst:DIABP/815/TRTPN 54/PROBT, lst:DIABP/815/TRTPN 54/PVAL",
            id="listing_trtpn_probt_and_its_merged_slot",
        ),
        pytest.param(
            _listing_token,
            15,
            45,
            ("lst:DIABP/815/BASE/ESTIMATE",),
            "lst:DIABP/815/BASE/ESTIMATE",
            id="listing_estimate_token",
        ),
    ],
)
def test_bridge_mismatch_pins_its_counts_and_ids(
    mutate: Callable[[ReferenceFixture, _Context], None],
    logs: int,
    cells: int,
    mismatches: tuple[str, ...],
    shown: str,
    reference: ReferenceFixture,
    monkeypatch: pytest.MonkeyPatch,
    capsys: pytest.CaptureFixture[str],
    tmp_path: Path,
    write_paths: RepoPaths,
    repo_paths: RepoPaths,
    result_07_02: ProgramResult,
    tolerances: compare.Tolerances,
    listing_tables: Mapping[str, tuple[sas_reference.ListingTable, ...]],
    file_state: Callable[[str | Path], Any],
) -> None:
    """One historical printed value changed in the capture, control and baseline texts and their
    raw copies, digests and the manifest's bridge rebound together: a log observation count, a
    blank listing cell printed as ``.``, a TRTPN ``Pr > |t|``, which the merged p-value rows
    compare a second time as that row's ``PVAL`` slot, or one estimate token. The bridge qualify
    recomputes on admission is the manifest's, matched out of exactly 15 log counts and 46 listing
    cells with exactly these IDs, and only downgrades the verdict to RESIDUE PASS (row 12). The
    result, stdout, ``--json`` and the report's bridge subsection and criteria table all carry
    the counts and IDs; the checkout's report is left as it was (AAP 0.6.4, 0.6.6, 0.7.3)."""
    reference.install_seam(monkeypatch)
    checkout_report = file_state(repo_paths.report_file)
    mutate(reference, _Context(tolerances, listing_tables))
    reference.manifest["bridge"] = {
        "status": "mismatch",
        "log_counts_matched": logs,
        "listing_cells_matched": cells,
        "mismatches": list(mismatches),
    }
    reference.reseal()
    detail = f"mismatch: {logs} of 15 log counts, {cells} of 46 listing cells"
    run_record = reference.run_record("capture")

    result = _run(reference, run_record=run_record)
    _assert_outcome(result, _RESIDUE, _PASS, row="12")
    assert result.bridge is not None
    assert (
        result.bridge.status,
        result.bridge.log_counts_matched,
        result.bridge.listing_cells_matched,
        result.bridge.mismatches,
    ) == ("mismatch", logs, cells, mismatches)
    assert [
        (item.status, item.source, item.detail)
        for item in result.criteria
        if item.name == _BRIDGE_CRITERION
    ] == [("met", "computed", detail)]

    target = tmp_path / "bridge.json"
    code, out, err = _cli([*_reference_argv(reference), "--json", str(target)], capsys)
    assert code == _PASS, "\n".join(out + err)
    assert out[1:4] == [
        f"verdict: {_RESIDUE} [SAS {_SYSVLONG}; SAS/STAT {_SAS_STAT}]",
        "residue_threshold_ulps: 4",
        "bridge: mismatch",
    ], "\n".join(out)
    assert not [line for line in out if line.startswith("reason: ")], "\n".join(out)
    payload = json.loads(target.read_text(encoding="ascii"))
    assert (payload["verdict"], payload["row"], payload["bridge"]) == (_RESIDUE, "12", "mismatch")
    assert [item for item in payload["criteria"] if item["name"] == _BRIDGE_CRITERION] == [
        {"name": _BRIDGE_CRITERION, "status": "met", "source": "computed", "detail": detail}
    ]

    qualify.write_qualification_report(
        result,
        qualify.read_run_record(run_record),
        (reference.python_tables, result_07_02),
        paths=write_paths,
        references=str(reference.references),
    )
    lines = _section(write_paths.report_file).splitlines()
    assert (
        f"- Verdict: **{_RESIDUE}** \\[SAS {_SYSVLONG}; SAS/STAT {_SAS_STAT}\\] (failure-table "
        "row 12; `python -m wpct qualify` exits 0)"
    ) in lines
    position = lines.index("### Historical bridge")
    assert lines[position + 1 : position + 6] == [
        "",
        f"- Log counts matched: {logs} of 15",
        f"- Listing cells matched: {cells} of 46",
        f"- Mismatches: {shown}",
        (
            f"- Releases: capture SAS {_SYSVLONG}; SAS/STAT {_SAS_STAT}; 2016 references SAS 9.4 "
            "TS1M2 with SAS/STAT 13.2 on Windows"
        ),
    ]
    assert f"| {_BRIDGE_CRITERION} | met | computed | {detail} |" in lines
    assert file_state(repo_paths.report_file) == checkout_report


@pytest.mark.parametrize(
    ("mutate", "bridge"),
    [
        pytest.param(
            _log_observation_count,
            {"status": "match", "log_counts_matched": 15, "listing_cells_matched": 46},
            id="log_observation_count_manifest_left_at_match",
        ),
        pytest.param(
            _BLANK_TO_DOT,
            {"status": "match", "log_counts_matched": 15, "listing_cells_matched": 46},
            id="blank_to_dot_manifest_left_at_match",
        ),
        pytest.param(
            _TRTPN_PROBT,
            {
                "status": "mismatch",
                "log_counts_matched": 15,
                "listing_cells_matched": 44,
                "mismatches": ["lst:DIABP/815/TRTPN 81/PROBT", "lst:DIABP/815/TRTPN 81/PVAL"],
            },
            id="trtpn_probt_manifest_names_other_slots",
        ),
        pytest.param(
            _TRTPN_PROBT,
            {
                "status": "mismatch",
                "log_counts_matched": 15,
                "listing_cells_matched": 45,
                "mismatches": ["lst:DIABP/815/TRTPN 54/PROBT"],
            },
            id="trtpn_probt_manifest_omits_the_merged_slot",
        ),
    ],
)
def test_bridge_is_recomputed_on_admission(
    mutate: Callable[[ReferenceFixture, _Context], None],
    bridge: dict[str, Any],
    reference: ReferenceFixture,
    monkeypatch: pytest.MonkeyPatch,
    tolerances: compare.Tolerances,
    listing_tables: Mapping[str, tuple[sas_reference.ListingTable, ...]],
) -> None:
    """A historical value changed in the bound texts, their raw copies and digests, under a
    manifest bridge that is not the one the texts give: left at match, naming other slots, or
    leaving out the repeated TRTPN ``PVAL`` slot. qualify recomputes the bridge on admission,
    so the difference is BLOCKED under row 5 and nothing is compared; the recomputed bridge, from
    references that were not admitted, is unavailable (AAP 0.6.4, 0.6.6)."""
    reference.install_seam(monkeypatch)
    mutate(reference, _Context(tolerances, listing_tables))
    reference.manifest["bridge"] = {"mismatches": [], **bridge}
    reference.reseal()

    result = _run(reference)

    _assert_outcome(result, _BLOCKED, _STOP, row="5", phrase=_BRIDGE_RECOMPUTED)
    assert [reason.row for reason in result.reasons if reason.text == _BRIDGE_RECOMPUTED] == ["5"]
    assert not [quantity.quantity_id for quantity in result.quantities if quantity.evaluated]
    assert (result.bridge, result.references_label) == (None, "none admitted")


def _header_only_bridge(
    listing_tables: Mapping[str, tuple[sas_reference.ListingTable, ...]],
) -> dict[str, Any]:
    """The bridge a row-blind count gives tables without rows: 15 log counts and none of the 46
    listing cells, every cell's ID in bridge order."""
    return {
        "status": "mismatch",
        "log_counts_matched": 15,
        "listing_cells_matched": 0,
        "mismatches": [
            f"lst:{table.spec.PARAMCD}/{int(table.spec.ATPTN)}/{row.PARAMETER}/{slot}"
            for table in listing_tables[PROGRAM_07_02]
            if table.spec is not None
            for row in table.rows
            for slot in (
                "ESTIMATE",
                "STDERR",
                "TVALUE",
                "PROBT",
                *(("PVAL",) if row.EFFECT == "TRTPN" else ()),
            )
        ],
    }


@pytest.mark.parametrize(
    ("transform", "faults", "stale_bridge"),
    [
        pytest.param(_base_as_dependent, _WRONG_DEPENDENT_FAULTS, None, id="wrong_dependent"),
        pytest.param(_HEADER_ONLY, _HEADER_ONLY_FAULTS, _header_only_bridge, id="header_only"),
    ],
)
def test_a_structurally_invalid_listing_is_blocked_and_never_bridged(
    transform: Callable[[str], str],
    faults: tuple[str, ...],
    stale_bridge: Callable[[Mapping[str, tuple[sas_reference.ListingTable, ...]]], dict[str, Any]]
    | None,
    reference: ReferenceFixture,
    monkeypatch: pytest.MonkeyPatch,
    capsys: pytest.CaptureFixture[str],
    listing_tables: Mapping[str, tuple[sas_reference.ListingTable, ...]],
) -> None:
    """The capture, control and baseline listings alike, so control agreement holds, carry their
    tables under ``Dependent Variable: BASE`` with every printed token unchanged, or only their
    column headers, and the manifest's bridge is the one a count of matching tokens gives them:
    46 of 46 cells, or none. Neither listing is verified evidence: the control is rejected (row 4)
    and the bridge names each table's structural fault under row 5, so the verdict is BLOCKED with
    exit 2, the bridge is unavailable, never a match, and nothing is compared (AAP 0.5.6, 0.6.4,
    0.6.6)."""
    reference.install_seam(monkeypatch)
    for run, role in _LISTING_ROLES:
        reference.edit_text(run, role, transform)
    if stale_bridge is not None:
        reference.manifest["bridge"] = stale_bridge(listing_tables)
    reference.reseal()

    result = _run(reference)

    _assert_outcome(result, _BLOCKED, _STOP, row="4")
    shown = [(reason.row, reason.text) for reason in result.reasons]
    for fault in faults:
        control = fault.format(listing="control listing")
        bridge = fault.format(listing="program listing")
        assert ("4", f"control: {control}") in shown, shown
        assert ("5", f"historical bridge: {bridge}") in shown, shown
    assert _BRIDGE_RECOMPUTED not in [text for _row, text in shown]
    assert not [quantity.quantity_id for quantity in result.quantities if quantity.evaluated]
    assert (result.bridge, result.references_label) == (None, "none admitted")

    code, out, err = _cli(_reference_argv(reference), capsys)
    assert code == _STOP, "\n".join(out + err)
    assert out[3:5] == ["bridge: unavailable", "references: none admitted"], "\n".join(out)
    assert [
        line for line in out if line.startswith("reason: blocked: historical bridge: ")
    ] == [
        f"reason: blocked: historical bridge: {fault.format(listing='program listing')}"
        for fault in faults
    ], "\n".join(out)


def test_bridge_is_unavailable_when_admission_fails(
    reference: ReferenceFixture,
    monkeypatch: pytest.MonkeyPatch,
    capsys: pytest.CaptureFixture[str],
    tmp_path: Path,
    write_paths: RepoPaths,
    result_07_02: ProgramResult,
    tolerances: compare.Tolerances,
    listing_tables: Mapping[str, tuple[sas_reference.ListingTable, ...]],
) -> None:
    """One byte of a committed HEX16 file changed after hashing (row 3): the bound log and listing
    still give a bridge, but the references were not admitted, so stdout, ``--json``, the bridge
    criterion and the report's bridge subsection all say unavailable beside ``none admitted``,
    never a bridge result of evidence that was not admitted (AAP 0.6.4, 0.6.6, 0.7.3)."""
    reference.install_seam(monkeypatch)
    _hex16_byte(reference, _Context(tolerances, listing_tables))
    run_record = reference.run_record("capture")

    result = _run(reference, run_record=run_record)
    _assert_outcome(result, _BLOCKED, _STOP, row="3", phrase="SHA-256 or size differs")
    assert (result.bridge, result.references_label) == (None, "none admitted")
    assert [
        (item.status, item.detail) for item in result.criteria if item.name == _BRIDGE_CRITERION
    ] == [("not met", "unavailable")]

    target = tmp_path / "blocked.json"
    code, out, err = _cli([*_reference_argv(reference), "--json", str(target)], capsys)
    assert code == _STOP, "\n".join(out + err)
    assert out[1].startswith(f"verdict: {_BLOCKED}"), "\n".join(out)
    assert out[3:5] == ["bridge: unavailable", "references: none admitted"], "\n".join(out)
    payload = json.loads(target.read_text(encoding="ascii"))
    assert (payload["bridge"], payload["references"]) == ("unavailable", "none admitted")

    qualify.write_qualification_report(
        result,
        qualify.read_run_record(run_record),
        (reference.python_tables, result_07_02),
        paths=write_paths,
        references=str(reference.references),
    )
    lines = _section(write_paths.report_file).splitlines()
    assert "- Bridge to the 2016 log counts and listing cells: unavailable" in lines
    assert "- References: none admitted" in lines
    position = lines.index("### Historical bridge")
    assert lines[position + 1 : position + 3] == [
        "",
        "Unavailable: no capture program log and listing were admitted.",
    ]


def test_coverage_map_entry_14_compares_parameter_and_aliased(
    reference: ReferenceFixture, monkeypatch: pytest.MonkeyPatch
) -> None:
    """Entry #14 keeps its report ID, key and 40 value cells, and its Fields compared also names
    the raw SAS ``Parameter`` against the Python ``PARAMETER`` and the established SAS aliasing
    against ``ALIASED``, the discrete fields compared exactly beside the values."""
    entry = qualify.COVERAGE_MAP[13]
    assert entry.number == 14
    assert entry.report_id == (
        "parameter_estimates: full-precision GLM values (ESTIMATE STDERR TVALUE PROBT)"
    )
    assert (entry.sas_fields, entry.fields, entry.key) == (
        ("Estimate", "StdErr", "tValue", "Probt"),
        ("ESTIMATE", "STDERR", "TVALUE", "PROBT"),
        ("PARAMCD", "ATPTN", "EFFECT", "LEVEL"),
    )
    assert qualify._fields_compared(entry) == (
        "Estimate StdErr tValue Probt against ESTIMATE STDERR TVALUE PROBT; raw Parameter (native "
        "text, trailing blanks removed) against PARAMETER; the established SAS aliasing "
        "(glm_replica_estimates, glm_invxpx) against ALIASED"
    )
    assert not [other.number for other in qualify.COVERAGE_MAP[:13] if other.discrete_fields]

    reference.install_seam(monkeypatch)
    quantity = _run(reference).quantities[13]
    assert quantity.quantity_id == "parameter_estimates.values"
    assert (quantity.evaluated, quantity.expected, quantity.matched) == (True, 40, 40)


def test_production_python_frames_pass_the_shape_check_and_exact_pass(
    reference: ReferenceFixture, monkeypatch: pytest.MonkeyPatch
) -> None:
    """The frames the production run gives in memory (``qualify.run_python``), with the dtypes it
    emits (an int64 ``n``, float64 numerics, text codes, a boolean ``ALIASED``), have no column
    refused against ``schemas.EXPORTS``, and they and the nominal fixture's frames, which the
    fixture is built from, both give EXACT PASS against it."""
    reference.install_seam(monkeypatch)
    outcome, program_result = qualify.run_python()
    assert isinstance(outcome, Mapping) and program_result is not None, outcome
    assert set(outcome) == set(_PYTHON_TABLES)
    assert outcome["css_stats"]["n"].dtype == np.dtype("int64")
    assert outcome["parameter_estimates"]["ALIASED"].dtype == np.dtype("bool")
    for name, frame in outcome.items():
        assert qualify._python_refusals(name, frame) == {}, name

    for python_tables in (outcome, None):
        result = _run(reference, python_tables=python_tables)
        _assert_outcome(result, _EXACT, _PASS, row="13")
        assert all(q.evaluated and q.matched == q.expected for q in result.quantities)


def test_unestablished_aliasing_withholds_only_that_stratum_aliased_flags(
    reference: ReferenceFixture,
    monkeypatch: pytest.MonkeyPatch,
    capsys: pytest.CaptureFixture[str],
    write_paths: RepoPaths,
    result_07_02: ProgramResult,
) -> None:
    """SYSBP/816's replica BASE estimate 1 ULP from the captured fit, in its native, CSV and HEX16
    files, resealed, leaves that stratum's aliasing unestablished: BLOCKED under row 5, exit 2,
    with the reason naming the stratum and the missing evidence (AAP 0.6.1). That evidence bears
    only on SYSBP/816's ``ALIASED`` comparison, so every other comparison still runs beside it
    (AAP 0.6.4): with Python's ``TRTPN 0`` flag cleared in both strata, DIABP/815's established
    aliasing gives a row-8 reason, SYSBP/816's flags are not compared and a warning says why, and
    the references, their bridge and the report say what was admitted."""
    reference.install_seam(monkeypatch)
    paramcd, atptn = qualify.STRATA[1]
    label = _stratum_label(paramcd, atptn)
    row = _sas_row(
        reference, "glm_replica_estimates", PARAMCD=paramcd, ATPTN=atptn, Parameter="BASE"
    )
    frame = reference.native(reference.row("final", "glm_replica_estimates", "sas7bdat")).frame
    moved = _moved(float(frame["Estimate"].iat[row]), 1)
    _set_sas_values(reference, "glm_replica_estimates", {(row, "Estimate"): moved})
    unestablished = (
        f"aliasing unestablished for {label}: the replica fit does not reproduce the captured "
        "ParameterEstimates by bits (missing evidence: glm_replica_estimates)"
    )
    report_id = qualify.COVERAGE_MAP[13].report_id
    withheld = (
        f"{report_id}: {label}: ALIASED: 5 flags not compared: the stratum's SAS aliasing is "
        "unestablished"
    )

    code, out, err = _cli(_reference_argv(reference), capsys)
    assert code == _STOP, "\n".join(out + err)
    assert out[1:5] == [
        f"verdict: {_BLOCKED} [SAS {_SYSVLONG}; SAS/STAT {_SAS_STAT}]",
        "residue_threshold_ulps: 4",
        "bridge: match",
        f"references: {reference.references}",
    ], "\n".join(out)
    assert int(next(line for line in out if line.startswith("matched_cells: ")).split()[1]) > 0
    assert f"reason: blocked: {unestablished}" in out and f"reason: warning: {withheld}" in out

    estimates = reference.python_tables["parameter_estimates"]
    cleared = (estimates["PARAMETER"] == "TRTPN 0").to_numpy(dtype=bool)
    assert int(cleared.sum()) == 2 and estimates.loc[cleared, "ALIASED"].astype(bool).all()
    estimates.loc[cleared, "ALIASED"] = False
    run_record = reference.run_record("capture")

    result = _run(reference, run_record=run_record)
    _assert_outcome(result, _BLOCKED, _STOP, row="5", phrase=unestablished)
    found = [(reason.row, reason.text) for reason in result.reasons if reason.row is not None]
    differs = (
        f"{report_id}: {_stratum_label(*qualify.STRATA[0])}: ALIASED: 1 cell: ALIASED differs "
        "from the established SAS aliasing"
    )
    assert sorted(found) == [("5", unestablished), ("8", differs)], found
    assert [reason.text for reason in result.reasons if reason.kind == "warning"] == [withheld]
    assert all(
        quantity.evaluated and quantity.matched == quantity.expected > 0
        for quantity in result.quantities
    ), result.quantities
    assert [stratum for stratum, _reason in result.unestablished_aliasing] == [label]
    assert result.references_admitted and not result.admitted
    assert result.references_label == str(reference.references)
    assert result.bridge is not None and result.bridge.status == "match"
    assert result.loader_csvs is not None

    qualify.write_qualification_report(
        result,
        qualify.read_run_record(run_record),
        (reference.python_tables, result_07_02),
        paths=write_paths,
        references=str(reference.references),
    )
    section = _section(write_paths.report_file)
    lines = section.splitlines()
    assert "- References: the --references directory (outside the checkout)" in lines
    assert "- Bridge to the 2016 log counts and listing cells: match" in lines
    assert (
        f"The SAS aliasing of {label} is unestablished, so ALIASED was not compared there and the "
        "verdict is BLOCKED (row 5)."
    ) in section


def _invxpx_unbound(fixture: ReferenceFixture, context: _Context) -> None:
    """Every ``glm_invxpx`` file removed with its index rows and manifest entries, resealed."""
    _unbound_files("glm_invxpx")(fixture, context)


def _sysbp_invxpx_label_removed(fixture: ReferenceFixture, _context: _Context) -> None:
    """SYSBP/816's ``BASE`` row of ``glm_invxpx`` with its ``Parameter`` label removed, alike in
    its native, CSV and HEX16 files, resealed: that stratum's matrix rows no longer name its
    parameters, while DIABP/815's still do."""
    paramcd, atptn = qualify.STRATA[1]
    row = _sas_row(fixture, "glm_invxpx", PARAMCD=paramcd, ATPTN=atptn, Parameter="BASE")
    _set_sas_values(fixture, "glm_invxpx", {(row, "Parameter"): ""})


def _final_file_byte(table: str, file_format: str) -> Callable[[ReferenceFixture, _Context], None]:
    """One byte of the final ``table``'s ``file_format`` file changed after the reseal: that file
    alone no longer matches its manifest entry."""

    def mutate(fixture: ReferenceFixture, _context: _Context) -> None:
        path = fixture.path(fixture.row("final", table, file_format))
        data = bytearray(path.read_bytes())
        position = len(data.rstrip(b"\r\n")) - 1
        data[position] = ord("1") if data[position] != ord("1") else ord("2")
        path.write_bytes(bytes(data))

    return mutate


@pytest.mark.parametrize(
    ("mutate", "row", "withheld", "problem"),
    [
        pytest.param(
            _invxpx_unbound,
            "5",
            (0, 1),
            "missing evidence: glm_invxpx, not admitted",
            id="invxpx_unbound",
        ),
        pytest.param(
            _sysbp_invxpx_label_removed,
            "4",
            (1,),
            "glm_invxpx (SYSBP/816): a Parameter label names no parameter (missing evidence: "
            "glm_invxpx)",
            id="sysbp_invxpx_label_removed",
        ),
        *(
            pytest.param(
                _final_file_byte("glm_replica_estimates", file_format),
                "3",
                (0, 1),
                "missing evidence: glm_replica_estimates, not admitted",
                id=f"replica_{file_format}_digest",
            )
            # The HEX16 file leaves the table unbuilt; the CSV leaves it built from its HEX16 and
            # native files, yet not admitted, so it establishes no aliasing either.
            for file_format in ("hex16", "csv")
        ),
    ],
)
def test_aliasing_evidence_not_admitted_withholds_only_those_strata_aliased_flags(
    mutate: Callable[[ReferenceFixture, _Context], None],
    row: str,
    withheld: tuple[int, ...],
    problem: str,
    reference: ReferenceFixture,
    monkeypatch: pytest.MonkeyPatch,
    capsys: pytest.CaptureFixture[str],
    tolerances: compare.Tolerances,
    listing_tables: Mapping[str, tuple[sas_reference.ListingTable, ...]],
) -> None:
    """Evidence only the SAS aliasing reads, the final ``glm_replica_estimates`` and
    ``glm_invxpx``, that is not admitted (unbound, refused by its digest, or one stratum's matrix
    rows unbound) gives BLOCKED with exit 2, decided by the first row its reasons match. Only the
    ``ALIASED`` comparison depends on it (AAP 0.6.4): every quantity is still compared, and with
    Python's ``TRTPN 0`` flag cleared in both strata each stratum whose aliasing stands gives its
    row-8 reason, while each other stratum's flags are not compared, a warning says why and its
    row-5 reason names the stratum and the missing evidence (AAP 0.6.1). The references, their
    bridge and the report's opening say what was admitted."""
    reference.install_seam(monkeypatch)
    mutate(reference, _Context(tolerances, listing_tables))
    labels = [_stratum_label(*stratum) for stratum in qualify.STRATA]
    unestablished = [labels[position] for position in withheld]
    compared = [label for label in labels if label not in unestablished]
    report_id = qualify.COVERAGE_MAP[13].report_id

    code, out, err = _cli(_reference_argv(reference), capsys)
    assert code == _STOP, "\n".join(out + err)
    assert out[1:5] == [
        f"verdict: {_BLOCKED} [SAS {_SYSVLONG}; SAS/STAT {_SAS_STAT}]",
        "residue_threshold_ulps: 4",
        "bridge: match",
        f"references: {reference.references}",
    ], "\n".join(out)
    assert int(next(line for line in out if line.startswith("matched_cells: ")).split()[1]) > 0

    estimates = reference.python_tables["parameter_estimates"]
    cleared = (estimates["PARAMETER"] == "TRTPN 0").to_numpy(dtype=bool)
    assert int(cleared.sum()) == 2 and estimates.loc[cleared, "ALIASED"].astype(bool).all()
    estimates.loc[cleared, "ALIASED"] = False
    result = _run(reference)

    _assert_outcome(result, _BLOCKED, _STOP, row=row)
    assert [(label, reason.row, reason.text) for label, reason in result.unestablished_aliasing] == [
        (label, "5", f"aliasing unestablished for {label}: {problem}") for label in unestablished
    ]
    assert result.aliasing_evidence_reasons, result.reasons
    assert result.references_admitted and not result.admitted
    assert all(
        quantity.evaluated and quantity.matched == quantity.expected > 0
        for quantity in result.quantities
    ), result.quantities
    admission = {"0", "1", "2", "3", "4", "5"}
    differs = "ALIASED: 1 cell: ALIASED differs from the established SAS aliasing"
    assert sorted(
        (reason.row, reason.text)
        for reason in result.reasons
        if reason.row is not None and reason.row not in admission
    ) == [("8", f"{report_id}: {label}: {differs}") for label in compared]
    warnings = [reason.text for reason in result.reasons if reason.kind == "warning"]
    for label in labels:
        withheld_warning = (
            f"{report_id}: {label}: ALIASED: 5 flags not compared: the stratum's SAS aliasing is "
            "unestablished"
        )
        assert (withheld_warning in warnings) == (label in unestablished), warnings
    assert result.references_label == str(reference.references)
    assert result.bridge is not None and result.bridge.status == "match"
    assert result.loader_csvs is not None
    coverage = next(item for item in result.criteria if item.name.startswith("The 14-entry"))
    assert coverage.detail == "14 of 14 entries evaluated"
    opening = qualify._introduction(result)
    assert (
        "In this run the SAS evidence was admitted, apart from aliasing evidence the findings "
        "below name, and 14 of 14 in-scope quantities were compared keyed"
    ) in opening
    assert (
        f"The SAS aliasing of {', '.join(unestablished)} is unestablished, so ALIASED was not "
        f"compared there and the verdict is BLOCKED (row {row})."
    ) in opening


def test_digest_mismatch_outside_aliasing_evidence_stops_every_comparison(
    reference: ReferenceFixture,
    monkeypatch: pytest.MonkeyPatch,
    tolerances: compare.Tolerances,
    listing_tables: Mapping[str, tuple[sas_reference.ListingTable, ...]],
) -> None:
    """The control of the case above: the same one-byte change to the ``css_stats`` HEX16 file,
    evidence the comparisons read, leaves the references not admitted (row 3), so none of the 14
    quantities is evaluated and neither the references nor their bridge stand (AAP 0.6.4)."""
    reference.install_seam(monkeypatch)
    _final_file_byte("css_stats", "hex16")(reference, _Context(tolerances, listing_tables))

    result = _run(reference)

    _assert_outcome(result, _BLOCKED, _STOP, row="3", phrase="SHA-256 or size differs")
    assert [
        (quantity.evaluated, quantity.not_evaluated_reason) for quantity in result.quantities
    ] == [(False, "the references were not admitted")] * len(qualify.COVERAGE_MAP)
    assert not result.aliasing_evidence_reasons and not result.unestablished_aliasing
    assert not result.references_admitted
    assert result.references_label == "none admitted" and result.bridge is None


@pytest.mark.parametrize(
    ("mutate", "expected"),
    [
        pytest.param(
            _repeat_first_row("css_anadata", AVISITN=777.0),
            {("css_anadata.categorical", 1, "logic", 1), ("css_anadata.counts", 1, "logic", 1)},
            id="extra_record",
        ),
        pytest.param(
            _drop_first_row("css_anadata"),
            {("css_anadata.categorical", 1, "logic", 1), ("css_anadata.counts", 1, "logic", 1)},
            id="missing_record",
        ),
        pytest.param(
            _repeat_first_row("css_anadata"),
            {("css_anadata.categorical", 1, "logic", 1), ("css_anadata.counts", 1, "logic", 1)},
            id="duplicated_record",
        ),
        pytest.param(
            _drop_first_row("parameter_estimates"),
            {("parameter_estimates.values", 5, "logic", 1)},
            id="missing_estimate",
        ),
        pytest.param(
            _repeat_first_row("css_stats"),
            {("css_stats.rows", 3, "none", 1)},
            id="duplicated_summary_row",
        ),
    ],
)
def test_key_coverage_differences_are_walked(
    mutate: Callable[[ReferenceFixture, _Context], None],
    expected: set[tuple[str, int, str, int]],
    reference: ReferenceFixture,
    monkeypatch: pytest.MonkeyPatch,
    tolerances: compare.Tolerances,
    listing_tables: Mapping[str, tuple[sas_reference.ListingTable, ...]],
) -> None:
    """A missing, extra or duplicated Python key of a pinned stratum (row 7) is walked as a
    difference of the quantity that compares its table's key set: its findings name the quantity,
    the stratum, the first stage whose inputs differ and the cell count, and never a key."""
    reference.install_seam(monkeypatch)
    mutate(reference, _Context(tolerances, listing_tables))
    admission = qualify.admit_references(reference.references, external_evidence=reference.external)
    assert admission.admitted and admission.evidence is not None, admission.reasons

    findings = qualify.walk_6b(admission.evidence, reference.python_tables)

    label = _stratum_label(*qualify.STRATA[0])
    walked = {
        (finding.quantity_id, finding.stage, finding.outcome, finding.cells)
        for finding in findings
        if f"{finding.paramcd}/{finding.atptn}" == label
    }
    assert walked == expected and len(findings) == len(expected), findings
    text = json.dumps([finding.as_row() for finding in findings])
    assert not any(value in text for value in _subject_values(reference))


def _python_table_without_rows(table: str) -> Callable[[ReferenceFixture, _Context], None]:
    """Keep a Python table's columns and dtypes and drop every row."""

    def mutate(fixture: ReferenceFixture, _context: _Context) -> None:
        fixture.python_tables[table] = fixture.python_tables[table].iloc[0:0].copy()

    return mutate


@pytest.mark.parametrize(
    "emptied",
    [
        pytest.param(_python_table_without_rows, id="no_rows"),
        pytest.param(_drop_python_table, id="absent"),
    ],
)
@pytest.mark.parametrize(
    ("table", "expected"),
    [
        pytest.param(
            "css_anadata",
            {("css_anadata.categorical", 1, "logic", 1774), ("css_anadata.counts", 1, "logic", 30)},
            id="css_anadata",
        ),
        pytest.param("css_stats", {("css_stats.rows", 3, "none", 30)}, id="css_stats"),
        pytest.param(
            "parameter_estimates",
            {("parameter_estimates.values", 5, "logic", 5)},
            id="parameter_estimates",
        ),
    ],
)
def test_python_tables_without_rows_are_walked(
    table: str,
    expected: set[tuple[str, int, str, int]],
    emptied: Callable[[str], Callable[[ReferenceFixture, _Context], None]],
    reference: ReferenceFixture,
    monkeypatch: pytest.MonkeyPatch,
    tolerances: compare.Tolerances,
    listing_tables: Mapping[str, tuple[sas_reference.ListingTable, ...]],
) -> None:
    """A Python table without rows, or absent from the outcome, leaves every pinned key of each
    stratum missing (row 7). The walk finishes for each of them (AAP 0.6.5): every stratum gets
    one finding per quantity that compares the table's key set, with the stage and outcome it
    reaches and a cell for each pinned key, alike for both, and a frame without rows never
    raises."""
    reference.install_seam(monkeypatch)
    emptied(table)(reference, _Context(tolerances, listing_tables))
    admission = qualify.admit_references(reference.references, external_evidence=reference.external)
    assert admission.admitted and admission.evidence is not None, admission.reasons

    findings = qualify.walk_6b(admission.evidence, reference.python_tables)

    for stratum in qualify.STRATA:
        label = _stratum_label(*stratum)
        walked = {
            (finding.quantity_id, finding.stage, finding.outcome, finding.cells)
            for finding in findings
            if f"{finding.paramcd}/{finding.atptn}" == label
        }
        assert walked == expected, (label, findings)
    assert len(findings) == len(qualify.STRATA) * len(expected), findings


@pytest.mark.parametrize(
    ("mutate", "expected", "record"),
    [
        pytest.param(
            _merge_defect, {(7, "logic", 1)}, ("recompute_6a", 7, False), id="python_merge_defect"
        ),
        pytest.param(
            _carried_drift, {(6, "residue", 1)}, ("walk_6b", 6, True), id="carried_probt_drift"
        ),
        pytest.param(_misplaced_pval, {(7, "logic", 1)}, None, id="pval_off_the_merged_rows"),
    ],
)
def test_triage_holds_merged_pvalues_to_both_relations(
    mutate: Callable[[ReferenceFixture, _Context], None],
    expected: set[tuple[int, str, int]],
    record: tuple[str, int, bool] | None,
    reference: ReferenceFixture,
    monkeypatch: pytest.MonkeyPatch,
    tolerances: compare.Tolerances,
    listing_tables: Mapping[str, tuple[sas_reference.ListingTable, ...]],
) -> None:
    """Generated triage holds every merged row to both merge relations, SAS ``pval`` against its
    Probt and Python's merged ``pval`` against its PROBT: a relation that holds on one side only,
    at an endpoint row or off it, is stage-7 logic and never residue, and a difference the merge
    carries from PROBT, with both relations holding, is placed at stage 6 and not in the merge."""
    reference.install_seam(monkeypatch)
    mutate(reference, _Context(tolerances, listing_tables))
    admission = qualify.admit_references(reference.references, external_evidence=reference.external)
    assert admission.admitted and admission.evidence is not None, admission.reasons

    records, located = qualify.recompute_6a(admission.evidence, reference.python_tables)
    walked = qualify.walk_6b(admission.evidence, reference.python_tables)

    label = _stratum_label(*qualify.STRATA[0])
    findings = {
        (finding.stage, finding.outcome, finding.cells)
        for finding in (*located, *walked)
        if finding.quantity_id == "css_stats.pval" and f"{finding.paramcd}/{finding.atptn}" == label
    }
    assert findings == expected, (located, walked)
    claimed = [
        (item["method"], item["stage"], item["stage_inputs_bit_identical"])
        for item in records
        if item["quantity_id"] == "css_stats.pval"
    ]
    assert claimed == ([] if record is None else [record]), records


_SYNTHETIC_SECRET = "synthetic-secret-value"
_FIX_COMMIT = "f" * 40
_PROTECTED_TEXT = "holds a secret or a subject value in its cause or detail (text not shown)"
_FIX_ID_TEXT = "has a fix_commit that is neither empty nor a git object ID"
_RESIDUE_TEXT = "is residue without a maximum ULP distance of at most 4"


def _typed_finding(row: Mapping[str, str]) -> qualify.TriageFinding:
    """The :class:`qualify.TriageFinding` of one ``triage_findings.csv`` row, counts as integers."""
    return qualify.TriageFinding(
        **{
            **row,
            "stage": int(row["stage"]),
            "attempts": int(row["attempts"]),
            "cells": int(row["cells"]),
            "ulp_max": int(row["ulp_max"]) if row["ulp_max"] else None,
        }
    )


@pytest.mark.parametrize(
    ("edit", "problem"),
    [
        pytest.param({"fix_commit": "fix-1"}, _FIX_ID_TEXT, id="unknown_fix_id"),
        pytest.param({"fix_commit": _FIX_COMMIT.upper()}, _FIX_ID_TEXT, id="fix_id_upper_case"),
        pytest.param(
            {"fix_commit": _FIX_COMMIT, "attempts": "0"},
            "has a fix_commit but records no fix attempt",
            id="fix_id_without_attempt",
        ),
        pytest.param(
            {"attempts": "4"},
            "records more fix attempts than the cap of 3 per quantity class",
            id="attempts_over_cap",
        ),
        pytest.param({"attempts": "9" * 25}, "is malformed", id="attempts_unbounded"),
        pytest.param({"cells": "0"}, "counts no differing cell", id="zero_cells"),
        pytest.param(
            {"outcome": "residue", "ulp_max": "5"}, _RESIDUE_TEXT, id="residue_over_threshold"
        ),
        pytest.param({"outcome": "residue", "ulp_max": ""}, _RESIDUE_TEXT, id="residue_without_ulp"),
        pytest.param(
            {"cause": "the stage-4 inputs differ for {subject}"},
            _PROTECTED_TEXT,
            id="subject_value_in_cause",
        ),
        pytest.param({"detail": "1 cell; {subject}"}, _PROTECTED_TEXT, id="subject_value_in_detail"),
        pytest.param({"cause": "seen with {secret}"}, _PROTECTED_TEXT, id="secret_in_cause"),
        pytest.param({"fix_commit": _FIX_COMMIT, "attempts": "3"}, None, id="fix_within_cap"),
        pytest.param({"outcome": "residue", "ulp_max": "4"}, None, id="residue_at_threshold"),
    ],
)
def test_triage_findings_are_admitted_and_written_under_one_schema(
    edit: Mapping[str, str],
    problem: str | None,
    reference: ReferenceFixture,
    monkeypatch: pytest.MonkeyPatch,
    capsys: pytest.CaptureFixture[str],
    tmp_path: Path,
) -> None:
    """A ``triage_findings.csv`` row that breaks the AAP 0.6.5 schema, or whose cause or detail
    holds a secret or a subject value, is rejected under row 5 by its rule, never by its text, and
    is not admitted; ``write_triage_outputs`` refuses the same finding before it writes anything.
    A valid row is admitted, and the writer emits exactly the committed bytes."""
    monkeypatch.setenv("SODA_PASSWORD", _SYNTHETIC_SECRET)
    protected = {
        "subject": str(reference.python_tables["css_anadata"]["USUBJID"].iat[0]),
        "secret": _SYNTHETIC_SECRET,
    }
    row = reference.finding("css_stats.mean", _stratum_label(*qualify.STRATA[0]), 4, "logic")
    row.update({column: text.format(**protected) for column, text in edit.items()})
    reference.install_seam(monkeypatch)
    reference.add_triage_findings([row])
    finding = _typed_finding(row)
    target = tmp_path / "triage"
    target.mkdir()

    admission = qualify.admit_references(reference.references, external_evidence=reference.external)
    assert admission.evidence is not None, admission.reasons
    triage = [
        (reason.row, reason.text)
        for reason in admission.reasons
        if reason.text.startswith("triage_findings.csv:")
    ]
    subject_values = admission.evidence.subject_values
    assert protected["subject"] in subject_values
    if problem is None:
        assert admission.admitted and triage == [], admission.reasons
        assert admission.evidence.findings == (finding,)
        _, written = qualify.write_triage_outputs(
            target, [], [finding], subject_values=subject_values
        )
        assert written.read_bytes() == (reference.references / _FINDINGS_NAME).read_bytes()
        return
    assert triage == [("5", f"triage_findings.csv: data row 1 {problem}")]
    assert admission.evidence.findings == ()
    with pytest.raises(ValueError, match=re.escape(f"data row 1 {problem}")) as refused:
        qualify.write_triage_outputs(target, [], [finding], subject_values=subject_values)
    assert list(target.iterdir()) == []
    code, out, err = _cli(_reference_argv(reference), capsys)
    assert code == 2, "\n".join(out + err)
    assert any(line.startswith("verdict: BLOCKED") for line in out), "\n".join(out)
    assert f"reason: blocked: triage_findings.csv: data row 1 {problem}" in out, "\n".join(out)
    shown = [str(refused.value), *(reason.text for reason in admission.reasons), *out, *err]
    assert not any(value in text for text in shown for value in protected.values())


#: A non-ASCII subject identifier and ``SODA_USER`` stand-in for the triage text checks: the JSON
#: ASCII escape is the one form of either an ASCII ``triage_findings.csv`` can hold.
_TRIAGE_SUBJECT = "01-701-\u00c41015"
_TRIAGE_USER = "synthetic-\u00e9-q22"


@pytest.mark.parametrize(
    ("cause", "user", "parsed", "written"),
    [
        pytest.param(
            f"the stage-4 inputs differ for {json.dumps(_TRIAGE_SUBJECT)[1:-1]}",
            None,
            f"data row 1 {_PROTECTED_TEXT}",
            f"data row 1 {_PROTECTED_TEXT}",
            id="subject_json_escape",
        ),
        pytest.param(
            f"seen in a log of {json.dumps(_TRIAGE_USER)[1:-1]}",
            _TRIAGE_USER,
            f"data row 1 {_PROTECTED_TEXT}",
            f"data row 1 {_PROTECTED_TEXT}",
            id="secret_json_escape",
        ),
        pytest.param(
            "the stage-4 inputs differ for "
            f"{_TRIAGE_SUBJECT.encode('utf-8').decode('latin-1')}",
            None,
            "holds a byte outside ASCII",
            "a field holds a character outside ASCII",
            id="subject_utf8_in_a_latin1_view",
        ),
        pytest.param(
            "the sums differ, seen by sum",
            "sum",
            f"data row 1 {_PROTECTED_TEXT}",
            f"data row 1 {_PROTECTED_TEXT}",
            id="short_secret_whole",
        ),
        pytest.param("the sums differ", "sum", None, None, id="short_secret_inside_a_word"),
    ],
)
def test_a_triage_cause_is_checked_in_every_byte_form(
    cause: str,
    user: str | None,
    parsed: str | None,
    written: str | None,
    reference: ReferenceFixture,
    monkeypatch: pytest.MonkeyPatch,
    tmp_path: Path,
) -> None:
    """``_parse_findings`` and ``write_triage_outputs`` check a finding's cause by the one output
    check (:func:`qualify.holds_protected_value`): a subject value or a secret value in its JSON
    ASCII escape is refused under the protected-text rule, the Latin-1 view of a subject value's
    UTF-8 bytes never passes the ASCII rule, and a secret value counts where it stands whole but
    not inside an ordinary word. A refusal shows no text and the writer creates no file before it
    (AAP 0.5.8, 0.6.5)."""
    if user is not None:
        monkeypatch.setenv("SODA_USER", user)
    row = reference.finding("css_stats.mean", _stratum_label(*qualify.STRATA[0]), 4, "logic")
    row["cause"] = cause
    columns = qualify.TRIAGE_FINDINGS_COLUMNS
    buffer = io.StringIO()
    csv.writer(buffer, lineterminator="\n").writerows([columns, [row[c] for c in columns]])
    data = buffer.getvalue().encode("latin-1")
    finding = _typed_finding(row)
    target = tmp_path / "triage"
    target.mkdir()

    findings, problems = qualify._parse_findings(
        data, protected=qualify.ProtectedValues.of(qualify._secret_values(), {_TRIAGE_SUBJECT})
    )

    assert problems == (() if parsed is None else (parsed,))
    assert findings == (() if parsed is not None else (finding,))
    if written is None:
        assert qualify.write_triage_outputs(
            target, [], [finding], subject_values={_TRIAGE_SUBJECT}
        ) == (target / _EVIDENCE_NAME, target / _FINDINGS_NAME)
        return
    with pytest.raises(ValueError) as refused:
        qualify.write_triage_outputs(target, [], [finding], subject_values={_TRIAGE_SUBJECT})
    assert str(refused.value) == f"the triage findings are invalid: {written}"
    assert list(target.iterdir()) == []


_PLANTED = b"planted by another writer\n"
_PAIR_TEXT = "recomputation_evidence.json and triage_findings.csv are written together or not at all"
#: The ``triage_findings.csv`` columns as AAP 0.6.5 lists them, spelled out apart from qualify.
_TRIAGE_COLUMNS = (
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


def _plant_file(name: str) -> Callable[[Path, pytest.MonkeyPatch], None]:
    """Another writer's file ``name`` stands in the triage directory before the call."""

    def plant(directory: Path, _monkeypatch: pytest.MonkeyPatch) -> None:
        (directory / name).write_bytes(_PLANTED)

    return plant


def _plant_findings_link(directory: Path, _monkeypatch: pytest.MonkeyPatch) -> None:
    """``triage_findings.csv`` is a link to a file beside the triage directory."""
    elsewhere = directory.parent / "elsewhere.csv"
    elsewhere.write_bytes(_PLANTED)
    (directory / _FINDINGS_NAME).symlink_to(elsewhere)


def _findings_appear_after_vetting(directory: Path, monkeypatch: pytest.MonkeyPatch) -> None:
    """Another writer creates ``triage_findings.csv`` once the JSON is written, after both names
    passed the vetting, so the second exclusive create itself is refused."""
    write = qualify._write_new_file

    def write_then_plant(descriptor: int, data: bytes) -> None:
        write(descriptor, data)
        if not (directory / _FINDINGS_NAME).exists():
            (directory / _FINDINGS_NAME).write_bytes(_PLANTED)

    monkeypatch.setattr(qualify, "_write_new_file", write_then_plant)


def _evidence_swapped_then_findings_appear(
    directory: Path, monkeypatch: pytest.MonkeyPatch
) -> None:
    """Another writer renames its own file over the JSON just written, then creates
    ``triage_findings.csv``: the name no longer holds the file the call created, so it is kept."""
    write = qualify._write_new_file

    def write_then_swap(descriptor: int, data: bytes) -> None:
        write(descriptor, data)
        if not (directory / _FINDINGS_NAME).exists():
            (directory / "swap.tmp").write_bytes(_PLANTED)
            os.replace(directory / "swap.tmp", directory / _EVIDENCE_NAME)
            (directory / _FINDINGS_NAME).write_bytes(_PLANTED)

    monkeypatch.setattr(qualify, "_write_new_file", write_then_swap)


def _findings_write_fails(directory: Path, monkeypatch: pytest.MonkeyPatch) -> None:
    """The disk fills part of the way through ``triage_findings.csv``, after the JSON is written."""
    write = qualify._write_new_file
    calls: list[bytes] = []

    def write_or_fill(descriptor: int, data: bytes) -> None:
        calls.append(data)
        if len(calls) < 2:
            write(descriptor, data)
            return
        os.write(descriptor, data[:8])
        os.close(descriptor)
        raise OSError(errno.ENOSPC, os.strerror(errno.ENOSPC))

    monkeypatch.setattr(qualify, "_write_new_file", write_or_fill)


@pytest.mark.parametrize(
    ("obstruct", "error", "failing", "reason", "outcome", "left"),
    [
        pytest.param(None, None, "", "", "", (), id="nominal"),
        pytest.param(
            _plant_file(_FINDINGS_NAME),
            qualify.OutputPathError,
            _FINDINGS_NAME,
            "the file exists and is never replaced",
            "none was written",
            (_FINDINGS_NAME,),
            id="findings_exist",
        ),
        pytest.param(
            _plant_file(_EVIDENCE_NAME),
            qualify.OutputPathError,
            _EVIDENCE_NAME,
            "the file exists and is never replaced",
            "none was written",
            (_EVIDENCE_NAME,),
            id="evidence_exists",
        ),
        pytest.param(
            _plant_findings_link,
            qualify.OutputPathError,
            _FINDINGS_NAME,
            "the name is a link",
            "none was written",
            (_FINDINGS_NAME,),
            id="findings_link",
        ),
        pytest.param(
            _findings_appear_after_vetting,
            qualify.OutputPathError,
            _FINDINGS_NAME,
            "the file exists and is never replaced",
            "none was left",
            (_FINDINGS_NAME,),
            id="findings_appear_after_vetting",
        ),
        pytest.param(
            _evidence_swapped_then_findings_appear,
            qualify.OutputPathError,
            _FINDINGS_NAME,
            "the file exists and is never replaced",
            f"{_EVIDENCE_NAME} could not be removed",
            (_EVIDENCE_NAME, _FINDINGS_NAME),
            id="evidence_swapped_is_kept",
        ),
        pytest.param(
            _findings_write_fails,
            OSError,
            _FINDINGS_NAME,
            os.strerror(errno.ENOSPC),
            "none was left",
            (),
            id="findings_write_fails",
        ),
    ],
)
def test_triage_outputs_are_written_as_a_pair_or_not_at_all(
    obstruct: Callable[[Path, pytest.MonkeyPatch], None] | None,
    error: type[Exception] | None,
    failing: str,
    reason: str,
    outcome: str,
    left: tuple[str, ...],
    reference: ReferenceFixture,
    monkeypatch: pytest.MonkeyPatch,
    tmp_path: Path,
) -> None:
    """``write_triage_outputs`` leaves both outputs or neither (AAP 0.4.3, 0.6.5): a refused name,
    vetted before either file is created, or a create or write that still fails, raises the same
    kind of error naming both outputs; the file the call created is removed again, another
    writer's entry is left as it was, and a retry once the obstacle is gone writes both. A nominal
    call writes both with exactly the bytes the evidence and findings contracts describe."""
    record = _record("css_stats.mean", "mean", _stats_key(reference), 3)
    row = reference.finding("css_stats.mean", _stratum_label(*qualify.STRATA[0]), 4, "logic")
    lines = (_TRIAGE_COLUMNS, tuple(row[column] for column in _TRIAGE_COLUMNS))
    expected = {
        _EVIDENCE_NAME: f"{json.dumps([record], indent=2, sort_keys=True)}\n".encode("ascii"),
        _FINDINGS_NAME: "".join(f"{','.join(line)}\n" for line in lines).encode("ascii"),
    }
    target = tmp_path / "pair" / "triage"
    target.mkdir(parents=True)
    write = qualify._write_new_file
    if obstruct is not None:
        assert error is not None
        obstruct(target, monkeypatch)
        pattern = f"{re.escape(reason)}.*; {re.escape(_PAIR_TEXT)}, and {re.escape(outcome)}$"
        with pytest.raises(error, match=pattern) as refused:
            qualify.write_triage_outputs(target, [record], [_typed_finding(row)])
        assert str(target / failing) in str(refused.value)
        assert sorted(path.name for path in target.iterdir()) == sorted(left)
        for name in left:
            assert (target / name).read_bytes() == _PLANTED
            (target / name).unlink()
        monkeypatch.setattr(qualify, "_write_new_file", write)
    written = qualify.write_triage_outputs(target, [record], [_typed_finding(row)])
    assert written == (target / _EVIDENCE_NAME, target / _FINDINGS_NAME)
    assert {path.name: path.read_bytes() for path in target.iterdir()} == expected


#: Synthetic ``SODA_USER`` and ``SODA_PASSWORD`` stand-ins for the record-key checks; the password
#: holds the two characters a JSON string escapes, so only its escaped form stands in the JSON.
_RECORD_KEY_USER = "synthetic-user-q15"
_RECORD_KEY_PASSWORD = 'synthetic"pass\\q15'
_JSON_PROTECTED_TEXT = (
    "the evidence records are invalid: their JSON holds a secret or a subject value (text not "
    "shown)"
)


@pytest.mark.parametrize(
    ("component", "text", "environment", "refusal"),
    [
        pytest.param("LEVEL", "54", {}, None, id="clean_key_is_written"),
        pytest.param(
            "LEVEL", "TRTPN {subject}", {}, _JSON_PROTECTED_TEXT, id="subject_value_in_level"
        ),
        pytest.param(
            "LEVEL",
            f"TRTPN {_TRIAGE_SUBJECT}",
            {},
            _JSON_PROTECTED_TEXT,
            id="subject_value_in_its_json_escape",
        ),
        pytest.param(
            "EFFECT",
            _SYNTHETIC_SECRET,
            {"SODA_PASSWORD": _SYNTHETIC_SECRET},
            _JSON_PROTECTED_TEXT,
            id="password_in_effect",
        ),
        pytest.param(
            "LEVEL",
            f"TRTPN {_RECORD_KEY_PASSWORD}",
            {"SODA_PASSWORD": _RECORD_KEY_PASSWORD},
            _JSON_PROTECTED_TEXT,
            id="password_in_its_json_escape",
        ),
        pytest.param(
            "LEVEL",
            f"seen by {_RECORD_KEY_USER}",
            {"SODA_USER": _RECORD_KEY_USER},
            _JSON_PROTECTED_TEXT,
            id="user_in_level",
        ),
        pytest.param(
            "PARAMCD",
            "{subject}",
            {},
            "an evidence record is invalid: its key names no pinned stratum",
            id="subject_value_as_paramcd",
        ),
    ],
)
def test_triage_outputs_refuse_protected_text_in_a_record_key(
    component: str,
    text: str,
    environment: Mapping[str, str],
    refusal: str | None,
    reference: ReferenceFixture,
    monkeypatch: pytest.MonkeyPatch,
    tmp_path: Path,
) -> None:
    """``write_triage_outputs`` holds the evidence JSON to the protected-value check the CSV gets
    and admission's subject scan applies to the committed file (AAP 0.5.8, 0.6.5): a record whose
    key carries a subject value or a ``SODA_USER`` or ``SODA_PASSWORD`` value, in any byte form,
    or names no pinned stratum, is refused by its rule before either output is created, so
    neither file exists afterwards and the message shows no protected text. The same record with
    a clean key is written."""
    for name, value in environment.items():
        monkeypatch.setenv(name, value)
    subject = str(reference.python_tables["css_anadata"]["USUBJID"].iat[0])
    paramcd, atptn = qualify.STRATA[0]
    key: dict[str, object] = {
        "PARAMCD": paramcd,
        "ATPTN": int(atptn),
        "EFFECT": "TRTPN",
        "LEVEL": "54",
    }
    key[component] = text.format(subject=subject)
    record = _record(
        "parameter_estimates.values", "ESTIMATE", {}, 2, method="walk_6b", stage=6, recomputed=False
    )
    record["key"] = key
    row = reference.finding("css_stats.mean", _stratum_label(paramcd, atptn), 4, "logic")
    target = tmp_path / "triage"
    target.mkdir()
    subjects = {subject, _TRIAGE_SUBJECT}

    if refusal is None:
        written = qualify.write_triage_outputs(
            target, [record], [_typed_finding(row)], subject_values=subjects
        )
        assert written == (target / _EVIDENCE_NAME, target / _FINDINGS_NAME)
        assert json.loads(written[0].read_bytes()) == [record]
        return
    with pytest.raises(ValueError) as refused:
        qualify.write_triage_outputs(
            target, [record], [_typed_finding(row)], subject_values=subjects
        )
    assert str(refused.value) == refusal
    assert list(target.iterdir()) == []
    protected = [subject, _TRIAGE_SUBJECT, *environment.values()]
    assert not [value for value in protected if value in str(refused.value)]


# --- Triage: the stage a seeded difference reaches (AAP 0.6.5) -----------------------------------


def test_stage_modules_name_the_six_remediation_modules(repo_paths: RepoPaths) -> None:
    """Each 6b stage names the modules a fix of it may touch, as AAP 0.6.5's stage table lists
    them: the six remediation modules of 0.9.1 and no other, the multi-module stages kept whole
    and both model stages on ``model.py``."""
    package = "python/wpct/wpct"
    expected = {
        1: (
            f"{package}/selection.py",
            f"{package}/programs/wpct_f_07_02.py",
            f"{package}/xpt_reader.py",
        ),
        2: (f"{package}/selection.py", f"{package}/sas_semantics.py"),
        3: (f"{package}/summary.py", f"{package}/sas_semantics.py"),
        4: (f"{package}/summary.py",),
        5: (f"{package}/model.py",),
        6: (f"{package}/model.py",),
        7: (f"{package}/programs/wpct_f_07_02.py",),
    }
    assert dict(qualify.STAGE_MODULES) == expected
    assert set(qualify.STAGE_MODULES) == set(qualify.STAGES)
    modules = {module for stage in expected.values() for module in stage}
    assert len(modules) == 6
    assert all((repo_paths.repo_root / module).is_file() for module in modules)


def _sas_row(fixture: ReferenceFixture, table: str, **values: object) -> int:
    """The position of the one row of the final run's SAS ``table`` whose columns have
    ``values``."""
    frame = fixture.native(fixture.row("final", table, "sas7bdat")).frame
    mask = np.ones(len(frame), dtype=bool)
    for column, value in values.items():
        mask &= (frame[column] == value).to_numpy(dtype=bool)
    hits = np.flatnonzero(mask)
    assert len(hits) == 1, f"{table}: {len(hits)} rows with {values}"
    return int(hits[0])


def _set_sas_values(
    fixture: ReferenceFixture, table: str, changes: Mapping[tuple[int, str], object]
) -> None:
    """Give the final run's SAS ``table`` new values at ``(row, column)`` alike in its native
    frame, its CSV and HEX16 files and a baseline HEX16 copy, then reseal: a SAS that computed
    those values, not a damaged file. A numeric cell given a SAS missing code as text (``"."``,
    ``".A"``) holds that missing value."""

    def mutate(native: _Native) -> None:
        for (row, column), value in changes.items():
            code = value if column in native.markers and isinstance(value, str) else None
            native.frame.loc[row, column] = math.nan if code is not None else value
            if column in native.markers:
                native.markers[column][row] = code

    fixture.set_native("final", table, mutate)
    native = fixture.native(fixture.row("final", table, "sas7bdat"))
    rewritten = _Table(
        qualify.REFERENCE_TABLES[table],
        tuple((column.name, column.type) for column in native.columns),
        native.frame,
        native.markers,
    )
    rows = [fixture.row("final", table, file_format) for file_format in ("csv", "hex16")]
    if fixture.has_row("baseline", table, "hex16", table=table):
        rows.append(fixture.row("baseline", table, "hex16"))
    for row in rows:
        data = rewritten.csv() if row["format"] == "csv" else rewritten.hex16()
        fixture.path(row).write_bytes(data)
    fixture.reseal()


def _first_stats_row(fixture: ReferenceFixture, field_name: str) -> int:
    """The first ``css_stats`` row of the first stratum whose ``field_name`` is finite and
    nonzero, so it can be moved by whole ULPs."""
    frame = fixture.python_tables["css_stats"]
    values = frame[field_name].to_numpy(dtype="float64")
    mask = _stratum_mask(frame, *qualify.STRATA[0]) & np.isfinite(values) & (values != 0)
    return int(np.flatnonzero(mask)[0])


def _moved_statistic(field_name: str) -> Callable[[ReferenceFixture, _Context], None]:
    """Move Python's ``field_name`` of one first-stratum ``css_stats`` row by 1 ULP; its operands
    and its SUM, CSS and USS stay SAS's."""

    def mutate(fixture: ReferenceFixture, _context: _Context) -> None:
        frame = fixture.python_tables["css_stats"]
        position = _first_stats_row(fixture, field_name)
        frame.loc[position, field_name] = _moved(float(frame[field_name].iat[position]), 1)

    return mutate


def _mean_in_sum(fixture: ReferenceFixture, _context: _Context) -> None:
    """SAS's SUM of one statistics row moved, and SAS's mean recomputed as that SUM / N: 6a
    reproduces SAS, and Python's SUM, which its operands still give, differs from SAS's."""
    stats = fixture.python_tables["css_stats"]
    position = _first_stats_row(fixture, "mean")
    key = {name: stats[name].iat[position] for name in ("PARAMCD", "ATPTN", "AVISITN", "TRTPN")}
    sums_row = _sas_row(fixture, "summary_sums", **key)
    sums = fixture.native(fixture.row("final", "summary_sums", "sas7bdat")).frame
    total = float(sums["sum"].iat[sums_row])
    n, mean = float(stats["n"].iat[position]), float(stats["mean"].iat[position])
    moved = next(
        _moved(total, steps)
        for steps in range(1, 64)
        if _bits(_moved(total, steps) / n) != _bits(mean)
    )
    _set_sas_values(fixture, "summary_sums", {(sums_row, "sum"): moved})
    stats_row = _sas_row(fixture, "css_stats", **key)
    _set_sas_values(fixture, "css_stats", {(stats_row, "mean"): moved / n})


def _median_split_group(fixture: ReferenceFixture, _context: _Context) -> None:
    """One non-missing CHG record of Python's statistics BY group given another AVISIT text, and
    that row's median moved 1 ULP: a derived-variable difference, which reaches the median's
    operands too, so the first stage whose inputs differ is stage 2, not stage 4."""
    stats = fixture.python_tables["css_stats"]
    anadata = fixture.python_tables["css_anadata"]
    position = _first_stats_row(fixture, "median")
    mask = np.ones(len(anadata), dtype=bool)
    for name in ("PARAMCD", "ATPTN", "AVISITN", "TRTPN"):
        mask &= (anadata[name] == stats[name].iat[position]).to_numpy(dtype=bool)
    record = int(np.flatnonzero(mask & anadata["CHG"].notna().to_numpy())[0])
    anadata.loc[record, "AVISIT"] = f"{anadata['AVISIT'].iat[record]} (moved)"
    stats.loc[position, "median"] = _moved(float(stats["median"].iat[position]), 1)


def _sas_median_split_group(fixture: ReferenceFixture, _context: _Context) -> None:
    """One non-missing CHG record of SAS's ``glm_input`` given another AVISIT text inside the
    first statistics row's ``(AVISITN, TRTPN)``, and that row's Python median moved 1 ULP:
    stages 1 to 3 agree, and only the full BY list ``avisitn trtpn avisit trtp_short`` tells the
    SUMMARY operands apart, which grouping by ``(AVISITN, TRTPN)`` alone would not see."""
    stats = fixture.python_tables["css_stats"]
    position = _first_stats_row(fixture, "median")
    options = {"role": "glm_input", "stratum": _FIRST_LABEL}
    frame = fixture.native(
        fixture.row("final", "glm_input", "sas7bdat", table=_FIRST_GLM_INPUT, stratum=_FIRST_LABEL)
    ).frame
    mask = frame["CHG"].notna().to_numpy()
    for name in ("AVISITN", "TRTPN"):
        mask &= (frame[name] == float(stats[name].iat[position])).to_numpy(dtype=bool)
    record = int(np.flatnonzero(mask)[0])
    moved = f"{frame['AVISIT'].iat[record]} (moved)"

    def split(native: _Native) -> None:
        # The HEX16 file carries no character column, so the native file alone holds AVISIT.
        native.frame.loc[record, "AVISIT"] = moved

    fixture.set_native("final", _FIRST_GLM_INPUT, split, **options)
    fixture.reseal()
    stats.loc[position, "median"] = _moved(float(stats["median"].iat[position]), 1)


def _treatment_level(fixture: ReferenceFixture) -> str:
    """The first non-aliased TRTPN level of the first stratum's Python estimates."""
    frame = fixture.python_tables["parameter_estimates"]
    mask = _stratum_mask(frame, *qualify.STRATA[0]) & (frame["EFFECT"] == "TRTPN").to_numpy(
        dtype=bool
    )
    return str(frame[mask & ~frame["ALIASED"].to_numpy(dtype=bool)]["LEVEL"].iat[0])


def _moved_estimate(
    effect: str, *, level: bool = False, **steps: int
) -> Callable[[ReferenceFixture, _Context], None]:
    """Move fields of the first stratum's Python estimate of ``effect`` (at the first
    non-aliased TRTPN level when ``level``) by ``steps`` ULPs each."""

    def mutate(fixture: ReferenceFixture, _context: _Context) -> None:
        frame = fixture.python_tables["parameter_estimates"]
        position = _estimate_row(frame, effect, _treatment_level(fixture) if level else "")
        for name, count in steps.items():
            frame.loc[position, name] = _moved(float(frame[name].iat[position]), count)

    return mutate


def _python_least_squares_ss(fixture: ReferenceFixture, _context: _Context) -> None:
    """Give the first stratum's ``glm_modelanova`` SS the reductions Python's least squares
    computes on SAS's GLM input in its record order (Type I after the effects before it, Type
    III after every other effect): a SAS whose fit the 6a refit reproduces bit for bit. The
    nominal fixture derives its sums of squares otherwise."""
    config = wpct_f_07_02.Config()
    paramcd, atptn = qualify.STRATA[0]
    row = fixture.row(
        "final",
        "glm_input",
        "sas7bdat",
        table=_glm_input_name(paramcd, atptn),
        stratum=_stratum_label(paramcd, atptn),
    )
    frame = fixture.native(row).frame
    variables = [config.c_var, config.b_var, config.tn_var]
    data = frame[frame["AVISITN"] == float(config.e_visn)].sort_values("_WPCT_SEQ")
    data = data.dropna(subset=variables)
    response = data[config.c_var].to_numpy(dtype="float64")
    levels = data[config.tn_var].to_numpy(dtype="float64")
    covariate = [data[config.b_var].to_numpy(dtype="float64")]
    reference_level = float(config.ref_trtn)
    treatment = [
        (levels == level).astype("float64") for level in sorted(set(levels) - {reference_level})
    ]

    def ssr(*columns: np.ndarray) -> float:
        design = np.column_stack([np.ones(len(response)), *columns])
        return float(sm.OLS(response, design).fit().ssr)

    full = ssr(*covariate, *treatment)
    reductions = {
        (1.0, config.b_var): ssr() - ssr(*covariate),
        (1.0, config.tn_var): ssr(*covariate) - full,
        (3.0, config.b_var): ssr(*treatment) - full,
        (3.0, config.tn_var): ssr(*covariate) - full,
    }
    changes = {
        (
            _sas_row(
                fixture,
                "glm_modelanova",
                PARAMCD=paramcd,
                ATPTN=atptn,
                HypothesisType=hypothesis,
                Source=source,
            ),
            "SS",
        ): value
        for (hypothesis, source), value in reductions.items()
    }
    _set_sas_values(fixture, "glm_modelanova", changes)


def _error_ms_one_ulp(fixture: ReferenceFixture, context: _Context) -> None:
    """The reproduced sums of squares, but SAS's Error MS 1 ULP away from the refit's."""
    _python_least_squares_ss(fixture, context)
    paramcd, atptn = qualify.STRATA[0]
    row = _sas_row(fixture, "glm_overallanova", PARAMCD=paramcd, ATPTN=atptn, Source="Error")
    frame = fixture.native(fixture.row("final", "glm_overallanova", "sas7bdat")).frame
    moved = _moved(float(frame["MS"].iat[row]), 1)
    _set_sas_values(fixture, "glm_overallanova", {(row, "MS"): moved})


def _error_ss_one_ulp(fixture: ReferenceFixture, _context: _Context) -> None:
    """SAS's Error SS of the first stratum 1 ULP away from the refit's residual sum of squares,
    alone: its DF, MS, RootMSE and ModelANOVA SS keep their values."""
    paramcd, atptn = qualify.STRATA[0]
    row = _sas_row(fixture, "glm_overallanova", PARAMCD=paramcd, ATPTN=atptn, Source="Error")
    frame = fixture.native(fixture.row("final", "glm_overallanova", "sas7bdat")).frame
    moved = _moved(float(frame["SS"].iat[row]), 1)
    _set_sas_values(fixture, "glm_overallanova", {(row, "SS"): moved})


def _ascending_class_levels(fixture: ReferenceFixture, _context: _Context) -> None:
    """SAS's ClassLevels lists the first stratum's levels ascending, the REF= level first, while
    Python's design keeps the reference last."""
    paramcd, atptn = qualify.STRATA[0]
    row = _sas_row(fixture, "glm_classlevels", PARAMCD=paramcd, ATPTN=atptn)
    listed = fixture.native(fixture.row("final", "glm_classlevels", "sas7bdat")).frame["Values"]
    ascending = " ".join(sorted(str(listed.iat[row]).split(), key=float))
    assert ascending != listed.iat[row]
    _set_sas_values(fixture, "glm_classlevels", {(row, "Values"): ascending})


def _xpx_cell(fixture: ReferenceFixture, _context: _Context) -> None:
    """SAS's X'X of the first stratum 1 larger at the BASE diagonal: an integer cross product,
    so the difference cannot be SAS's rounding."""
    config = wpct_f_07_02.Config()
    paramcd, atptn = qualify.STRATA[0]
    row = _sas_row(fixture, "glm_xpx", PARAMCD=paramcd, ATPTN=atptn, Parameter=config.b_var)
    frame = fixture.native(fixture.row("final", "glm_xpx", "sas7bdat")).frame
    larger = float(frame[config.b_var].iat[row]) + 1
    _set_sas_values(fixture, "glm_xpx", {(row, config.b_var): larger})


def _all_of(
    *mutators: Callable[[ReferenceFixture, _Context], None],
) -> Callable[[ReferenceFixture, _Context], None]:
    def mutate(fixture: ReferenceFixture, context: _Context) -> None:
        for mutator in mutators:
            mutator(fixture, context)

    return mutate


_ESTIMATE_TWO_ULPS = _moved_estimate("BASE", ESTIMATE=2)
_MODEL_MODULE = "a fix may touch python/wpct/wpct/model.py"
_SUMMARY_MODULE = "a fix may touch python/wpct/wpct/summary.py"
_DERIVATION_MODULES = (
    "a fix may touch python/wpct/wpct/selection.py, python/wpct/wpct/sas_semantics.py"
)


@pytest.mark.parametrize(
    ("mutate", "quantity_id", "field_name", "record", "finding"),
    [
        pytest.param(
            _moved_statistic("mean"),
            "css_stats.mean",
            "mean",
            ("walk_6b", 4, True),
            (4, "residue", "Python's SUM CSS USS equal summary_sums, and its mean differs", ""),
            id="mean_with_sas_sums",
        ),
        pytest.param(
            _mean_in_sum,
            "css_stats.mean",
            "mean",
            ("recompute_6a", 4, True),
            (4, "residue", "reproduces SAS, and Python's SUM differs from SAS's", ""),
            id="mean_located_in_the_sum",
        ),
        pytest.param(
            _moved_statistic("std"),
            "css_stats.std",
            "std",
            ("walk_6b", 4, True),
            (4, "residue", "equal summary_sums, and its std differs from css_stats", ""),
            id="std_with_sas_css",
        ),
        pytest.param(
            _moved_statistic("median"),
            "css_stats.median",
            "median",
            ("recompute_6a", 4, True),
            (4, "residue", "on bit-identical inputs; the 6a recomputation from SAS's own", ""),
            id="median_on_sas_operands",
        ),
        pytest.param(
            _median_split_group,
            "css_stats.median",
            "median",
            ("walk_6b", 2, False),
            (2, "logic", "the stage-2 inputs differ", _DERIVATION_MODULES),
            id="median_after_a_derived_variable_difference",
        ),
        pytest.param(
            _sas_median_split_group,
            "css_stats.median",
            "median",
            ("walk_6b", 4, False),
            (4, "logic", "the stage-4 inputs differ", _SUMMARY_MODULE),
            id="median_full_by_group",
        ),
        pytest.param(
            _ESTIMATE_TWO_ULPS,
            "parameter_estimates.values",
            "ESTIMATE",
            ("walk_6b", 6, True),
            (6, "residue", "every stage agrees on its inputs; arithmetic at stage 6", ""),
            id="estimate_refit_not_corroborated",
        ),
        pytest.param(
            _all_of(_python_least_squares_ss, _ESTIMATE_TWO_ULPS),
            "parameter_estimates.values",
            "ESTIMATE",
            ("recompute_6a", 6, True),
            (6, "residue", "the 6a recomputation from SAS's own values reproduces SAS", ""),
            id="estimate_refit_corroborated",
        ),
        pytest.param(
            _all_of(_error_ms_one_ulp, _ESTIMATE_TWO_ULPS),
            "parameter_estimates.values",
            "ESTIMATE",
            ("walk_6b", 6, True),
            (6, "residue", "every stage agrees on its inputs; arithmetic at stage 6", ""),
            id="estimate_refit_mse_differs",
        ),
        pytest.param(
            _all_of(_python_least_squares_ss, _error_ss_one_ulp, _ESTIMATE_TWO_ULPS),
            "parameter_estimates.values",
            "ESTIMATE",
            ("walk_6b", 6, True),
            (6, "residue", "every stage agrees on its inputs; arithmetic at stage 6", ""),
            id="estimate_refit_error_ss_differs",
        ),
        pytest.param(
            _all_of(_ascending_class_levels, _ESTIMATE_TWO_ULPS),
            "parameter_estimates.values",
            "ESTIMATE",
            ("walk_6b", 5, False),
            (5, "logic", "the stage-5 inputs differ", _MODEL_MODULE),
            id="class_order_from_classlevels",
        ),
        pytest.param(
            _all_of(_xpx_cell, _ESTIMATE_TWO_ULPS),
            "parameter_estimates.values",
            "ESTIMATE",
            ("walk_6b", 5, False),
            (5, "logic", "the stage-5 inputs differ", _MODEL_MODULE),
            id="cross_products_differ",
        ),
        pytest.param(
            _moved_estimate("TRTPN", level=True, TVALUE=1, PROBT=1),
            "parameter_estimates.values",
            "PROBT",
            ("walk_6b", 6, False),
            (6, "logic", "upstream at stage 6 and not distribution arithmetic", _MODEL_MODULE),
            id="probt_after_a_t_difference",
        ),
        pytest.param(
            _moved_estimate("TRTPN", level=True, PROBT=1),
            "parameter_estimates.values",
            "PROBT",
            ("recompute_6a", 6, True),
            (6, "residue", "the 6a recomputation from SAS's own values reproduces SAS", ""),
            id="probt_on_python_t_and_dfe",
        ),
    ],
)
def test_triage_names_the_stage_a_seeded_difference_reaches(
    mutate: Callable[[ReferenceFixture, _Context], None],
    quantity_id: str,
    field_name: str,
    record: tuple[str, int, bool],
    finding: tuple[int, str, str, str],
    reference: ReferenceFixture,
    monkeypatch: pytest.MonkeyPatch,
    tolerances: compare.Tolerances,
    listing_tables: Mapping[str, tuple[sas_reference.ListingTable, ...]],
) -> None:
    """A seeded difference gets the record and finding of the stage it reaches.

    A matched mean or standard deviation is read only after Python's SUM or CSS is compared
    with SAS's; quantile operands group by the full BY list, and operands that differ leave the
    cell to the 6b walk, which names the first stage whose inputs differ; the GLM refit follows
    the CLASS order of ``glm_classlevels`` and stands for SAS's fit only when its DFE, Error SS,
    MSE, RootMSE and ModelANOVA SS have SAS's bits; Python's X'X must be ``glm_xpx``; and a PROBT
    is recomputed only once Python's t and DFE have SAS's bits, the walk placing it at stage 6
    otherwise. A logic finding names the modules a fix of its stage may touch; no other finding
    names one.
    """
    reference.install_seam(monkeypatch)
    mutate(reference, _Context(tolerances, listing_tables))
    admission = qualify.admit_references(reference.references, external_evidence=reference.external)
    assert admission.admitted and admission.evidence is not None, admission.reasons

    records, located = qualify.recompute_6a(admission.evidence, reference.python_tables)
    walked = qualify.walk_6b(admission.evidence, reference.python_tables)

    paramcd, atptn = qualify.STRATA[0]
    mine = [
        item
        for item in records
        if (item["quantity_id"], item["field"]) == (quantity_id, field_name)
        and (item["key"]["PARAMCD"], item["key"]["ATPTN"]) == (paramcd, atptn)
    ]
    assert [
        (item["method"], item["stage"], item["stage_inputs_bit_identical"]) for item in mine
    ] == [record], records
    assert mine[0]["recomputed_from_sas_values_bit_identical"] is (record[0] == "recompute_6a")
    stage, outcome, cause, modules = finding
    source = located if record[0] == "recompute_6a" else walked
    rows = [
        item
        for item in source
        if (item.quantity_id, item.paramcd, item.atptn, item.stage, item.outcome)
        == (quantity_id, paramcd, _int_text(atptn), stage, outcome)
    ]
    assert len(rows) == 1, [*located, *walked]
    assert cause in rows[0].cause, rows[0]
    if modules:
        assert rows[0].detail.endswith(f"; {modules}"), rows[0]
    else:
        assert "a fix may touch" not in rows[0].detail, rows[0]


def test_walk_6b_selects_a_differing_cell_at_its_own_key(
    reference: ReferenceFixture, monkeypatch: pytest.MonkeyPatch
) -> None:
    """A differing cell handed to :func:`qualify.walk_6b` selects that cell alone: its quantity,
    field, stratum, aggregate key and bit pair, the key matched as keys pair (AAP 0.6.1), numeric
    values by bit pattern and text without trailing blanks. Another key of the stratum with the
    same bit pair is not walked with it, and a cell given without its key selects no aggregate
    cell."""
    reference.install_seam(monkeypatch)
    stats = reference.python_tables["css_stats"]
    medians = stats["median"].to_numpy(dtype="float64")
    movable = _stratum_mask(stats, *qualify.STRATA[0]) & np.isfinite(medians) & (medians != 0)
    shared = next(value for value in medians[movable] if (medians[movable] == value).sum() > 1)
    for position in np.flatnonzero(movable & (medians == shared))[:2]:
        stats.loc[position, "median"] = _moved(float(shared), 1)
    admission = qualify.admit_references(reference.references, external_evidence=reference.external)
    assert admission.admitted and admission.evidence is not None, admission.reasons
    cells = [
        cell
        for cell in qualify.differing_cells(admission.evidence, reference.python_tables)
        if cell.quantity_id == "css_stats.median"
    ]
    assert len(cells) == 2 and cells[0].key != cells[1].key, cells
    assert len({(cell.sas_pattern, cell.python_pattern) for cell in cells}) == 1, cells

    def walked(selection: Sequence[qualify.DifferingCell]) -> list[tuple[str, str, int, str, int]]:
        findings = qualify.walk_6b(admission.evidence, reference.python_tables, selection)
        return [
            (
                finding.quantity_id,
                f"{finding.paramcd}/{finding.atptn}",
                finding.stage,
                finding.outcome,
                finding.cells,
            )
            for finding in findings
        ]

    label = _stratum_label(*qualify.STRATA[0])
    for cell in cells:
        written = replace(
            cell,
            key={
                column: f"{value}  " if isinstance(value, str) else int(value)
                for column, value in cell.key.items()
            },
        )
        for selection in ([cell], [written]):
            assert walked(selection) == [("css_stats.median", label, 4, "residue", 1)], selection
        assert walked([replace(cell, key=None)]) == [], cell
    assert walked(cells) == [("css_stats.median", label, 4, "residue", 2)]


@pytest.mark.parametrize(
    ("mutate", "method"),
    [
        pytest.param(_mean_in_sum, "recompute_6a", id="mean_located_in_the_sum"),
        pytest.param(_moved_statistic("mean"), "walk_6b", id="mean_with_sas_sums"),
        pytest.param(_moved_statistic("std"), "walk_6b", id="std_with_sas_css"),
    ],
)
def test_generated_residue_record_is_the_one_qualify_accepts(
    mutate: Callable[[ReferenceFixture, _Context], None],
    method: str,
    reference: ReferenceFixture,
    monkeypatch: pytest.MonkeyPatch,
    tolerances: compare.Tolerances,
    listing_tables: Mapping[str, tuple[sas_reference.ListingTable, ...]],
) -> None:
    """The record :func:`qualify.recompute_6a` gives a seeded mean or standard deviation
    difference is one ``qualify`` accepts: locating a cause by 6a and validating a ``recompute_6a``
    record read a match through the same SUM or CSS follow-up, so 6a claims the cell only where
    Python's SUM differs from SAS's and the 6b walk claims it where the sums agree (AAP 0.6.4,
    0.6.5)."""
    reference.install_seam(monkeypatch)
    mutate(reference, _Context(tolerances, listing_tables))
    admission = qualify.admit_references(reference.references, external_evidence=reference.external)
    assert admission.admitted and admission.evidence is not None, admission.reasons

    records, _located = qualify.recompute_6a(admission.evidence, reference.python_tables)
    assert [record["method"] for record in records] == [method], records
    reference.add_evidence(records)

    _assert_outcome(_run(reference), "RESIDUE PASS", 0, row="11")


_ESTIMATES_ID = "parameter_estimates: full-precision GLM values (ESTIMATE STDERR TVALUE PROBT)"
_STD_ID = "css_stats: PROC SUMMARY statistic std"
_NOT_REPRODUCED = "the 6a recomputation from SAS's own values does not reproduce SAS"


def test_a_glm_residue_record_needs_the_sas_error_ss_reproduced(
    reference: ReferenceFixture,
    monkeypatch: pytest.MonkeyPatch,
    tolerances: compare.Tolerances,
    listing_tables: Mapping[str, tuple[sas_reference.ListingTable, ...]],
) -> None:
    """The 6a refit stands for SAS's fit only when its residual sum of squares has the bits of
    the OverallANOVA Error SS too (AAP 0.5.4, 0.6.5): the ``recompute_6a`` record generated for a
    2-ULP estimate on a corroborated refit is accepted residue, and once SAS's Error SS alone moves
    1 ULP, alike in its native, CSV and HEX16 files and resealed, the same record is invalid and
    leaves the cell under row 10 (AAP 0.6.4)."""
    reference.install_seam(monkeypatch)
    context = _Context(tolerances, listing_tables)
    _all_of(_python_least_squares_ss, _ESTIMATE_TWO_ULPS)(reference, context)
    admission = qualify.admit_references(reference.references, external_evidence=reference.external)
    assert admission.admitted and admission.evidence is not None, admission.reasons
    records, _located = qualify.recompute_6a(admission.evidence, reference.python_tables)
    assert [(record["field"], record["method"]) for record in records] == [
        ("ESTIMATE", "recompute_6a")
    ], records
    reference.add_evidence(records)
    _assert_outcome(_run(reference), _RESIDUE, _PASS, row="11")

    _error_ss_one_ulp(reference, context)
    result = _run(reference)

    _assert_outcome(result, _NUMERIC, _FAIL, row="10")
    assert [(reason.row, reason.kind, reason.text) for reason in result.reasons] == [
        (
            "10",
            "numeric",
            f"{_ESTIMATES_ID}: {_FIRST_LABEL}: ESTIMATE: {_INVALID_RECORD}{_NOT_REPRODUCED}",
        )
    ]


def test_triage_takes_a_negative_sas_css_without_raising(
    reference: ReferenceFixture, monkeypatch: pytest.MonkeyPatch
) -> None:
    """A finite negative SAS CSS, alike in its native, CSV and HEX16 files and resealed, lies
    outside the domain of sqrt(CSS / (N - 1)) (AAP 0.6.5, 6a standard deviation), so 6a cannot
    reproduce SAS from it, and nothing raises: :func:`qualify.recompute_6a` and
    :func:`qualify.walk_6b` return, the 6b walk ending the 3-ULP std cell in a stage-4 gap, for
    which no record is generated, and a ``recompute_6a`` record for the cell is invalid, leaving
    it under row 10 (AAP 0.6.4)."""
    reference.install_seam(monkeypatch)
    stats = reference.python_tables["css_stats"]
    position = _first_stats_row(reference, "std")
    key = {name: stats[name].iat[position] for name in ("PARAMCD", "ATPTN", "AVISITN", "TRTPN")}
    sums_row = _sas_row(reference, "summary_sums", **key)
    sums = reference.native(reference.row("final", "summary_sums", "sas7bdat")).frame
    css = float(sums["css"].iat[sums_row])
    assert css > 0
    _set_sas_values(reference, "summary_sums", {(sums_row, "css"): -css})
    stats.loc[position, "std"] = _moved(float(stats["std"].iat[position]), 3)
    admission = qualify.admit_references(reference.references, external_evidence=reference.external)
    assert admission.admitted and admission.evidence is not None, admission.reasons

    records, located = qualify.recompute_6a(admission.evidence, reference.python_tables)
    walked = qualify.walk_6b(admission.evidence, reference.python_tables)

    paramcd, atptn = qualify.STRATA[0]
    assert records == []
    assert not located
    assert [
        (item.quantity_id, item.paramcd, item.atptn, item.stage, item.outcome) for item in walked
    ] == [("css_stats.std", paramcd, _int_text(atptn), 4, "gap")], walked
    reference.add_evidence([_record("css_stats.std", "std", _stats_key(reference, position), 3)])
    result = _run(reference)

    _assert_outcome(result, _NUMERIC, _FAIL, row="10")
    assert [(reason.row, reason.kind, reason.text) for reason in result.reasons] == [
        ("10", "numeric", f"{_STD_ID}: {_FIRST_LABEL}: std: {_INVALID_RECORD}{_NOT_REPRODUCED}")
    ]


_CSS_GAP = (
    "the admitted evidence cannot establish stage 4: summary_sums.css, from output "
    "out=work._wpct_sums sum=sum css=css uss=uss;, holds no CSS PROC SUMMARY gives the BY "
    "group's operands"
)
_WALK_STAGE_4_UNESTABLISHED = (
    "the repeated 6b walk cannot establish stage 4 from the admitted evidence"
)


@pytest.mark.parametrize(
    "css",
    [
        pytest.param("negative", id="negative"),
        pytest.param(".", id="missing_beside_operands"),
        pytest.param(".A", id="special_missing_code"),
    ],
)
def test_a_walk_6b_record_needs_a_sas_css_in_its_domain(
    css: str, reference: ReferenceFixture, monkeypatch: pytest.MonkeyPatch
) -> None:
    """The 6b walk reads SAS's CSS at stage 4 of a ``css_stats`` cell, so a CSS outside the domain
    of a sum of squared deviations of the BY group's operands is a gap naming ``summary_sums.css``
    and its statement, never arithmetic (AAP 0.6.5 Gaps): the generated ``walk_6b`` record that
    makes a 3-ULP std difference RESIDUE PASS on SAS's own CSS gets no successor once the CSS,
    alike in its native, CSV and HEX16 files and resealed, is negative, missing beside operands
    or a special missing code, and the same record is then invalid, leaving the cell under row 10
    (AAP 0.6.4)."""
    reference.install_seam(monkeypatch)
    stats = reference.python_tables["css_stats"]
    position = _first_stats_row(reference, "std")
    key = {name: stats[name].iat[position] for name in ("PARAMCD", "ATPTN", "AVISITN", "TRTPN")}
    stats.loc[position, "std"] = _moved(float(stats["std"].iat[position]), 3)
    admission = qualify.admit_references(reference.references, external_evidence=reference.external)
    assert admission.admitted and admission.evidence is not None, admission.reasons
    records, _located = qualify.recompute_6a(admission.evidence, reference.python_tables)
    walked = qualify.walk_6b(admission.evidence, reference.python_tables)
    assert [(record["field"], record["method"], record["stage"]) for record in records] == [
        ("std", "walk_6b", 4)
    ], records
    assert [(item.stage, item.outcome) for item in walked] == [(4, "residue")], walked
    reference.add_evidence(records)
    _assert_outcome(_run(reference), _RESIDUE, _PASS, row="11")

    sums_row = _sas_row(reference, "summary_sums", **key)
    sums = reference.native(reference.row("final", "summary_sums", "sas7bdat")).frame
    before = float(sums["css"].iat[sums_row])
    assert before > 0
    _set_sas_values(
        reference, "summary_sums", {(sums_row, "css"): -before if css == "negative" else css}
    )
    admission = qualify.admit_references(reference.references, external_evidence=reference.external)
    assert admission.admitted and admission.evidence is not None, admission.reasons
    again, _located = qualify.recompute_6a(admission.evidence, reference.python_tables)
    walked = qualify.walk_6b(admission.evidence, reference.python_tables)
    result = _run(reference)

    paramcd, atptn = qualify.STRATA[0]
    assert again == []
    assert [
        (item.quantity_id, item.paramcd, item.atptn, item.stage, item.outcome, item.cause)
        for item in walked
    ] == [("css_stats.std", paramcd, _int_text(atptn), 4, "gap", _CSS_GAP)], walked
    _assert_outcome(result, _NUMERIC, _FAIL, row="10")
    assert [(reason.row, reason.kind, reason.text) for reason in result.reasons] == [
        (
            "10",
            "numeric",
            f"{_STD_ID}: {_FIRST_LABEL}: std: {_INVALID_RECORD}{_WALK_STAGE_4_UNESTABLISHED}",
        )
    ]


@pytest.mark.parametrize("column", ["TRTPN", "AVISITN"])
def test_a_record_keyed_by_negative_zero_names_its_own_cell(column: str, tmp_path: Path) -> None:
    """Signed zero counts in a key as in a value (AAP 0.6.2): the record triage generates for a
    cell on a ``-0.0`` key component is written with ``-0.0``, which validation reads back as that
    cell's ``0x8000000000000000`` key bits, so the record names its own cell and the record of the
    ``+0`` cell beside it names that one; the two never claim one cell (AAP 0.6.5)."""
    entry = qualify._ENTRY_BY_ID["css_stats.mean"]
    paramcd, atptn = qualify.STRATA[0]

    def cell_key(zero: float) -> tuple[Any, ...]:
        numbers = {"ATPTN": atptn, "AVISITN": 2.0, "TRTPN": 54.0, column: zero}
        return tuple(paramcd if name == "PARAMCD" else _bits(numbers[name]) for name in entry.key)

    negative, positive = cell_key(-0.0), cell_key(0.0)
    records = []
    for key in (negative, positive):
        record = _record(entry.quantity_id, "mean", {}, 1)
        record["key"] = qualify._json_key(qualify._key_values(entry.key, key))
        records.append(record)
    target = tmp_path / "triage"
    target.mkdir()

    evidence, _ = qualify.write_triage_outputs(target, records, [])

    text = evidence.read_text(encoding="ascii")
    assert re.findall(rf'"{column}": (\S+?),?\n', text) == ["-0.0", "0"], text
    loaded = json.loads(text)
    position = entry.key.index(column)
    assert [qualify._record_key(entry, item["key"])[position] for item in loaded] == [
        0x8000_0000_0000_0000,
        0,
    ]
    assert [qualify._record_identity(item) for item in loaded] == [
        qualify._cell_identity(entry.quantity_id, "mean", negative),
        qualify._cell_identity(entry.quantity_id, "mean", positive),
    ]


# --- Triage end to end: generated, written, restaged and readmitted (AAP 0.6.5) ------------------


def _replica_off_the_captured_fit(fixture: ReferenceFixture, _context: _Context) -> None:
    """SAS's replica fit of the first stratum 1 ULP away from the captured BASE estimate: the
    replica no longer reproduces the captured fit, so the stratum's aliasing is unestablished
    and the refit is never run."""
    paramcd, atptn = qualify.STRATA[0]
    row = _sas_row(fixture, "glm_replica_estimates", PARAMCD=paramcd, ATPTN=atptn, Parameter="BASE")
    frame = fixture.native(fixture.row("final", "glm_replica_estimates", "sas7bdat")).frame
    moved = _moved(float(frame["Estimate"].iat[row]), 1)
    _set_sas_values(fixture, "glm_replica_estimates", {(row, "Estimate"): moved})


def _mean_three_ulps_in_the_sum(fixture: ReferenceFixture, _context: _Context) -> None:
    """The first ``css_stats`` mean 3 ULPs from SAS's, the difference in SAS's SUM."""
    _move_mean(fixture, 3)


def _store_bytes(*roots: Path) -> dict[str, bytes]:
    """Every file below ``roots``, by path, with its bytes."""
    return {
        str(path): path.read_bytes()
        for root in roots
        for path in sorted(root.rglob("*"))
        if path.is_file()
    }


_RESIDUE_DIVERGENCE = (
    "- `css_stats.mean` DIABP/815: stage 4 (PROC SUMMARY sums and statistics), residue, 1 cell, "
    "maximum ULP 3: arithmetic at stage 4 on bit-identical inputs; the 6a recomputation from SAS's "
    "own values reproduces SAS, and Python's SUM differs from SAS's"
)
_STAGE_5_GAP = (
    "the admitted evidence cannot establish stage 5: glm_invxpx and glm_xpx, from ods output XPX= "
    "InvXPX= with xpx inverse on the replica MODEL statement, and glm_nobs and glm_classlevels"
)
_GAP_DIVERGENCE = (
    "- `parameter_estimates.values` DIABP/815: stage 5 (GLM input data, design matrix, CLASS "
    "level order and aliasing), gap, 1 cell, maximum ULP 2: the admitted evidence cannot "
    "establish stage 5: glm\\_invxpx and glm\\_xpx, from ods output XPX= InvXPX= with xpx inverse "
    "on the replica MODEL statement, and glm\\_nobs and glm\\_classlevels"
)


@pytest.mark.parametrize(
    ("mutate", "records_made", "findings_made", "verdict", "exit_code", "row", "phrase", "line"),
    [
        pytest.param(
            _mean_three_ulps_in_the_sum,
            [("css_stats.mean", "mean", "recompute_6a", 4, 3, True, True)],
            [
                (
                    "css_stats.mean",
                    "DIABP",
                    "815",
                    4,
                    "residue",
                    3,
                    1,
                    (
                        "arithmetic at stage 4 on bit-identical inputs; the 6a recomputation from "
                        "SAS's own values reproduces SAS, and Python's SUM differs from SAS's"
                    ),
                    "1 cell; stage 4: PROC SUMMARY sums and statistics",
                )
            ],
            _RESIDUE,
            _PASS,
            "11",
            None,
            _RESIDUE_DIVERGENCE,
            id="residue_in_the_sum",
        ),
        pytest.param(
            _all_of(_replica_off_the_captured_fit, _ESTIMATE_TWO_ULPS),
            [],
            [
                (
                    "parameter_estimates.values",
                    "DIABP",
                    "815",
                    5,
                    "gap",
                    2,
                    1,
                    _STAGE_5_GAP,
                    "1 cell; stage 5: GLM input data, design matrix, CLASS level order and aliasing",
                )
            ],
            _BLOCKED,
            _STOP,
            "5",
            (
                "aliasing unestablished for DIABP/815: the replica fit does not reproduce the "
                "captured ParameterEstimates by bits (missing evidence: glm_replica_estimates)"
            ),
            _GAP_DIVERGENCE,
            id="gap_replica_not_reproducing_the_fit",
        ),
    ],
)
def test_generated_triage_is_written_restaged_and_readmitted(
    mutate: Callable[[ReferenceFixture, _Context], None],
    records_made: list[tuple[Any, ...]],
    findings_made: list[tuple[Any, ...]],
    verdict: str,
    exit_code: int,
    row: str,
    phrase: str | None,
    line: str,
    reference: ReferenceFixture,
    monkeypatch: pytest.MonkeyPatch,
    capsys: pytest.CaptureFixture[str],
    tmp_path: Path,
    write_paths: RepoPaths,
    repo_paths: RepoPaths,
    result_07_02: ProgramResult,
    tolerances: compare.Tolerances,
    listing_tables: Mapping[str, tuple[sas_reference.ListingTable, ...]],
    file_state: Callable[[str | Path], Any],
) -> None:
    """Triage from a seeded difference to the report (AAP 0.6.4, 0.6.5, 0.7.3).

    :func:`qualify.recompute_6a` and :func:`qualify.walk_6b` return the records and findings and
    write nothing; :func:`qualify.write_triage_outputs` writes them into an attempt's ``triage/``
    directory; the golden folder takes those bytes, bound by the manifest's ``evidence`` entry
    and the ``triage_findings`` index row; and qualify, run again, admits the findings it was
    given. A 3-ULP mean placed in SAS's SUM is accepted residue (RESIDUE PASS, row 11). A replica
    fit that no longer reproduces the captured fit leaves the GLM estimate's stage 5 a gap naming
    ``glm_invxpx``, ``glm_xpx`` and the SAS statement that would produce them, with no record, so
    it is never residue, and the unestablished aliasing is BLOCKED (row 5). The report's first
    divergence line names the finding without a record key or subject value, and the checkout's
    report is left as it was.
    """
    reference.install_seam(monkeypatch)
    checkout_report = file_state(repo_paths.report_file)
    mutate(reference, _Context(tolerances, listing_tables))
    admission = qualify.admit_references(reference.references, external_evidence=reference.external)
    assert admission.evidence is not None, admission.reasons
    stores = _store_bytes(reference.references, reference.external)

    records, located = qualify.recompute_6a(admission.evidence, reference.python_tables)
    walked = qualify.walk_6b(admission.evidence, reference.python_tables)

    assert _store_bytes(reference.references, reference.external) == stores
    assert [
        (
            item["quantity_id"],
            item["field"],
            item["method"],
            item["stage"],
            item["ulp_distance"],
            item["stage_inputs_bit_identical"],
            item["recomputed_from_sas_values_bit_identical"],
        )
        for item in records
    ] == records_made
    findings = [*located, *walked]
    assert [
        (
            item.quantity_id,
            item.paramcd,
            item.atptn,
            item.stage,
            item.outcome,
            item.ulp_max,
            item.cells,
            item.cause,
            item.detail,
        )
        for item in findings
    ] == findings_made

    triage = tmp_path / "attempt" / "triage"
    triage.mkdir(parents=True)
    written = qualify.write_triage_outputs(
        triage, records, findings, subject_values=admission.evidence.subject_values
    )
    assert written == (triage / _EVIDENCE_NAME, triage / _FINDINGS_NAME)
    for path in written:
        shutil.copyfile(path, reference.references / path.name)
    reference._triage()
    run_record = reference.run_record("capture")

    result = _run(reference, run_record=run_record)
    _assert_outcome(result, verdict, exit_code, row=row, phrase=phrase)
    assert result.findings == tuple(findings)
    code, out, err = _cli(_reference_argv(reference), capsys)
    assert code == exit_code, "\n".join(out + err)
    assert f"verdict: {verdict} [SAS {_SYSVLONG}; SAS/STAT {_SAS_STAT}]" in out, "\n".join(out)

    qualify.write_qualification_report(
        result,
        qualify.read_run_record(run_record),
        (reference.python_tables, result_07_02),
        paths=write_paths,
        references=str(reference.references),
    )
    section = _section(write_paths.report_file)
    lines = section.splitlines()
    assert (
        f"- Verdict: **{verdict}** \\[SAS {_SYSVLONG}; SAS/STAT {_SAS_STAT}\\] (failure-table "
        f"row {row}; `python -m wpct qualify` exits {exit_code})"
    ) in lines
    position = lines.index("### First divergence")
    assert lines[position + 1 : position + 4] == ["", line, ""]
    leaked = sum(value in section for value in _subject_values(reference))
    assert leaked == 0, f"{leaked} subject values stand in the qualification section"
    assert file_state(repo_paths.report_file) == checkout_report


@pytest.mark.parametrize(
    "through_link",
    [
        pytest.param(False, id="directory_inside_the_checkout"),
        pytest.param(True, id="link_from_outside_resolving_inside_the_checkout"),
    ],
)
def test_triage_outputs_are_never_written_inside_the_checkout(
    through_link: bool, repo_paths: RepoPaths, tmp_path: Path
) -> None:
    """``write_triage_outputs`` refuses any directory inside the checkout (AAP 0.4.3, 0.6.5),
    named directly or reached through a link that stands outside it, by the path it resolves to.
    The refused directory does not exist, so a write that got past the refusal could create
    nothing in the checkout."""
    inside = repo_paths.repo_root / f"wpct-triage-refused-{tmp_path.name}"
    assert not inside.exists()
    target = inside / "triage"
    if through_link:
        link = tmp_path / "attempt"
        link.symlink_to(inside, target_is_directory=True)
        target = link / "triage"

    with pytest.raises(
        qualify.OutputPathError, match="triage outputs are never written inside the checkout"
    ) as refused:
        qualify.write_triage_outputs(target, [], [])

    assert refused.value.resolved == inside / "triage"
    assert not inside.exists()


def _program_step(observations: int = 3, *notes: str) -> tuple[str, ...]:
    """One echoed DATA step of an included copy: its program records, ``notes`` among them, and
    the process-time note that ends it."""
    return (
        "1         +data work.a; set work.b; run;",
        f"NOTE: There were {observations} observations read from the data set WORK.B.",
        *notes,
        f"NOTE: The data set WORK.A has {observations} observations and 2 variables.",
        "NOTE: DATA statement used (Total process time):",
        "      real time           0.01 seconds",
        "      cpu time            0.01 seconds",
    )


def _pdf_note(attempt: str, folder: str) -> str:
    """SAS's ODS PDF destination record for an output under ``<attempt>/<folder>/pdf``."""
    return (
        f'NOTE: Writing ODS PDF output to DISK destination "{_ODA_ROOT}/{attempt}/{folder}/pdf/'
        f'{PROGRAM_07_02}_Box_plot_DIABP_815.pdf", printer "PDF".'
    )


_CONTROL_END = tuple(_control_epilogue(2))
#: A launcher capture step: its code writes only reserved objects, so all its records go.
_APPEND_STEP = (
    "MPRINT(WPCT_APPEND):   proc append base=wpctcap.css_stats data=work._wpct_stats force;",
    "MPRINT(WPCT_APPEND):   run;",
    "NOTE: Appending WORK._WPCT_STATS to WPCTCAP.CSS_STATS.",
    "NOTE: There were 60 observations read from the data set WORK._WPCT_STATS.",
    "NOTE: 60 observations added.",
    "NOTE: The data set WPCTCAP.CSS_STATS has 60 observations and 9 variables.",
    "NOTE: PROCEDURE APPEND used (Total process time):",
    "      real time           0.00 seconds",
)
#: The launcher's clean-up step, which deletes only a reserved WORK member, so it is excluded too.
_DELETE_STEP = (
    "MPRINT(WPCT_APPEND):   proc datasets library=work memtype=data nolist nodetails;",
    "MPRINT(WPCT_APPEND):   delete _wpct_stats;",
    "MPRINT(WPCT_APPEND):   quit;",
    (
        "WARNING: The file WORK._WPCT_STATS (memtype=DATA) was not found, but appears on a DELETE "
        "statement."
    ),
    "NOTE: PROCEDURE DATASETS used (Total process time):",
)
#: A step a reserved macro generated that writes a program data set: neither instrumentation nor
#: a program step, so its records cannot be attributed.
_MACRO_PROGRAM_STEP = (
    "MPRINT(WPCT_APPEND):   data work.css_stats;",
    "MPRINT(WPCT_APPEND):   set work._wpct_stats;",
    "MPRINT(WPCT_APPEND):   run;",
    "NOTE: There were 60 observations read from the data set WORK._WPCT_STATS.",
    "NOTE: The data set WORK.CSS_STATS has 60 observations and 9 variables.",
    "NOTE: DATA statement used (Total process time):",
)
_RESERVED_NOBS_NOTE = "NOTE: The data set WORK._WPCT_NOBS has 2 observations and 5 variables."


@pytest.mark.parametrize(
    ("capture", "control", "phrases"),
    [
        pytest.param(
            (*_program_step(), *_LAUNCHER_FINISH), (*_program_step(), *_CONTROL_END), (), id="agree"
        ),
        pytest.param(
            _program_step(),
            (*_program_step(), *_CONTROL_END),
            ("the capture program log: no record of %wpct_finish follows the included copy",),
            id="capture_without_finish",
        ),
        pytest.param(
            (*_program_step(), *_LAUNCHER_FINISH),
            (*_program_step(), "NOTE: (WPCT ODA) The control copy returned."),
            ("the control program log: no record of the control epilogue follows the included",),
            id="control_without_epilogue",
        ),
        pytest.param(
            (*_program_step(), *_CONTROL_END),
            (*_program_step(), *_CONTROL_END),
            ("the capture program log: it holds a record of the control epilogue, which no such",),
            id="capture_with_the_control_epilogue",
        ),
        pytest.param(
            ("MPRINT(WPCT_FINISH):   options NOSYNTAXCHECK;", *_program_step(), *_LAUNCHER_FINISH),
            (*_program_step(), *_CONTROL_END),
            ("the capture program log: a record of %wpct_finish stands before the included copy",),
            id="finish_before_the_copy",
        ),
        pytest.param(
            (*_program_step()[1:], *_LAUNCHER_FINISH),
            (*_program_step(), *_CONTROL_END),
            ("the capture program log: no line of an included copy is echoed, so there is no",),
            id="no_included_copy",
        ),
        pytest.param(
            (
                *_program_step(),
                "NOTE: (WPCT CAPTURE) The second step follows.",
                *_program_step(4),
                *_LAUNCHER_FINISH,
            ),
            (
                *_program_step(),
                "NOTE: (WPCT ODA) The second step follows.",
                *_program_step(),
                *_CONTROL_END,
            ),
            ("the first at record 3",),
            id="tagged_record_does_not_end_the_region",
        ),
        pytest.param(
            (*_program_step(), *_APPEND_STEP, *_LAUNCHER_FINISH),
            (*_program_step(), *_CONTROL_END),
            (),
            id="instrumentation_step_excluded",
        ),
        pytest.param(
            (*_program_step(), *_DELETE_STEP, *_LAUNCHER_FINISH),
            (*_program_step(), *_CONTROL_END),
            (),
            id="instrumentation_delete_step_excluded",
        ),
        pytest.param(
            (*_program_step(), *_MACRO_PROGRAM_STEP, *_LAUNCHER_FINISH),
            (*_program_step(), *_CONTROL_END),
            (
                (
                    "the capture program log holds 2 program records that cannot be attributed to "
                    "a step, the first at line 10"
                ),
                "the capture has 4 program records and the control 2",
            ),
            id="reserved_macro_writing_a_program_data_set",
        ),
        pytest.param(
            (*_program_step(3, _RESERVED_NOBS_NOTE), *_LAUNCHER_FINISH),
            (*_program_step(), *_CONTROL_END),
            (),
            id="reserved_note_in_a_program_step",
        ),
        pytest.param(
            (*_program_step(), _RESERVED_NOBS_NOTE, *_LAUNCHER_FINISH),
            (*_program_step(), *_CONTROL_END),
            (
                (
                    "the capture program log holds 1 program record that cannot be attributed to "
                    "a step, the first at line 7"
                ),
                "the capture has 3 program records and the control 2",
            ),
            id="reserved_note_outside_a_step",
        ),
        pytest.param(
            (*_program_step(3, _pdf_note(_ATTEMPTS["final"], "work")), *_LAUNCHER_FINISH),
            (*_program_step(3, _pdf_note(_ATTEMPTS["control"], "control")), *_CONTROL_END),
            (),
            id="own_run_folders_masked",
        ),
        pytest.param(
            (*_program_step(3, _pdf_note(_ATTEMPTS["final"], "control")), *_LAUNCHER_FINISH),
            (*_program_step(3, _pdf_note(_ATTEMPTS["control"], "control")), *_CONTROL_END),
            ("the first at record 2",),
            id="other_attempt_child_kept",
        ),
    ],
)
def test_control_agreement_bounds_attributes_and_masks_records(
    capture: tuple[str, ...], control: tuple[str, ...], phrases: tuple[str, ...]
) -> None:
    """Control agreement (AAP 0.5.6) reads each log's program region, from the first echoed line
    of the included copy to the first record of ``%wpct_finish`` or of the control epilogue, and
    a missing or misplaced boundary rejects. A step is excluded only when its code writes only
    reserved objects, a reserved-name note only inside a program step, and a record that cannot
    be attributed rejects. Each run's own attempt folder is masked with one token; every other
    path stays distinct."""
    problems = qualify.control_agreement(
        _lf_text(capture),
        _lf_text(control),
        capture_attempt=_ATTEMPTS["final"],
        control_attempt=_ATTEMPTS["control"],
    )

    assert len(problems) == len(phrases), problems
    for phrase in phrases:
        assert sum(phrase in problem for problem in problems) == 1, problems


#: The fixture's three program logs, which control agreement and baseline control agreement read.
_PROGRAM_LOGS = (
    ("final", "program_log"),
    ("control", "control_program_log"),
    ("baseline", "baseline_program_log"),
)
#: The first record of ``%wpct_finish`` in a launcher program log, and of the control epilogue in
#: the control program log: the echoed call.
_LAUNCHER_FINISH_RECORD = r"MPRINT\(WPCT_FINISH\):"
_CONTROL_FINISH_CALL = r"\d+ +%wpct_oda_control_finish$"
#: Where an included copy ends in every program log: SAS's record that closes the %INCLUDE.
_INCLUDE_ENDING = r"NOTE: %INCLUDE \(level \d+\) ending\.$"
#: The bridge self-check's reason when a capture program log has no program region to read.
_BRIDGE_DIFFERS = (
    "5",
    "the manifest's bridge differs from the bridge recomputed from the bound log and listing",
)
#: A step of the included copy whose code opens it and prints one record.
_UNFINISHED_STEP = (
    "9001      +data work.after; set work.unfinished;",
    "NOTE: There were 4 observations read from the data set WORK.UNFINISHED.",
)
#: The reasons of a record that cannot be attributed in each of the three program logs.
_UNATTRIBUTABLE_REASONS = tuple(
    (
        "4",
        (
            f"{agreement}control agreement: the {name} program log holds 1 program record that "
            f"cannot be attributed to a step, the first at line {{{line}}}"
        ),
    )
    for agreement, name, line in (
        ("", "capture", "final"),
        ("", "control", "control"),
        ("baseline ", "capture", "baseline"),
        ("baseline ", "control", "control"),
    )
)


def _insert_lines(
    anchor: str, lines: Sequence[str], *, after: bool = False
) -> Callable[[str], str]:
    """Insert ``lines`` before, or with ``after`` after, the first log line ``anchor`` matches."""

    def transform(text: str) -> str:
        log = text.split("\n")
        at = next((number for number, line in enumerate(log) if re.match(anchor, line)), None)
        assert at is not None, f"log contract: no program log line matches {anchor!r}"
        position = at + 1 if after else at
        log[position:position] = lines
        return "\n".join(log)

    return transform


def _control_region_reasons(problem: str) -> tuple[tuple[str, str], ...]:
    """Every reason a control program log without a program region gives, ``problem`` saying
    why: control acceptance's own and its bridge scanner's, and control agreement's with the
    capture and with the baseline."""
    return (
        ("4", f"control: the control program log: {problem}"),
        ("4", "control: the bridge scanner finds 0 of the 15 checkpoints"),
        ("4", f"control agreement: the control program log: {problem}"),
        ("4", f"baseline control agreement: the control program log: {problem}"),
    )


def _in_every_program_log(
    transform: Callable[[str], str],
) -> tuple[tuple[str, str, Callable[[str], str]], ...]:
    return tuple((run, role, transform) for run, role in _PROGRAM_LOGS)


def _first_line(fixture: ReferenceFixture, run: str, role: str, pattern: str) -> int:
    """The 1-based number of the first line of a committed text artefact ``pattern`` matches."""
    text = fixture.path(fixture.row(run, role, "text")).read_bytes().decode("latin-1")
    lines = [line.rstrip("\r") for line in text.split("\n")]
    number = next((number for number, line in enumerate(lines, 1) if re.match(pattern, line)), None)
    assert number is not None, f"no line of the {run} {role} matches {pattern!r}"
    return number


@dataclass(frozen=True)
class _RegionCase:
    """Program-log edits (AAP 0.5.6: the program region and the attribution of its records) and
    what admission gives for them.

    ``edits`` holds ``(run, role, transform)``. ``reasons`` lists, as ``(row, text)``, every
    reason with a row, word for word; ``{name}`` in a text is the 1-based line of the edited log
    that ``lines[name]`` gives as ``(run, role, pattern)``: the first line the pattern matches.
    """

    edits: tuple[tuple[str, str, Callable[[str], str]], ...]
    verdict: str
    exit_code: int
    row: str
    reasons: tuple[tuple[str, str], ...] = ()
    lines: Mapping[str, tuple[str, str, str]] = field(default_factory=dict)


_REGION_CASES = [
    pytest.param(
        _RegionCase(
            (
                (
                    "final",
                    "program_log",
                    _insert_lines(_LAUNCHER_FINISH_RECORD, ("9001      +run;",), after=True),
                ),
            ),
            _BLOCKED,
            _STOP,
            "4",
            (
                (
                    "4",
                    (
                        "control agreement: the capture program log: the included copy continues "
                        "at line {copy}, after the first record of %wpct_finish at line {finish}"
                    ),
                ),
                _BRIDGE_DIFFERS,
            ),
            {
                "copy": ("final", "program_log", r"9001 +\+run;$"),
                "finish": ("final", "program_log", _LAUNCHER_FINISH_RECORD),
            },
        ),
        id="launcher_finish_followed_by_echoed_source",
    ),
    pytest.param(
        _RegionCase(
            (
                (
                    "control",
                    "control_program_log",
                    _insert_lines(_CONTROL_FINISH_CALL, ("9001      +run;",), after=True),
                ),
            ),
            _BLOCKED,
            _STOP,
            "4",
            _control_region_reasons(
                "the included copy continues at line {copy}, after the first record of the "
                "control epilogue at line {finish}"
            ),
            {
                "copy": ("control", "control_program_log", r"9001 +\+run;$"),
                "finish": ("control", "control_program_log", _CONTROL_FINISH_CALL),
            },
        ),
        id="control_epilogue_followed_by_echoed_source",
    ),
    pytest.param(
        _RegionCase(
            (
                (
                    "final",
                    "program_log",
                    _insert_lines(
                        r"MPRINT\(WPCT_FINISH\): +ods path ",
                        ("MPRINT(WPCT_FINISH):   options SYNTAXCHECK;",),
                        after=True,
                    ),
                ),
            ),
            _BLOCKED,
            _STOP,
            "4",
            (
                (
                    "4",
                    (
                        "control agreement: the capture program log: it holds 2 invocations of "
                        "%wpct_finish, the second at line {second}"
                    ),
                ),
                _BRIDGE_DIFFERS,
            ),
            {"second": ("final", "program_log", r"MPRINT\(WPCT_FINISH\): +options SYNTAXCHECK;$")},
        ),
        id="two_launcher_finishes",
    ),
    pytest.param(
        _RegionCase(
            (
                (
                    "control",
                    "control_program_log",
                    _insert_lines(
                        r"MPRINT\(WPCT_ODA_CONTROL_FINISH\): +ods path ",
                        (
                            "9002       %wpct_oda_control_finish",
                            "MPRINT(WPCT_ODA_CONTROL_FINISH):   options NOSYNTAXCHECK;",
                        ),
                        after=True,
                    ),
                ),
            ),
            _BLOCKED,
            _STOP,
            "4",
            _control_region_reasons(
                "it holds 2 invocations of the control epilogue, the second at line {second}"
            ),
            {"second": ("control", "control_program_log", r"9002 +%wpct_oda_control_finish$")},
        ),
        id="two_control_epilogues",
    ),
    pytest.param(
        _RegionCase(
            (
                (
                    "final",
                    "program_log",
                    _insert_lines(
                        r"MPRINT\(WPCT_FINISH\): +ods path ",
                        ("MPRINT(WPCT_ODA_CONTROL_FINISH):   options NOSYNTAXCHECK;",),
                        after=True,
                    ),
                ),
            ),
            _BLOCKED,
            _STOP,
            "4",
            (
                (
                    "4",
                    (
                        "control agreement: the capture program log: it holds a record of the "
                        "control epilogue, which no such run executes, at line {foreign}"
                    ),
                ),
                _BRIDGE_DIFFERS,
            ),
            {"foreign": ("final", "program_log", r"MPRINT\(WPCT_ODA_CONTROL_FINISH\):")},
        ),
        id="control_epilogue_in_a_launcher_log",
    ),
    pytest.param(
        _RegionCase(
            (
                (
                    "control",
                    "control_program_log",
                    _insert_lines(
                        r"MPRINT\(WPCT_ODA_CONTROL_FINISH\): +ods path ",
                        ("MPRINT(WPCT_FINISH):   options NOSYNTAXCHECK;",),
                        after=True,
                    ),
                ),
            ),
            _BLOCKED,
            _STOP,
            "4",
            _control_region_reasons(
                "it holds a record of %wpct_finish, which no such run executes, at line {foreign}"
            ),
            {"foreign": ("control", "control_program_log", _LAUNCHER_FINISH_RECORD)},
        ),
        id="launcher_finish_in_the_control_log",
    ),
    *(
        pytest.param(
            _RegionCase(
                _in_every_program_log(_insert_lines(_INCLUDE_ENDING, inserted)),
                _BLOCKED,
                _STOP,
                "4",
                _UNATTRIBUTABLE_REASONS,
                {
                    name: (run, role, re.escape(_UNFINISHED_STEP[1]))
                    for name, (run, role) in zip(("final", "control", "baseline"), _PROGRAM_LOGS)
                },
            ),
            id=name,
        )
        for name, inserted in (
            ("step_open_at_the_region_end", _UNFINISHED_STEP),
            (
                "step_abandoned_by_the_next_step",
                (
                    *_UNFINISHED_STEP,
                    "9002      +data work.next; set work.after; run;",
                    "NOTE: DATA statement used (Total process time):",
                ),
            ),
            (
                "step_completed_as_another_kind",
                (
                    "9001      +proc sort data=work.unfinished; by usubjid;",
                    _UNFINISHED_STEP[1],
                    "NOTE: DATA statement used (Total process time):",
                ),
            ),
        )
    ),
    *(
        pytest.param(
            _RegionCase(
                _in_every_program_log(_insert_lines(_INCLUDE_ENDING, inserted)),
                _EXACT,
                _PASS,
                "13",
            ),
            id=name,
        )
        for name, inserted in (
            (
                "global_statement_note_after_its_code",
                (
                    "9001      +%put NOTE: (WPCT TEST) a global note with 1 number;",
                    "NOTE: (WPCT TEST) a global note with 1 number",
                ),
            ),
            (
                "macro_put_note_after_its_call",
                (
                    "9001      +%assert_depend(vars=max_boxes_per_page);",
                    'NOTE: (ASSERT_DEPEND) PASS, found mac var MAX_BOXES_PER_PAGE with value "20"',
                ),
            ),
        )
    ),
]


@pytest.mark.parametrize("case", _REGION_CASES)
def test_program_region_boundary_and_record_attribution_decide_admission(
    case: _RegionCase, reference: ReferenceFixture, monkeypatch: pytest.MonkeyPatch
) -> None:
    """Control agreement reads each program log's region only up to the first record of its own
    run kind's finish, and attributes every program record in it to one step (AAP 0.5.6). The
    copy's source after that boundary, a second invocation of the finish or a record of the other
    run kind's finish rejects the region, naming the line; a record whose step never completes
    with its own process-time note before the next step or the region end cannot be attributed and
    rejects. A note a global statement or a macro's ``%put`` prints after its own code belongs to
    that code, so identical such notes in every log still agree."""
    reference.install_seam(monkeypatch)
    for run, role, transform in case.edits:
        reference.edit_text(run, role, transform)
    reference.reseal()
    result = _run(reference)

    numbers = {name: _first_line(reference, *located) for name, located in case.lines.items()}
    _assert_outcome(result, case.verdict, case.exit_code, row=case.row)
    found = [(reason.row, reason.text) for reason in result.reasons if reason.row is not None]
    expected = [(row, text.format(**numbers)) for row, text in case.reasons]
    assert sorted(found) == sorted(expected), found


_CAPTURE_FINISHED_RECORD = "NOTE: (WPCT CAPTURE) Capture finished with SYSCC={}: native copies."
_CAPTURE_FAILED_RECORD = "ERROR: (WPCT CAPTURE) Capture failed with SYSCC={}. See the ERROR lines."
_CONTROL_FINISHED_RECORD = "NOTE: (WPCT ODA) Control finished with SYSCC={}."
_CONTROL_HALTED_RECORD = "ERROR: (WPCT ODA) Control halted: CONTINUE=0."


@pytest.mark.parametrize(
    ("parser", "lines", "syscc", "holds"),
    [
        pytest.param("launcher", (_CAPTURE_FINISHED_RECORD.format(0),), 0, True, id="finished"),
        pytest.param(
            "launcher",
            (_CAPTURE_FINISHED_RECORD.format(0), _CAPTURE_FAILED_RECORD.format(8)),
            8,
            False,
            id="finished_then_failed",
        ),
        pytest.param(
            "launcher",
            (_CAPTURE_FAILED_RECORD.format(12), _CAPTURE_FINISHED_RECORD.format(0)),
            12,
            False,
            id="failed_then_finished",
        ),
        pytest.param(
            "launcher", (_CAPTURE_FINISHED_RECORD.format(4),), 4, False, id="finished_nonzero"
        ),
        pytest.param(
            "launcher",
            (_CAPTURE_FINISHED_RECORD.format(0), _CAPTURE_FINISHED_RECORD.format(0)),
            None,
            False,
            id="two_finished",
        ),
        pytest.param(
            "launcher", (_CAPTURE_FINISHED_RECORD.format("00"),), None, False, id="not_an_integer"
        ),
        pytest.param("launcher", (), None, False, id="no_record"),
        pytest.param("control", (_CONTROL_FINISHED_RECORD.format(0),), 0, True, id="control"),
        pytest.param(
            "control",
            (_CONTROL_FINISHED_RECORD.format(0), _CONTROL_HALTED_RECORD),
            None,
            False,
            id="control_finished_then_halted",
        ),
        pytest.param(
            "control",
            (_CONTROL_HALTED_RECORD, _CONTROL_FINISHED_RECORD.format(0)),
            None,
            False,
            id="control_halted_then_finished",
        ),
        pytest.param(
            "control", (_CONTROL_FINISHED_RECORD.format(4),), 4, False, id="control_nonzero"
        ),
    ],
)
def test_completion_records_give_the_syscc_their_check_reads(
    parser: str, lines: tuple[str, ...], syscc: int | None, holds: bool
) -> None:
    """The completion parsers (AAP 0.5.6, 0.8.4) return the condition's problems and the SYSCC
    together, so a check and the attempt record or manifest built from it cannot disagree: a
    failure or halted record beside a success record never yields SYSCC=0, and a record that
    does not print SAS's integer form yields none."""
    log = _lf_text(lines)
    record = (
        qualify.completion_record(log) if parser == "launcher" else qualify.control_completion(log)
    )

    assert record.syscc == syscc
    assert (not record.problems) is holds, record.problems
    if parser == "launcher":
        assert qualify.completion_status(log) == record.problems


_STAMP_HEADER = "The SAS System" + " " * 80 + "{stamp}   {page}"
_STAMPS = ("Wednesday, December  2, 2026 12:29:00 AM", "Thursday, December  3, 2026 01:15:07 PM")
_LISTING_BODY = (
    "",
    "The GLM Procedure",
    "TRTPN     0        0.00000000 B       .                .         .    ",
)


def _listing(stamp: str, *, body: Sequence[str] = _LISTING_BODY, two_line: bool = False) -> str:
    """Two listing pages as SAS prints them: each opens with its header (the stamp beside the title
    and page number, or for ``two_line`` on page 2 the title and page number line then a second
    title ending with the stamp), page 2 after a form feed."""
    pages = [_STAMP_HEADER.format(stamp=stamp, page=1), *body]
    if two_line:
        pages += ["\fBox Plot - a title too long for the stamp  2", f"Analysis Timepoint: X   {stamp}"]
    else:
        pages.append("\f" + _STAMP_HEADER.format(stamp=stamp, page=2))
    return _lf_text([*pages, *body])


@pytest.mark.parametrize(
    ("capture", "control", "phrases"),
    [
        pytest.param(_listing(_STAMPS[0]), _listing(_STAMPS[1]), (), id="one_line_headers"),
        pytest.param(
            _listing(_STAMPS[0], two_line=True),
            _listing(_STAMPS[1], two_line=True),
            (),
            id="two_line_header",
        ),
        pytest.param(
            _listing(_STAMPS[0]).replace("\n", "\r\n"), _listing(_STAMPS[1]), (), id="crlf_endings"
        ),
        pytest.param(
            _listing(_STAMPS[0], body=(*_LISTING_BODY, f"Run at {_STAMPS[0]}   3")),
            _listing(_STAMPS[1], body=(*_LISTING_BODY, f"Run at {_STAMPS[1]}   3")),
            ("the listings differ from body line 4 on",),
            id="body_line_with_a_stamp",
        ),
        pytest.param(
            _listing(_STAMPS[0], body=(*_LISTING_BODY, "TRTPN     54   ")),
            _listing(_STAMPS[0], body=(*_LISTING_BODY, "TRTPN     54")),
            ("the listings differ from body line 4 on",),
            id="trailing_blanks",
        ),
    ],
)
def test_listing_agreement_removes_only_page_headers(
    capture: str, control: str, phrases: tuple[str, ...]
) -> None:
    """Listings agree line for line once only the complete header at the top of each page is
    removed (AAP 0.5.6); a body line that prints a date-time stays, and trailing blanks count."""
    assert qualify.listing_agreement(capture, control) == phrases


#: The parameters of the default GLM in each stratum, the rows of its XPX and InvXPX with the
#: response, SAS-padded as ParameterEstimates prints CLASS levels, and the V7 matrix columns in
#: another storage order than the rows.
_MATRIX_PARAMETERS = (
    ("INTERCEPT", ""),
    ("BASE", ""),
    ("TRTPN", "0"),
    ("TRTPN", "54"),
    ("TRTPN", "81"),
)
_MATRIX_LABELS = ("Intercept", "BASE", "TRTPN     0", "TRTPN     54", "TRTPN     81", "CHG")
_MATRIX_COLUMNS = ("CHG", "TRTPN_81", "TRTPN_54", "TRTPN_0", "BASE", "Intercept")


def _synthetic_matrix(
    labels: Sequence[str], columns: Sequence[str], character: Sequence[str] = ()
) -> qualify._SasTable:
    """An admitted ``glm_invxpx``-shaped table holding the rows ``labels`` in each stratum, the
    numeric matrix columns ``columns`` and the character columns ``character``."""
    rows = [(paramcd, atptn, label) for paramcd, atptn in qualify.STRATA for label in labels]
    num = {"ATPTN": tuple(_bits(atptn) for _, atptn, _ in rows)}
    num.update({name.upper(): tuple(range(len(rows))) for name in columns})
    char = {
        "PARAMCD": tuple(paramcd for paramcd, _, _ in rows),
        "PARAMETER": tuple(label for _, _, label in rows),
    }
    char.update({name.upper(): ("",) * len(rows) for name in character})
    names = ("PARAMCD", "ATPTN", "Parameter", *columns, *character)
    return qualify._SasTable(
        name="glm_invxpx",
        spec=qualify.REFERENCE_TABLES["glm_invxpx"],
        stratum="",
        keys=tuple((paramcd, _bits(atptn), label) for paramcd, atptn, label in rows),
        num=MappingProxyType(num),
        char=MappingProxyType(char),
        native_order=tuple(range(len(rows))),
        names=MappingProxyType({name.upper(): name for name in names}),
    )


def _replaced(names: Sequence[str], old: str, new: str) -> tuple[str, ...]:
    return tuple(new if name == old else name for name in names)


@pytest.mark.parametrize(
    ("labels", "columns", "character", "parameters", "problem"),
    [
        pytest.param(
            _MATRIX_LABELS,
            _replaced(_MATRIX_COLUMNS, "BASE", "AGE"),
            (),
            _MATRIX_PARAMETERS,
            "its matrix columns do not bind one-to-one to its rows by label (columns naming no "
            "row: 1; rows naming no column: 1)",
            id="unrelated_column",
        ),
        pytest.param(
            _MATRIX_LABELS,
            (*_MATRIX_COLUMNS, "EXTRA"),
            (),
            _MATRIX_PARAMETERS,
            "(columns naming no row: 1; rows naming no column: 0)",
            id="extra_column",
        ),
        pytest.param(
            _MATRIX_LABELS,
            tuple(name for name in _MATRIX_COLUMNS if name != "CHG"),
            (),
            _MATRIX_PARAMETERS,
            "(columns naming no row: 0; rows naming no column: 1)",
            id="missing_response_column",
        ),
        pytest.param(
            _replaced(_MATRIX_LABELS, "CHG", "AVAL"),
            _MATRIX_COLUMNS,
            (),
            _MATRIX_PARAMETERS,
            "its rows are not the stratum's ParameterEstimates parameters and the response CHG, "
            "once each",
            id="no_response_row",
        ),
        pytest.param(
            (*_MATRIX_LABELS, "AGE"),
            (*_MATRIX_COLUMNS, "AGE"),
            (),
            _MATRIX_PARAMETERS,
            "its rows are not the stratum's ParameterEstimates parameters and the response CHG, "
            "once each",
            id="extra_parameter_row",
        ),
        pytest.param(
            (*_MATRIX_LABELS, "chg"),
            _MATRIX_COLUMNS,
            (),
            _MATRIX_PARAMETERS,
            "two Parameter labels name one parameter",
            id="two_response_rows",
        ),
        pytest.param(
            ("Intercept", "TRTPN     1", "TRTPN    -1", "CHG"),
            ("Intercept", "TRTPN_1", "TRTPN__1", "CHG"),
            (),
            (("INTERCEPT", ""), ("TRTPN", "1"), ("TRTPN", "-1")),
            "two Parameter labels collapse to one name, so no column binds them",
            id="labels_collapse",
        ),
        pytest.param(
            _MATRIX_LABELS,
            _replaced(_MATRIX_COLUMNS, "BASE", "TRTPN0"),
            (),
            _MATRIX_PARAMETERS,
            "two matrix columns collapse to one name, so no label binds them",
            id="columns_collapse",
        ),
        pytest.param(
            _replaced(_MATRIX_LABELS, "TRTPN     54", "TRTPN 5 4"),
            _MATRIX_COLUMNS,
            (),
            _MATRIX_PARAMETERS,
            "a Parameter label names no parameter",
            id="label_names_no_parameter",
        ),
        pytest.param(
            _MATRIX_LABELS,
            _MATRIX_COLUMNS,
            ("NOTE",),
            _MATRIX_PARAMETERS,
            "a matrix column is not numeric",
            id="character_matrix_column",
        ),
    ],
)
def test_matrix_binding_refuses_what_labels_cannot_bind(
    labels: Sequence[str],
    columns: Sequence[str],
    character: Sequence[str],
    parameters: Sequence[tuple[str, str]],
    problem: str,
) -> None:
    """XPX and InvXPX rows and columns bind to the stratum's parameters and the response only by
    label, one-to-one (AAP 0.5.4, 0.6.1): an unrelated, extra or missing column or row, labels or
    columns that collapse to one name, an unsplittable label or a character matrix column refuse
    the binding with a problem naming the table and the stratum, never a storage position."""
    label = _stratum_label(*qualify.STRATA[0])
    binding, text = qualify._bind_matrix(
        _synthetic_matrix(labels, columns, character), label, parameters, "CHG"
    )

    assert binding is None
    assert text.startswith(f"glm_invxpx ({label}): ") and problem in text, text


def test_matrix_binding_by_label() -> None:
    """Each stratum's rows bind the V7 matrix columns of their labels, whatever the storage order
    of either and the padding of the CLASS levels; the response row and column are the dependent's
    and the other stratum's rows are not read."""
    matrix = _synthetic_matrix(_MATRIX_LABELS, _MATRIX_COLUMNS)
    for offset, label in enumerate(_stratum_label(*stratum) for stratum in qualify.STRATA):
        binding, text = qualify._bind_matrix(matrix, label, _MATRIX_PARAMETERS, "CHG")

        assert (binding is not None, text) == (True, "")
        first = offset * len(_MATRIX_LABELS)
        assert dict(binding.rows) == {
            key: first + position for position, key in enumerate(_MATRIX_PARAMETERS)
        }
        assert dict(binding.columns) == {
            ("INTERCEPT", ""): "INTERCEPT",
            ("BASE", ""): "BASE",
            ("TRTPN", "0"): "TRTPN_0",
            ("TRTPN", "54"): "TRTPN_54",
            ("TRTPN", "81"): "TRTPN_81",
        }
        assert (binding.response_row, binding.response_column) == (first + 5, "CHG")


def _held_as_numbers(table: qualify._SasTable, column: str) -> qualify._SasTable:
    """``table`` with its character ``column`` held as patterns instead of text."""
    char = {name: values for name, values in table.char.items() if name != column}
    num = {**table.num, column: tuple(range(table.rows))}
    return replace(table, char=MappingProxyType(char), num=MappingProxyType(num))


def test_type_specific_readers_refuse_a_column_of_another_type() -> None:
    """The readers that take a column by its declared type fail closed on a column held as the
    other type, without raising: a numeric ``Parameter`` binds no matrix row and gives no
    parameter rows, and a numeric ``PARAMCD`` places no row in a stratum."""
    matrix = _synthetic_matrix(_MATRIX_LABELS, _MATRIX_COLUMNS)
    label = _stratum_label(*qualify.STRATA[0])
    numeric_parameter = _held_as_numbers(matrix, "PARAMETER")

    assert qualify._bind_matrix(numeric_parameter, label, _MATRIX_PARAMETERS, "CHG") == (
        None,
        f"glm_invxpx ({label}): there is no character Parameter column",
    )
    assert qualify._parameter_rows(numeric_parameter, label) is None
    numeric_stratum = _held_as_numbers(matrix, "PARAMCD")
    assert {qualify._row_stratum(numeric_stratum, row) for row in range(matrix.rows)} == {""}


# --- Staged copies, the settings copy and the instrumentation diff (AAP 0.5.2, 0.5.3, 0.5.8) ---

#: The baseline launcher's staged-copy inserts, as the launcher committed at build base writes
#: them: ParameterEstimates appended after line 280 (c) and css_stats after line 308 (d).
_LEGACY_INSERTS: Mapping[int, tuple[str, ...]] = MappingProxyType(
    {
        280: tuple(_append_block("pe", "parameter_estimates", "&css_pval_ds")),
        308: tuple(_append_block("stats", "css_stats", "css_stats")),
    }
)


def _program_lines(repo_paths: RepoPaths) -> list[str]:
    text = (repo_paths.repo_root / _PROGRAM_RELATIVE).read_bytes().decode("latin-1")
    return [line.rstrip("\r") for line in _lines(text)]


def _copy(
    attempt: str, folder: str, inserts: Mapping[int, Sequence[str]]
) -> Callable[[list[str]], list[str]]:
    return lambda program: _staged_copy(program, attempt, folder, inserts)


def _deleted_line(program: list[str]) -> list[str]:
    staged = _staged_copy(program, _ATTEMPTS["baseline"], "work", _LEGACY_INSERTS)
    del staged[149]
    return staged


def _other_folder_at_126(program: list[str]) -> list[str]:
    staged = _staged_copy(program, _ATTEMPTS["baseline"], "work", _LEGACY_INSERTS)
    staged[125] = staged[125].replace(_ATTEMPTS["baseline"], "baseline-02")
    return staged


def _replaced_line(
    inserts: Mapping[int, Sequence[str]], anchor: int, old: str, new: str
) -> Mapping[int, tuple[str, ...]]:
    lines = tuple(new if line == old else line for line in inserts[anchor])
    assert lines != tuple(inserts[anchor]), f"no inserted line after {anchor} is {old!r}"
    return {**inserts, anchor: lines}


@pytest.mark.parametrize(
    ("mode", "build", "phrases"),
    [
        pytest.param(
            "baseline", _copy(_ATTEMPTS["baseline"], "work", _LEGACY_INSERTS), (), id="baseline"
        ),
        pytest.param(
            "instrumented",
            _copy(_ATTEMPTS["final"], "work", {**_INSERTS, 280: _INSERTS[280][:-4]}),
            (
                (
                    "the insertion after line 280 (@@ -280,0 +283,45 @@) is not the permitted "
                    "instrumented insert: 45 lines where 49 are permitted"
                ),
            ),
            id="instrumented_without_the_glm_input_capture",
        ),
        pytest.param(
            "instrumented",
            _copy(
                _ATTEMPTS["final"],
                "work",
                {**_INSERTS, 308: (*_INSERTS[308], "proc datasets lib=work kill nolist; quit;")},
            ),
            (
                "the insertion after line 308 (@@ -308,0 ",
                "an inserted statement is not one of the capture statements that only observe",
            ),
            id="instrumented_with_an_extra_statement",
        ),
        pytest.param(
            "baseline",
            _copy(
                _ATTEMPTS["baseline"],
                "work",
                _replaced_line(
                    _LEGACY_INSERTS,
                    280,
                    '  PARAMCD = "&&paramcd_val&pdx";',
                    "  PARAMCD = upcase(PARAMCD);",
                ),
            ),
            (
                (
                    "is not the permitted baseline insert: 7 lines where 7 are permitted, the "
                    "first difference at its line 3"
                ),
                "an inserted statement is not one of the capture statements that only observe",
            ),
            id="baseline_assignment_from_a_function",
        ),
        pytest.param(
            "baseline",
            _copy(
                _ATTEMPTS["baseline"],
                "work",
                {**_LEGACY_INSERTS, 308: (*_LEGACY_INSERTS[308], "data css_stats;")},
            ),
            (
                "the insertion after line 308 (@@ -308,0 ",
                "an inserted statement writes a name outside work._wpct_* and wpctcap.*",
            ),
            id="baseline_writes_a_program_data_set",
        ),
        pytest.param(
            "baseline",
            _copy(_ATTEMPTS["baseline"], "work", _INSERTS),
            (
                "the baseline copy changes lines it may not change: @@ -262,0 ",
                "the baseline copy changes lines it may not change: @@ -274,0 ",
                "the insertion after line 280 (@@ -280,0 ",
                "the insertion after line 308 (@@ -308,0 ",
            ),
            id="instrumented_copy_as_a_baseline",
        ),
        pytest.param(
            "baseline",
            _copy(_ATTEMPTS["baseline"], "work", {280: _LEGACY_INSERTS[280]}),
            ("the baseline copy has no insertion after line 308",),
            id="baseline_without_insert_d",
        ),
        pytest.param(
            "baseline",
            _copy(
                _ATTEMPTS["baseline"],
                "work",
                {**_LEGACY_INSERTS, 200: ("data work._wpct_extra;", "set css_stats;", "run;")},
            ),
            ("the baseline copy changes lines it may not change: @@ -200,0 +201,3 @@",),
            id="insert_after_another_line",
        ),
        pytest.param(
            "baseline",
            _deleted_line,
            ("the baseline copy changes lines it may not change: @@ -150 ",),
            id="program_line_deleted",
        ),
        pytest.param(
            "control",
            _copy(_ATTEMPTS["control"], "control", {280: _LEGACY_INSERTS[280]}),
            ("the control copy changes lines it may not change: @@ -280,0 ",),
            id="control_copy_with_an_insert",
        ),
        pytest.param(
            "baseline",
            _copy(_ATTEMPTS["baseline"], "control", _LEGACY_INSERTS),
            ("line 126 is not replaced in the baseline form",),
            id="baseline_writing_the_control_folder",
        ),
        pytest.param(
            "baseline",
            _other_folder_at_126,
            ("lines 85 and 126 of the baseline copy name different attempt folders",),
            id="two_attempt_folders",
        ),
    ],
)
def test_staged_diff_holds_exactly_the_anchored_edits(
    mode: str,
    build: Callable[[list[str]], list[str]],
    phrases: tuple[str, ...],
    repo_paths: RepoPaths,
) -> None:
    """``check_staged_diff`` compares a staged copy with the permitted anchored edits of its kind
    (AAP 0.5.3, 0.5.6): lines 85 and 126 in the mode's form under one attempt folder, then after
    each anchor exactly the permitted lines, nothing elsewhere and no statement it does not
    recognize. Each problem names the hunk it concerns."""
    program = _program_lines(repo_paths)
    diff = qualify.unified_diff(
        _lf_text(program),
        _lf_text(build(program)),
        f"a/{_PROGRAM_RELATIVE}",
        f"b/{PROGRAM_07_02}_staged.sas",
    )

    problems = qualify.check_staged_diff(diff, mode)

    if not phrases:
        assert problems == ()
    for phrase in phrases:
        assert any(phrase in problem for problem in problems), (phrase, problems)
    assert len(problems) == len(phrases), problems


def _setting_edit(pattern: str, replacement: str) -> Callable[[str], str]:
    def edit(text: str) -> str:
        edited, count = re.subn(pattern, replacement, text, count=1, flags=re.MULTILINE)
        assert count == 1, f"the settings copy has no line matching {pattern}"
        return edited

    return edit


def _outside_the_block(text: str) -> str:
    lines = text.split("\n")
    for number in (1, 400):
        lines[number - 1] += " "
    return "\n".join(lines)


@pytest.mark.parametrize(
    ("edit", "attempt", "problems"),
    [
        pytest.param(lambda text: text, _ATTEMPTS["final"], [], id="nominal"),
        pytest.param(
            _setting_edit(r"^%let wpct_csvdir .*\n", ""),
            _ATTEMPTS["final"],
            [
                (
                    "the launcher settings hunk @@ -177,3 +177,2 @@ deletes or adds lines; the "
                    "settings copy only fills values"
                ),
                "the settings copy fills wpct_repo 0 times, not once",
                "the settings copy fills wpct_workdir 0 times, not once",
            ],
            id="wpct_csvdir_deleted",
        ),
        pytest.param(
            _setting_edit(r"^(%let wpct_numfmt\s*=\s*)BEST16\.;", r"\g<1>E32.17;"),
            _ATTEMPTS["final"],
            ["the settings copy fills wpct_numfmt 0 times, not once"],
            id="wpct_numfmt_left_committed",
        ),
        pytest.param(
            _setting_edit(r"^(%let wpct_encoding = )latin1;", r"\g<1>utf8;  "),
            _ATTEMPTS["final"],
            [
                (
                    "the launcher settings hunk @@ -180,2 +180,2 @@ changes a line other than "
                    "wpct_repo, wpct_workdir and wpct_numfmt"
                ),
                "the settings copy fills wpct_numfmt 0 times, not once",
            ],
            id="wpct_encoding_changed",
        ),
        pytest.param(
            _setting_edit(rf"/{_ATTEMPTS['final']}/work;", "/capture-09/work;"),
            _ATTEMPTS["final"],
            ["the settings copy's wpct_workdir is not <attempt>/work beside its wpct_repo"],
            id="wpct_workdir_under_another_folder",
        ),
        pytest.param(
            lambda text: text,
            "capture-02",
            ["the settings copy's attempt folder is not named after the attempt"],
            id="folder_of_another_attempt",
        ),
        pytest.param(
            _outside_the_block,
            _ATTEMPTS["final"],
            [
                (
                    "the launcher settings hunk @@ -1 +1 @@ lies outside lines 173-185, the "
                    "settings block"
                ),
                (
                    "the launcher settings hunk @@ -400 +400 @@ lies outside lines 173-185, the "
                    "settings block"
                ),
            ],
            id="two_lines_outside_the_block",
        ),
    ],
)
def test_settings_copy_fills_exactly_the_three_values(
    edit: Callable[[str], str], attempt: str, problems: list[str], repo_paths: RepoPaths
) -> None:
    """The settings copy differs from the committed launcher only in the values of wpct_repo,
    wpct_workdir and wpct_numfmt (AAP 0.5.2, 0.5.8): a deleted or other changed line, a value left
    unfilled, a folder of another attempt and each hunk outside lines 173-185 are problems, every
    hunk problem naming its range."""
    launcher = _git_blob(repo_paths.repo_root, _LAUNCHER_RELATIVE)
    uploaded = edit(_settings_copy(launcher, _ATTEMPTS["final"]).decode("latin-1"))
    data = uploaded.encode("latin-1")

    found = qualify.settings_copy_problems(
        launcher, data, qualify.launcher_settings_diff(launcher, data), _NUMFMT, attempt=attempt
    )

    assert found == problems


def _git_headers(diff: bytes) -> bytes:
    return (
        f"diff --git a/{_LAUNCHER_RELATIVE} b/{_LAUNCHER_RELATIVE}\nindex 11c51ef..1ebfe67 100644\n"
    ).encode("latin-1") + diff


@pytest.mark.parametrize(
    ("launcher_edit", "diff_edit", "runbook_edit", "phrases"),
    [
        pytest.param(None, None, None, (), id="nominal"),
        pytest.param(None, _git_headers, None, (), id="nominal_with_git_headers"),
        pytest.param(
            lambda data: b"/* another first line */\n" + data,
            None,
            None,
            ("does not run to the launcher of run.git_sha_tested",),
            id="launcher_of_another_revision",
        ),
        pytest.param(
            None,
            lambda diff: diff.replace(
                f"+++ b/{_LAUNCHER_RELATIVE}".encode("latin-1"), b"+++ b/other.sas"
            ),
            None,
            ("the launcher instrumentation diff has a file header that does not name the launcher",),
            id="file_header_of_another_file",
        ),
        pytest.param(
            None,
            None,
            lambda _runbook: b"",
            ("the launcher instrumentation diff differs from the RUNBOOK section 11 hunks",),
            id="runbook_without_section_11",
        ),
    ],
)
def test_instrumentation_diff_runs_to_the_tested_launcher(
    launcher_edit: Callable[[bytes], bytes] | None,
    diff_edit: Callable[[bytes], bytes] | None,
    runbook_edit: Callable[[bytes], bytes] | None,
    phrases: tuple[str, ...],
    repo_paths: RepoPaths,
) -> None:
    """The launcher instrumentation diff applies, hunk by hunk, to the launcher of the tested
    revision and equals the RUNBOOK section 11 hunks (AAP 0.5.8), so a diff copied from the
    RUNBOOK but running to another launcher, or naming another file, is refused."""
    launcher = _git_blob(repo_paths.repo_root, _LAUNCHER_RELATIVE)
    runbook = _git_blob(repo_paths.repo_root, _RUNBOOK_RELATIVE)
    diff = _runbook_diff(runbook)
    assert diff, "RUNBOOK section 11 records no launcher diff"

    problems = qualify._instrumentation_problems(
        launcher if launcher_edit is None else launcher_edit(launcher),
        diff if diff_edit is None else diff_edit(diff),
        runbook if runbook_edit is None else runbook_edit(runbook),
    )

    if not phrases:
        assert problems == []
    for phrase in phrases:
        assert any(phrase in problem for problem in problems), (phrase, problems)


_NO_BASELINE_REVISION = (
    "no ancestor of run.git_sha_tested has the launcher the instrumentation diff starts from"
)
_NOT_GITS_DIFF = (
    "the launcher instrumentation diff differs from the diff git computes from its baseline "
    "revision to run.git_sha_tested"
)
_NOT_THE_RUNBOOKS = "the launcher instrumentation diff differs from the RUNBOOK section 11 hunks"


def _first_removed_line_edited(text: str) -> str:
    """The first line the diff removes, changed, so the launcher it starts from is another."""
    lines = text.split("\n")
    body = next(n for n, line in enumerate(lines) if line.startswith("@@"))
    removed = next(n for n in range(body, len(lines)) if lines[n].startswith("-"))
    lines[removed] += " /* edited */"
    return "\n".join(lines)


def _first_hunk_extended(launcher: bytes) -> Callable[[str], str]:
    """The diff with its first hunk grown by the unchanged launcher line after it, removed and
    added again: the same launcher on both sides, in hunks git does not write."""

    def transform(text: str) -> str:
        lines = text.split("\n")
        body = next(n for n, line in enumerate(lines) if line.startswith("@@"))
        header = re.fullmatch(r"@@ -(\d+)(?:,(\d+))? \+(\d+)(?:,(\d+))? @@(.*)", lines[body])
        assert header is not None, lines[body]
        old_start, old_count = int(header[1]), 1 if header[2] is None else int(header[2])
        new_start, new_count = int(header[3]), 1 if header[4] is None else int(header[4])
        assert old_count and new_count, (
            "fixture contract: the first RUNBOOK section 11 hunk replaces launcher lines"
        )
        following = launcher.decode("latin-1").split("\n")[new_start - 1 + new_count]
        end = next(
            (n for n in range(body + 1, len(lines)) if not lines[n].startswith(("-", "+"))),
            len(lines),
        )
        lines[body] = f"@@ -{old_start},{old_count + 1} +{new_start},{new_count + 1} @@{header[5]}"
        lines.insert(body + 1 + old_count, f"-{following}")
        lines.insert(end + 1, f"+{following}")
        return "\n".join(lines)

    return transform


def _git_answering_except(subcommand: str, script: str) -> Callable[..., None]:
    """Put a git on ``PATH`` that runs ``script`` for ``subcommand`` and is the real git otherwise;
    ``<sleep>`` in ``script`` stands for the absolute path of sleep(1)."""

    def mutate(
        _fixture: ReferenceFixture, monkeypatch: pytest.MonkeyPatch, tmp_path: Path
    ) -> None:
        real, sleep = shutil.which("git"), shutil.which("sleep")
        assert real is not None and sleep is not None, _GIT_REQUIRED
        monkeypatch.setattr(qualify, "_GIT_TIMEOUT_SECONDS", 3)
        wrapper = (
            f'#!/bin/sh\nif [ "$3" = {subcommand} ]; then '
            f"{script.replace('<sleep>', shlex.quote(sleep))}; fi\n"
            f'exec {shlex.quote(real)} "$@"\n'
        )
        _git_on_path(monkeypatch, tmp_path / "bin", wrapper)

    return mutate


def _without_baseline_commit(
    fixture: ReferenceFixture, monkeypatch: pytest.MonkeyPatch, tmp_path: Path
) -> None:
    """Bind the fixture to a repository whose capture commit sits directly on the checkout's
    ``HEAD``, as the checkout's own history stands: no ancestor has the launcher the RUNBOOK
    section 11 diff starts from."""
    directory = tmp_path / "unbased"
    directory.mkdir()
    repository = build_fixture_repository(
        directory, RepoPaths.checkout().repo_root, baseline=False
    )
    repository.install(monkeypatch)
    fixture.manifest["run"]["git_sha_tested"] = repository.head
    fixture.write_manifest()


def _instrumentation_edit(
    transform: Callable[[str], str] | Callable[[bytes], Callable[[str], str]], *, launcher: bool
) -> Callable[..., None]:
    """Edit the committed instrumentation diff and its raw copy alike, then reseal; ``transform``
    is first given the launcher at ``git_sha_tested`` when ``launcher`` is true."""

    def mutate(fixture: ReferenceFixture, _monkeypatch: pytest.MonkeyPatch, _tmp: Path) -> None:
        tested = _git_blob(RepoPaths.checkout().repo_root, _LAUNCHER_RELATIVE)
        edit = transform(tested) if launcher else transform
        fixture.edit_text("final", "launcher_instrumentation_diff", edit)
        fixture.reseal()

    return mutate


@pytest.mark.parametrize(
    ("mutate", "verdict", "exit_code", "row", "reasons"),
    [
        pytest.param(lambda *_: None, "EXACT PASS", 0, "13", (), id="nominal_bound_to_baseline"),
        pytest.param(
            _without_baseline_commit,
            "BLOCKED",
            2,
            "5",
            (("5", _NO_BASELINE_REVISION),),
            id="old_side_in_no_ancestor",
        ),
        pytest.param(
            _instrumentation_edit(_first_removed_line_edited, launcher=False),
            "BLOCKED",
            2,
            "5",
            (("5", _NO_BASELINE_REVISION), ("5", _NOT_THE_RUNBOOKS)),
            id="removed_line_of_no_revision",
        ),
        pytest.param(
            _instrumentation_edit(_first_hunk_extended, launcher=True),
            "BLOCKED",
            2,
            "5",
            (("5", _NOT_GITS_DIFF), ("5", _NOT_THE_RUNBOOKS)),
            id="removed_lines_not_gits",
        ),
        pytest.param(
            _git_answering_except("log", "exec <sleep> 60"),
            "BLOCKED",
            2,
            "5",
            (
                (
                    "5",
                    (
                        "git cannot list the launcher's revisions up to run.git_sha_tested: git "
                        "did not finish within 3 s"
                    ),
                ),
            ),
            id="git_log_unanswered",
        ),
        pytest.param(
            _git_answering_except("diff", "exit 128"),
            "BLOCKED",
            2,
            "5",
            (
                (
                    "5",
                    (
                        "git cannot diff the launcher from the baseline revision to "
                        "run.git_sha_tested: git exited with status 128"
                    ),
                ),
            ),
            id="git_diff_failed",
        ),
    ],
)
def test_instrumentation_diff_is_bound_to_a_baseline_revision(
    mutate: Callable[[ReferenceFixture, pytest.MonkeyPatch, Path], None],
    verdict: str,
    exit_code: int,
    row: str,
    reasons: tuple[tuple[str, str], ...],
    reference: ReferenceFixture,
    monkeypatch: pytest.MonkeyPatch,
    tmp_path: Path,
) -> None:
    """Admission reverse-applies the committed launcher instrumentation diff to the launcher at
    ``git_sha_tested``, finds a commit at or before it with that launcher, and requires git's diff
    from that commit to ``git_sha_tested`` to equal the committed one byte for byte (AAP 0.5.5,
    0.5.8). The nominal diff, git's own from the fixture repository's baseline commit, is
    admitted. A launcher no ancestor holds, removed lines git would not write, and a git that does
    not answer or fails are each refused under row 5, naming the cause."""
    reference.install_seam(monkeypatch)
    mutate(reference, monkeypatch, tmp_path)

    result = _run(reference)

    _assert_outcome(result, verdict, exit_code, row=row)
    found = [(reason.row, reason.text) for reason in result.reasons if reason.row is not None]
    assert sorted(found) == sorted(reasons), found


def test_settings_hunks_outside_the_block_are_each_located(
    reference: ReferenceFixture, monkeypatch: pytest.MonkeyPatch, repo_paths: RepoPaths
) -> None:
    """Admission names each settings hunk outside the settings block by its range, one reason
    per hunk, and the run is BLOCKED under row 5 (AAP 0.5.8)."""
    reference.install_seam(monkeypatch)
    path = reference.path(reference.row("final", "launcher_uploaded", "text"))
    uploaded = _outside_the_block(path.read_bytes().decode("latin-1")).encode("latin-1")
    path.write_bytes(uploaded)
    launcher = _git_blob(repo_paths.repo_root, _LAUNCHER_RELATIVE)
    raw = qualify.launcher_settings_diff(launcher, uploaded).decode("latin-1")
    redacted = raw.replace(_RAW_VALUES["<ODA_HOME>"], "<ODA_HOME>")
    reference.edit_text(
        "final",
        "launcher_settings_diff",
        lambda text: redacted if "<ODA_HOME>" in text else raw,
    )
    reference.reseal()

    result = _run(reference)

    _assert_outcome(result, "BLOCKED", 2, row="5")
    outside = [reason.text for reason in result.reasons if "lies outside lines" in reason.text]
    assert outside == [
        "the launcher settings hunk @@ -1 +1 @@ lies outside lines 173-185, the settings block",
        (
            "the launcher settings hunk @@ -400 +400 @@ lies outside lines 173-185, the settings "
            "block"
        ),
    ]
    assert not any("differs from the raw settings diff" in r.text for r in result.reasons)


def _declared_columns_of(table: str) -> list[str]:
    """The columns ``table``'s reference table declares, as admission passes them to
    :func:`qualify.parse_hex16_file`."""
    return [column.name for column in qualify.REFERENCE_TABLES[table].columns]


def _pair_inputs(
    fixture: ReferenceFixture,
) -> tuple[qualify.HexTable, _Native, qualify.DecoderTable]:
    """The baseline css_anadata HEX16 file, its native pair and the final's verified decoder."""
    hex_table, problems = qualify.parse_hex16_file(
        fixture.path(fixture.row("baseline", "css_anadata", "hex16")).read_bytes(),
        qualify.REFERENCE_TABLES["css_anadata"].key,
        declared_columns=_declared_columns_of("css_anadata"),
    )
    assert hex_table is not None, problems
    decoder_hex, problems = qualify.parse_hex16_file(
        fixture.path(fixture.row("final", "decoder_check", "hex16")).read_bytes(),
        ("LABEL",),
        declared_columns=_declared_columns_of("decoder_check"),
    )
    assert decoder_hex is not None, problems
    decoder, problems = qualify.build_decoder_table(
        dict(zip((key[0] for key in decoder_hex.keys), decoder_hex.pattern_column("VALUE") or ())),
        fixture.native(fixture.row("final", "decoder_check", "sas7bdat")).table(),
    )
    assert decoder is not None, problems
    native = fixture.native(fixture.row("final", "css_anadata", "sas7bdat")).copy()
    return hex_table, native, decoder


def _first_cell(native: _Native, missing: bool) -> tuple[str, int]:
    """The first non-key numeric cell that is missing, or that holds a nonzero number."""
    return next(
        (column, row)
        for column, markers in native.markers.items()
        if column not in qualify.REFERENCE_TABLES["css_anadata"].key
        for row, marker in enumerate(markers)
        if (marker is not None) is missing and (missing or native.frame[column].iat[row] != 0)
    )


def _one_ulp(native: _Native) -> None:
    column, row = _first_cell(native, missing=False)
    native.frame.loc[native.frame.index[row], column] = _moved(native.frame[column].iat[row], 1)


def _one_code(native: _Native) -> None:
    column, row = _first_cell(native, missing=True)
    native.markers[column][row] = ".A"


def _every_code(native: _Native) -> None:
    for markers in native.markers.values():
        markers[:] = [".A" if marker == "." else marker for marker in markers]


def _finite_cell_missing(native: _Native) -> None:
    column, row = _first_cell(native, missing=False)
    native.markers[column][row] = "."


@pytest.mark.parametrize(
    ("edit", "verified", "phrases"),
    [
        pytest.param(None, False, (), id="own_table"),
        pytest.param(None, True, (), id="verified_decoder"),
        pytest.param(
            _one_ulp,
            False,
            ("css_anadata: the HEX16 and sas7bdat values disagree on 1 cell",),
            id="one_ulp",
        ),
        pytest.param(
            _one_code,
            False,
            ("do not give one pattern for each missing code and one code for each pattern",),
            id="two_codes_for_one_pattern",
        ),
        pytest.param(
            _finite_cell_missing,
            False,
            ("a cell missing in the native file holds a pattern that is not a NaN pattern",),
            id="missing_cell_with_finite_bits",
        ),
        pytest.param(_every_code, False, (), id="codes_relabelled_own_table"),
        pytest.param(
            _every_code,
            True,
            ("css_anadata: the HEX16 and sas7bdat values disagree on",),
            id="codes_relabelled_verified_decoder",
        ),
        pytest.param(
            "native",
            False,
            ("css_anadata: the native file is unavailable, so the pair cannot be cross-checked",),
            id="native_unavailable",
        ),
        pytest.param(
            "hex16",
            False,
            ("css_anadata: the HEX16 file is unavailable, so the pair cannot be cross-checked",),
            id="hex16_unavailable",
        ),
    ],
)
def test_baseline_pairs_are_cross_checked_without_and_with_the_decoder(
    edit: Callable[[_Native], None] | str | None,
    verified: bool,
    phrases: tuple[str, ...],
    reference: ReferenceFixture,
) -> None:
    """A baseline attempt's HEX16 job builds no decoder_check (AAP 0.5.4), so its native and HEX16
    pairs are cross-checked through a table of their own: keys both ways, the bits of every finite
    cell and one NaN pattern per missing code; the final's verified decoder then ties each code
    to SAS's pattern (AAP 0.6.3). A missing side fails closed."""
    hex_table, native, decoder = _pair_inputs(reference)
    if callable(edit):
        edit(native)

    problems = qualify.native_cross_check(
        "css_anadata",
        qualify.REFERENCE_TABLES["css_anadata"],
        "",
        None if edit == "hex16" else hex_table,
        None if edit == "native" else native.table(),
        decoder if verified else None,
    )

    if not phrases:
        assert problems == ()
    for phrase in phrases:
        assert any(phrase in problem for problem in problems), (phrase, problems)


def _flipped_means(cells: int) -> Callable[[ReferenceFixture], list[str]]:
    """The reasons of a run whose first ``cells`` Python ``css_stats`` means, all in the first
    pinned stratum, have their lowest bit flipped, with no evidence record."""

    def reasons(fixture: ReferenceFixture) -> list[str]:
        frame = fixture.python_tables["css_stats"]
        for row in range(cells):
            label = frame.index[row]
            frame.loc[label, "mean"] = _from_bits(_bits(frame.loc[label, "mean"]) ^ 1)
        return [reason.text for reason in _run(fixture).reasons]

    return reasons


def _duplicated_hex16_keys(copies: int) -> Callable[[ReferenceFixture], list[str]]:
    """The reasons of a run whose final ``summary_sums`` HEX16 file gives its next ``copies``
    records the first record's key."""

    def edit(header: list[str], records: list[list[str]]) -> None:
        for row in range(1, copies + 1):
            for name in ("PARAMCD", "ATPTN", "AVISITN", "TRTPN"):
                for column in (name, f"{name}_hex16"):
                    if column in header:
                        records[row][header.index(column)] = records[0][header.index(column)]

    def reasons(fixture: ReferenceFixture) -> list[str]:
        fixture.edit_hex16("final", "summary_sums", edit)
        fixture.reseal()
        return [reason.text for reason in _run(fixture).reasons]

    return reasons


def _program_log_errors(text: str) -> Callable[[ReferenceFixture], list[str]]:
    """The ERROR-line problems acceptance finds in a program log reading ``text``."""

    def reasons(_fixture: ReferenceFixture) -> list[str]:
        return list(qualify._error_line_problems((("program", text),)))

    return reasons


def _moved_native_sums(cells: int) -> Callable[[ReferenceFixture], list[str]]:
    """The reasons of a run whose final ``summary_sums`` native file, as the seam reads it, holds
    its first ``cells`` ``sum`` values one ULP away from their HEX16 bits."""

    def mutate(native: _Native) -> None:
        for row in range(cells):
            label = native.frame.index[row]
            native.frame.loc[label, "sum"] = _moved(float(native.frame.loc[label, "sum"]), 1)

    def reasons(fixture: ReferenceFixture) -> list[str]:
        fixture.set_native("final", "summary_sums", mutate)
        return [reason.text for reason in _run(fixture).reasons]

    return reasons


@pytest.mark.parametrize(
    ("reasons", "expected"),
    [
        pytest.param(
            _flipped_means(1),
            "css_stats: PROC SUMMARY statistic mean: DIABP/815: mean: 1 cell differs with no "
            "valid evidence record",
            id="one_differing_cell",
        ),
        pytest.param(
            _flipped_means(2),
            "css_stats: PROC SUMMARY statistic mean: DIABP/815: mean: 2 cells differ with no "
            "valid evidence record",
            id="two_differing_cells",
        ),
        pytest.param(
            _duplicated_hex16_keys(1),
            "final summary_sums: HEX16 file: 1 key is duplicated",
            id="one_duplicated_key",
        ),
        pytest.param(
            _duplicated_hex16_keys(2),
            "final summary_sums: HEX16 file: 2 keys are duplicated",
            id="two_duplicated_keys",
        ),
        pytest.param(
            _program_log_errors("NOTE: one\nERROR: first\n"),
            "the program log holds 1 line beginning ERROR, at line 2",
            id="one_error_line",
        ),
        pytest.param(
            _program_log_errors("ERROR: first\nNOTE: one\nERROR: second\n"),
            "the program log holds 2 lines beginning ERROR, the first at line 1",
            id="two_error_lines",
        ),
        pytest.param(
            _moved_native_sums(1),
            "summary_sums: the HEX16 and sas7bdat values disagree on 1 cell",
            id="one_disagreeing_cell",
        ),
        pytest.param(
            _moved_native_sums(2),
            "summary_sums: the HEX16 and sas7bdat values disagree on 2 cells",
            id="two_disagreeing_cells",
        ),
    ],
)
def test_count_phrases_agree_in_number(
    reasons: Callable[[ReferenceFixture], list[str]],
    expected: str,
    reference: ReferenceFixture,
    monkeypatch: pytest.MonkeyPatch,
) -> None:
    """A reason's count phrase agrees in number with its count: a count of one takes the singular
    noun and verb, any other count the plural, with the count first."""
    reference.install_seam(monkeypatch)

    texts = reasons(reference)

    assert expected in texts, texts


def test_reference_hashes_name_only_bound_paths(
    reference: ReferenceFixture, monkeypatch: pytest.MonkeyPatch
) -> None:
    """The committed files the report lists are those whose file was opened and matched its
    index row. A committed path holding a subject value fails the scan of the manifest and the
    index that list it, so none is listed
    (:func:`test_the_manifest_and_the_index_are_subject_scanned`)."""
    reference.install_seam(monkeypatch)
    stats_hex16 = reference.row("final", "css_stats", "hex16")
    altered = bytearray(reference.path(stats_hex16).read_bytes())
    altered[-2] = ord("1") if altered[-2] != ord("1") else ord("2")
    reference.path(stats_hex16).write_bytes(bytes(altered))

    result = _run(reference)

    paths = [path for path, _ in result.committed_files]
    assert stats_hex16["path"] not in paths
    assert reference.row("final", "css_stats", "csv")["path"] in paths



def _drop_lines(marker: str) -> Callable[[str], str]:
    """A text edit that removes every line holding ``marker``."""

    def transform(text: str) -> str:
        return "".join(line for line in text.splitlines(True) if marker not in line)

    return transform


def _second_release_record(text: str) -> str:
    """Repeat the program log's release record beneath itself, stating another SYSVLONG."""
    lines = text.splitlines(True)
    first = next(n for n, line in enumerate(lines) if f"SYSVLONG={_SYSVLONG} " in line)
    lines.insert(first + 1, lines[first].replace(_SYSVLONG, "9.04.01M0P000000"))
    return "".join(lines)


def _sas_edit(**values: str) -> Callable[[ReferenceFixture, _Context], None]:
    return _manifest_edit(lambda manifest: manifest["sas"].update(values))


@pytest.mark.parametrize(
    ("mutate", "verdict", "exit_code", "phrases", "labelled"),
    [
        pytest.param(
            _sas_edit(sysvlong="9.04.01M0P000000"),
            "BLOCKED",
            2,
            ("sas.sysvlong differs from the SYSVLONG the bound program log states",),
            False,
            id="manifest_sysvlong_disagrees",
        ),
        pytest.param(
            _sas_edit(sas_stat_release="15.0"),
            "BLOCKED",
            2,
            ("sas.sas_stat_release differs from the SAS/STAT release",),
            False,
            id="manifest_sas_stat_release_disagrees",
        ),
        pytest.param(
            _sas_edit(encoding="latin1"),
            "BLOCKED",
            2,
            ("sas.encoding differs from the SYSENCODING the bound program log states",),
            True,
            id="manifest_encoding_disagrees",
        ),
        pytest.param(
            _sas_edit(host="synthetic-other-host"),
            "BLOCKED",
            2,
            ("sas.host differs from the SYSHOSTNAME",),
            True,
            id="manifest_host_disagrees",
        ),
        pytest.param(
            _text_edit("final", "program_log", _drop_lines("SYSVLONG=")),
            "BLOCKED",
            2,
            (
                "sas.sysvlong is not corroborated: the bound program log states no SYSVLONG",
                "sas.encoding is not corroborated: the bound program log states no SYSENCODING",
            ),
            False,
            id="program_log_without_release_record",
        ),
        pytest.param(
            _text_edit("final", "program_log", _drop_lines("Custom version information")),
            "BLOCKED",
            2,
            ("sas.sas_stat_release is not corroborated",),
            False,
            id="program_log_without_sas_stat_line",
        ),
        pytest.param(
            _text_edit("final", "program_log", _second_release_record),
            "BLOCKED",
            2,
            ("sas.sysvlong differs from the SYSVLONG the bound program log states",),
            False,
            id="program_log_with_a_disagreeing_second_record",
        ),
        pytest.param(
            _text_edit(
                "final",
                "hex16_log",
                lambda text: text.replace(f"SYSHOSTNAME={_HOST}", "SYSHOSTNAME=synthetic-other"),
            ),
            "BLOCKED",
            2,
            ("sas.host differs from the SYSHOSTNAME",),
            True,
            id="hex16_log_states_another_host",
        ),
        pytest.param(
            _text_edit("final", "hex16_log", _drop_lines("SYSHOSTNAME=")),
            "EXACT PASS",
            0,
            (),
            True,
            id="hex16_log_without_host_record",
        ),
    ],
)
def test_release_encoding_and_host_are_corroborated(
    mutate: Callable[[ReferenceFixture, _Context], None],
    verdict: str,
    exit_code: int,
    phrases: tuple[str, ...],
    labelled: bool,
    reference: ReferenceFixture,
    monkeypatch: pytest.MonkeyPatch,
    capsys: pytest.CaptureFixture[str],
    tolerances: compare.Tolerances,
    listing_tables: Mapping[str, tuple[sas_reference.ListingTable, ...]],
) -> None:
    """Admission corroborates the manifest's ``sas`` block with the bound logs (AAP 0.5.4, 0.5.8).

    ``sysvlong``, ``sas_stat_release`` and ``encoding`` must equal every value the program log's
    environment record states, and ``host`` every host record of the HEX16 log; a HEX16 log with
    no host record leaves the host a recorded string. A missing or disagreeing record is a row-5
    reason naming the field and never its value, and the verdict line carries the release label
    only when both release fields are corroborated (AAP 0.6.4, 0.6.6).
    """
    reference.install_seam(monkeypatch)
    mutate(reference, _Context(tolerances, listing_tables))
    result = _run(reference)

    _assert_outcome(result, verdict, exit_code, row="5" if phrases else "13")
    for phrase in phrases:
        assert any(phrase in r.text for r in result.reasons if r.row == "5"), phrase
    environment = [r for r in result.reasons if r.text.startswith("sas.")]
    assert len(environment) == len(phrases), [r.text for r in environment]
    shown = "\n".join(r.text for r in environment)
    for value in ("9.04.01M0P000000", "15.0", "latin1", "synthetic-other"):
        assert value not in shown
    assert result.release == ((_SYSVLONG, _SAS_STAT) if labelled else None)
    code, out, err = _cli(_reference_argv(reference), capsys)
    assert code == exit_code, "\n".join(out + err)
    label = f" [SAS {_SYSVLONG}; SAS/STAT {_SAS_STAT}]" if labelled else ""
    assert out[1] == f"verdict: {verdict}{label}", "\n".join(out)


def _options_edit(**values: str) -> Callable[[ReferenceFixture, _Context], None]:
    return _manifest_edit(lambda manifest: manifest["sas"]["options"].update(values))


def _log_value(
    run: str, role: str, old: str, new: str
) -> Callable[[ReferenceFixture, _Context], None]:
    """Replace the one occurrence of ``old`` in the bound ``(run, role)`` log with ``new``."""

    def transform(text: str) -> str:
        assert text.count(old) == 1, f"{run} {role} holds {old!r} {text.count(old)} times"
        return text.replace(old, new)

    return _text_edit(run, role, transform)


def _unchanged(_fixture: ReferenceFixture, _context: _Context) -> None:
    """The nominal fixture as it stands."""


def _option_differs(option: str, record: str) -> tuple[str, str]:
    """The row-5 reason of a ``sas.options`` value the final program log's ``record`` contradicts."""
    return ("5", f"sas.options.{option} differs from the {record} the bound program log states")


def _option_unstated(option: str, record: str) -> tuple[str, str]:
    """The row-5 reason of a ``sas.options`` value whose ``record`` the final program log lacks."""
    return (
        "5",
        f"sas.options.{option} is not corroborated: the bound program log states no {record}",
    )


_CONTROL_LOCALE_DIFFERS = (
    "the LOCALE the bound control program log states differs from the final program log's"
)
_BASELINE_NUMFMT_DIFFERS = (
    "the WPCT_NUMFMT the bound baseline program log states differs from the final program log's"
)


@pytest.mark.parametrize(
    ("mutate", "verdict", "exit_code", "reasons"),
    [
        pytest.param(_unchanged, _EXACT, _PASS, (), id="nominal_admits"),
        pytest.param(
            _options_edit(ENCODING="LATIN1"),
            _BLOCKED,
            _STOP,
            (_option_differs("ENCODING", "ENCODING"),),
            id="manifest_encoding_option_disagrees",
        ),
        pytest.param(
            _options_edit(LOCALE="DE_DE"),
            _BLOCKED,
            _STOP,
            (_option_differs("LOCALE", "LOCALE"),),
            id="manifest_locale_disagrees",
        ),
        pytest.param(
            _options_edit(wpct_encoding="wlatin1"),
            _BLOCKED,
            _STOP,
            (_option_differs("wpct_encoding", "WPCT_ENCODING"),),
            id="manifest_wpct_encoding_disagrees",
        ),
        pytest.param(
            _options_edit(wpct_numfmt="E32.17"),
            _BLOCKED,
            _STOP,
            (
                # The settings copy fills wpct_numfmt, which the manifest must also name.
                ("5", "the settings copy's wpct_numfmt differs from the manifest's"),
                _option_differs("wpct_numfmt", "WPCT_NUMFMT"),
            ),
            id="manifest_wpct_numfmt_disagrees",
        ),
        pytest.param(
            _text_edit("final", "program_log", _drop_lines("WPCT_ENCODING=")),
            _BLOCKED,
            _STOP,
            (
                _option_unstated("wpct_encoding", "WPCT_ENCODING"),
                _option_unstated("wpct_numfmt", "WPCT_NUMFMT"),
            ),
            id="program_log_without_settings_record",
        ),
        pytest.param(
            _text_edit("final", "program_log", _drop_lines(" LOCALE=")),
            _BLOCKED,
            _STOP,
            (_option_unstated("ENCODING", "ENCODING"), _option_unstated("LOCALE", "LOCALE")),
            id="program_log_without_encoding_and_locale_record",
        ),
        pytest.param(
            _log_value("control", "control_program_log", "LOCALE=EN_US", "LOCALE=DE_DE"),
            _BLOCKED,
            _STOP,
            (("5", _CONTROL_LOCALE_DIFFERS),),
            id="control_locale_differs",
        ),
        pytest.param(
            _text_edit("control", "control_program_log", _drop_lines("SYSVLONG=")),
            _BLOCKED,
            _STOP,
            (
                ("5", "the bound control program log states no SYSVLONG"),
                ("5", "the bound control program log states no SYSENCODING"),
            ),
            id="control_program_log_without_release_record",
        ),
        pytest.param(
            _log_value(
                "baseline", "baseline_program_log", f"WPCT_NUMFMT={_NUMFMT}", "WPCT_NUMFMT=E32.17"
            ),
            _BLOCKED,
            _STOP,
            (("5", _BASELINE_NUMFMT_DIFFERS),),
            id="baseline_numfmt_differs",
        ),
        pytest.param(
            _text_edit("baseline", "baseline_program_log", _drop_lines("WPCT_ENCODING=")),
            _BLOCKED,
            _STOP,
            (("5", "the bound baseline program log states no WPCT_NUMFMT"),),
            id="baseline_program_log_without_settings_record",
        ),
    ],
)
def test_options_and_bound_run_environments_are_corroborated(
    mutate: Callable[[ReferenceFixture, _Context], None],
    verdict: str,
    exit_code: int,
    reasons: tuple[tuple[str, str], ...],
    reference: ReferenceFixture,
    monkeypatch: pytest.MonkeyPatch,
    tolerances: compare.Tolerances,
    listing_tables: Mapping[str, tuple[sas_reference.ListingTable, ...]],
) -> None:
    """Admission holds ``sas.options`` and the bound runs to the bound program logs (AAP 0.5.5,
    0.5.6, 0.5.8).

    The manifest's ``ENCODING``, ``LOCALE``, ``wpct_encoding`` and ``wpct_numfmt`` must equal what
    the launcher's records in the final program log state [WPCT-F.07.02_capture.sas:1168-1170],
    and a missing record is a reason of its own. The bound control program log must state the
    final run's SYSVLONG, SYSENCODING, ENCODING and LOCALE, and the bound baseline program log
    those and its WPCT_NUMFMT (``qualify.environment_agreement``, which the driver's binding also
    applies). Each is a row-5 reason naming the field and never its value; every other reason
    stays as in the nominal fixture.
    """
    reference.install_seam(monkeypatch)
    mutate(reference, _Context(tolerances, listing_tables))
    result = _run(reference)

    _assert_outcome(result, verdict, exit_code, row="5" if reasons else "13")
    decisive = [(r.row, r.text) for r in result.reasons if r.kind != "warning"]
    assert decisive == list(reasons), decisive
    shown = "\n".join(r.text for r in result.reasons)
    for value in ("LATIN1", "DE_DE", "wlatin1", "E32.17"):
        assert value not in shown
    assert result.release == (_SYSVLONG, _SAS_STAT)


def _under(path: str | None, folder: str) -> bool:
    return path is not None and (path == folder or path.startswith(f"{folder}{os.sep}"))


def _opened_path(path: object, dir_fd: int | None = None) -> str | None:
    """The real path an open or listing call names; a descriptor or a ``dir_fd``-relative name is
    resolved through ``/proc/self/fd`` (Linux)."""
    try:
        if isinstance(path, int):
            return os.path.realpath(os.readlink(f"/proc/self/fd/{path}"))
        text = os.fsdecode(path)  # type: ignore[arg-type]
        if dir_fd is not None and not os.path.isabs(text):
            text = os.path.join(os.readlink(f"/proc/self/fd/{dir_fd}"), text)
        return os.path.realpath(text)
    except (OSError, TypeError, ValueError):
        return None


@pytest.mark.parametrize(
    ("gate", "closeout", "phrase"),
    [
        pytest.param("blocked", None, _GATE_BLOCKED, id="gate_blocked"),
        pytest.param("capture", "blocked", _CLOSEOUT_BLOCKED, id="closeout_blocked"),
    ],
)
def test_gate_blocked_report_never_opens_a_present_folder(
    gate: str,
    closeout: str | None,
    phrase: str,
    reference: ReferenceFixture,
    monkeypatch: pytest.MonkeyPatch,
    capsys: pytest.CaptureFixture[str],
    write_paths: RepoPaths,
    repo_paths: RepoPaths,
    file_state: Callable[[str | Path], Any],
) -> None:
    """Row 0: in report mode a run record whose gate decided ``blocked``, or whose gate decided
    ``capture`` and whose close-out decided ``blocked``, gives BLOCKED, exit 2, and neither
    ``--references`` nor ``--external-evidence`` is ever opened, though a valid folder and store
    stand there."""
    reference.install_seam(monkeypatch)
    record = reference.run_record(gate, closeout=closeout)
    checkout_report = file_state(repo_paths.report_file)
    folders = (os.path.realpath(reference.references), os.path.realpath(reference.external))
    touched: list[str] = []
    called: list[str] = []

    def note(path: str | None) -> None:
        if any(_under(path, folder) for folder in folders):
            touched.append(str(path))

    real_open, real_builtin_open = os.open, builtins.open
    real_listdir, real_scandir = os.listdir, os.scandir

    def spy_open(path: Any, flags: int, mode: int = 0o777, *, dir_fd: int | None = None) -> int:
        note(_opened_path(path, dir_fd))
        return real_open(path, flags, mode, dir_fd=dir_fd)

    def spy_builtin_open(file: Any, *args: Any, **kwargs: Any) -> Any:
        note(_opened_path(file))
        return real_builtin_open(file, *args, **kwargs)

    def spy_listdir(path: Any = ".") -> list[str]:
        note(_opened_path(path))
        return real_listdir(path)

    def spy_scandir(path: Any = ".") -> Iterator[os.DirEntry[str]]:
        note(_opened_path(path))
        return real_scandir(path)

    def spy(name: str) -> Callable[..., Any]:
        target = getattr(qualify, name)

        def wrapper(*args: Any, **kwargs: Any) -> Any:
            called.append(name)
            return target(*args, **kwargs)

        return wrapper

    with monkeypatch.context() as patched:
        patched.setattr(qualify, "RepoPaths", SimpleNamespace(checkout=lambda: write_paths))
        for name in ("_read_native", "validate_references", "admit_references"):
            patched.setattr(qualify, name, spy(name))
        patched.setattr(os, "open", spy_open)
        patched.setattr(builtins, "open", spy_builtin_open)
        patched.setattr(io, "open", spy_builtin_open)
        patched.setattr(os, "listdir", spy_listdir)
        patched.setattr(os, "scandir", spy_scandir)
        code, out, err = _cli(
            [*_reference_argv(reference), "--report", "--run-record", str(record)], capsys
        )

    assert code == _STOP, "\n".join(out + err)
    assert f"verdict: {_BLOCKED}" in out
    assert "references: none admitted" in out
    assert touched == [] and called == []
    section = write_paths.report_file.read_text(encoding="utf-8").split(_QUALIFICATION_TITLE, 1)[1]
    assert f"**{_BLOCKED}**" in section and "- References: none admitted" in section
    assert file_state(repo_paths.report_file) == checkout_report
    result = _run(reference, run_record=record)
    _assert_outcome(result, _BLOCKED, _STOP, row="0", phrase=phrase)


@pytest.mark.parametrize("option", ["--references", "--external-evidence"])
@pytest.mark.parametrize("placement", ["is_exports", "holds_exports"])
def test_gate_blocked_fallback_never_reads_default_exports_inside_a_store(
    option: str,
    placement: str,
    reference: ReferenceFixture,
    monkeypatch: pytest.MonkeyPatch,
    capsys: pytest.CaptureFixture[str],
    tmp_path: Path,
    write_paths: RepoPaths,
    repo_paths: RepoPaths,
    file_state: Callable[[str | Path], Any],
) -> None:
    """Row 0 admits nothing, so the ``--json`` tolerance result and the report's existing sections
    fall back to the default export directory; where ``--references`` or ``--external-evidence``
    is or holds that directory, a stand-in for it under ``tmp_path``, nothing under either store
    is opened or listed, and its exports are unavailable as absent files are: the malformed export
    standing there neither leaves the tolerance result null nor carries the sections (AAP 0.4.5,
    0.6.7)."""
    reference.install_seam(monkeypatch)
    record = reference.run_record("blocked")
    checkout_report = file_state(repo_paths.report_file)
    holder = tmp_path / "store"
    exports = holder / "sas_exports"
    exports.mkdir(parents=True)
    # Read, this headerless export raises InputDataError, which no fresh result survives.
    (exports / schemas.SAS_EXPORT_FILES[0]).write_bytes(b"")
    monkeypatch.setattr(RepoPaths, "sas_exports_dir", property(lambda _paths: exports))
    argv = _reference_argv(reference)
    argv[argv.index(option) + 1] = str(exports if placement == "is_exports" else holder)
    folders = tuple(
        os.path.realpath(argv[argv.index(name) + 1])
        for name in ("--references", "--external-evidence")
    )
    target = tmp_path / "q.json"
    touched: list[str] = []

    def note(path: str | None) -> None:
        if any(_under(path, folder) for folder in folders):
            touched.append(str(path))

    real_open, real_builtin_open, real_path_open = os.open, builtins.open, Path.open
    real_listdir, real_scandir = os.listdir, os.scandir

    def spy_open(path: Any, flags: int, mode: int = 0o777, *, dir_fd: int | None = None) -> int:
        note(_opened_path(path, dir_fd))
        return real_open(path, flags, mode, dir_fd=dir_fd)

    def spy_builtin_open(file: Any, *args: Any, **kwargs: Any) -> Any:
        note(_opened_path(file))
        return real_builtin_open(file, *args, **kwargs)

    def spy_path_open(path: Path, *args: Any, **kwargs: Any) -> Any:
        # Python 3.10's Path.open calls the io.open its accessor bound at import, which no patch
        # of io.open reaches, and the export loader reads through Path.open.
        note(_opened_path(path))
        return real_path_open(path, *args, **kwargs)

    def spy_listdir(path: Any = ".") -> list[str]:
        note(_opened_path(path))
        return real_listdir(path)

    def spy_scandir(path: Any = ".") -> Iterator[os.DirEntry[str]]:
        note(_opened_path(path))
        return real_scandir(path)

    with monkeypatch.context() as patched:
        patched.setattr(qualify, "RepoPaths", SimpleNamespace(checkout=lambda: write_paths))
        patched.setattr(os, "open", spy_open)
        patched.setattr(builtins, "open", spy_builtin_open)
        patched.setattr(io, "open", spy_builtin_open)
        patched.setattr(Path, "open", spy_path_open)
        patched.setattr(os, "listdir", spy_listdir)
        patched.setattr(os, "scandir", spy_scandir)
        code, out, err = _cli(
            [*argv, "--json", str(target), "--report", "--run-record", str(record)], capsys
        )

    assert code == _STOP, "\n".join(out + err)
    assert f"verdict: {_BLOCKED}" in out and "references: none admitted" in out
    assert _errors(err) == [], err
    assert touched == []
    counts = json.loads(target.read_text(encoding="ascii"))["tolerance_result"]
    assert counts is not None and set(counts) == set(compare.STATUSES), counts
    lines = _section(write_paths.report_file).splitlines()
    assert not any(line.startswith("The sections above are carried") for line in lines)
    tolerance = next(line for line in lines if line.startswith("- Tolerance result ("))
    assert "unavailable" not in tolerance, tolerance
    assert file_state(repo_paths.report_file) == checkout_report


# --- Admission: table shapes, the column catalog and the decoder (AAP 0.5.4, 0.5.7, 0.6.3) ------

_FIRST_LABEL = _stratum_label(*qualify.STRATA[0])
_FIRST_GLM_INPUT = _glm_input_name(*qualify.STRATA[0])
_OTHER_STRATUM = {"PARAMCD": qualify.STRATA[1][0], "ATPTN": qualify.STRATA[1][1]}


def _edit_glm_input(
    fixture: ReferenceFixture, rows: Sequence[int] | None, values: Mapping[str, object]
) -> None:
    """Set ``values`` in ``rows`` (every row for ``None``) of the first stratum's ``glm_input``
    HEX16 and native files alike, then reseal. A numeric key's text and ``<KEY>_hex16`` change
    together; a numeric ``None`` is the missing code ``.``."""

    def hex_edit(header: list[str], records: list[list[str]]) -> None:
        for row in range(len(records)) if rows is None else rows:
            for column, value in values.items():
                if isinstance(value, str):
                    records[row][header.index(column)] = value
                    continue
                pattern = _MISSING_PATTERNS["."] if value is None else _bits(value)
                if f"{column}_hex16" in header:
                    records[row][header.index(column)] = _int_text(value)
                    records[row][header.index(f"{column}_hex16")] = _hex16(pattern)
                else:
                    records[row][header.index(column)] = _hex16(pattern)

    def native_edit(native: _Native) -> None:
        for row in range(len(native.frame)) if rows is None else rows:
            for column, value in values.items():
                if isinstance(value, str):
                    native.frame.loc[row, column] = value
                    continue
                native.frame.loc[row, column] = math.nan if value is None else float(value)
                native.markers[column][row] = "." if value is None else None

    options = {"role": "glm_input", "stratum": _FIRST_LABEL}
    fixture.edit_hex16("final", _FIRST_GLM_INPUT, hex_edit, **options)
    fixture.set_native("final", _FIRST_GLM_INPUT, native_edit, **options)
    fixture.reseal()


_OUTSIDE = f"rows lie outside its bound stratum {_FIRST_LABEL}"
_NOT_A_PERMUTATION = "its _WPCT_SEQ is not a permutation of 1 to"


@pytest.mark.parametrize(
    ("rows", "values", "phrase"),
    [
        pytest.param([0], _OTHER_STRATUM, f"{_OUTSIDE} (1 of ", id="one_row_of_another_stratum"),
        pytest.param(None, _OTHER_STRATUM, _OUTSIDE, id="every_row_of_another_stratum"),
        pytest.param([1], {"_WPCT_SEQ": 1.0}, _NOT_A_PERMUTATION, id="sequence_repeated"),
        pytest.param([0], {"_WPCT_SEQ": 1.5}, _NOT_A_PERMUTATION, id="sequence_not_integer"),
        pytest.param([0], {"_WPCT_SEQ": 0.0}, _NOT_A_PERMUTATION, id="sequence_out_of_range"),
        pytest.param([0], {"_WPCT_SEQ": None}, _NOT_A_PERMUTATION, id="sequence_missing"),
    ],
)
def test_glm_input_rows_are_their_stratum_in_sas_record_order(
    rows: Sequence[int] | None,
    values: Mapping[str, object],
    phrase: str,
    reference: ReferenceFixture,
    monkeypatch: pytest.MonkeyPatch,
) -> None:
    """A ``glm_input`` file of its pinned size is admitted only when every row's key carries its
    bound PARAMCD/ATPTN stratum and ``_WPCT_SEQ`` numbers the rows 1 to that size, each once;
    otherwise row 4 (Shapes), with a reason that names no record key."""
    reference.install_seam(monkeypatch)
    _edit_glm_input(reference, rows, values)
    result = _run(reference)

    _assert_outcome(result, "BLOCKED", 2, row="4", phrase=f"{_FIRST_GLM_INPUT}: {phrase}")
    shown = " ".join(reason.text for reason in result.reasons)
    assert not any(value in shown for value in _subject_values(reference))


def _declare_keys(path: str, keys: Sequence[str]) -> Callable[[ReferenceFixture], None]:
    def mutate(fixture: ReferenceFixture) -> None:
        fixture.file_meta[path]["keys"] = list(keys)
        fixture.reseal()

    return mutate


def _drop_last_final_row(table: str) -> Callable[[ReferenceFixture], None]:
    """Drop the last row of a final table from its HEX16, CSV and native files alike, so the
    folder stays self-consistent but holds fewer rows than the pinned count."""

    def drop(native: _Native) -> None:
        native.frame = native.frame.iloc[:-1].reset_index(drop=True)
        native.markers = {name: values[:-1] for name, values in native.markers.items()}

    def mutate(fixture: ReferenceFixture) -> None:
        fixture.edit_hex16("final", table, lambda _header, records: records.pop(), baseline=False)
        path = fixture.path(fixture.row("final", table, "csv"))
        header, records = _read_csv(path)
        _write_csv(path, header, records[:-1])
        fixture.set_native("final", table, drop)
        fixture.reseal()

    return mutate


def _drop_last_baseline_row(table: str) -> Callable[[ReferenceFixture], None]:
    def mutate(fixture: ReferenceFixture) -> None:
        fixture.edit_hex16("baseline", table, lambda _header, records: records.pop())
        fixture.reseal()

    return mutate


@pytest.mark.parametrize(
    ("mutate", "row", "phrase"),
    [
        pytest.param(
            _declare_keys(f"{PROGRAM_07_02}_css_stats.hex16.csv", ["PARAMCD", "ATPTN", "AVISITN"]),
            "5",
            "final css_stats hex16: the manifest's keys are not the key PARAMCD ATPTN AVISITN "
            "TRTPN",
            id="hex16_table_keys_incomplete",
        ),
        pytest.param(
            _declare_keys("parameter_estimates.sas7bdat", ["ATPTN", "PARAMCD", "Parameter"]),
            "5",
            "final parameter_estimates sas7bdat: the manifest's keys are not the key PARAMCD "
            "ATPTN Parameter",
            id="native_table_keys_reordered",
        ),
        pytest.param(
            _declare_keys(_CATALOG_NAME, ["role", "run", "table", "column"]),
            "5",
            "final external_columns csv: the manifest's keys are not the key role run table "
            "stratum column",
            id="catalog_keys_incomplete",
        ),
        pytest.param(
            _drop_last_final_row("summary_sums"),
            "4",
            "summary_sums: native and HEX16 rows differ from the",
            id="committed_table_short_of_its_pinned_rows",
        ),
        pytest.param(
            _drop_last_baseline_row("parameter_estimates"),
            "4",
            "baseline parameter_estimates: HEX16 rows differ from the",
            id="baseline_hex16_short_of_its_pinned_rows",
        ),
    ],
)
def test_committed_keys_and_pinned_shapes_in_both_scopes(
    mutate: Callable[[ReferenceFixture], None],
    row: str,
    phrase: str,
    reference: ReferenceFixture,
    monkeypatch: pytest.MonkeyPatch,
) -> None:
    """Each committed manifest entry declares exactly its bound table's key, and each committed
    table holds its pinned rows: a self-consistent folder that breaks either is refused by
    ``validate_references(scope="committed")`` and by full admission alike (AAP 0.6.4)."""
    reference.install_seam(monkeypatch)
    mutate(reference)

    committed = qualify.validate_references(reference.references, scope="committed")
    assert any(phrase in reason.text for reason in committed), [r.text for r in committed]
    _assert_outcome(_run(reference), "BLOCKED", 2, row=row, phrase=phrase)


def _numbers_in_hex16(column: str) -> Callable[[list[str], list[list[str]]], None]:
    """A HEX16 edit storing the character key ``column`` as the numbers 1 to the row count, in
    file order: its key text as the native file's text of each number, and a ``<column>_hex16``
    counterpart holding its bits."""

    def edit(header: list[str], records: list[list[str]]) -> None:
        at = header.index(column)
        header.append(f"{column}_hex16")
        for position, record in enumerate(records):
            record[at] = str(float(position + 1))
            record.append(_hex16(_bits(float(position + 1))))

    return edit


def _numbers_in_native(column: str) -> Callable[[_Native], None]:
    """The native edit agreeing with :func:`_numbers_in_hex16`: ``column`` stored as the numbers 1
    to the row count, in row order, as a numeric column 8 bytes wide."""

    def edit(native: _Native) -> None:
        native.frame[column] = [float(position + 1) for position in range(len(native.frame))]
        native.markers[column] = [None] * len(native.frame)
        native.columns = [
            qualify.NativeColumn(entry.name, "num", 8) if entry.name == column else entry
            for entry in native.columns
        ]

    return edit


def _text_stored_as_numbers(table: str, column: str) -> Callable[[ReferenceFixture], None]:
    """Store the character ``column`` of the final ``table`` as the numbers 1 to its row count,
    alike in its native file and its HEX16 file (key text and a ``<column>_hex16`` counterpart),
    and in its column catalog row for an external table, then reseal: the pair agrees cell by cell
    and only the declared type is broken. A baseline HEX16 counterpart gets the same edit, so
    baseline agreement holds."""

    def mutate(fixture: ReferenceFixture) -> None:
        fixture.edit_hex16("final", table, _numbers_in_hex16(column))
        fixture.set_native("final", table, _numbers_in_native(column))
        _catalog_column_type(fixture, table, column)
        fixture.reseal()

    return mutate


def _catalog_column_type(fixture: ReferenceFixture, table: str, column: str) -> None:
    """For an external ``table``, set the ``external_columns.csv`` type and width of ``column`` to
    those its final native file now stores; a committed table has no catalog row."""
    if qualify.REFERENCE_TABLES[table].committed:
        return
    stored = next(
        entry
        for entry in fixture.native(fixture.row("final", table, "sas7bdat")).columns
        if entry.name == column
    )
    path = fixture.references / _CATALOG_NAME
    header, records = _read_csv(path)
    for record in records:
        if (record[header.index("table")], record[header.index("column")]) == (table, column):
            record[header.index("type")] = stored.type
            record[header.index("length")] = str(stored.length)
    _write_csv(path, header, records)


def _text_in_hex16(column: str) -> Callable[[list[str], list[list[str]]], None]:
    """A HEX16 edit storing the numeric key ``column`` as text: its ``<column>_hex16`` counterpart
    dropped and each key text written as ``T`` and the number, as :func:`_text_in_native` stores
    it, so no key text is a number."""

    def edit(header: list[str], records: list[list[str]]) -> None:
        drop = header.index(f"{column}_hex16")
        del header[drop]
        at = header.index(column)
        for record in records:
            del record[drop]
            record[at] = f"T{record[at]}"

    return edit


def _text_in_native(column: str) -> Callable[[_Native], None]:
    """The native edit agreeing with :func:`_text_in_hex16`: the numeric key ``column`` stored as
    character, each value as ``T`` and its integer text, as wide as its longest text."""

    def edit(native: _Native) -> None:
        texts = [f"T{_int_text(value)}" for value in native.frame[column]]
        native.frame[column] = texts
        del native.markers[column]
        native.columns = [
            qualify.NativeColumn(entry.name, "char", max(map(len, texts)))
            if entry.name == column
            else entry
            for entry in native.columns
        ]

    return edit


def _numbers_stored_as_text(table: str, column: str) -> Callable[[ReferenceFixture], None]:
    """Store the numeric key ``column`` of the final ``table`` as text that is no number, alike in
    its native file and its HEX16 file, and in its column catalog row for an external table, then
    reseal: the pair agrees cell by cell and only the declared type is broken, so reading the key
    by that type would convert text to a number. A baseline HEX16 counterpart gets the same
    edit."""

    def mutate(fixture: ReferenceFixture) -> None:
        fixture.edit_hex16("final", table, _text_in_hex16(column))
        fixture.set_native("final", table, _text_in_native(column))
        _catalog_column_type(fixture, table, column)
        fixture.reseal()

    return mutate


@pytest.mark.parametrize(
    ("table", "column"),
    [
        pytest.param("glm_xpx", "Parameter", id="xpx_parameter_numeric"),
        pytest.param("glm_invxpx", "Parameter", id="invxpx_parameter_numeric"),
        pytest.param("parameter_estimates", "Parameter", id="estimates_parameter_numeric"),
        pytest.param("css_anadata", "USUBJID", id="anadata_subject_key_numeric"),
        pytest.param("css_anadata", "PARAMCD", id="anadata_stratum_key_numeric"),
    ],
)
def test_wrongly_typed_native_column_is_refused_before_any_check_reads_it(
    table: str, column: str, reference: ReferenceFixture, monkeypatch: pytest.MonkeyPatch
) -> None:
    """A character column that a native and HEX16 pair stores consistently, but as numbers, is a
    shape difference (AAP 0.5.6 Shapes, row 4) naming the table and the column; the table is
    withdrawn before the matrix binding, aliasing, stratum counts or the subject scan read it by
    its declared type, so admission gives BLOCKED with exit 2 and never raises."""
    reference.install_seam(monkeypatch)
    _text_stored_as_numbers(table, column)(reference)

    result = _run(reference)

    phrase = f"{table}: column {column} is stored as num, not as the declared char"
    _assert_outcome(result, _BLOCKED, _STOP, row="4", phrase=phrase)
    shown = " ".join(reason.text for reason in result.reasons)
    assert not any(value in shown for value in _subject_values(reference))


@pytest.mark.parametrize(
    ("table", "column"),
    [
        pytest.param("css_stats", "ATPTN", id="stats_stratum_key_text"),
        pytest.param("css_stats", "AVISITN", id="stats_visit_key_text"),
        pytest.param("summary_sums", "TRTPN", id="sums_treatment_key_text"),
        pytest.param("css_anadata", "ATPTN", id="anadata_stratum_key_text"),
    ],
)
def test_wrongly_typed_numeric_key_is_refused_before_any_pairing(
    table: str, column: str, reference: ReferenceFixture, monkeypatch: pytest.MonkeyPatch
) -> None:
    """A numeric key that a native and HEX16 pair stores consistently, but as text that is no
    number, is a shape difference naming the table and the declared column (AAP 0.5.6 Shapes,
    row 4). Admission refuses the native file before pairing it, so no key text is converted to a
    number; the table is not admitted and the run gives BLOCKED with exit 2. The public native
    cross-check the capture driver calls refuses the pair with the same problem, through the
    verified decoder or the pair's own table, and returns it instead of raising (AAP 0.6.3)."""
    reference.install_seam(monkeypatch)
    _numbers_stored_as_text(table, column)(reference)

    result = _run(reference)

    phrase = f"{table}: column {column} is stored as char, not as the declared num"
    _assert_outcome(result, _BLOCKED, _STOP, row="4", phrase=phrase)
    spec = qualify.REFERENCE_TABLES[table]
    hex_table, problems = qualify.parse_hex16_file(
        reference.path(reference.row("final", table, "hex16")).read_bytes(),
        spec.key,
        declared_columns=_declared_columns_of(table),
    )
    assert hex_table is not None, problems
    native = reference.native(reference.row("final", table, "sas7bdat")).table()
    for decoder in (_pair_inputs(reference)[2], None):
        assert qualify.native_cross_check(table, spec, "", hex_table, native, decoder) == (phrase,)


def _subject_named_column(
    table: str, kind: str, width: int, subject: str = "USUBJID"
) -> Callable[[ReferenceFixture], str]:
    """Add to the final ``table`` a stored column named with a ``subject`` value of the external
    store, ``kind`` and ``width`` bytes wide: numeric in its native file and its HEX16 file alike,
    or character in its native file alone, and listed in the column catalog for an external
    table; then reseal and return the value."""

    def mutate(fixture: ReferenceFixture) -> str:
        value = min(str(entry) for entry in fixture.python_tables["css_anadata"][subject])
        rows = len(fixture.native(fixture.row("final", table, "sas7bdat")).frame)
        numbers = [float(position + 1) for position in range(rows)]

        def native(entry: _Native) -> None:
            entry.frame[value] = numbers if kind == "num" else ["x"] * rows
            if kind == "num":
                entry.markers[value] = [None] * rows
            entry.columns.append(qualify.NativeColumn(value, kind, width))

        def hex16(header: list[str], records: list[list[str]]) -> None:
            header.append(value)
            for record, number in zip(records, numbers, strict=True):
                record.append(_hex16(_bits(number)))

        fixture.set_native("final", table, native)
        if kind == "num":
            fixture.edit_hex16("final", table, hex16, baseline=False)
        if not qualify.REFERENCE_TABLES[table].committed:
            path = fixture.references / _CATALOG_NAME
            header, records = _read_csv(path)
            added = {"role": table, "run": "final", "table": table, "stratum": ""}
            added.update(column=value, type=kind, length=str(width))
            _write_csv(path, header, [*records, [added[name] for name in header]])
        fixture.reseal()
        return value

    return mutate


_SHORT_UNDECLARED = (
    "css_stats: 1 undeclared column is stored in fewer than 8 bytes and is compared as its 8-byte "
    "in-memory pattern"
)
_CATALOG_UNDECLARED = (
    "external_columns.csv does not describe exactly the columns and types of the final "
    "css_anadata: 1 undeclared column"
)


@pytest.mark.parametrize(
    ("mutate", "phrases"),
    [
        pytest.param(
            _subject_named_column("css_stats", "num", 8),
            ("css_stats: 1 stored column is not a declared column",),
            id="numeric_pair",
        ),
        pytest.param(
            _subject_named_column("css_stats", "num", 4),
            ("css_stats: 1 stored column is not a declared column", _SHORT_UNDECLARED),
            id="short_numeric_pair",
        ),
        pytest.param(
            _subject_named_column("css_stats", "char", 1),
            ("css_stats: 1 stored column is not a declared column",),
            id="character_native_column",
        ),
        pytest.param(
            _subject_named_column("glm_xpx", "char", 1),
            (
                "glm_xpx: 1 matrix column is not numeric",
                "glm_xpx: it holds 7 matrix columns, not the 6 of its rows per stratum",
            ),
            id="character_matrix_column",
        ),
        pytest.param(
            # A STUDYID value is a SAS name, so the catalog row naming it is well formed.
            _subject_named_column("css_anadata", "char", 1, subject="STUDYID"),
            ("css_anadata: 1 stored column is not a declared column", _CATALOG_UNDECLARED),
            id="external_column_in_the_catalog",
        ),
    ],
)
def test_a_stored_column_the_table_does_not_declare_is_counted_never_named(
    mutate: Callable[[ReferenceFixture], str],
    phrases: tuple[str, ...],
    reference: ReferenceFixture,
    monkeypatch: pytest.MonkeyPatch,
    capsys: pytest.CaptureFixture[str],
    tmp_path: Path,
    write_paths: RepoPaths,
) -> None:
    """A native column the reference table does not declare is the file's own: the shape problems,
    the cross-check's warnings and the column-catalog reasons count it and never name it, so a
    column named with a subject value of the external store gives BLOCKED with exit 2 while no
    reason, stdout or stderr line, ``--json`` text or report text shows the value (AAP 0.5.6
    Shapes, 0.6.3, 0.6.4, 0.8.3)."""
    reference.install_seam(monkeypatch)
    value = mutate(reference)
    record = reference.run_record("capture")
    target = tmp_path / "result.json"

    result = _run(reference)
    argv = [*_reference_argv(reference), "--json", str(target)]
    with monkeypatch.context() as patched:
        patched.setattr(qualify, "RepoPaths", SimpleNamespace(checkout=lambda: write_paths))
        code, out, err = _cli([*argv, "--report", "--run-record", str(record)], capsys)

    _assert_outcome(result, _BLOCKED, _STOP, row="4", phrase=phrases[0])
    texts = [reason.text for reason in result.reasons]
    assert all(any(phrase in text for text in texts) for phrase in phrases), texts
    assert code == _STOP, "\n".join(out + err)
    assert any(line.startswith(f"verdict: {_BLOCKED}") for line in out), "\n".join(out)
    report = write_paths.report_file.read_text(encoding="utf-8")
    shown = [*texts, *out, *err, target.read_text(encoding="ascii"), report]
    assert not [text for text in shown if value in text]


def _studyid_named_header(
    table: str, file_format: str, cell: str
) -> Callable[[ReferenceFixture], str]:
    """Add to the final ``table``'s ``file_format`` file, HEX16 or CSV, a header column named with
    a STUDYID value of the external store and holding ``cell`` in every row, as a supplier could;
    a HEX16 edit reaches its baseline counterpart alike. Reseal and return the value."""

    def mutate(fixture: ReferenceFixture) -> str:
        value = min(str(entry) for entry in fixture.python_tables["css_anadata"]["STUDYID"])

        def edit(header: list[str], records: list[list[str]]) -> None:
            header.append(value)
            for record in records:
                record.append(cell)

        if file_format == "hex16":
            fixture.edit_hex16("final", table, edit)
        else:
            path = fixture.path(fixture.row("final", table, file_format))
            header, records = _read_csv(path)
            edit(header, records)
            _write_csv(path, header, records)
        fixture.reseal()
        return value

    return mutate


@pytest.mark.parametrize(
    ("mutate", "row", "phrases"),
    [
        pytest.param(
            _studyid_named_header("css_stats", "hex16", "not hex digits"),
            "5",
            (
                (
                    "final css_stats: 1 undeclared HEX16 column holds 60 values that are not 16 "
                    "hex digits"
                ),
            ),
            id="hex16_column_not_hex",
        ),
        pytest.param(
            _studyid_named_header("css_stats", "hex16", _hex16(_bits(1.0))),
            "5",
            ("css_stats: 1 HEX16 column has no numeric native column",),
            id="hex16_column_valid_hex",
        ),
        pytest.param(
            _studyid_named_header("glm_xpx", "csv", "not a number"),
            "5",
            (
                (
                    "final glm_xpx CSV: dynamic header columns: 7, not the 6 design and response "
                    "columns"
                ),
                "final glm_xpx CSV: 1 undeclared column: 12 cells are not numbers",
            ),
            id="matrix_csv_column_not_a_number",
        ),
        pytest.param(
            _studyid_named_header("css_stats", "csv", "1"),
            "5",
            ("final css_stats CSV: header columns the export does not write: 1",),
            id="export_csv_column",
        ),
    ],
)
def test_a_header_column_the_table_does_not_declare_is_counted_never_named(
    mutate: Callable[[ReferenceFixture], str],
    row: str,
    phrases: tuple[str, ...],
    reference: ReferenceFixture,
    monkeypatch: pytest.MonkeyPatch,
    capsys: pytest.CaptureFixture[str],
    tmp_path: Path,
    write_paths: RepoPaths,
) -> None:
    """A HEX16 or CSV header column the reference table does not declare is the file's own: the
    HEX16 digit check, the native cross-check and the CSV checks count it and never name it, so a
    column named with a STUDYID value of the external store, in a consistently resealed folder,
    gives BLOCKED with exit 2 while no reason, stdout or stderr line, ``--json`` text or report
    text shows the value (AAP 0.5.7, 0.6.4, 0.8.3)."""
    reference.install_seam(monkeypatch)
    value = mutate(reference)
    record = reference.run_record("capture")
    target = tmp_path / "result.json"

    result = _run(reference)
    argv = [*_reference_argv(reference), "--json", str(target)]
    with monkeypatch.context() as patched:
        patched.setattr(qualify, "RepoPaths", SimpleNamespace(checkout=lambda: write_paths))
        code, out, err = _cli([*argv, "--report", "--run-record", str(record)], capsys)

    _assert_outcome(result, _BLOCKED, _STOP, row=row, phrase=phrases[0])
    texts = [reason.text for reason in result.reasons]
    assert all(any(phrase in text for text in texts) for phrase in phrases), texts
    assert code == _STOP, "\n".join(out + err)
    assert any(line.startswith(f"verdict: {_BLOCKED}") for line in out), "\n".join(out)
    report = write_paths.report_file.read_text(encoding="utf-8")
    shown = [*texts, *out, *err, target.read_text(encoding="ascii"), report]
    assert not [text for text in shown if value in text]


_UNDECLARED_HEX16 = "1 undeclared HEX16 column holds 1 value that is not 16 hex digits"


@pytest.mark.parametrize(
    ("table", "column", "declared", "problem"),
    [
        pytest.param(
            "css_stats",
            "mean",
            True,
            "HEX16 column mean: 1 value is not 16 hex digits",
            id="declared_column",
        ),
        pytest.param(
            "css_stats",
            "AVISITN_hex16",
            True,
            "HEX16 column AVISITN_hex16: 1 value is not 16 hex digits",
            id="numeric_key_counterpart",
        ),
        pytest.param("glm_xpx", "", True, _UNDECLARED_HEX16, id="matrix_column"),
        pytest.param("css_stats", "mean", False, _UNDECLARED_HEX16, id="nothing_declared"),
    ],
)
def test_hex16_digit_problems_name_only_declared_columns(
    table: str, column: str, declared: bool, problem: str, reference: ReferenceFixture
) -> None:
    """``parse_hex16_file`` names a pattern column whose cell is not 16 hex digits only when the
    table declares it, or declares the numeric key it is the ``_hex16`` counterpart of; an XPX
    matrix column, whose name is a SAS parameter label, and any column of a call that declares
    none are counted (AAP 0.5.7, 0.6.4)."""
    spec = qualify.REFERENCE_TABLES[table]
    header, records = _read_csv(reference.path(reference.row("final", table, "hex16")))
    fixed = {name.upper() for name in _declared_columns_of(table)}
    name = column or next(
        name
        for name in header[len(spec.key) :]
        if name.upper() not in fixed and not name.upper().endswith("_HEX16")
    )
    records[0][header.index(name)] = "not hex digits"
    options = {"declared_columns": _declared_columns_of(table)} if declared else {}

    hex_table, problems = qualify.parse_hex16_file(_csv_bytes(header, records), spec.key, **options)

    assert hex_table is None
    assert problems == (problem,)



def _catalog_edit(
    table: str, column: str, action: str, field_name: str = "", text: str = ""
) -> Callable[[ReferenceFixture], None]:
    """Edit the one ``external_columns.csv`` row of ``table``'s ``column`` and reseal: ``set`` its
    ``field_name`` to ``text``, ``drop`` it, ``repeat`` it, or ``move`` it to the committed
    ``css_stats`` table, which no external native file is."""

    def mutate(fixture: ReferenceFixture) -> None:
        path = fixture.references / _CATALOG_NAME
        header, records = _read_csv(path)
        found = [
            position
            for position, record in enumerate(records)
            if (record[header.index("table")], record[header.index("column")]) == (table, column)
        ]
        assert len(found) == 1, f"{table}.{column}: {len(found)} catalog rows"
        record = records[found[0]]
        if action == "set":
            record[header.index(field_name)] = text
        elif action == "drop":
            del records[found[0]]
        elif action == "repeat":
            records.insert(found[0], list(record))
        else:
            moved = dict(zip(header, record, strict=True))
            moved.update(role="css_stats", table="css_stats", stratum="")
            records.append([moved[name] for name in header])
        _write_csv(path, header, records)
        fixture.reseal()

    return mutate


_NOT_EXACT = "external_columns.csv does not describe exactly the columns and types of the final"


@pytest.mark.parametrize(
    ("mutate", "phrase"),
    [
        pytest.param(
            _catalog_edit("css_anadata", "BASE", "move"),
            "external_columns.csv has 1 row on no external native table",
            id="row_on_a_committed_table",
        ),
        pytest.param(
            _catalog_edit(_FIRST_GLM_INPUT, "_WPCT_SEQ", "repeat"),
            f"lists a column of the final {_FIRST_GLM_INPUT} ({_FIRST_LABEL}) more than once: "
            "_WPCT_SEQ",
            id="column_repeated",
        ),
        pytest.param(
            _catalog_edit("css_anadata", "BASE", "drop"),
            f"{_NOT_EXACT} css_anadata: BASE",
            id="column_missing",
        ),
        pytest.param(
            _catalog_edit("css_anadata", "BASE", "set", "type", "char"),
            f"{_NOT_EXACT} css_anadata: BASE",
            id="column_type_differs",
        ),
        pytest.param(
            _catalog_edit("css_anadata", "BASE", "set", "column", "1BASE"),
            "malformed row",
            id="column_name_not_a_sas_name",
        ),
        pytest.param(
            _catalog_edit("css_anadata", "BASE", "set", "length", "2"),
            "malformed row",
            id="numeric_width_below_three",
        ),
        pytest.param(
            _catalog_edit("css_anadata", "USUBJID", "set", "length", "0"),
            "malformed row",
            id="character_width_zero",
        ),
        pytest.param(
            _catalog_edit("css_anadata", "BASE", "set", "length", "9" * 5000),
            "malformed row",
            id="width_beyond_integer_conversion",
        ),
    ],
)
def test_column_catalog_describes_exactly_the_external_tables(
    mutate: Callable[[ReferenceFixture], None],
    phrase: str,
    reference: ReferenceFixture,
    monkeypatch: pytest.MonkeyPatch,
) -> None:
    """Every ``external_columns.csv`` row names an external native table, a SAS column name, a
    type and a width SAS stores, and each external table's columns are listed once each with their
    reference types: anything else is a column-catalog mismatch (row 5) in both scopes, never an
    exception or a silently unused row (AAP 0.5.8, 0.6.3)."""
    reference.install_seam(monkeypatch)
    mutate(reference)

    committed = qualify.validate_references(reference.references, scope="committed")
    assert any(phrase in reason.text for reason in committed), [r.text for r in committed]
    _assert_outcome(_run(reference), "BLOCKED", 2, row="5", phrase=phrase)


#: The reason a committed CSV that is no SAS table gives, after the label of its role, when its
#: manifest ``columns`` are not those :func:`qualify.metadata_csv_columns` computes from its bytes.
_METADATA_COLUMNS = (
    "the manifest's columns are not the file's header, each column char and as long as its "
    "longest value"
)


def _header_counted(columns: list[dict[str, Any]]) -> None:
    """Every width at least as long as its column's name: the declaration of a writer that counts
    the header row."""
    for column in columns:
        column["length"] = max(column["length"], len(column["name"]))


def _first_column_numeric(columns: list[dict[str, Any]]) -> None:
    columns[0]["type"] = "num"


def _first_columns_swapped(columns: list[dict[str, Any]]) -> None:
    columns[0], columns[1] = columns[1], columns[0]


@pytest.mark.parametrize(
    ("path", "label"),
    [
        pytest.param(_INDEX_NAME, "the evidence index", id="evidence_index"),
        pytest.param(_CATALOG_NAME, "final external_columns csv", id="external_columns"),
        pytest.param(_FINDINGS_NAME, "final triage_findings csv", id="triage_findings"),
    ],
)
@pytest.mark.parametrize(
    "change",
    [
        pytest.param(_header_counted, id="header_counted"),
        pytest.param(_first_column_numeric, id="numeric_type"),
        pytest.param(_first_columns_swapped, id="columns_reordered"),
    ],
)
def test_manifest_columns_of_metadata_csvs_are_bound_to_their_bytes(
    path: str,
    label: str,
    change: Callable[[list[dict[str, Any]]], None],
    reference: ReferenceFixture,
    monkeypatch: pytest.MonkeyPatch,
) -> None:
    """The manifest ``columns`` of ``evidence_index.csv``, ``external_columns.csv`` and
    ``triage_findings.csv`` are exactly those :func:`qualify.metadata_csv_columns` computes from the
    file's bytes. The fixture's declaration passes; one that departs from it in a width, a type or
    the column order, under a manifest whose every digest still holds and with the file unchanged,
    is a column-catalog mismatch naming the file's role, in both scopes (row 5, AAP 0.5.8,
    0.6.3)."""
    reference.install_seam(monkeypatch)
    if path == _FINDINGS_NAME:
        reference.add_triage_findings([])
    entry = _manifest_entry(reference, path)
    data = (reference.references / path).read_bytes()
    assert entry["columns"] == qualify.metadata_csv_columns(data)
    assert qualify.validate_references(reference.references, scope="committed") == ()
    declared = copy.deepcopy(entry["columns"])
    change(entry["columns"])
    assert entry["columns"] != declared, f"the change leaves the {path} declaration as it was"
    reference.write_manifest()

    assert (reference.references / path).read_bytes() == data
    phrase = f"{label}: {_METADATA_COLUMNS}"
    committed = qualify.validate_references(reference.references, scope="committed")
    assert [(reason.row, reason.text) for reason in committed] == [("5", phrase)]
    _assert_outcome(_run(reference), _BLOCKED, _STOP, row="5", phrase=phrase)


#: The one reason a failed decoder check adds for the pairs whose missing cells it leaves
#: undecodable.
_UNDECODED = "missing cells cannot be decoded: the decoder check did not pass"


@pytest.mark.parametrize(
    ("label", "pattern", "phrase"),
    [
        pytest.param(
            "-0",
            0,
            "decoder check failed: the value labelled -0 has another pattern",
            id="finite_value_given_another_pattern",
        ),
        pytest.param(
            ".B",
            _MISSING_PATTERNS[".A"],
            "decoder check failed: the missing codes do not give distinct patterns",
            id="two_missing_codes_given_one_pattern",
        ),
    ],
)
def test_failed_decoder_check_is_reported_without_a_cascade(
    label: str,
    pattern: int,
    phrase: str,
    reference: ReferenceFixture,
    monkeypatch: pytest.MonkeyPatch,
) -> None:
    """A failed decoder check stands as row 5 with one reason that no missing cell can be decoded,
    each pair's missing cells being checked only against one another and the checks that read
    HEX16 values not evaluated. No other table is said to disagree with its native file and no
    matrix, GLM input or aliasing reason follows from it, in either scope (AAP 0.5.7, 0.6.3,
    0.6.4)."""
    reference.install_seam(monkeypatch)
    reference.set_hex_cell("final", "decoder_check", {"LABEL": label}, "VALUE", pattern)
    reference.reseal()

    committed = qualify.validate_references(reference.references, scope="committed")
    admission = qualify.admit_references(
        reference.references, external_evidence=reference.external
    )
    assert admission.evidence is not None and not admission.evidence.aliasing
    result = _run(reference)
    _assert_outcome(result, "BLOCKED", 2, row="5", phrase=phrase)
    for texts in (
        [reason.text for reason in committed],
        [reason.text for reason in result.reasons if reason.row is not None],
    ):
        assert phrase in texts, texts
        assert sum(_UNDECODED in text for text in texts) == 1, texts
        assert all(
            text.startswith(("decoder check failed:", "decoder_check:", _UNDECODED))
            for text in texts
        ), texts


#: The texts the launcher records from the program's PROC GLM with its default settings
#: [whitepapers/WPCT/WPCT-F.07.02.sas:111-120,268-279].
_PINNED_WHERE, _PINNED_CLASS, _PINNED_MODEL = (
    "avisitn = 99",
    'trtpn (ref="0")',
    "chg = base trtpn / solution",
)


@pytest.mark.parametrize(
    ("where", "class_text", "model", "unpinned"),
    [
        pytest.param(_PINNED_WHERE, _PINNED_CLASS, _PINNED_MODEL, (), id="launcher_form"),
        pytest.param(
            "AVISITN=99", 'TRTPN(REF="0")', "CHG=BASE  TRTPN/SOLUTION", (), id="case_and_blanks"
        ),
        pytest.param("avisitn = 98", _PINNED_CLASS, _PINNED_MODEL, ("WHERE",), id="other_visit"),
        pytest.param("avisitn eq 99", _PINNED_CLASS, _PINNED_MODEL, ("WHERE",), id="other_operator"),
        pytest.param(
            "avisitn = 99; %put x;", _PINNED_CLASS, _PINNED_MODEL, ("WHERE",), id="where_injection"
        ),
        pytest.param(
            _PINNED_WHERE, 'trtpn (ref="54")', _PINNED_MODEL, ("CLASS",), id="other_reference"
        ),
        pytest.param(_PINNED_WHERE, "trtpn", _PINNED_MODEL, ("CLASS",), id="no_reference"),
        pytest.param(
            _PINNED_WHERE, 'base (ref="0")', _PINNED_MODEL, ("CLASS",), id="other_class_variable"
        ),
        pytest.param(
            _PINNED_WHERE, _PINNED_CLASS, "chg = base / solution", ("MODEL",), id="dropped_term"
        ),
        pytest.param(
            _PINNED_WHERE,
            _PINNED_CLASS,
            "chg = base trtpn aval / solution",
            ("MODEL",),
            id="extra_term",
        ),
        pytest.param(
            _PINNED_WHERE,
            _PINNED_CLASS,
            "aval = base trtpn / solution",
            ("MODEL",),
            id="other_response",
        ),
        pytest.param(
            _PINNED_WHERE,
            _PINNED_CLASS,
            "chg = trtpn base / solution",
            ("MODEL",),
            id="reordered_terms",
        ),
        pytest.param(
            _PINNED_WHERE,
            _PINNED_CLASS,
            "chg = base %sysfunc(cats(trt,pn)) / solution",
            ("MODEL",),
            id="model_macro_trigger",
        ),
        pytest.param(_PINNED_WHERE, _PINNED_CLASS, "chg = base trtpn", ("MODEL",), id="no_solution"),
        pytest.param(
            _PINNED_WHERE,
            'trtpn (ref="54")',
            "aval = base trtpn / solution",
            ("CLASS", "MODEL"),
            id="two_texts",
        ),
    ],
)
def test_recorded_glm_texts_bind_to_the_pinned_fit(
    where: str, class_text: str, model: str, unpinned: tuple[str, ...]
) -> None:
    """The recorded WHERE, CLASS and MODEL texts yield the pinned fit's columns only when each is
    exactly its statement, names and keywords in any case and blanks only between tokens. Any other
    text, a macro trigger or a semicolon included, is named and yields no column."""
    assert qualify._unpinned_glm_texts(where, class_text, model) == unpinned
    expected = (("AVISITN", 99.0), "TRTPN", ("CHG", "BASE", "TRTPN"))
    assert qualify._parse_glm_texts(where, class_text, model) == (None if unpinned else expected)


def test_replica_statements_are_the_pinned_fit() -> None:
    """The statements the ODA driver's replica fit runs are the program's PROC GLM, and each matches
    the pattern the recorded texts are held to."""
    assert dict(qualify._GLM_STATEMENTS) == {
        "where": "AVISITN = 99",
        "class": 'TRTPN (ref="0")',
        "model": "CHG = BASE TRTPN / solution",
    }
    assert qualify._unpinned_glm_texts(*qualify._GLM_STATEMENTS.values()) == ()


@pytest.mark.parametrize(
    ("column", "text", "named"),
    [
        pytest.param("WPCT_MODEL", "CHG = BASE / solution", "MODEL", id="model_without_trtpn"),
        pytest.param("WPCT_CLASS", 'BASE (ref="0")', "CLASS", id="class_on_base"),
        pytest.param("WPCT_WHERE", "AVISITN eq 99", "WHERE", id="where_operator"),
    ],
)
def test_glm_input_consistency_counts_only_the_pinned_fit(
    column: str,
    text: str,
    named: str,
    reference: ReferenceFixture,
    monkeypatch: pytest.MonkeyPatch,
) -> None:
    """A ``glm_nobs`` text other than the pinned fit's is a row-4 reason, even where the columns it
    names would give the same counts; the evidence never chooses the columns counted."""
    reference.install_seam(monkeypatch)

    def alter(native: _Native) -> None:
        native.frame[column] = text

    reference.set_native("final", "glm_nobs", alter)
    result = _run(reference)

    _assert_outcome(
        result,
        "BLOCKED",
        2,
        row="4",
        phrase=f"the recorded {named} text differs from the pinned fit's",
    )


@pytest.mark.parametrize("row", ["Read", "Used"])
@pytest.mark.parametrize(
    ("kind", "computed"),
    [
        pytest.param("Read", "the glm_input rows the WHERE text selects", id="NObsRead"),
        pytest.param("Used", "the complete cases of glm_input", id="NObsUsed"),
    ],
)
def test_glm_input_consistency_checks_the_structured_nobs_counts(
    kind: str,
    computed: str,
    row: str,
    reference: ReferenceFixture,
    monkeypatch: pytest.MonkeyPatch,
) -> None:
    """The ``NObsRead`` and ``NObsUsed`` counts this release writes on every NObs row are held to
    the WHERE and complete-case counts as each Label row's ``N`` is (AAP 0.5.6): one of them one
    higher on one row, alike in its native, CSV and HEX16 forms and resealed, is the row-4 reason
    alone, naming the stratum and the column, while every ``N`` still agrees."""
    reference.install_seam(monkeypatch)
    column = f"NObs{kind}"
    key = _first_stratum_key(Label=f"Number of Observations {row}")
    count = float(_native_value(reference, "glm_nobs", key, column))
    _set_final_cells(reference, "glm_nobs", key, {column: count + 1})
    result = _run(reference)

    reason = (
        f"{qualify._STRATUM_LABELS[0]}: NObs {kind} differs from {computed} "
        f"({column} of 1 of the 2 rows)"
    )
    _assert_outcome(result, "BLOCKED", 2, row="4", phrase=reason)
    assert [(found.row, found.text) for found in result.reasons if found.row is not None] == [
        ("4", reason)
    ]


_NOBS_READ = "Number of Observations Read"
_NOBS_USED = "Number of Observations Used"
_NOBS_OTHER = f'whose Label is neither "{_NOBS_READ}" nor "{_NOBS_USED}"'
_NOBS_READ_DIFFERS = "NObs Read differs from the glm_input rows the WHERE text selects"
_NOBS_NO_READ = f'{_NOBS_READ_DIFFERS} (no row labelled "{_NOBS_READ}")'
_NOBS_NO_USED = (
    f'NObs Used differs from the complete cases of glm_input (no row labelled "{_NOBS_USED}")'
)


@pytest.mark.parametrize(
    ("labels", "row", "phrase", "reasons"),
    [
        pytest.param(
            {"Read": "unread", "Used": "unused"},
            "4",
            _NOBS_OTHER,
            (f"glm_nobs holds 2 rows {_NOBS_OTHER}", _NOBS_NO_READ, _NOBS_NO_USED),
            id="labels_only_containing_read_and_used",
        ),
        pytest.param(
            {"Read": _NOBS_READ.lower()},
            "4",
            _NOBS_OTHER,
            (f"glm_nobs holds 1 row {_NOBS_OTHER}", _NOBS_NO_READ),
            id="read_label_in_another_case",
        ),
        pytest.param(
            {"Used": _NOBS_READ},
            "5",
            "glm_nobs: HEX16 file: 1 key is duplicated",
            (f'{_NOBS_READ_DIFFERS} (2 rows labelled "{_NOBS_READ}")', _NOBS_NO_USED),
            id="both_rows_labelled_read",
        ),
    ],
)
def test_glm_input_consistency_binds_each_count_to_its_exact_label(
    labels: Mapping[str, str],
    row: str,
    phrase: str,
    reasons: tuple[str, ...],
    reference: ReferenceFixture,
    monkeypatch: pytest.MonkeyPatch,
) -> None:
    """Each NObs count's ``N`` is read from the one row whose Label is exactly the release's text
    for it, trailing blanks aside and case kept, never from a Label that merely contains ``read``
    or ``used``; the stratum holds exactly those two rows (AAP 0.5.4, 0.5.6). The first stratum's
    Label rows rewritten as ``labels``, alike in their native, CSV and HEX16 forms and resealed,
    while every count still agrees, is BLOCKED with exit 2 on ``row``. ``glm_input_consistency``
    on the bound tables gives ``reasons``, each naming the stratum and the Label it lacks, repeats
    or does not expect; on row 4 they are the admission's row-4 reasons. A repeated Label repeats
    the table key, so admission refuses ``glm_nobs`` on row 5 before the check is reached."""
    reference.install_seam(monkeypatch)
    for kind, text in labels.items():
        key = _first_stratum_key(Label=f"Number of Observations {kind}")
        _set_final_cells(reference, "glm_nobs", key, {"Label": text})
    result = _run(reference)

    expected = tuple(f"{_FIRST_LABEL}: {reason}" for reason in reasons)
    _assert_outcome(result, "BLOCKED", 2, row=row, phrase=phrase)
    admitted = tuple(found.text for found in result.reasons if found.row == "4")
    assert admitted == (expected if row == "4" else ())
    frames = {
        stratum: reference.native(
            reference.row(
                "final",
                "glm_input",
                "sas7bdat",
                table=_glm_input_name(paramcd, atptn),
                stratum=stratum,
            )
        ).frame
        for (paramcd, atptn), stratum in zip(qualify.STRATA, qualify._STRATUM_LABELS, strict=True)
    }
    nobs = reference.native(reference.row("final", "glm_nobs", "sas7bdat")).frame
    classlevels = reference.native(reference.row("final", "glm_classlevels", "sas7bdat")).frame
    assert qualify.glm_input_consistency(frames, nobs, classlevels) == expected


@pytest.mark.parametrize(
    ("table", "columns"),
    [
        pytest.param(
            "glm_classlevels",
            (
                ("PARAMCD", "char"),
                ("ATPTN", "num"),
                ("Class", "char"),
                ("Levels", "num"),
                ("Values", "char"),
            ),
            id="glm_classlevels",
        ),
        pytest.param(
            "glm_nobs",
            (
                ("PARAMCD", "char"),
                ("ATPTN", "num"),
                ("WPCT_WHERE", "char"),
                ("WPCT_CLASS", "char"),
                ("WPCT_MODEL", "char"),
                ("Label", "char"),
                ("N", "num"),
                ("NObsUsed", "num"),
                ("NObsRead", "num"),
                ("SumFreqsUsed", "num"),
                ("SumFreqsRead", "num"),
                ("Label1", "char"),
                ("nvalue1", "num"),
                ("DependentVariables", "char"),
            ),
            id="glm_nobs",
        ),
    ],
)
def test_ods_table_columns_are_those_observed_on_the_release(
    table: str, columns: tuple[tuple[str, str], ...]
) -> None:
    """The registry's ClassLevels and NObs columns are, in storage order and with their SAS types,
    those ``dictionary.columns`` gave on SAS 9.04.01M9P060525 with SAS/STAT 15.4 for the program's
    fit captured as the launcher's extension (c) captures it."""
    spec = qualify.REFERENCE_TABLES[table]
    assert tuple((column.name, column.type) for column in spec.columns) == columns


#: The final run's table CSVs: the launcher's exports, then those the HEX16 job writes.
_FINAL_CSV_TABLES = (
    *qualify.LAUNCHER_CSV_COLUMNS,
    *(table for table in qualify._COMMITTED_TABLES if table not in qualify.LAUNCHER_CSV_COLUMNS),
)


@pytest.mark.parametrize(
    ("table", "edit", "problems"),
    [
        *(pytest.param(table, None, (), id=f"nominal_{table}") for table in _FINAL_CSV_TABLES),
        pytest.param(
            "css_stats",
            _index_column(""),
            ("has a header column without a name",),
            id="unnamed_index_column",
        ),
        pytest.param(
            "css_stats",
            _renamed("mean", "average"),
            (
                "the header lacks the export columns mean",
                "header columns the export does not write: 1",
            ),
            id="renamed_column",
        ),
    ],
)
def test_table_csv_check_is_the_one_rule_of_driver_and_checker(
    table: str,
    edit: _CsvEdit | None,
    problems: tuple[str, ...],
    reference: ReferenceFixture,
) -> None:
    """``check_table_csv``, which the driver's capture acceptance and qualify's admission both
    apply, passes every CSV as ``%wpct_export_csv`` writes it, with the pinned row count and the
    native table's storage order, and names exactly what departs from that form."""
    header, records = _read_csv(reference.path(reference.row("final", table, "csv")))
    if edit is not None:
        edit(header, records)
    native = reference.native(reference.row("final", table, "sas7bdat"))
    rows = qualify.REFERENCE_TABLES[table].expected_rows(
        qualify.pinned_cardinality(RepoPaths.checkout())
    )

    found = qualify.check_table_csv(
        _csv_bytes(header, records),
        table,
        rows=rows,
        native_columns=[column.name for column in native.columns],
    )

    assert found == problems


def test_table_constants_derived_from_the_schemas_keep_their_values() -> None:
    """The ParameterEstimates matching key, the captured SAS ParameterEstimates columns, the
    launcher's CSV columns and the committed tables come from ``wpct.schemas`` and the table
    registry, and keep the values the launcher writes and the evidence index commits."""
    assert qualify._PARAMETER_KEY == ("PARAMCD", "ATPTN", "EFFECT", "LEVEL")
    estimates = qualify.REFERENCE_TABLES["parameter_estimates"]
    assert estimates.key == ("PARAMCD", "ATPTN", "Parameter")
    assert tuple((column.name, column.type) for column in estimates.columns) == (
        ("PARAMCD", "char"),
        ("ATPTN", "num"),
        ("Dependent", "char"),
        ("Parameter", "char"),
        ("Estimate", "num"),
        ("Biased", "num"),
        ("StdErr", "num"),
        ("tValue", "num"),
        ("Probt", "num"),
    )
    assert dict(qualify.LAUNCHER_CSV_COLUMNS) == {
        "css_anadata": schemas.export_spec(PROGRAM_07_02, "css_anadata").columns,
        "css_stats": schemas.export_spec(PROGRAM_07_02, "css_stats").columns,
        "parameter_estimates": (
            *("PARAMCD", "ATPTN", "Parameter"),
            *("Estimate", "StdErr", "tValue", "Probt"),
        ),
    }
    assert qualify._COMMITTED_TABLES == (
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


@pytest.mark.parametrize(
    ("shared", "literal"),
    [
        pytest.param(qualify.TABLE_FORMATS, ("sas7bdat", "csv", "hex16"), id="table_formats"),
        pytest.param(
            qualify.INDEX_KEYS, ("role", "run", "table", "format", "stratum"), id="index_keys"
        ),
    ],
)
def test_shared_manifest_vocabulary_is_the_schema_literal(
    shared: tuple[str, ...], literal: tuple[str, ...]
) -> None:
    """The table-file formats and the evidence-index key, defined once in qualify and consumed by
    the driver and the reference fixture, are the literal values of the manifest schema and the
    evidence index (AAP 0.5.8), asserted here apart from those consumers."""
    assert shared == literal


def _restart(started: str, finished: str) -> Callable[[dict[str, Any]], None]:
    """Give the manifest's run these timestamps, with the run_id that names the start."""

    def edit(manifest: dict[str, Any]) -> None:
        manifest["run"].update(
            run_id=f"{PROGRAM_07_02}-{started}", started_utc=started, finished_utc=finished
        )

    return edit


@pytest.mark.parametrize(
    ("edit", "phrase"),
    [
        pytest.param(
            lambda manifest: manifest.update(schema_version=True),
            "schema_version is not the integer 1",
            id="boolean_version",
        ),
        pytest.param(
            _restart("2026-12-01T00:00:00Z", "2026-11-30T23:59:59Z"),
            "run.started_utc is after run.finished_utc",
            id="reversed_timestamps",
        ),
        pytest.param(
            _restart("2026-12-01T00:00:00.5Z", "2026-12-01T00:00:00.25Z"),
            "run.started_utc is after run.finished_utc",
            id="reversed_fractions",
        ),
        *(
            pytest.param(
                _restart("2026-12-01T00:00:00Z", finished),
                "run.finished_utc is not a real ISO 8601 UTC instant",
                id=name,
            )
            for name, finished in (
                ("month_13", "2026-13-01T00:30:00Z"),
                ("february_30", "2026-02-30T00:30:00Z"),
                ("hour_24", "2026-12-01T24:00:00Z"),
                ("non_ascii_digits", "\uff12\uff10\uff12\uff16-12-01T00:30:00Z"),
                ("local_offset", "2026-12-01T00:30:00+00:00"),
            )
        ),
        pytest.param(
            lambda manifest: manifest["python"].update(dependencies={}),
            "python.dependencies does not name numpy, pandas, scipy, statsmodels, pyreadstat, "
            "pytest",
            id="no_dependencies",
        ),
        pytest.param(
            lambda manifest: manifest["python"]["dependencies"].pop("scipy"),
            "python.dependencies does not name scipy",
            id="dependency_not_named",
        ),
        pytest.param(
            lambda manifest: manifest["python"]["dependencies"].update(numpy=""),
            "python.dependencies is not an object of non-empty strings",
            id="dependency_without_version",
        ),
        pytest.param(
            lambda manifest: manifest["bridge"].update(status="mismatch", log_counts_matched=16),
            "bridge.log_counts_matched is more than the 15 pinned log checkpoints",
            id="log_counts_out_of_range",
        ),
        pytest.param(
            lambda manifest: manifest["bridge"].update(
                status="mismatch", listing_cells_matched=47
            ),
            "bridge.listing_cells_matched is more than the 46 pinned listing cells",
            id="listing_cells_out_of_range",
        ),
    ],
)
def test_manifest_value_domains_are_malformed(
    reference_template: ReferenceFixture, edit: Callable[[dict[str, Any]], object], phrase: str
) -> None:
    """A manifest value outside its AAP 0.5.8 domain makes the manifest malformed (row 2)."""
    manifest = copy.deepcopy(reference_template.manifest)
    assert qualify.validate_manifest(manifest) == ()
    edit(manifest)

    reasons = qualify.validate_manifest(manifest)

    assert reasons and all(reason.row == "2" for reason in reasons), reasons
    assert any(phrase in reason.text for reason in reasons), reasons


def _file_entry(
    kind: str, edit: Callable[[dict[str, Any]], object]
) -> Callable[[dict[str, Any]], None]:
    """Apply ``edit`` to the ``committed`` summary_sums CSV entry or the first ``external`` one."""

    def apply(manifest: dict[str, Any]) -> None:
        edit(manifest["files"][_file_ordinals(manifest)[kind] - 1])

    return apply


def _file_ordinals(manifest: Mapping[str, Any]) -> dict[str, int]:
    """The ``files[N]`` ordinals reasons give the entries :func:`_file_entry` edits."""
    numbered = list(enumerate(manifest["files"], start=1))
    return {
        "committed": next(number for number, entry in numbered if entry.get("path") == _SUMS_CSV),
        "external": next(number for number, entry in numbered if entry.get("committed") is False),
    }


@pytest.mark.parametrize(
    ("edit", "expected"),
    [
        pytest.param(
            lambda manifest: manifest.update(program=7, extra_key=1),
            ("the manifest has 1 unknown key", f"program is not {PROGRAM_07_02}"),
            id="program_and_unknown_key",
        ),
        pytest.param(
            lambda manifest: (manifest.pop("bridge"), manifest.update(program=7)),
            ("the manifest lacks bridge", f"program is not {PROGRAM_07_02}"),
            id="no_bridge_and_program",
        ),
        pytest.param(
            lambda manifest: manifest["run"].update(attempt="bad id!", zzz=1),
            ("run has 1 unknown key", "run.attempt is not a valid string"),
            id="run",
        ),
        pytest.param(
            lambda manifest: (
                manifest["sas"]["options"].pop("LOCALE"),
                manifest["sas"]["options"].update(java_version=5),
            ),
            ("sas.options lacks LOCALE", "sas.options.java_version is not a string"),
            id="sas_options",
        ),
        pytest.param(
            lambda manifest: (
                manifest["python"].update(zzz=1),
                manifest["python"]["dependencies"].pop("scipy"),
            ),
            ("python has 1 unknown key", "python.dependencies does not name scipy"),
            id="python",
        ),
        pytest.param(
            lambda manifest: (
                manifest["inputs"]["macros"].pop(qualify.LAUNCHER_MACROS[0]),
                manifest["inputs"]["macros"].update({qualify.LAUNCHER_MACROS[1]: "nothex"}),
            ),
            (
                f"inputs.macros lacks {qualify.LAUNCHER_MACROS[0]}",
                f"inputs.macros.{qualify.LAUNCHER_MACROS[1]} is not a valid string",
            ),
            id="input_macros",
        ),
        pytest.param(
            lambda manifest: manifest["log"].update(zzz=1, error_count=-1),
            ("log has 1 unknown key", "log.error_count is not an integer of at least 0"),
            id="log",
        ),
        pytest.param(
            _file_entry("committed", lambda entry: (entry.pop("rows"), entry.update(bytes=-1))),
            (
                "files[{committed}] lacks rows",
                "files[{committed}].bytes is not an integer of at least 0",
            ),
            id="committed_file",
        ),
        pytest.param(
            _file_entry(
                "committed",
                lambda entry: (
                    entry["columns"][0].pop("length"),
                    entry["columns"][0].update(type="float"),
                ),
            ),
            (
                "files[{committed}].columns[1] lacks length",
                "files[{committed}].columns[1].type is neither num nor char",
            ),
            id="committed_column",
        ),
        pytest.param(
            _file_entry("external", lambda entry: entry.update(zzz=1, sha256="x")),
            (
                "files[{external}] has 1 unknown key",
                "files[{external}].sha256 is not a valid string",
            ),
            id="external_file",
        ),
        pytest.param(
            lambda manifest: manifest.update(evidence={"path": 5, "zzz": 1}),
            (
                "evidence lacks sha256",
                "evidence has 1 unknown key",
                "evidence.path is not a string",
            ),
            id="evidence",
        ),
        pytest.param(
            lambda manifest: manifest["bridge"].update(zzz=1, status="bogus"),
            (
                "bridge has 1 unknown key",
                "bridge.status is neither match nor mismatch",
                "bridge.status disagrees with its matched counts",
            ),
            id="bridge",
        ),
        # A files entry of unknown kind still has the fields both kinds share checked; the
        # committed-only fields it holds are neither unknown keys nor judged.
        pytest.param(
            _file_entry(
                "committed",
                lambda entry: (entry.pop("committed"), entry.update(rows=-1, sha256="x")),
            ),
            (
                "files[{committed}] lacks committed",
                "files[{committed}].sha256 is not a valid string",
                "files[{committed}].rows is not an integer of at least 0",
            ),
            id="file_without_committed",
        ),
        pytest.param(
            _file_entry("external", lambda entry: entry.update(committed="no", rows=1.5, zzz=1)),
            (
                "files[{external}] has 1 unknown key",
                "files[{external}].committed is not a boolean",
                "files[{external}].rows is not an integer of at least 0",
            ),
            id="file_committed_not_boolean",
        ),
        # run_id's type and form are checked without run.started_utc; naming it needs both.
        pytest.param(
            lambda manifest: (manifest["run"].pop("started_utc"), manifest["run"].update(run_id=7)),
            ("run lacks started_utc", "run.run_id is not a string"),
            id="run_id_type_without_start",
        ),
        pytest.param(
            lambda manifest: (
                manifest["run"].pop("started_utc"),
                manifest["run"].update(run_id=f"{PROGRAM_07_02}-yesterday"),
            ),
            ("run lacks started_utc", "run.run_id is not the program and a UTC instant"),
            id="run_id_form_without_start",
        ),
        pytest.param(
            lambda manifest: manifest["run"].pop("started_utc"),
            ("run lacks started_utc",),
            id="run_id_well_formed_without_start",
        ),
        pytest.param(
            lambda manifest: manifest["run"].update(run_id=f"{PROGRAM_07_02}-2000-01-01T00:00:00Z"),
            ("run.run_id is not the program and run.started_utc",),
            id="run_id_naming_another_start",
        ),
        # Malformed members are counted and hide no pin fault of the well-formed ones; a pin
        # whose member is malformed is reported once, by that count.
        pytest.param(
            lambda manifest: (
                manifest["python"]["dependencies"].update(numpy=5),
                manifest["python"]["dependencies"].pop("scipy"),
            ),
            (
                "python.dependencies is not an object of non-empty strings: 1 malformed member",
                "python.dependencies does not name scipy",
            ),
            id="malformed_dependency_and_missing_pin",
        ),
        pytest.param(
            lambda manifest: (
                manifest["python"]["dependencies"].update(
                    {"numpy": "", "saspy": None, "": "1.0", "unpinned_tool": 5, "pandas": "0.0"}
                ),
                manifest["python"]["dependencies"].pop("scipy"),
            ),
            (
                "python.dependencies is not an object of non-empty strings: 4 malformed members",
                "python.dependencies does not name scipy",
                (
                    "python.dependencies.pandas does not meet its pin ==2.3.3 in "
                    "python/wpct/requirements.txt"
                ),
                "python.dependencies has 1 unpinned package",
            ),
            id="malformed_dependencies_beside_pin_faults",
        ),
    ],
)
def test_manifest_faults_are_reported_together(
    reference_template: ReferenceFixture,
    edit: Callable[[dict[str, Any]], object],
    expected: tuple[str, ...],
) -> None:
    """A missing or unknown key in an object leaves the values of its present keys checked, at the
    top level and in every nested object, so every row-2 reason is reported at once (AAP 0.6.4)."""
    manifest = copy.deepcopy(reference_template.manifest)
    ordinals = _file_ordinals(manifest)
    edit(manifest)

    reasons = qualify.validate_manifest(manifest)

    assert all(reason.row == "2" for reason in reasons), reasons
    assert [reason.text for reason in reasons] == [
        f"manifest.json: {text.format(**ordinals)}" for text in expected
    ]


def test_every_manifest_fault_is_reported_by_qualification(
    reference: ReferenceFixture, monkeypatch: pytest.MonkeyPatch
) -> None:
    """Key-set faults at the top level beside value faults in a files entry of unknown kind, in
    run_id without run.started_utc and in python.dependencies beside a malformed member: the
    admission reports every one of them and BLOCKS at row 2 (AAP 0.6.4)."""
    reference.install_seam(monkeypatch)
    manifest = reference.manifest
    committed = _file_ordinals(manifest)["committed"]
    manifest.update(program=7, extra_key=1)
    manifest.pop("bridge")
    entry = manifest["files"][committed - 1]
    entry.pop("committed")
    entry.update(rows=-1, sha256="x")
    manifest["run"].pop("started_utc")
    manifest["run"]["run_id"] = 7
    manifest["python"]["dependencies"].update(numpy=5)
    manifest["python"]["dependencies"].pop("scipy")
    reference.write_manifest()
    expected = [
        f"manifest.json: {text}"
        for text in (
            "the manifest lacks bridge",
            "the manifest has 1 unknown key",
            f"program is not {PROGRAM_07_02}",
            "run lacks started_utc",
            "run.run_id is not a string",
            "python.dependencies is not an object of non-empty strings: 1 malformed member",
            "python.dependencies does not name scipy",
            f"files[{committed}] lacks committed",
            f"files[{committed}].sha256 is not a valid string",
            f"files[{committed}].rows is not an integer of at least 0",
        )
    ]

    result = _run(reference)

    _assert_outcome(result, _BLOCKED, _STOP, row="2")
    assert [(reason.row, reason.text) for reason in result.reasons] == [
        ("2", text) for text in expected
    ]
    assert not any(quantity.evaluated for quantity in result.quantities)


_PINS = "python/wpct/requirements.txt"
_SAS_PINS = "python/wpct/reference/sas_capture/requirements-sas.txt"


@pytest.mark.parametrize(
    ("requirements", "sas", "expected"),
    [
        pytest.param(b"a==1\n", None, (("a", _PINS, "==1"),), id="no_sas_pin_file"),
        pytest.param(
            b"# pins\na==1  # direct\n\n",
            b"saspy>=5.0,<6\n",
            (("a", _PINS, "==1"), ("saspy", _SAS_PINS, "<6,>=5.0")),
            id="first_install_range",
        ),
        pytest.param(b"a>=1\n", None, f"{_PINS} pins a to neither one exact", id="other_range"),
        pytest.param(
            b"saspy>=5.0,<6\n",
            None,
            f"{_PINS} pins saspy to neither one exact version nor saspy>=5.0,<6 of "
            "requirements-sas.txt",
            id="first_install_range_outside_its_file",
        ),
        pytest.param(b"a==1\n", b"a>=5.0,<6\n", f"{_SAS_PINS} pins a to neither", id="range_of_a"),
        pytest.param(b"a==1.*\n", None, f"{_PINS} pins a to neither one exact", id="wildcard"),
        pytest.param(b"a==1\n", b"A==1\n", f"{_SAS_PINS} pins A a second time", id="twice"),
        pytest.param(b"a ==\n", None, f"{_PINS} holds a line that is not a requirement", id="no_pin"),
        pytest.param(b"a==1\n", b"\xff\n", f"{_SAS_PINS} is not UTF-8 text", id="not_utf8"),
    ],
)
def test_requirement_pins_read_exact_pins_and_the_first_install_range(
    tmp_path: Path,
    requirements: bytes,
    sas: bytes | None,
    expected: tuple[tuple[str, ...], ...] | str,
) -> None:
    """The pin inventory ``python.dependencies`` and the driver are held to (AAP 0.3.1): exact
    pins and the one first-install range, requirements-sas.txt only where it exists; any other
    line refuses the inventory with every problem named."""
    project = tmp_path / "python" / "wpct"
    (project / "reference" / "sas_capture").mkdir(parents=True)
    (project / "requirements.txt").write_bytes(requirements)
    if sas is not None:
        (project / "reference" / "sas_capture" / "requirements-sas.txt").write_bytes(sas)
    paths = RepoPaths(repo_root=tmp_path, write_root=tmp_path)

    if isinstance(expected, str):
        with pytest.raises(qualify.InputDataError, match=re.escape(expected)):
            qualify.requirement_pins(paths)
    else:
        assert [tuple(pin) for pin in qualify.requirement_pins(paths)] == list(expected)


@pytest.mark.parametrize(
    ("specifier", "version", "admitted"),
    [
        pytest.param("==2.2.6", "2.2.6", True, id="exact"),
        pytest.param("==2.2.6", "2.2.6.0", False, id="exact_padded"),
        pytest.param("==2.2.6", "2.2.6+local", False, id="exact_local"),
        pytest.param("<6,>=5.0", "5.110.0", True, id="in_range"),
        pytest.param("<6,>=5.0", "6.0", False, id="above_range"),
        pytest.param("<6,>=5.0", "not a version", False, id="no_version"),
    ],
)
def test_requirement_pin_admits_only_its_version(
    specifier: str, version: str, admitted: bool
) -> None:
    """An exact pin admits its version character for character; the first-install range admits a
    version it contains."""
    pin = qualify.RequirementPin("saspy", _SAS_PINS, specifier)

    assert pin.admits(version) is admitted


@pytest.mark.parametrize(
    ("started", "finished"),
    [
        pytest.param("2028-02-29T23:59:59Z", "2028-03-01T00:00:00Z", id="leap_day"),
        pytest.param("2026-12-01T00:00:00.5Z", "2026-12-01T00:00:00.50Z", id="equal_fractions"),
        pytest.param("2026-12-01T00:00:00.05Z", "2026-12-01T00:00:00.5Z", id="ordered_fractions"),
    ],
)
def test_manifest_run_instants_in_order_are_valid(
    reference_template: ReferenceFixture, started: str, finished: str
) -> None:
    """Real UTC instants with the start not after the end pass, fractions compared by value."""
    manifest = copy.deepcopy(reference_template.manifest)
    _restart(started, finished)(manifest)

    assert qualify.validate_manifest(manifest) == ()


# --- Validation subset, reachability and the unchanged reproduce command --------------------------


def test_validation_subset_without_the_external_store(
    reference: ReferenceFixture, monkeypatch: pytest.MonkeyPatch
) -> None:
    """``validate_references(scope="committed")`` needs no external store; the full admission of
    ``run_qualification`` does, so without it the verdict is BLOCKED by row 5."""
    reference.install_seam(monkeypatch)
    shutil.rmtree(reference.external)

    assert qualify.validate_references(reference.references, scope="committed") == ()
    result = _run(reference)
    _assert_outcome(result, _BLOCKED, _STOP, row="5", phrase="external evidence store")


# --- Evidence-index, evidence-file and external-store bindings (AAP 0.2.6, 0.5.8, 0.6.4) ---------


def _binding_label(row: Mapping[str, str]) -> str:
    """The label a reason gives an index row's binding: run, role, the table unless it is the
    role's own name, format and stratum, with empty parts left out."""
    table = "" if row["table"] == row["role"] else row["table"]
    parts = (row["run"], row["role"], table, row["format"], row["stratum"])
    return " ".join(part for part in parts if part)


def _listed(text: str) -> list[str]:
    """The comma-separated list a reason gives after its first ': '."""
    return text.split(": ", 1)[1].split(", ")


def _manifest_entry(fixture: ReferenceFixture, path: str) -> dict[str, Any]:
    entries = [entry for entry in fixture.manifest["files"] if entry.get("path") == path]
    assert len(entries) == 1, f"{path}: {len(entries)} manifest entries"
    return entries[0]


def _renamed_index(fixture: ReferenceFixture) -> None:
    (fixture.references / _INDEX_NAME).rename(fixture.references / "supplier_inventory.csv")
    _manifest_entry(fixture, _INDEX_NAME)["path"] = "supplier_inventory.csv"
    fixture.write_manifest()


def _second_index(fixture: ReferenceFixture) -> None:
    shutil.copyfile(fixture.references / _INDEX_NAME, fixture.references / "copy_of_index.csv")
    entry = copy.deepcopy(_manifest_entry(fixture, _INDEX_NAME))
    entry["path"] = "copy_of_index.csv"
    fixture.manifest["files"].append(entry)
    fixture.write_manifest()


def _index_entry_keys(fixture: ReferenceFixture) -> None:
    _manifest_entry(fixture, _INDEX_NAME)["keys"] = ["role", "run"]
    fixture.write_manifest()


@pytest.mark.parametrize(
    ("mutate", "verdict", "exit_code", "row", "phrase"),
    [
        pytest.param(_renamed_index, "EXACT PASS", 0, "13", None, id="supplier_file_name"),
        pytest.param(
            _second_index,
            "BLOCKED",
            2,
            "5",
            "2 hash-verified committed manifest entries are evidence indexes",
            id="two_indexes_by_content",
        ),
        pytest.param(
            _index_entry_keys,
            "BLOCKED",
            2,
            "5",
            "the evidence index's manifest entry is not of format csv with the keys "
            "role run table format stratum",
            id="index_entry_metadata",
        ),
    ],
)
def test_evidence_index_is_identified_by_its_contents(
    mutate: Callable[[ReferenceFixture], None],
    verdict: str,
    exit_code: int,
    row: str,
    phrase: str | None,
    reference: ReferenceFixture,
    monkeypatch: pytest.MonkeyPatch,
) -> None:
    """The index is the one hash-verified committed manifest entry whose bytes are an
    evidence-index CSV, whatever its name (AAP 0.2.6); zero or several are a missing required
    file, and its manifest format and keys are a binding check of their own (AAP 0.5.8)."""
    reference.install_seam(monkeypatch)
    mutate(reference)
    result = _run(reference)

    _assert_outcome(result, verdict, exit_code, row=row, phrase=phrase)


def test_an_entry_with_the_index_signature_does_not_displace_the_index(
    reference: ReferenceFixture, monkeypatch: pytest.MonkeyPatch
) -> None:
    """Another manifest entry declared as format csv with the index keys is not taken for the
    index: no manifest schema signature selects evidence (AAP 0.2.6)."""
    reference.install_seam(monkeypatch)
    _manifest_entry(reference, _CATALOG_NAME)["keys"] = list(qualify.INDEX_KEYS)
    reference.write_manifest()
    result = _run(reference)

    assert not [reason for reason in result.reasons if "evidence index" in reason.text], [
        reason.text for reason in result.reasons
    ]


def test_index_reasons_name_every_missing_and_duplicated_binding(
    reference: ReferenceFixture, monkeypatch: pytest.MonkeyPatch
) -> None:
    """Every missing or duplicated binding is named by run, role, table, format and stratum, with
    no cap on their number (AAP 0.6.4: every admission reason found is reported)."""
    reference.install_seam(monkeypatch)
    removed = [
        row
        for row in reference.index
        if row["role"] == "glm_input"
        or (row["committed"] == "true" and row["format"] == "csv" and row["table"])
    ]
    assert len(removed) > 12 and any(row["stratum"] for row in removed)
    reference.index[:] = [row for row in reference.index if row not in removed]
    duplicate = reference.row("final", "css_stats", "hex16")
    reference.index.append(dict(duplicate))
    reference.reseal()
    result = _run(reference)

    _assert_outcome(result, "BLOCKED", 2, row="5")
    unbound = [reason.text for reason in result.reasons if "not bound" in reason.text]
    duplicated = [reason.text for reason in result.reasons if "duplicated" in reason.text]
    assert len(unbound) == 1 and len(duplicated) == 1, [r.text for r in result.reasons]
    assert unbound[0].startswith(f"{len(removed)} required evidence files")
    assert sorted(_listed(unbound[0])) == sorted(_binding_label(row) for row in removed)
    assert _listed(duplicated[0]) == [_binding_label(duplicate)]


def _ordinal(fixture: ReferenceFixture, path: str) -> int:
    """The ``files[N]`` ordinal, counted from 1, of the manifest entry that lists ``path``."""
    return next(
        number
        for number, entry in enumerate(fixture.manifest["files"], start=1)
        if entry.get("path") == path
    )


def _changed_digit(path: Path) -> None:
    """Change the last digit of a file in place, its size kept and no digest resealed."""
    data = bytearray(path.read_bytes())
    data[-2] = ord("1") if data[-2] != ord("1") else ord("2")
    path.write_bytes(bytes(data))


def _sealed_hex16_byte(fixture: ReferenceFixture) -> tuple[tuple[str, str], ...]:
    """One byte of the sealed final ``glm_fitstatistics`` HEX16 file changed."""
    row = fixture.row("final", "glm_fitstatistics", "hex16")
    _changed_digit(fixture.path(row))
    where = f"manifest files[{_ordinal(fixture, row['path'])}] ({_binding_label(row)})"
    return (("3", f"{where}: its SHA-256 or size differs from the manifest"),)


def _native_row_dropped(fixture: ReferenceFixture) -> tuple[tuple[str, str], ...]:
    """The final ``css_stats`` native frame loses a row while its bytes, and so every digest,
    stay: the file was read and refused, which its pair's row-5 reason says."""

    def drop(native: _Native) -> None:
        native.frame = native.frame.iloc[1:].reset_index(drop=True)

    fixture.set_native("final", "css_stats", drop)
    row = fixture.row("final", "css_stats", "sas7bdat")
    where = f"manifest files[{_ordinal(fixture, row['path'])}] ({_binding_label(row)})"
    return (
        ("3", f"{where}: its row count differs from the manifest"),
        ("5", "css_stats: the native file was refused"),
    )


def _unbound_file_changed(fixture: ReferenceFixture) -> tuple[tuple[str, str], ...]:
    """A changed committed file whose path no index row binds: no validated binding names it."""
    row = fixture.row("final", "summary_sums", "csv")
    fixture.index.remove(row)
    fixture.reseal()
    _changed_digit(fixture.path(row))
    number = _ordinal(fixture, row["path"])
    return (
        ("3", f"manifest files[{number}]: its SHA-256 or size differs from the manifest"),
        ("5", f"the manifest lists 1 file the index does not bind: files[{number}]"),
    )


@pytest.mark.parametrize(
    "mutate",
    [
        pytest.param(_sealed_hex16_byte, id="sealed_hex16_byte"),
        pytest.param(_native_row_dropped, id="native_row_dropped"),
        pytest.param(_unbound_file_changed, id="unbound_path"),
    ],
)
def test_row_3_reasons_name_the_binding_the_index_gives_their_path(
    mutate: Callable[[ReferenceFixture], tuple[tuple[str, str], ...]],
    reference: ReferenceFixture,
    monkeypatch: pytest.MonkeyPatch,
) -> None:
    """A row-3 reason names its manifest entry by ordinal and, once the evidence index binds the
    entry's path, by that binding's run, role, table, format and stratum; an entry no single index
    row binds keeps its ordinal alone. The listed path, unvalidated manifest text, is never shown
    (AAP 0.6.4: a rejection names the file's role)."""
    reference.install_seam(monkeypatch)
    expected = mutate(reference)
    result = _run(reference)

    _assert_outcome(result, "BLOCKED", 2, row="3")
    given = [(reason.row, reason.text) for reason in result.reasons]
    assert [pair for pair in expected if pair not in given] == [], given
    listed = [entry["path"] for entry in reference.manifest["files"] if entry["committed"]]
    assert [text for row, text in given if row == "3" and any(p in text for p in listed)] == []


_GLM_INPUT_STRATA = (("DIABP/815", "glm_input_DIABP_815"), ("SYSBP/816", "glm_input_SYSBP_816"))


def _glm_input_natives_unreadable(fixture: ReferenceFixture) -> tuple[tuple[str, str], ...]:
    """Both external glm_input native files hold bytes the native reader refuses."""
    expected: list[tuple[str, str]] = []
    for stratum, table in _GLM_INPUT_STRATA:
        row = fixture.row("final", "glm_input", "sas7bdat", table=table, stratum=stratum)
        del fixture.native_registry[_sha256(fixture.path(row).read_bytes())]
        label = _binding_label(row)
        expected.append(("5", f"the {label} file cannot be read, so its rows cannot be counted"))
        expected.append(("5", f"{table} ({stratum}): the native file was refused"))
    return tuple(expected)


def _glm_input_hex16_missing(fixture: ReferenceFixture) -> tuple[tuple[str, str], ...]:
    """Both external glm_input HEX16 files are gone."""
    expected: list[tuple[str, str]] = []
    for stratum, table in _GLM_INPUT_STRATA:
        row = fixture.row("final", "glm_input", "hex16", table=table, stratum=stratum)
        fixture.path(row).unlink()
        expected.append(("5", f"the external {_binding_label(row)} file is missing"))
    return tuple(expected)


@pytest.mark.parametrize(
    "mutate",
    [
        pytest.param(_glm_input_natives_unreadable, id="natives_unreadable"),
        pytest.param(_glm_input_hex16_missing, id="hex16_missing"),
    ],
)
def test_external_reasons_name_each_stratum_apart(
    mutate: Callable[[ReferenceFixture], tuple[tuple[str, str], ...]],
    reference: ReferenceFixture,
    monkeypatch: pytest.MonkeyPatch,
) -> None:
    """The same fault in both strata's external files gives one reason per stratum, each naming
    its table and stratum, so no two strata share a line (AAP 0.6.4: a rejection names the file's
    role and stratum); a native file that was read and refused is never called unavailable."""
    reference.install_seam(monkeypatch)
    expected = mutate(reference)
    result = _run(reference)

    _assert_outcome(result, "BLOCKED", 2, row="5")
    given = [(reason.row, reason.text) for reason in result.reasons]
    assert [pair for pair in expected if pair not in given] == [], given
    assert len(given) == len(set(given)), given
    assert not [text for _row, text in given if "native file is unavailable" in text], given


def test_unlisted_golden_files_are_named_only_by_a_plain_path(
    reference: ReferenceFixture, monkeypatch: pytest.MonkeyPatch
) -> None:
    """A file in the golden folder that the index does not list is row 5 (AAP 0.5.8), named when
    its path is plain ASCII and holds no protected value. Any other is counted under the nearest
    folder that may be named, or at the top level, so neither an unusual name nor a subject value
    is shown (AAP 0.6.4)."""
    reference.install_seam(monkeypatch)
    subject = min(_subject_values(reference))
    for relative in (
        "notes/extra_evidence.txt",
        "notes/odd name;$x.txt",
        "odd dir;/inner/file.txt",
        f"{subject}.txt",
    ):
        path = reference.references / relative
        path.parent.mkdir(parents=True, exist_ok=True)
        path.write_bytes(b"an evidence file the index does not list\n")
    result = _run(reference)

    _assert_outcome(result, "BLOCKED", 2, row="5")
    unlisted = [reason.text for reason in result.reasons if "not listed in the index" in reason.text]
    assert unlisted == [
        (
            "4 files in the golden folder are not listed in the index: notes/extra_evidence.txt, "
            "2 files whose names are not shown at the top level, 1 file whose name is not shown "
            "in notes/"
        )
    ], [reason.text for reason in result.reasons]
    assert not [reason.text for reason in result.reasons if subject in reason.text]


def test_a_missing_final_listing_leaves_the_independent_checks_running(
    reference: ReferenceFixture, monkeypatch: pytest.MonkeyPatch
) -> None:
    """A missing final listing skips only the checks that read it: the completion record of the
    session log is still checked (AAP 0.6.4)."""
    reference.install_seam(monkeypatch)
    reference.edit_text("final", "session_log", _drop_completion)
    listing = reference.row("final", "program_listing", "text")
    reference.path(listing).unlink()
    reference.raw_path(listing).unlink()
    reference.index.remove(listing)
    reference.reseal()
    result = _run(reference)

    _assert_outcome(
        result, "BLOCKED", 2, row="4", phrase="the final program listing is missing"
    )
    assert any(
        "lacks 'Capture finished with SYSCC=0'" in reason.text for reason in result.reasons
    ), [reason.text for reason in result.reasons]


def test_raw_copies_of_texts_that_share_a_file_name_are_kept_apart(
    reference: ReferenceFixture, monkeypatch: pytest.MonkeyPatch
) -> None:
    """Two committed texts in different golden folders may share a file name: each raw copy lies
    below raw/ at its own indexed path, so both are admitted (AAP 0.5.8)."""
    reference.install_seam(monkeypatch)
    final = reference.row("final", "session_log", "text")
    control = reference.row("control", "control_session_log", "text")
    committed, raw = reference.path(control), reference.raw_path(control)
    control["path"] = f"control/{Path(final['path']).name}"
    committed.rename(reference.path(control))
    raw.rename(reference.raw_path(control))
    reference.reseal()
    assert reference.raw_path(control).name == reference.raw_path(final).name
    assert reference.raw_path(control) != reference.raw_path(final)
    result = _run(reference)

    _assert_outcome(result, "EXACT PASS", 0, row="13")


def _evidence_copy(fixture: ReferenceFixture, data: bytes | None = None) -> Path:
    """An evidence file outside both stores: the committed bytes, or ``data``."""
    path = fixture.run_dir / "alternate_evidence.json"
    committed = (fixture.references / _EVIDENCE_NAME).read_bytes()
    path.write_bytes(committed if data is None else data)
    return path


def _explicit_same_bytes(fixture: ReferenceFixture) -> dict[str, Any]:
    return {"evidence": _evidence_copy(fixture)}


def _explicit_other_bytes(fixture: ReferenceFixture) -> dict[str, Any]:
    return {"evidence": _evidence_copy(fixture, b"[]\n")}


def _explicit_missing(fixture: ReferenceFixture) -> dict[str, Any]:
    return {"evidence": fixture.run_dir / "absent_evidence.json"}


def _entry_outside_the_root(fixture: ReferenceFixture) -> dict[str, Any]:
    """The manifest names a byte-identical copy beside the folder, while the index binds the
    committed file."""
    outside = fixture.references.parent / "elsewhere.json"
    shutil.copyfile(fixture.references / _EVIDENCE_NAME, outside)
    fixture.manifest["evidence"]["path"] = f"../{outside.name}"
    fixture.write_manifest()
    return {}


def _entry_other_digest(fixture: ReferenceFixture) -> dict[str, Any]:
    fixture.manifest["evidence"]["sha256"] = _sha256(b"[]\n")
    fixture.write_manifest()
    return {}


def _no_evidence_entry(fixture: ReferenceFixture) -> dict[str, Any]:
    fixture.manifest.pop("evidence")
    fixture.write_manifest()
    return {}


@pytest.mark.parametrize(
    ("mutate", "verdict", "exit_code", "row", "phrase"),
    [
        pytest.param(_explicit_same_bytes, "RESIDUE PASS", 0, "11", None, id="explicit_same"),
        pytest.param(
            _explicit_other_bytes,
            "BLOCKED",
            2,
            "3",
            "the --evidence file is not the indexed evidence file",
            id="explicit_other_bytes",
        ),
        pytest.param(
            _explicit_missing,
            "BLOCKED",
            2,
            "3",
            "the --evidence file is missing",
            id="explicit_missing",
        ),
        pytest.param(
            _entry_outside_the_root,
            "BLOCKED",
            2,
            "3",
            "does not match the indexed recomputation evidence",
            id="entry_path_outside_the_root",
        ),
        pytest.param(
            _entry_other_digest,
            "BLOCKED",
            2,
            "3",
            "does not match the indexed recomputation evidence",
            id="entry_other_digest",
        ),
        pytest.param(
            _no_evidence_entry,
            "FAIL (numeric)",
            1,
            "10",
            "nothing authenticates it",
            id="no_evidence_entry",
        ),
    ],
)
def test_recomputation_evidence_is_the_indexed_file(
    mutate: Callable[[ReferenceFixture], dict[str, Any]],
    verdict: str,
    exit_code: int,
    row: str,
    phrase: str | None,
    reference: ReferenceFixture,
    monkeypatch: pytest.MonkeyPatch,
    tolerances: compare.Tolerances,
    listing_tables: Mapping[str, tuple[sas_reference.ListingTable, ...]],
) -> None:
    """The evidence used is the indexed recomputation evidence, read below the references root;
    the manifest's evidence entry and an explicit ``--evidence`` file must agree with it, or the
    inconsistent binding is row 3 (AAP 0.5.8, 0.6.4). The 3-ULP record makes a consistent binding
    RESIDUE PASS."""
    reference.install_seam(monkeypatch)
    _with_mean_record(3)(reference, _Context(tolerances, listing_tables))
    result = _run(reference, **mutate(reference))

    _assert_outcome(result, verdict, exit_code, row=row, phrase=phrase)


# --- Evidence records and the residue bound, one rule at a time (AAP 0.6.4, 0.6.5) ---------------

#: The nominal fixture's cells: the pinned rows times the fields of the 14 entries, 3,548 x 12 +
#: 3,548 x 2 + 60 + 9 x 60 + 60 x 2 + 10 x 4, all matched; and its matched missing cells, a SAS
#: ``.`` against a Python NaN each: 20 BASE, 20 CHG, 56 merged pval, and the STDERR, TVALUE and
#: PROBT of the two aliased ParameterEstimates rows.
_NOMINAL_CELLS = 3_548 * 12 + 3_548 * 2 + 60 + 9 * 60 + 60 * 2 + 10 * 4
_NOMINAL_MISSING = 20 + 20 + 56 + 3 * 2
_MEAN_ID = "css_stats: PROC SUMMARY statistic mean"
_N_ID = "css_stats: PROC SUMMARY statistic n"
_RECORD_VALUES_ID = "css_anadata: record-level numeric values (BASE CHG)"
_NO_VALID_RECORD = "1 cell differs with no valid evidence record"
_INVALID_RECORD = "1 cell differs and its evidence record is invalid: "


def _numeric_reason(report_id: str, field_name: str, text: str) -> str:
    """The printed row-10 reason of one first-stratum cell of ``report_id``'s ``field_name``."""
    return f"reason: numeric: {report_id}: {_FIRST_LABEL}: {field_name}: {text}"


def _invalid_warning(rule: str) -> str:
    """The printed warning of one evidence record that breaks the schema rule ``rule``."""
    return f"reason: warning: 1 evidence record is invalid: {rule}"


@dataclass(frozen=True)
class _RecordCase:
    """One evidence-record or residue-bound mutation and everything it prints.

    ``reasons`` are every ``reason:`` line, in order. One cell of one quantity differs: of
    ``quantity``, with ``expected`` cells, the ``bit_identical_share=`` text ``share``, its
    ``max_ulp`` (None prints ``-``) and its ``matched_missing`` cells; every other quantity is
    bit-identical. ``total_ulp`` is ``max_ulp_distance``, the maximum over all quantities.
    """

    mutate: Callable[[ReferenceFixture, _Context], None]
    verdict: str
    exit_code: int
    row: str
    reasons: tuple[str, ...]
    max_ulp: int | None
    total_ulp: int
    quantity: str = _MEAN_ID
    expected: int = 60
    share: str = "59/60"
    matched_missing: int = 0


def _twin_records(fixture: ReferenceFixture, _context: _Context) -> None:
    """Move the first mean 3 ULPs in SAS's SUM and commit two identical, otherwise valid records
    for it: two records for one cell make both invalid."""
    _move_mean(fixture, 3)
    record = _record("css_stats.mean", "mean", _stats_key(fixture), 3)
    fixture.add_evidence([record, dict(record)])


def _sas_mean_off_its_sum(fixture: ReferenceFixture, _context: _Context) -> None:
    """Move SAS's first mean 3 ULPs while SAS's SUM keeps the value Python's operands give, and
    commit a recompute_6a record whose flag says 6a reproduces SAS: SUM / N is not SAS's mean."""
    stats = fixture.python_tables["css_stats"]
    key = {name: stats[name].iat[0] for name in ("PARAMCD", "ATPTN", "AVISITN", "TRTPN")}
    moved = _moved(float(stats["mean"].iat[0]), 3)
    sums = fixture.native(fixture.row("final", "summary_sums", "sas7bdat")).frame
    total = float(sums["sum"].iat[_sas_row(fixture, "summary_sums", **key)])
    assert _bits(total / float(stats["n"].iat[0])) != _bits(moved)
    _set_sas_values(fixture, "css_stats", {(_sas_row(fixture, "css_stats", **key), "mean"): moved})
    fixture.add_evidence([_record("css_stats.mean", "mean", _stats_key(fixture), 3)])


def _subject_record(
    field_name: str, own_key: bool
) -> Callable[[ReferenceFixture, _Context], None]:
    """Move Python's ``field_name`` 2 ULPs in the first first-stratum ``css_anadata`` record where
    it is finite and nonzero, and commit a recompute_6a record for that cell, keyed by the cell's
    own subject key or by its stratum alone, whose other keys claim an accepted residue."""

    def mutate(fixture: ReferenceFixture, _context: _Context) -> None:
        frame = fixture.python_tables["css_anadata"]
        values = frame[field_name].to_numpy(dtype="float64")
        mask = _stratum_mask(frame, *qualify.STRATA[0]) & np.isfinite(values) & (values != 0)
        position = int(np.flatnonzero(mask)[0])
        frame.loc[position, field_name] = _moved(float(values[position]), 2)
        texts = ("STUDYID", "USUBJID", "PARAMCD") if own_key else ("PARAMCD",)
        numbers = ("ATPTN", "AVISITN") if own_key else ("ATPTN",)
        record = frame.iloc[position]
        key = {
            **{name: str(record[name]) for name in texts},
            **{name: int(_int_text(record[name])) for name in numbers},
        }
        fixture.add_evidence(
            [
                {
                    "quantity_id": "css_anadata.numeric",
                    "field": field_name,
                    "key": key,
                    "method": "recompute_6a",
                    "stage": 2,
                    "ulp_distance": 2,
                    "stage_inputs_bit_identical": True,
                    "recomputed_from_sas_values_bit_identical": True,
                }
            ]
        )

    return mutate


def _python_mean_missing(fixture: ReferenceFixture, _context: _Context) -> None:
    """Python's first mean becomes missing where SAS's is finite."""
    frame = fixture.python_tables["css_stats"]
    assert math.isfinite(float(frame["mean"].iat[0]))
    frame.loc[0, "mean"] = math.nan


def _python_n_plus_one(fixture: ReferenceFixture, _context: _Context) -> None:
    """Python's first integer count ``n`` is one more than SAS's."""
    frame = fixture.python_tables["css_stats"]
    frame.loc[0, "n"] = frame["n"].iat[0] + 1


_WALK_RECORD = {"method": "walk_6b", "recomputed": False}
_RECOMPUTE_FLAG = "a recompute_6a record must state recomputed_from_sas_values_bit_identical true"

_RECORD_CASES = [
    pytest.param(
        _RecordCase(
            _with_mean_record(3, in_sum=False, stage=4, **_WALK_RECORD),
            _RESIDUE,
            _PASS,
            "11",
            (),
            3,
            3,
        ),
        id="walk_6b_stage_4_accepted",
    ),
    pytest.param(
        _RecordCase(
            _with_mean_record(3, in_sum=False, stage=None, **_WALK_RECORD),
            _NUMERIC,
            _FAIL,
            "10",
            (
                _invalid_warning("a walk_6b record names no stage"),
                _numeric_reason(_MEAN_ID, "mean", _NO_VALID_RECORD),
            ),
            3,
            3,
        ),
        id="walk_6b_without_its_stage",
    ),
    pytest.param(
        _RecordCase(_with_mean_record(3), _RESIDUE, _PASS, "11", (), 3, 3),
        id="recompute_6a_three_ulps_accepted",
    ),
    pytest.param(
        _RecordCase(
            _with_mean_record(3, recomputed=False),
            _NUMERIC,
            _FAIL,
            "10",
            (
                _invalid_warning(_RECOMPUTE_FLAG),
                _numeric_reason(_MEAN_ID, "mean", _NO_VALID_RECORD),
            ),
            3,
            3,
        ),
        id="recompute_6a_false_recomputation_flag",
    ),
    pytest.param(
        _RecordCase(_with_mean_record(4), _RESIDUE, _PASS, "11", (), 4, 4),
        id="recompute_6a_four_ulps_accepted",
    ),
    pytest.param(
        _RecordCase(
            _with_mean_record(5),
            _NUMERIC,
            _FAIL,
            "10",
            (_numeric_reason(_MEAN_ID, "mean", "1 cell differs by more than 4 ULPs"),),
            5,
            5,
        ),
        id="recompute_6a_five_ulps",
    ),
    pytest.param(
        _RecordCase(
            _twin_records,
            _NUMERIC,
            _FAIL,
            "10",
            (
                _numeric_reason(
                    _MEAN_ID,
                    "mean",
                    f"{_INVALID_RECORD}two records name the same cell, so both are invalid",
                ),
            ),
            3,
            3,
        ),
        id="two_valid_records_for_one_cell",
    ),
    pytest.param(
        _RecordCase(
            _sas_mean_off_its_sum,
            _NUMERIC,
            _FAIL,
            "10",
            (
                _numeric_reason(
                    _MEAN_ID,
                    "mean",
                    f"{_INVALID_RECORD}the 6a recomputation from SAS's own values does not "
                    "reproduce SAS",
                ),
            ),
            3,
            3,
        ),
        id="recompute_6a_true_flag_recomputation_fails",
    ),
    *(
        pytest.param(
            _RecordCase(
                _subject_record(field_name, own_key=False),
                _NUMERIC,
                _FAIL,
                "10",
                (
                    _invalid_warning("a subject-level cell can have no valid record"),
                    _numeric_reason(_RECORD_VALUES_ID, field_name, _NO_VALID_RECORD),
                ),
                2,
                2,
                quantity=_RECORD_VALUES_ID,
                expected=3_548 * 2,
                share=f"{3_548 * 2 - 40 - 1}/{3_548 * 2 - 40}",
                matched_missing=40,
            ),
            id=f"subject_level_{field_name}_stratum_keyed_record",
        )
        for field_name in ("BASE", "CHG")
    ),
    pytest.param(
        _RecordCase(
            _python_mean_missing,
            _LOGIC,
            _FAIL,
            "8",
            (f"reason: logic: {_MEAN_ID}: {_FIRST_LABEL}: mean: 1 cell: missingness differs",),
            0,
            0,
            share="59/59",
        ),
        id="missingness_differs",
    ),
    pytest.param(
        _RecordCase(
            _python_n_plus_one,
            _LOGIC,
            _FAIL,
            "8",
            (f"reason: logic: {_N_ID}: {_FIRST_LABEL}: n: 1 cell: a count or code differs",),
            None,
            0,
            quantity=_N_ID,
            share="-",
        ),
        id="integer_count_differs",
    ),
]


@pytest.mark.parametrize("case", _RECORD_CASES)
def test_each_evidence_rule_and_residue_bound_alone(
    case: _RecordCase,
    reference: ReferenceFixture,
    monkeypatch: pytest.MonkeyPatch,
    capsys: pytest.CaptureFixture[str],
    tolerances: compare.Tolerances,
    listing_tables: Mapping[str, tuple[sas_reference.ListingTable, ...]],
) -> None:
    """Each record case changes one thing against an accepted control: a stage-4 ``walk_6b``
    record and ``recompute_6a`` records at 3 and 4 ULPs are residue, while their twins without the
    stage, with a false recomputation flag, at 5 ULPs, with a second record for the cell or with a
    recomputation that does not reproduce SAS are not. A subject-level difference is never
    residue under a record keyed by its stratum, and shows no subject value. A missing value and
    a count differ as logic, not as numerics. Each reason line names the exact rule, and the
    counts are those of the one differing cell, in the printed lines and in ``--json`` (AAP
    0.6.2, 0.6.4, 0.6.5)."""
    reference.install_seam(monkeypatch)
    case.mutate(reference, _Context(tolerances, listing_tables))
    result = _run(reference)

    _assert_outcome(result, case.verdict, case.exit_code, row=case.row)
    qualify._print_result(result)
    out = capsys.readouterr().out.splitlines()
    shown = "\n".join(out)
    assert out[1:3] == [
        f"verdict: {case.verdict} [SAS {_SYSVLONG}; SAS/STAT {_SAS_STAT}]",
        "residue_threshold_ulps: 4",
    ], shown
    assert out[5:10] == [
        f"expected_cells: {_NOMINAL_CELLS}",
        f"matched_cells: {_NOMINAL_CELLS}",
        "differing_cells: 1",
        f"matched_missing_cells: {_NOMINAL_MISSING}",
        f"max_ulp_distance: {case.total_ulp}",
    ], shown
    quantities = [line for line in out if line.startswith("quantity: ")]
    differing = [line for line in quantities if " differing=0 " not in line]
    ulp = "-" if case.max_ulp is None else str(case.max_ulp)
    assert len(differing) == 1, shown
    assert differing[0].startswith(
        f"quantity: {case.quantity} expected={case.expected} matched={case.expected} differing=1 "
        f"bit_identical_share={case.share} max_ulp={ulp} "
    ), differing
    assert differing[0].endswith(f" matched_missing={case.matched_missing}"), differing
    assert [line for line in out if line.startswith("reason: ")] == list(case.reasons), shown

    data = qualify._json_payload(result)
    payload = _strict_json(data)
    assert (payload["verdict"], payload["exit_code"], payload["row"]) == (
        case.verdict,
        case.exit_code,
        case.row,
    )
    assert (
        payload["differing_cells"],
        payload["matched_missing_cells"],
        payload["max_ulp_distance"],
    ) == (1, _NOMINAL_MISSING, case.total_ulp)
    item = next(item for item in payload["quantities"] if item["quantity"] == case.quantity)
    assert (item["differing"], item["max_ulp"], item["matched_missing"]) == (
        1,
        case.max_ulp,
        case.matched_missing,
    )
    texts = [f"reason: {reason['kind']}: {reason['text']}" for reason in payload["reasons"]]
    assert texts == list(case.reasons)
    everything = f"{shown}\n{data.decode('ascii')}"
    assert not [value for value in _subject_values(reference) if value in everything]


_SAME_CELL_WARNING = (
    "reason: warning: 1 evidence record names a cell that does not differ and is ignored"
)
_OTHERWISE_WARNING = (
    "reason: warning: 1 evidence record names a cell that differs other than numerically (in "
    "keys or columns, counts, codes, flags, missingness or finiteness: rows 7 to 9), which no "
    "record can make residue, and is ignored"
)


def _record_on_missing_mean(fixture: ReferenceFixture, context: _Context) -> list[dict[str, Any]]:
    record = _record("css_stats.mean", "mean", _stats_key(fixture), 0)
    _python_mean_missing(fixture, context)
    return [record]


def _record_on_larger_count(fixture: ReferenceFixture, context: _Context) -> list[dict[str, Any]]:
    record = _record("css_stats.n", "n", _stats_key(fixture), 0)
    _python_n_plus_one(fixture, context)
    return [record]


def _record_on_missing_key(fixture: ReferenceFixture, context: _Context) -> list[dict[str, Any]]:
    record = _record("css_stats.mean", "mean", _stats_key(fixture), 0)
    _missing_and_extra_key(fixture, context)
    return [record]


def _record_on_extra_unpinned_key(
    fixture: ReferenceFixture, _context: _Context
) -> list[dict[str, Any]]:
    """A Python-only ``css_stats`` row in a stratum outside the pinned ones, and a record for its
    mean: a key difference that the 6b walk does not take up, since it names no pinned stratum."""
    frame = fixture.python_tables["css_stats"]
    added = frame.iloc[[0]].copy()
    added["ATPTN"] = 999.0
    fixture.python_tables["css_stats"] = pd.concat([frame, added], ignore_index=True)
    return [_record("css_stats.mean", "mean", _stats_key(fixture, len(frame)), 0)]


def _record_on_absent_column(
    fixture: ReferenceFixture, _context: _Context
) -> list[dict[str, Any]]:
    record = _record("css_stats.mean", "mean", _stats_key(fixture), 0)
    frame = fixture.python_tables["css_stats"]
    fixture.python_tables["css_stats"] = frame.drop(columns="mean")
    return [record]


def _record_on_identical_cell(
    fixture: ReferenceFixture, _context: _Context
) -> list[dict[str, Any]]:
    return [_record("css_stats.mean", "mean", _stats_key(fixture, 1), 0)]


def _records_on_missing_and_identical_means(
    fixture: ReferenceFixture, context: _Context
) -> list[dict[str, Any]]:
    identical = _record_on_identical_cell(fixture, context)
    return [*_record_on_missing_mean(fixture, context), *identical]


@pytest.mark.parametrize(
    ("prepare", "verdict", "exit_code", "row", "stands", "warnings"),
    [
        pytest.param(
            _record_on_missing_mean,
            _LOGIC,
            _FAIL,
            "8",
            f"reason: logic: {_MEAN_ID}: {_FIRST_LABEL}: mean: 1 cell: missingness differs",
            (_OTHERWISE_WARNING,),
            id="missingness_differs",
        ),
        pytest.param(
            _record_on_larger_count,
            _LOGIC,
            _FAIL,
            "8",
            f"reason: logic: {_N_ID}: {_FIRST_LABEL}: n: 1 cell: a count or code differs",
            (_OTHERWISE_WARNING,),
            id="count_differs",
        ),
        pytest.param(
            _record_on_missing_key,
            _LOGIC,
            _FAIL,
            "7",
            None,
            (_OTHERWISE_WARNING,),
            id="key_missing_in_python",
        ),
        pytest.param(
            _record_on_extra_unpinned_key,
            _LOGIC,
            _FAIL,
            "7",
            None,
            (_OTHERWISE_WARNING,),
            id="extra_key_outside_the_pinned_strata",
        ),
        pytest.param(
            _record_on_absent_column,
            _LOGIC,
            _FAIL,
            "7",
            "reason: logic: the Python css_stats lacks the compared columns mean",
            (_OTHERWISE_WARNING,),
            id="python_column_absent",
        ),
        pytest.param(
            _record_on_identical_cell,
            _EXACT,
            _PASS,
            "13",
            None,
            (_SAME_CELL_WARNING,),
            id="cell_does_not_differ",
        ),
        pytest.param(
            _records_on_missing_and_identical_means,
            _LOGIC,
            _FAIL,
            "8",
            f"reason: logic: {_MEAN_ID}: {_FIRST_LABEL}: mean: 1 cell: missingness differs",
            (_SAME_CELL_WARNING, _OTHERWISE_WARNING),
            id="one_record_of_each",
        ),
    ],
)
def test_an_ignored_record_is_told_apart_by_how_its_cell_differs(
    prepare: Callable[[ReferenceFixture, _Context], list[dict[str, Any]]],
    verdict: str,
    exit_code: int,
    row: str,
    stands: str | None,
    warnings: tuple[str, ...],
    reference: ReferenceFixture,
    monkeypatch: pytest.MonkeyPatch,
    capsys: pytest.CaptureFixture[str],
    tolerances: compare.Tolerances,
    listing_tables: Mapping[str, tuple[sas_reference.ListingTable, ...]],
) -> None:
    """An evidence record for a cell that is no finite numeric difference is ignored with a
    warning that says how its cell stands: "does not differ" only for a cell that is identical,
    and its own warning for one that differs in a count, missingness, key or absent column, which
    rows 7 to 9 decide and no record makes residue. The record changes no verdict, row or other
    reason: they equal those of the same comparison without evidence (AAP 0.6.4, 0.6.5)."""
    reference.install_seam(monkeypatch)
    records = prepare(reference, _Context(tolerances, listing_tables))
    without = _run(reference)
    reference.add_evidence(records)
    result = _run(reference)

    _assert_outcome(result, verdict, exit_code, row=row)
    _assert_outcome(without, verdict, exit_code, row=row)
    assert [reason for reason in result.reasons if reason.kind != "warning"] == [
        reason for reason in without.reasons if reason.kind != "warning"
    ]
    qualify._print_result(result)
    out = capsys.readouterr().out.splitlines()
    shown = "\n".join(out)
    reasons = [line for line in out if line.startswith("reason: ")]
    assert [line for line in reasons if line.startswith("reason: warning: ")] == list(
        warnings
    ), shown
    if stands is not None:
        assert stands in reasons, shown


def test_a_record_keyed_by_a_subject_is_refused_without_showing_it(
    reference: ReferenceFixture,
    monkeypatch: pytest.MonkeyPatch,
    capsys: pytest.CaptureFixture[str],
    tolerances: compare.Tolerances,
    listing_tables: Mapping[str, tuple[sas_reference.ListingTable, ...]],
) -> None:
    """A record for a differing subject-level cell keyed by the cell's own STUDYID and USUBJID
    puts subject values into the committed evidence, which then fails the subject scan its index
    row records: the folder is not admitted (row 5), so the difference is never residue, and no
    subject value is printed, written to ``--json`` or carried by a reason (AAP 0.5.8, 0.6.4,
    0.6.5)."""
    reference.install_seam(monkeypatch)
    _subject_record("CHG", own_key=True)(reference, _Context(tolerances, listing_tables))
    result = _run(reference)

    _assert_outcome(result, _BLOCKED, _STOP, row="5")
    qualify._print_result(result)
    out = capsys.readouterr().out.splitlines()
    assert [line for line in out if line.startswith("reason: ")] == [
        (
            "reason: blocked: final recomputation_evidence json: the committed file fails the "
            "subject scan its index row records as passed"
        )
    ], out
    assert "references: none admitted" in out and "differing_cells: 0" in out, out
    everything = "\n".join([*out, qualify._json_payload(result).decode("ascii")])
    assert not [value for value in _subject_values(reference) if value in everything]


@pytest.mark.parametrize(
    ("evidence", "verdict", "exit_code", "refusal"),
    [
        pytest.param(_evidence_copy, _RESIDUE, _PASS, None, id="copy_of_the_indexed_bytes"),
        pytest.param(
            lambda fixture: _evidence_copy(fixture, b"[]\n"),
            _BLOCKED,
            _STOP,
            "the --evidence file is not the indexed evidence file the manifest's evidence entry "
            "binds",
            id="other_bytes",
        ),
        pytest.param(
            lambda fixture: fixture.run_dir / "absent_evidence.json",
            _BLOCKED,
            _STOP,
            "the --evidence file is missing",
            id="path_holding_no_file",
        ),
    ],
)
def test_evidence_option_is_held_to_the_indexed_file(
    evidence: Callable[[ReferenceFixture], Path],
    verdict: str,
    exit_code: int,
    refusal: str | None,
    reference: ReferenceFixture,
    monkeypatch: pytest.MonkeyPatch,
    capsys: pytest.CaptureFixture[str],
    tmp_path: Path,
    tolerances: compare.Tolerances,
    listing_tables: Mapping[str, tuple[sas_reference.ListingTable, ...]],
) -> None:
    """``--evidence`` on the command line, against a 3-ULP SUM difference and its valid record: a
    copy of the indexed evidence outside the references is that evidence, so the cell is the one
    accepted residue; other bytes, or a path that holds no file, are row 3, and nothing is
    compared (AAP 0.6.4)."""
    reference.install_seam(monkeypatch)
    _with_mean_record(3)(reference, _Context(tolerances, listing_tables))
    target = tmp_path / "evidence_option.json"
    argv = [*_reference_argv(reference), "--evidence", str(evidence(reference)), "--json"]
    code, out, err = _cli([*argv, str(target)], capsys)
    shown = "\n".join(out + err)

    assert code == exit_code, shown
    assert out[1] == f"verdict: {verdict} [SAS {_SYSVLONG}; SAS/STAT {_SAS_STAT}]", shown
    reasons = [line for line in out if line.startswith("reason: ")]
    quantities = [line for line in out if line.startswith("quantity: ")]
    payload = _strict_json(target.read_bytes())
    if refusal is None:
        assert out[4:10] == [
            f"references: {reference.references}",
            f"expected_cells: {_NOMINAL_CELLS}",
            f"matched_cells: {_NOMINAL_CELLS}",
            "differing_cells: 1",
            f"matched_missing_cells: {_NOMINAL_MISSING}",
            "max_ulp_distance: 3",
        ], shown
        differing = [line for line in quantities if " differing=0 " not in line]
        assert len(differing) == 1, shown
        assert differing[0].startswith(
            f"quantity: {_MEAN_ID} expected=60 matched=60 differing=1 bit_identical_share=59/60 "
            "max_ulp=3 "
        ), differing
        assert differing[0].endswith(" matched_missing=0"), differing
        assert (reasons, payload["row"]) == ([], "11"), shown
    else:
        assert out[4:10] == [
            "references: none admitted",
            f"expected_cells: {_NOMINAL_CELLS}",
            "matched_cells: 0",
            "differing_cells: 0",
            "matched_missing_cells: 0",
            "max_ulp_distance: -",
        ], shown
        unread = " not evaluated: the references were not admitted"
        assert all(line.endswith(unread) for line in quantities), shown
        assert (reasons, payload["row"]) == ([f"reason: blocked: {refusal}"], "3"), shown
    assert (payload["verdict"], payload["exit_code"]) == (verdict, exit_code)


#: The reason a regular-file refusal of ``--evidence`` gives, as ``_Admitter._read`` words it.
_NOT_REGULAR = "is not a contained regular file with one hard link"


def _ignored_evidence_option(problem: str) -> str:
    """The warning of an explicit ``--evidence`` that cannot be read, beside a manifest without
    an evidence entry; it names the option, never the path."""
    return (
        f"the --evidence file {problem} and the manifest has no evidence entry, so --evidence is "
        "ignored"
    )


def _explicit_evidence(fixture: ReferenceFixture, kind: str) -> Path:
    """An explicit ``--evidence`` path outside both stores: a readable empty record list, or one
    that holds no readable file: nothing, a directory or a FIFO without a writer."""
    path = fixture.run_dir / f"{kind}_evidence.json"
    if kind == "readable":
        path.write_bytes(b"[]\n")
    elif kind == "directory":
        path.mkdir()
    elif kind == "fifo":
        os.mkfifo(path)
    elif kind != "missing":
        raise ValueError(f"unknown explicit evidence kind {kind!r}")
    return path


@contextlib.contextmanager
def _unblocked(seconds: int = 120) -> Iterator[None]:
    """Fail, rather than hang, when the body blocks for ``seconds``: a FIFO opened for reading
    without ``O_NONBLOCK`` waits for a writer forever. ``pytest.fail`` is no ``OSError``, so no
    read refusal of qualify absorbs it."""

    def expire(_signum: int, _frame: object) -> None:
        pytest.fail(f"qualification blocked for {seconds} s")

    previous = signal.signal(signal.SIGALRM, expire)
    signal.alarm(seconds)
    try:
        yield
    finally:
        signal.alarm(0)
        signal.signal(signal.SIGALRM, previous)


@pytest.mark.parametrize(
    ("kind", "expected"),
    [
        pytest.param(None, [], id="default_absent"),
        pytest.param(
            "readable",
            [
                (
                    "an evidence file is present but the manifest has no evidence entry, so "
                    "nothing authenticates it and it is ignored"
                )
            ],
            id="readable",
        ),
        pytest.param("missing", [_ignored_evidence_option("is missing")], id="missing"),
        pytest.param("directory", [_ignored_evidence_option(_NOT_REGULAR)], id="directory"),
        pytest.param("fifo", [_ignored_evidence_option(_NOT_REGULAR)], id="fifo"),
    ],
)
def test_an_evidence_option_without_an_entry_is_ignored_with_a_warning(
    kind: str | None,
    expected: list[str],
    reference: ReferenceFixture,
    monkeypatch: pytest.MonkeyPatch,
) -> None:
    """Without a manifest evidence entry no evidence file is used, so the verdict stays EXACT
    PASS; an explicit ``--evidence`` still gives one warning, which says why when the path is
    missing, a directory or a FIFO (read without blocking), while the absent default file leaves
    nothing to ignore and gives no reason (AAP 0.6.4)."""
    reference.install_seam(monkeypatch)
    assert "evidence" not in reference.manifest
    assert not (reference.references / _EVIDENCE_NAME).exists()
    evidence = None if kind is None else _explicit_evidence(reference, kind)
    with _unblocked():
        result = _run(reference, evidence=evidence)

    _assert_outcome(result, _EXACT, _PASS, row="13")
    assert [(reason.kind, reason.row, reason.text) for reason in result.reasons] == [
        ("warning", None, text) for text in expected
    ]


def test_an_evidence_option_directory_without_an_entry_is_a_printed_warning(
    reference: ReferenceFixture,
    monkeypatch: pytest.MonkeyPatch,
    capsys: pytest.CaptureFixture[str],
) -> None:
    """``python -m wpct qualify --evidence <directory>`` on a manifest without an evidence entry
    prints EXACT PASS, exit 0, and one warning naming the ``--evidence`` file but not its path,
    with nothing on stderr (AAP 0.6.4)."""
    reference.install_seam(monkeypatch)
    target = _explicit_evidence(reference, "directory")
    code, out, err = _cli([*_reference_argv(reference), "--evidence", str(target)], capsys)
    shown = "\n".join(out + err)

    assert (code, err) == (_PASS, []), shown
    assert out[1] == f"verdict: {_EXACT} [SAS {_SYSVLONG}; SAS/STAT {_SAS_STAT}]", shown
    assert [line for line in out if line.startswith("reason: ")] == [
        f"reason: warning: {_ignored_evidence_option(_NOT_REGULAR)}"
    ], shown
    assert str(target) not in shown and target.name not in shown, shown


@pytest.mark.parametrize(
    ("store", "phrase", "unread"),
    [
        pytest.param(
            lambda fixture, repo: repo / "python" / "wpct" / "tests",
            "lies inside the checkout",
            True,
            id="inside_the_checkout",
        ),
        pytest.param(
            lambda fixture, repo: fixture.references / "logs",
            "and --references lie one inside the other",
            False,
            id="inside_references",
        ),
        pytest.param(
            lambda fixture, repo: fixture.references.parent.parent,
            "and --references lie one inside the other",
            False,
            id="containing_references",
        ),
    ],
)
def test_external_store_lies_outside_the_checkout_and_apart_from_references(
    store: Callable[[ReferenceFixture, Path], Path],
    phrase: str,
    unread: bool,
    reference: ReferenceFixture,
    monkeypatch: pytest.MonkeyPatch,
    repo_paths: RepoPaths,
) -> None:
    """An external store in the checkout, inside ``--references`` or holding it is refused under
    row 5 before any subject-level read (AAP 0.5.8, 0.8.3). Where the store shares no file with
    the golden folder, nothing below it is opened."""
    reference.install_seam(monkeypatch)
    external = store(reference, repo_paths.repo_root)
    below = f"{os.path.realpath(external)}{os.sep}"
    opened: list[str] = []
    real_open = os.open

    def spy_open(path: Any, flags: int, mode: int = 0o777, *, dir_fd: int | None = None) -> int:
        target = _opened_path(path, dir_fd)
        if target is not None and target.startswith(below):
            opened.append(target)
        return real_open(path, flags, mode, dir_fd=dir_fd)

    with monkeypatch.context() as patched:
        patched.setattr(os, "open", spy_open)
        result = qualify.run_qualification(
            reference.references, reference.python_tables, None, external_evidence=external
        )

    _assert_outcome(result, "BLOCKED", 2, row="5", phrase=phrase)
    attempted = [
        reason.text
        for reason in result.reasons
        if re.match(r"the external (final|baseline) ", reason.text)
        or "the raw copy of" in reason.text
    ]
    assert attempted == []
    if unread:
        assert opened == []


# --- Admission gates, each broken alone (AAP 0.5.6, 0.5.8, 0.6.1; failure-table rows 4 and 5) ---


@dataclass(frozen=True)
class _Gate:
    """One admission gate broken alone in the nominal fixture, every digest it does not test
    resealed (AAP 0.7.2).

    ``reasons`` lists, as ``(row, text)``, every reason with a row that the run gives, word for
    word: the gate's own reason in the deciding ``row``, and what the broken gate itself entails,
    such as the unbound role of an artefact that is gone. A reason of any other gate, or a gate
    reason that goes missing, fails the case.
    """

    mutate: Callable[[ReferenceFixture, _Context], None]
    row: str
    reasons: tuple[tuple[str, str], ...]


def _first_finite(column: str) -> _CsvEdit:
    """Flip the lowest bit of the first finite ``column`` cell of a HEX16 file."""

    def edit(header: list[str], records: list[list[str]]) -> None:
        position = header.index(column)
        for record in records:
            pattern = int(record[position], 16)
            if (pattern >> 52) & 0x7FF != 0x7FF:
                record[position] = _hex16(pattern ^ 1)
                return
        raise AssertionError(f"the HEX16 file holds no finite {column} cell")

    return edit


def _new_baseline_key(header: list[str], records: list[list[str]]) -> None:
    """Give the first record a TRTPN that no capture record has, its text and bits alike."""
    records[0][header.index("TRTPN")] = "99"
    records[0][header.index("TRTPN_hex16")] = _hex16(_bits(99.0))


def _baseline_hex16(table: str, edit: _CsvEdit) -> Callable[[ReferenceFixture, _Context], None]:
    """Apply ``edit`` to the baseline HEX16 file of ``table`` alone and reseal, so every digest
    holds and only baseline agreement can see the change."""

    def mutate(fixture: ReferenceFixture, _context: _Context) -> None:
        fixture.edit_hex16("baseline", table, edit)
        fixture.reseal()

    return mutate


def _session_log_unbound(fixture: ReferenceFixture, _context: _Context) -> None:
    """Remove the final session log, its raw copy and its index row, and rewrite the index and its
    manifest entry. The manifest's log entry keeps naming the removed file, which no index row now
    binds; ``reseal`` would bind the entry to the session log's row, so it is not used."""
    row = fixture.row("final", "session_log", "text")
    fixture.path(row).unlink()
    fixture.raw_path(row).unlink()
    fixture.index.remove(row)
    columns = qualify.EVIDENCE_INDEX_COLUMNS
    records = [[entry[column] for column in columns] for entry in fixture.index]
    _write_csv(fixture.references / _INDEX_NAME, columns, records)
    data = (fixture.references / _INDEX_NAME).read_bytes()
    _manifest_entry(fixture, _INDEX_NAME).update(
        bytes=len(data),
        sha256=_sha256(data),
        rows=fixture._rows("csv", data),
        columns=fixture._columns(_INDEX_NAME, fixture.file_meta[_INDEX_NAME], data),
    )
    fixture.write_manifest()


def _session_log_file_absent(fixture: ReferenceFixture, _context: _Context) -> None:
    """Remove the final session log and its raw copy; its index row and every digest stay."""
    row = fixture.row("final", "session_log", "text")
    fixture.path(row).unlink()
    fixture.raw_path(row).unlink()


def _first_stratum_key(**names: str) -> dict[str, str | float]:
    """A key of the first pinned stratum: its PARAMCD and ATPTN, then ``names``."""
    paramcd, atptn = qualify.STRATA[0]
    return {"PARAMCD": paramcd, "ATPTN": atptn, **names}


def _native_row(
    fixture: ReferenceFixture, table: str, key: Mapping[str, str | float]
) -> np.ndarray:
    """The mask of the one native row of the final ``table`` whose key columns equal ``key``."""
    frame = fixture.native(fixture.row("final", table, "sas7bdat")).frame
    mask = np.ones(len(frame), dtype=bool)
    for name, value in key.items():
        mask &= (frame[name] == value).to_numpy(dtype=bool)
    assert int(mask.sum()) == 1, f"{table}: {int(mask.sum())} native rows with the key {key}"
    return mask


def _native_value(
    fixture: ReferenceFixture, table: str, key: Mapping[str, str | float], column: str
) -> Any:
    """The ``column`` value of the one native row of the final ``table`` whose key is ``key``."""
    frame = fixture.native(fixture.row("final", table, "sas7bdat")).frame
    return frame.loc[_native_row(fixture, table, key), column].iat[0]


def _set_final_cells(
    fixture: ReferenceFixture,
    table: str,
    key: Mapping[str, str | float],
    cells: Mapping[str, str | float],
) -> None:
    """Set ``cells`` of the one record of the final ``table`` whose key is ``key``, alike in its
    HEX16, CSV and native forms, and reseal. A character cell that is not a key column is held
    by the CSV and native forms only."""
    texts = {
        name: value if isinstance(value, str) else _int_text(value) for name, value in key.items()
    }

    def edit(header: list[str], records: list[list[str]], number: Callable[[float], str]) -> None:
        hits = [
            record
            for record in records
            if all(record[header.index(name)] == text for name, text in texts.items())
        ]
        assert len(hits) == 1, f"{table}: {len(hits)} records with the key {texts}"
        for column, value in cells.items():
            if column in header:
                hits[0][header.index(column)] = value if isinstance(value, str) else number(value)

    mask = _native_row(fixture, table, key)
    fixture.edit_hex16(
        "final",
        table,
        lambda header, records: edit(header, records, lambda value: _hex16(_bits(value))),
    )
    path = fixture.path(fixture.row("final", table, "csv"))
    header, records = _read_csv(path)
    edit(header, records, lambda value: _number_text(value, None))
    _write_csv(path, header, records)

    def native(entry: _Native) -> None:
        for column, value in cells.items():
            entry.frame.loc[mask, column] = value

    fixture.set_native("final", table, native)
    fixture.reseal()


def _nobs_count(kind: str) -> Callable[[ReferenceFixture, _Context], None]:
    """One observation more in ``N`` of the first stratum's NObs ``kind`` row (``Read`` or
    ``Used``); its ``NObsRead`` and ``NObsUsed`` stay as they are."""

    def mutate(fixture: ReferenceFixture, _context: _Context) -> None:
        key = _first_stratum_key(Label=f"Number of Observations {kind}")
        count = float(_native_value(fixture, "glm_nobs", key, "N"))
        _set_final_cells(fixture, "glm_nobs", key, {"N": count + 1})

    return mutate


def _class_levels(
    levels: Callable[[list[str]], list[str]],
) -> Callable[[ReferenceFixture, _Context], None]:
    """The first stratum's ClassLevels ``Values`` text with its levels rewritten by ``levels``."""

    def mutate(fixture: ReferenceFixture, _context: _Context) -> None:
        key = _first_stratum_key(Class=wpct_f_07_02.Config().tn_var)
        listed = str(_native_value(fixture, "glm_classlevels", key, "Values")).split()
        _set_final_cells(fixture, "glm_classlevels", key, {"Values": " ".join(levels(listed))})

    return mutate


def _restaged(inserts: Mapping[int, Sequence[str]]) -> Callable[[ReferenceFixture, _Context], None]:
    """Commit the final staged diff of a staged copy made with ``inserts`` instead of the
    permitted ones, its raw copy beside it, and reseal."""

    def mutate(fixture: ReferenceFixture, _context: _Context) -> None:
        text = (RepoPaths.checkout().repo_root / _PROGRAM_RELATIVE).read_bytes().decode("latin-1")
        program = [line.rstrip("\r") for line in _lines(text)]
        diff = qualify.unified_diff(
            _lf_text(program),
            _lf_text(_staged_copy(program, _ATTEMPTS["final"], "work", inserts)),
            f"a/{_PROGRAM_RELATIVE}",
            f"b/{PROGRAM_07_02}_staged.sas",
        )
        row = fixture.row("final", "staged_diff", "text")
        fixture.path(row).write_bytes(diff.encode("latin-1"))
        fixture.raw_path(row).write_bytes(_substitute(diff).encode("latin-1"))
        fixture.reseal()

    return mutate


def _replica_estimate(
    cells: Callable[[float], Mapping[str, str | float]],
) -> Callable[[ReferenceFixture, _Context], None]:
    """Set ``cells(estimate)`` of the first stratum's first replica estimate with a finite value,
    in ``glm_replica_estimates`` alone; the captured ParameterEstimates stay as they are."""

    def mutate(fixture: ReferenceFixture, _context: _Context) -> None:
        frame = fixture.native(fixture.row("final", "glm_replica_estimates", "sas7bdat")).frame
        paramcd, atptn = qualify.STRATA[0]
        rows = np.flatnonzero(
            _stratum_mask(frame, paramcd, atptn) & np.isfinite(frame["Estimate"].to_numpy())
        )
        label = str(frame["Parameter"].iat[rows[0]])
        estimate = float(frame["Estimate"].iat[rows[0]])
        key = _first_stratum_key(Parameter=label)
        _set_final_cells(fixture, "glm_replica_estimates", key, cells(estimate))

    return mutate


def _unestablished_with_aliased_flipped(fixture: ReferenceFixture, context: _Context) -> None:
    """The first stratum's replica estimate one ULP away, and Python's ALIASED flag of that
    stratum's aliased parameter flipped: with the aliasing unestablished, the ALIASED comparison
    is not made, so no row-8 reason follows (AAP 0.6.1)."""
    _replica_estimate(lambda estimate: {"Estimate": _moved(estimate, 1)})(fixture, context)
    _flip_aliased(fixture.python_tables["parameter_estimates"])


def _unbound_files(
    table: str, formats: Sequence[str] = qualify.TABLE_FORMATS
) -> Callable[[ReferenceFixture, _Context], None]:
    """Remove the final ``table`` files in ``formats``, with their index rows and manifest
    entries, and reseal."""

    def mutate(fixture: ReferenceFixture, _context: _Context) -> None:
        for file_format in formats:
            row = fixture.row("final", table, file_format)
            fixture.path(row).unlink()
            fixture.index.remove(row)
            fixture.file_meta.pop(row["path"])
        fixture.reseal()

    return mutate


def _duplicated_binding(
    table: str, file_format: str
) -> Callable[[ReferenceFixture, _Context], None]:
    """A second evidence-index row for the final ``table`` file in ``file_format``, resealed."""

    def mutate(fixture: ReferenceFixture, _context: _Context) -> None:
        fixture.index.append(dict(fixture.row("final", table, file_format)))
        fixture.reseal()

    return mutate


def _raw_session_log(
    transform: Callable[[str], str], *, reseal: bool = True
) -> Callable[[ReferenceFixture, _Context], None]:
    """Apply ``transform`` to the raw copy of the final session log alone; reseal, so its
    raw_sha256 holds, unless that digest is what the case tests."""

    def mutate(fixture: ReferenceFixture, _context: _Context) -> None:
        path = fixture.raw_path(fixture.row("final", "session_log", "text"))
        before = path.read_bytes().decode("latin-1")
        after = transform(before)
        assert after != before, "the edit leaves the raw session log unchanged"
        path.write_bytes(after.encode("latin-1"))
        if reseal:
            fixture.reseal()

    return mutate


def _one_home_value_changed(text: str) -> str:
    """The first of several occurrences of the raw ``<ODA_HOME>`` value given another value."""
    value = _RAW_VALUES["<ODA_HOME>"]
    assert text.count(value) > 1, "the raw session log holds the <ODA_HOME> value only once"
    return text.replace(value, "/home/u0000001", 1)


_RAW_COPY_INCONSISTENT = (
    "the raw copy of the final session_log is not the committed text with each redaction token "
    "replaced consistently"
)
#: A revision no repository holds: the SHA-1 of a synthetic text, never of a git object.
_ABSENT_REVISION = hashlib.sha1(b"WPCT synthetic fixture: no such revision").hexdigest()

_ADMISSION_GATE_CASES = [
    *(
        pytest.param(
            _Gate(
                _baseline_hex16(table, _first_finite(column)),
                "4",
                (("4", f"baseline agreement: {table}: 1 cell differs from the baseline's bits"),),
            ),
            id=f"baseline_{table}_cell",
        )
        for table, column in (
            ("css_stats", "mean"),
            ("parameter_estimates", "Estimate"),
            ("css_anadata", "CHG"),
        )
    ),
    pytest.param(
        _Gate(
            _baseline_hex16("css_stats", _new_baseline_key),
            "4",
            (
                (
                    "4",
                    (
                        "baseline agreement: css_stats: 1 key only in the capture, 1 only in the "
                        "baseline"
                    ),
                ),
            ),
        ),
        id="baseline_css_stats_key",
    ),
    pytest.param(
        _Gate(
            _session_log_unbound,
            "4",
            (
                ("4", "the final session log is missing"),
                ("4", "the manifest's log entry does not name the bound session log"),
                ("5", "1 required evidence file is not bound: final session_log text"),
            ),
        ),
        id="session_log_unbound",
    ),
    pytest.param(
        _Gate(
            _session_log_file_absent,
            "4",
            (
                ("4", "the final session log is missing"),
                ("5", "the final session_log text file the index binds is missing"),
            ),
        ),
        id="session_log_file_absent",
    ),
    *(
        pytest.param(
            _Gate(
                _nobs_count(kind),
                "4",
                (("4", f"DIABP/815: NObs {kind} differs from {text} (N of the {kind} row)"),),
            ),
            id=f"nobs_{kind.lower()}",
        )
        for kind, text in (
            ("Read", "the glm_input rows the WHERE text selects"),
            ("Used", "the complete cases of glm_input"),
        )
    ),
    *(
        pytest.param(
            _Gate(
                _class_levels(levels),
                "4",
                (
                    (
                        "4",
                        (
                            "DIABP/815: ClassLevels does not list exactly the CLASS levels of the "
                            "used rows"
                        ),
                    ),
                ),
            ),
            id=f"classlevels_{name}",
        )
        for name, levels in (
            ("level_unlisted", lambda listed: listed[1:]),
            ("unused_level_listed", lambda listed: [str(int(listed[0]) + 1), *listed[1:]]),
        )
    ),
    pytest.param(
        _Gate(
            _restaged({**_INSERTS, 308: (*_INSERTS[308], "data css_stats;")}),
            "4",
            (
                (
                    "4",
                    (
                        "final staged copy: the insertion after line 308 (@@ -308,0 +360,15 @@) is "
                        "not the permitted instrumented insert: 15 lines where 14 are permitted, "
                        "the first difference at its line 15"
                    ),
                ),
                (
                    "4",
                    (
                        "final staged copy: an inserted statement writes a name outside "
                        "work._wpct_* and wpctcap.*"
                    ),
                ),
            ),
        ),
        id="staged_statement_writes_a_program_data_set",
    ),
    pytest.param(
        _Gate(
            _restaged({**_INSERTS, 280: _INSERTS[280][:-4]}),
            "4",
            (
                (
                    "4",
                    (
                        "final staged copy: the insertion after line 280 (@@ -280,0 +283,45 @@) is "
                        "not the permitted instrumented insert: 45 lines where 49 are permitted, "
                        "the first difference at its line 46"
                    ),
                ),
            ),
        ),
        id="staged_glm_input_capture_omitted",
    ),
    *(
        pytest.param(
            _Gate(
                _replica_estimate(cells),
                "5",
                (
                    (
                        "5",
                        (
                            "aliasing unestablished for DIABP/815: the replica fit does not "
                            f"reproduce the captured ParameterEstimates by {by} (missing "
                            "evidence: glm_replica_estimates)"
                        ),
                    ),
                ),
            ),
            id=f"alias_replica_differs_by_{by}",
        )
        for by, cells in (
            ("bits", lambda estimate: {"Estimate": _moved(estimate, 1)}),
            ("key", lambda _estimate: {"Parameter": "TRTPN 99"}),
        )
    ),
    pytest.param(
        _Gate(
            _unestablished_with_aliased_flipped,
            "5",
            (
                (
                    "5",
                    (
                        "aliasing unestablished for DIABP/815: the replica fit does not reproduce "
                        "the captured ParameterEstimates by bits (missing evidence: "
                        "glm_replica_estimates)"
                    ),
                ),
            ),
        ),
        id="alias_unestablished_leaves_aliased_uncompared",
    ),
    pytest.param(
        _Gate(
            _unbound_files("glm_invxpx"),
            "5",
            (
                (
                    "5",
                    (
                        "3 required evidence files are not bound: final glm_invxpx sas7bdat, "
                        "final glm_invxpx csv, final glm_invxpx hex16"
                    ),
                ),
                *(
                    (
                        "5",
                        (
                            f"aliasing unestablished for {label}: missing evidence: glm_invxpx, "
                            "not admitted"
                        ),
                    )
                    for label in ("DIABP/815", "SYSBP/816")
                ),
            ),
        ),
        id="alias_invxpx_missing",
    ),
    pytest.param(
        _Gate(
            _unbound_files("glm_xpx", ("csv",)),
            "5",
            (("5", "1 required evidence file is not bound: final glm_xpx csv"),),
        ),
        id="index_role_missing",
    ),
    pytest.param(
        _Gate(
            _duplicated_binding("glm_xpx", "csv"),
            "5",
            (("5", "1 evidence-index binding is duplicated: final glm_xpx csv"),),
        ),
        id="index_role_duplicated",
    ),
    pytest.param(
        _Gate(
            _raw_session_log(
                lambda text: text.replace("Wrote the staged copy", "Wrote the staged Copy", 1)
            ),
            "5",
            (("5", _RAW_COPY_INCONSISTENT),),
        ),
        id="raw_copy_text_differs",
    ),
    pytest.param(
        _Gate(_raw_session_log(_one_home_value_changed), "5", (("5", _RAW_COPY_INCONSISTENT),)),
        id="raw_copy_token_replaced_inconsistently",
    ),
    pytest.param(
        _Gate(
            _raw_session_log(_one_home_value_changed, reseal=False),
            "5",
            (("5", "the raw copy of the final session_log does not match its raw_sha256"),),
        ),
        id="raw_copy_digest",
    ),
    *(
        pytest.param(
            _Gate(_manifest_edit(edit), "5", (("5", text),)),
            id=f"binding_{name}",
        )
        for name, edit, text in (
            (
                "launcher_sha256",
                lambda manifest: manifest["inputs"].update(
                    launcher_sha256=_sha256(b"another launcher")
                ),
                "inputs.launcher_sha256 is not the launcher's blob at run.git_sha_tested",
            ),
            (
                "advs_xpt_sha256",
                lambda manifest: manifest["inputs"].update(
                    advs_xpt_sha256=_sha256(b"another advs.xpt")
                ),
                f"inputs.advs_xpt_sha256 differs from the repository's {_ADVS_RELATIVE}",
            ),
            (
                "program_sha256",
                lambda manifest: manifest["inputs"].update(
                    program_sha256=_sha256(b"another program")
                ),
                f"inputs.program_sha256 differs from the repository's {_PROGRAM_RELATIVE}",
            ),
            (
                "macro_sha256",
                lambda manifest: manifest["inputs"]["macros"].update(
                    {qualify.LAUNCHER_MACROS[0]: _sha256(b"another macro")}
                ),
                "inputs.macros differs from the repository for 1 macro",
            ),
        )
    ),
    pytest.param(
        _Gate(
            _text_edit(
                "final", "launcher_settings_diff", lambda text: f"{text}+/* one more line */\n"
            ),
            "5",
            (("5", "the recomputed launcher settings diff differs from the raw settings diff"),),
        ),
        id="binding_settings_diff_not_the_uploaded_launchers",
    ),
    pytest.param(
        _Gate(
            _manifest_edit(
                lambda manifest: manifest["run"].update(git_sha_tested=_ABSENT_REVISION)
            ),
            "5",
            (
                ("5", "the launcher has no blob at run.git_sha_tested"),
                (
                    "5",
                    (
                        "git cannot tell whether run.git_sha_tested is an ancestor of HEAD: git "
                        "exited with status 128"
                    ),
                ),
                (
                    "5",
                    (
                        "the launcher instrumentation diff, or the launcher or RUNBOOK section 11 "
                        "at run.git_sha_tested, is unavailable"
                    ),
                ),
            ),
        ),
        id="binding_git_sha_tested_absent",
    ),
]


@pytest.mark.parametrize("gate", _ADMISSION_GATE_CASES)
def test_admission_gate_rejects_alone(
    gate: _Gate,
    reference: ReferenceFixture,
    monkeypatch: pytest.MonkeyPatch,
    tolerances: compare.Tolerances,
    listing_tables: Mapping[str, tuple[sas_reference.ListingTable, ...]],
) -> None:
    """Each admission gate rejects bad evidence on its own (AAP 0.5.6, 0.5.8, 0.6.1, 0.6.4): with
    one binding or acceptance condition broken, and every digest the case does not test resealed,
    the run is BLOCKED with exit 2, decided by the gate's row. Its reasons are exactly the gate's
    own and what the broken gate entails, each in its row, and none names a subject value."""
    reference.install_seam(monkeypatch)
    gate.mutate(reference, _Context(tolerances, listing_tables))
    result = _run(reference)

    _assert_outcome(result, _BLOCKED, _STOP, row=gate.row)
    found = [(reason.row, reason.text) for reason in result.reasons if reason.row is not None]
    assert sorted(found) == sorted(gate.reasons), found
    shown = "\n".join(reason.text for reason in result.reasons)
    assert not any(value in shown for value in _subject_values(reference))


def test_baseline_agreement_pairs_records_by_key(
    reference: ReferenceFixture, monkeypatch: pytest.MonkeyPatch
) -> None:
    """Baseline agreement pairs the capture's and the baseline's HEX16 records by key, never by
    file order (AAP 0.5.6): the three baseline files with their records reversed, and resealed,
    still agree."""
    reference.install_seam(monkeypatch)
    for table in ("css_stats", "parameter_estimates", "css_anadata"):
        reference.edit_hex16("baseline", table, lambda _header, records: records.reverse())
    reference.reseal()

    _assert_outcome(_run(reference), _EXACT, _PASS, row="13")


def _corrupted_references(tmp_path: Path) -> Path:
    folder = tmp_path / "corrupted"
    folder.mkdir()
    (folder / "manifest.json").write_bytes(b"{ this is not JSON\n")
    return folder


def test_cli_main_dispatches_qualify(tmp_path: Path, capsys: pytest.CaptureFixture[str]) -> None:
    """``wpct.__main__.main(["qualify", ...])`` reaches the checker: BLOCKED, exit 2."""
    folder = _corrupted_references(tmp_path)
    code, out, err = _cli(["--program", PROGRAM_07_02, "--references", str(folder)], capsys)

    assert code == _STOP, "\n".join(out + err)
    assert f"verdict: {_BLOCKED}" in out


def test_python_m_wpct_qualify_runs_in_a_subprocess(tmp_path: Path, repo_paths: RepoPaths) -> None:
    """``python -m wpct qualify`` from ``python/wpct/`` prints the same verdict and exits 2."""
    folder = _corrupted_references(tmp_path)
    completed = subprocess.run(
        [
            sys.executable,
            "-m",
            "wpct",
            "qualify",
            "--program",
            PROGRAM_07_02,
            "--references",
            str(folder),
        ],
        cwd=repo_paths.project_dir,
        env={**_subprocess_env(), "PYTHONDONTWRITEBYTECODE": "1"},
        stdin=subprocess.DEVNULL,
        capture_output=True,
        text=True,
        timeout=_SUBPROCESS_TIMEOUT,
        check=False,
    )

    assert completed.returncode == _STOP, completed.stdout + completed.stderr
    assert f"verdict: {_BLOCKED}" in completed.stdout.splitlines()


def test_qualify_accepts_only_wpct_f_07_02(
    tmp_path: Path, capsys: pytest.CaptureFixture[str]
) -> None:
    """Another ``--program`` is a usage error: one stderr line, exit 2, nothing on stdout."""
    code, out, err = _cli(
        ["--program", schemas.PROGRAM_07_07, "--references", str(tmp_path)], capsys
    )

    assert code == _STOP
    assert out == []
    assert len(err) == 1 and err[0].strip()


def test_reproduce_is_unchanged(
    monkeypatch: pytest.MonkeyPatch,
    capsys: pytest.CaptureFixture[str],
    write_paths: RepoPaths,
    repo_paths: RepoPaths,
    file_state: Callable[[str | Path], Any],
) -> None:
    """``reproduce`` still runs the same code: its summary lines, and the report headings of the
    committed report that precede any qualification section. The parser keeps ``reproduce`` as its
    only subcommand, so an empty or unknown command line still exits 2."""
    checkout_report = file_state(repo_paths.report_file)
    monkeypatch.setattr(cli, "build_paths", lambda: write_paths)

    assert cli.main(["reproduce"]) == cli.EXIT_OK
    out = capsys.readouterr().out.splitlines()
    assert out[0].startswith(f"{PROGRAM_07_02}: PASS 61, FAIL 0, NOT COMPARED 14; outputs in ")
    assert out[1].startswith(
        f"{schemas.PROGRAM_07_07}: PASS 175, FAIL 0, NOT COMPARED 17; outputs in "
    )
    assert out[2] == "Overall: PASS 236, FAIL 0, NOT COMPARED 31"
    assert out[3].startswith("Report: ")
    rendered = write_paths.report_file.read_text(encoding="utf-8").splitlines()
    committed = (repo_paths.repo_root / REPORT_RELATIVE).read_text(encoding="utf-8").splitlines()
    if _QUALIFICATION_TITLE in committed:
        committed = committed[: committed.index(_QUALIFICATION_TITLE)]
    assert [line for line in rendered if line.startswith("#")] == [
        line for line in committed if line.startswith("#")
    ]
    for argv in ([], ["report"]):
        with pytest.raises(SystemExit) as excinfo:
            cli.main(argv)
        assert excinfo.value.code == cli.EXIT_INPUT_ERROR
    actions = [
        action
        for action in cli.build_parser()._actions
        if isinstance(action, argparse._SubParsersAction)
    ]
    assert len(actions) == 1 and set(actions[0].choices) == {"reproduce"}
    assert file_state(repo_paths.report_file) == checkout_report


# --- Git that gives no answer, or fails (AAP 0.4.3, 0.4.5) ---------------------------------------

#: A git that never answers: it logs its arguments, then the shell is replaced by ``sleep``
#: (``<sleep>`` stands for its absolute path), which the timeout kills.
_HANGING_GIT = "#!/bin/sh\necho \"$*\" >> \"$0.calls\"\nexec <sleep> 60\n"
#: A git whose interpreter does not exist, so it cannot be started.
_UNSTARTABLE_GIT = "#!/nonexistent/wpct-no-interpreter\n"
_NOT_CHECKED = "the launcher and HEAD cannot be checked against run.git_sha_tested: "
_HEAD_UNKNOWN = (
    "python -m wpct qualify: error: HEAD cannot be determined, so it cannot be checked against "
    "the run record's tested revision: "
)
_NO_TESTED_REVISION = (
    "the run record names no tested revision (closeout.tested_sha), so the report cannot be bound "
    "to HEAD"
)


def _git_on_path(monkeypatch: pytest.MonkeyPatch, directory: Path, script: str | None) -> Path:
    """Make ``directory`` all of ``PATH``, holding an executable ``git`` with the text ``script``,
    or no git at all for None; return the git's path."""
    directory.mkdir()
    git = directory / "git"
    if script is not None:
        sleep = shutil.which("sleep")
        assert sleep is not None, "the hanging git needs sleep(1)"
        git.write_text(script.replace("<sleep>", shlex.quote(sleep)), encoding="utf-8")
        git.chmod(0o755)
    monkeypatch.setenv("PATH", str(directory))
    return git


@pytest.mark.parametrize(
    ("script", "cause"),
    [
        pytest.param(None, "git is not on PATH", id="not_on_path"),
        pytest.param(
            _UNSTARTABLE_GIT,
            f"git could not be started ({os.strerror(errno.ENOENT)})",
            id="not_startable",
        ),
        pytest.param(_HANGING_GIT, "git did not finish within 1 s", id="timed_out"),
    ],
)
def test_unanswering_git_is_named_instead_of_the_manifest(
    reference: ReferenceFixture,
    monkeypatch: pytest.MonkeyPatch,
    tmp_path: Path,
    script: str | None,
    cause: str,
) -> None:
    """When git gives no answer, the git bindings of row 5 say why in one reason, rather than that
    the launcher has no blob at run.git_sha_tested or that it is not an ancestor of HEAD, and no
    further git command is started, so a hanging git costs one timeout (AAP 0.4.3)."""
    reference.install_seam(monkeypatch)
    monkeypatch.setattr(qualify, "_GIT_TIMEOUT_SECONDS", 1)
    git = _git_on_path(monkeypatch, tmp_path / "bin", script)

    result = _run(reference)

    _assert_outcome(result, "BLOCKED", 2, row="5", phrase=f"{_NOT_CHECKED}{cause}")
    texts = [reason.text for reason in result.reasons]
    assert texts.count(f"{_NOT_CHECKED}{cause}") == 1, texts
    for blamed in ("has no blob", "not an ancestor", "is not the launcher's blob"):
        assert not any(blamed in text for text in texts), texts
    if script == _HANGING_GIT:
        calls = Path(f"{git}.calls").read_text(encoding="utf-8").splitlines()
        assert len(calls) == 1 and " cat-file blob " in f" {calls[0]} ", calls


@pytest.mark.parametrize(
    ("status", "expected"),
    [
        pytest.param(1, "run.git_sha_tested is not an ancestor of HEAD", id="not_an_ancestor"),
        pytest.param(
            128,
            "git cannot tell whether run.git_sha_tested is an ancestor of HEAD: "
            "git exited with status 128",
            id="cannot_compare",
        ),
    ],
)
def test_ancestry_reason_follows_the_merge_base_exit_status(
    reference: ReferenceFixture,
    monkeypatch: pytest.MonkeyPatch,
    tmp_path: Path,
    status: int,
    expected: str,
) -> None:
    """``git merge-base --is-ancestor`` exits 1 only for a revision that is not an ancestor; any
    other failure means git cannot compare the two, which row 5 names apart (AAP 0.4.3)."""
    reference.install_seam(monkeypatch)
    real = shutil.which("git")
    assert real is not None, _GIT_REQUIRED
    script = (
        f'#!/bin/sh\nif [ "$3" = merge-base ]; then exit {status}; fi\n'
        f'exec {shlex.quote(real)} "$@"\n'
    )
    _git_on_path(monkeypatch, tmp_path / "bin", script)

    result = _run(reference)

    _assert_outcome(result, "BLOCKED", 2, row="5", phrase=expected)
    assert [reason.text for reason in result.reasons if reason.row is not None] == [expected]


@pytest.mark.parametrize(
    ("script", "cause"),
    [
        pytest.param(None, "git is not on PATH", id="git_not_on_path"),
        pytest.param(_HANGING_GIT, "git did not finish within 1 s", id="git_timed_out"),
        pytest.param("", None, id="git_answers"),
    ],
)
def test_report_mode_names_git_when_head_cannot_be_determined(
    reference: ReferenceFixture,
    monkeypatch: pytest.MonkeyPatch,
    capsys: pytest.CaptureFixture[str],
    tmp_path: Path,
    write_paths: RepoPaths,
    repo_paths: RepoPaths,
    file_state: Callable[[str | Path], Any],
    script: str | None,
    cause: str | None,
) -> None:
    """Report mode never claims that HEAD differs from a tested revision equal to it: when git
    cannot give HEAD, its one stderr line names git's cause, exit 2, and neither the production
    run nor a verdict on stdout nor the report precedes it, while a git that answers lets the
    command reach the report writer (AAP 0.4.5, 0.7.3)."""
    checkout_report = file_state(repo_paths.report_file)
    ran: list[str] = []
    written: list[str] = []

    def run_python(_paths: RepoPaths) -> tuple[qualify.PythonOutcome, None]:
        ran.append("production driver")
        return reference.python_tables, None

    monkeypatch.setattr(qualify, "RepoPaths", SimpleNamespace(checkout=lambda: write_paths))
    monkeypatch.setattr(qualify, "run_python", run_python)
    monkeypatch.setattr(
        qualify, "write_qualification_report", lambda *_a, **_k: written.append("report")
    )
    monkeypatch.setattr(qualify, "_GIT_TIMEOUT_SECONDS", 1)
    monkeypatch.setattr(provenance, "_GIT_CALL_TIMEOUT_SECONDS", 1)
    if script != "":
        _git_on_path(monkeypatch, tmp_path / "bin", script)
    empty = tmp_path / "empty-references"
    empty.mkdir()
    argv = ["--program", PROGRAM_07_02, "--references", str(empty), "--report"]

    code, out, err = _cli([*argv, "--run-record", str(reference.run_record("capture"))], capsys)

    if cause is None:
        assert (ran, written) == (["production driver"], ["report"]), err
        assert not any("HEAD" in line for line in _errors(err)), err
    else:
        assert (code, out, err) == (2, [], [f"{_HEAD_UNKNOWN}{cause}"])
        assert (ran, written) == ([], [])
    assert not os.path.lexists(write_paths.report_file)
    assert file_state(repo_paths.report_file) == checkout_report


@pytest.mark.parametrize(
    ("field", "value", "message"),
    [
        pytest.param(
            ("closeout", "tested_sha"),
            "0" * 40,
            "HEAD differs from the run record's tested revision",
            id="other_revision",
        ),
        pytest.param(("closeout",), None, _NO_TESTED_REVISION, id="no_closeout"),
        pytest.param(("closeout", "tested_sha"), None, _NO_TESTED_REVISION, id="no_tested_sha"),
    ],
)
def test_report_mode_refuses_a_run_record_not_bound_to_head_before_the_run(
    reference: ReferenceFixture,
    monkeypatch: pytest.MonkeyPatch,
    capsys: pytest.CaptureFixture[str],
    tmp_path: Path,
    write_paths: RepoPaths,
    repo_paths: RepoPaths,
    file_state: Callable[[str | Path], Any],
    field: Sequence[str],
    value: object,
    message: str,
) -> None:
    """A valid run record whose tested revision is not HEAD, or that names none (a null
    ``closeout`` or ``closeout.tested_sha``, never called a differing revision), is refused once
    it is read: one stderr line, exit 2, and no production run, verdict on stdout, ``--json`` file
    or report precedes it (AAP 0.4.5, 0.7.3)."""
    checkout_report = file_state(repo_paths.report_file)
    record = json.loads(reference.run_record("capture").read_text(encoding="utf-8"))
    path = reference.run_dir / "unbound_run_record.json"
    path.write_bytes(_record_with(record, field, value))
    monkeypatch.setattr(qualify, "RepoPaths", SimpleNamespace(checkout=lambda: write_paths))
    monkeypatch.setattr(qualify, "run_python", _refuse_call("the production driver"))
    monkeypatch.setattr(qualify, "run_qualification", _refuse_call("the qualification"))
    monkeypatch.setattr(qualify, "write_qualification_report", _refuse_call("the report writer"))
    empty = tmp_path / "empty-references"
    empty.mkdir()
    target = tmp_path / "qualify.json"
    argv = ["--program", PROGRAM_07_02, "--references", str(empty), "--json", str(target)]

    code, out, err = _cli([*argv, "--report", "--run-record", str(path)], capsys)

    assert (code, out, err) == (2, [], [f"python -m wpct qualify: error: {message}"])
    assert not os.path.lexists(target)
    assert not os.path.lexists(write_paths.report_file)
    assert file_state(repo_paths.report_file) == checkout_report


# --- The report (AAP 0.4.5, 0.7.3) ---------------------------------------------------------------


def _without_qualification_section(text: str) -> str:
    """``text`` without a qualification section, which runs to the next ``## `` heading."""
    lines = text.split("\n")
    if _QUALIFICATION_TITLE not in lines:
        return text
    start = lines.index(_QUALIFICATION_TITLE)
    end = next(
        (number for number in range(start + 1, len(lines)) if lines[number].startswith("## ")),
        len(lines),
    )
    return "\n".join(lines[:start] + lines[end:])


def _section(report: Path) -> str:
    return report.read_text(encoding="utf-8").split(f"\n{_QUALIFICATION_TITLE}\n", 1)[1]


def test_report_is_deterministic(
    reference: ReferenceFixture,
    monkeypatch: pytest.MonkeyPatch,
    write_paths: RepoPaths,
    repo_paths: RepoPaths,
    result_07_02: ProgramResult,
    tmp_path_factory: pytest.TempPathFactory,
    file_state: Callable[[str | Path], Any],
) -> None:
    """The report of the nominal fixture is byte-identical across two writes: the existing
    sections, then the qualification section with its verdict and residue bound, and nowhere in
    the whole report a temporary path or a subject value."""
    reference.install_seam(monkeypatch)
    checkout_report = file_state(repo_paths.report_file)
    path = reference.run_record("capture")
    record = qualify.read_run_record(path)
    result = _run(reference, run_record=path)
    _assert_outcome(result, _EXACT, _PASS, row="13")

    written = []
    for _ in range(2):
        report = qualify.write_qualification_report(
            result,
            record,
            (reference.python_tables, result_07_02),
            paths=write_paths,
            references=str(reference.references),
        )
        assert report == write_paths.report_file.resolve()
        written.append(write_paths.report_file.read_bytes())

    assert written[0] == written[1]
    text = written[0].decode("utf-8")
    lines = text.splitlines()
    position = lines.index(_QUALIFICATION_TITLE)
    committed = _without_qualification_section(
        (repo_paths.repo_root / REPORT_RELATIVE).read_text(encoding="utf-8")
    )
    # The admitted loader CSVs add export subsections; the sections themselves are the existing
    # ones, in order, and the qualification section follows the last of them.
    assert [line for line in lines[:position] if line.startswith("## ")] == [
        line for line in committed.splitlines() if line.startswith("## ")
    ]
    assert not [line for line in lines[position + 1 :] if line.startswith("## ")]
    section = "\n".join(lines[position:])
    assert f"- Verdict: **{_EXACT}**" in section
    assert "`residue_threshold_ulps: 4`" in section
    assert str(tmp_path_factory.getbasetemp()) not in text
    leaked = sum(value in text for value in _subject_values(reference))
    assert leaked == 0, f"{leaked} subject values stand in the report"
    assert file_state(repo_paths.report_file) == checkout_report


def test_report_mode_replay_through_the_cli_is_byte_identical(
    reference: ReferenceFixture,
    monkeypatch: pytest.MonkeyPatch,
    capsys: pytest.CaptureFixture[str],
    write_paths: RepoPaths,
    repo_paths: RepoPaths,
    tmp_path_factory: pytest.TempPathFactory,
    file_state: Callable[[str | Path], Any],
) -> None:
    """``python -m wpct qualify ... --run-record PATH --report`` on the nominal fixture, with a run
    record whose tested revision is HEAD, run twice through the command line under a write root:
    each run exits 0 for EXACT PASS and writes the report, the second over a stale file, and the
    two reports and the two stdouts are byte-identical, with no temporary path in the report
    (AAP 0.4.5, 0.7.3)."""
    reference.install_seam(monkeypatch)
    checkout_report = file_state(repo_paths.report_file)
    monkeypatch.setattr(qualify, "RepoPaths", SimpleNamespace(checkout=lambda: write_paths))
    argv = [*_reference_argv(reference), "--run-record", str(reference.run_record("capture"))]
    runs = []

    for _ in range(2):
        code, out, err = _cli([*argv, "--report"], capsys)
        assert code == _PASS, "\n".join(out + err)
        assert _errors(err) == [], err
        runs.append((out, write_paths.report_file.read_bytes()))
        write_paths.report_file.write_bytes(b"stale report\n")

    (first_out, first), (second_out, second) = runs
    assert first == second
    assert first_out == second_out
    assert first_out[1] == f"verdict: {_EXACT} [SAS {_SYSVLONG}; SAS/STAT {_SAS_STAT}]"
    text = first.decode("utf-8")
    section = text.split(f"\n{_QUALIFICATION_TITLE}\n", 1)[1]
    assert f"- Verdict: **{_EXACT}**" in section
    assert "`residue_threshold_ulps: 4`" in section
    assert str(tmp_path_factory.getbasetemp()) not in text
    assert file_state(repo_paths.report_file) == checkout_report


@pytest.mark.parametrize(
    ("run_record", "message"),
    [
        pytest.param(
            "malformed",
            "the run record is not valid JSON: Expecting property name enclosed in double quotes: "
            "line 1 column 3",
            id="malformed",
        ),
        pytest.param("absent", "the run record cannot be read: FileNotFoundError", id="absent"),
        pytest.param(
            "other_revision",
            "HEAD differs from the run record's tested revision",
            id="other_revision",
        ),
        pytest.param("no_closeout", _NO_TESTED_REVISION, id="no_closeout"),
    ],
)
def test_report_mode_refuses_the_run_record_through_the_cli_and_keeps_the_report(
    run_record: str,
    message: str,
    reference: ReferenceFixture,
    monkeypatch: pytest.MonkeyPatch,
    capsys: pytest.CaptureFixture[str],
    write_paths: RepoPaths,
    repo_paths: RepoPaths,
    file_state: Callable[[str | Path], Any],
) -> None:
    """On the nominal fixture, which would otherwise give EXACT PASS, report mode with a malformed
    run record, an absent one, one whose tested revision is not HEAD or one with a null
    ``closeout`` exits 2 with that run record's one stderr line and nothing on stdout, and the
    report an earlier run wrote under the write root is left byte for byte and the write root's
    entries unchanged (AAP 0.4.5, 0.8.3)."""
    reference.install_seam(monkeypatch)
    checkout_report = file_state(repo_paths.report_file)
    record = json.loads(reference.run_record("capture").read_text(encoding="utf-8"))
    path = reference.run_dir / f"{run_record}_run_record.json"
    if run_record == "malformed":
        path.write_bytes(b"{ not json\n")
    elif run_record == "other_revision":
        path.write_bytes(_record_with(record, ("closeout", "tested_sha"), "0" * 40))
    elif run_record == "no_closeout":
        path.write_bytes(_record_with(record, ("closeout",), None))
    write_paths.report_file.parent.mkdir(parents=True)
    write_paths.report_file.write_bytes(b"# An earlier report\n")
    kept, entries = file_state(write_paths.report_file), _entries(write_paths.write_root)
    monkeypatch.setattr(qualify, "RepoPaths", SimpleNamespace(checkout=lambda: write_paths))

    code, out, err = _cli(
        [*_reference_argv(reference), "--run-record", str(path), "--report"], capsys
    )

    assert (code, out, err) == (_STOP, [], [f"python -m wpct qualify: error: {message}"])
    assert file_state(write_paths.report_file) == kept
    assert _entries(write_paths.write_root) == entries
    assert file_state(repo_paths.report_file) == checkout_report


def test_report_carries_the_sections_when_the_python_run_fails(
    reference: ReferenceFixture,
    monkeypatch: pytest.MonkeyPatch,
    write_paths: RepoPaths,
    repo_paths: RepoPaths,
    file_state: Callable[[str | Path], Any],
) -> None:
    """With a Python run that raised, the existing sections are carried byte for byte from the
    committed report at ``HEAD``, labelled as carried, and the verdict is FAIL (logic); the
    checkout's report is left as it was."""
    reference.install_seam(monkeypatch)
    checkout_report = file_state(repo_paths.report_file)
    path = reference.run_record("capture")
    record = qualify.read_run_record(path)
    failure = qualify.PythonRunFailure("error", "RuntimeError: synthetic failure")
    result = _run(reference, python_tables=failure, run_record=path)
    _assert_outcome(result, _LOGIC, _FAIL, row="6")

    qualify.write_qualification_report(
        result, record, (failure, None), paths=write_paths, references=str(reference.references)
    )

    text = write_paths.report_file.read_text(encoding="utf-8")
    head_report = _git_blob(repo_paths.repo_root, REPORT_RELATIVE.as_posix()).decode("utf-8")
    carried = _without_qualification_section(head_report).rstrip("\n")
    assert text.startswith(f"{carried}\n\n{_QUALIFICATION_TITLE}\n")
    section = _section(write_paths.report_file)
    assert "carried byte for byte" in section
    assert f"- Verdict: **{_LOGIC}**" in section
    assert file_state(repo_paths.report_file) == checkout_report


def test_carried_sections_leave_the_report_tolerance_unavailable_and_the_json_counts_kept(
    reference: ReferenceFixture,
    monkeypatch: pytest.MonkeyPatch,
    capsys: pytest.CaptureFixture[str],
    tmp_path: Path,
    write_paths: RepoPaths,
    repo_paths: RepoPaths,
    file_state: Callable[[str | Path], Any],
) -> None:
    """With ``--json --report``, a WPCT-F.07.07 run that raises ``InputDataError`` carries the
    existing sections: the report says so and that the current tolerance result is unavailable,
    naming the exception class and its message, and its verdict criterion is unmet for that
    reason, while ``--json``, written before the report, keeps the 07.02 counts it computed
    itself; the verdict and exit are unchanged (AAP 0.4.5)."""
    reference.install_seam(monkeypatch)
    checkout_report = file_state(repo_paths.report_file)
    cause = f"{schemas.PROGRAM_07_07}: synthetic input fault"

    def unreadable(*_args: Any, **_kwargs: Any) -> ProgramResult:
        raise qualify.InputDataError(cause)

    monkeypatch.setattr(qualify.wpct_f_07_07, "run", unreadable)
    monkeypatch.setattr(qualify, "RepoPaths", SimpleNamespace(checkout=lambda: write_paths))
    target = tmp_path / "q.json"
    record = reference.run_record("capture")
    argv = [*_reference_argv(reference), "--json", str(target)]

    code, out, err = _cli([*argv, "--report", "--run-record", str(record)], capsys)

    assert code == _PASS, "\n".join(out + err)
    assert _errors(err) == [], err
    assert out[1] == f"verdict: {_EXACT} [SAS {_SYSVLONG}; SAS/STAT {_SAS_STAT}]"
    payload = json.loads(target.read_text(encoding="ascii"))
    counts = payload["tolerance_result"]
    assert counts is not None and set(counts) == set(compare.STATUSES), counts
    assert sum(counts.values()) > 0, counts
    (json_verdict,) = [
        item["detail"] for item in payload["criteria"] if item["name"].startswith("One verdict")
    ]
    assert "the tolerance result is unavailable" not in json_verdict, json_verdict
    lines = _section(write_paths.report_file).splitlines()
    assert any(line.startswith("The sections above are carried byte for byte") for line in lines)
    assert (
        f"- Tolerance result ({PROGRAM_07_02}, `python/wpct/tolerances.json`): unavailable: "
        f"InputDataError: {cause}; it never changes the verdict"
    ) in lines
    (report_verdict,) = [line for line in lines if line.startswith("| One verdict")]
    assert "| not met | computed | " in report_verdict, report_verdict
    assert "the tolerance result is unavailable" in report_verdict, report_verdict
    assert f"- Verdict: **{_EXACT}**" in "\n".join(lines)
    assert file_state(repo_paths.report_file) == checkout_report


def test_report_of_a_rejected_folder_under_a_blocked_gate(
    reference: ReferenceFixture,
    monkeypatch: pytest.MonkeyPatch,
    write_paths: RepoPaths,
    repo_paths: RepoPaths,
    result_07_02: ProgramResult,
    tolerances: compare.Tolerances,
    listing_tables: Mapping[str, tuple[sas_reference.ListingTable, ...]],
    file_state: Callable[[str | Path], Any],
) -> None:
    """A present but rejected folder (one HEX16 byte changed) under a run record whose gate is
    ``blocked`` still gets a report: BLOCKED, with no reference admitted; the checkout's report
    is left as it was."""
    reference.install_seam(monkeypatch)
    checkout_report = file_state(repo_paths.report_file)
    _hex16_byte(reference, _Context(tolerances, listing_tables))
    path = reference.run_record("blocked")
    result = _run(reference, run_record=path)
    _assert_outcome(result, _BLOCKED, _STOP, row="0")

    qualify.write_qualification_report(
        result,
        qualify.read_run_record(path),
        (reference.python_tables, result_07_02),
        paths=write_paths,
        references=str(reference.references),
    )

    section = _section(write_paths.report_file)
    assert f"- Verdict: **{_BLOCKED}**" in section
    assert "- References: none admitted" in section
    assert file_state(repo_paths.report_file) == checkout_report


_LICENSING_TEXT = (
    "SAS OnDemand for Academics excludes commercial use without permission, so a licensed partner "
    "or customer session, or an approved trial, is the safer route."
)
_UNREAD_LOGS = (
    "the final session, program and HEX16 logs were not all admitted, so no warning was classified"
)


def _pinned_quantities(report_text: str, program: str) -> list[str]:
    """The Quantity cells of ``program``'s rows in the Not compared table of ``report_text``,
    byte for byte as ``report.render_report`` printed them."""
    prefix = f"| {program} | — | "
    return [line.split(" | ")[2] for line in report_text.splitlines() if line.startswith(prefix)]


@pytest.mark.parametrize(
    ("branch", "intro", "unread"),
    [
        pytest.param(
            "nominal",
            "In this run the SAS evidence was admitted and 14 of 14 in-scope quantities were "
            "compared keyed, in both directions and bit for bit.",
            None,
            id="nominal",
        ),
        pytest.param(
            "external_store_absent",
            "In this run no SAS evidence was admitted, so no quantity was compared; the findings "
            "below say why.",
            None,
            id="external_store_absent",
        ),
        pytest.param(
            "references_missing",
            "In this run no SAS evidence was admitted, so no quantity was compared; the findings "
            "below say why.",
            _UNREAD_LOGS,
            id="references_missing",
        ),
        pytest.param(
            "gate_blocked",
            "In this run the run record decided BLOCKED, so no reference file was opened, no SAS "
            "evidence was admitted and no quantity was compared.",
            "the run record decided BLOCKED, so no capture log was opened",
            id="gate_blocked",
        ),
    ],
)
def test_qualification_section_states_what_the_run_did(
    branch: str,
    intro: str,
    unread: str | None,
    reference: ReferenceFixture,
    monkeypatch: pytest.MonkeyPatch,
    write_paths: RepoPaths,
    repo_paths: RepoPaths,
    result_07_02: ProgramResult,
    tmp_path: Path,
) -> None:
    """The section's introduction and warning groups describe the branch that ran; the Quantity
    IDs of the coverage map, the exactness table and the 07.07 list equal the pinned report's
    byte for byte; the licensing note stands beside the recorded authorization; and with the
    external store absent the subject entries #1 and #2 carry its reason and no empty counts."""
    reference.install_seam(monkeypatch)
    path = reference.run_record("blocked" if branch == "gate_blocked" else "capture")
    result = _run(
        reference,
        run_record=path,
        external=branch != "external_store_absent",
        references=tmp_path / "absent" if branch == "references_missing" else None,
    )
    qualify.write_qualification_report(
        result,
        qualify.read_run_record(path),
        (reference.python_tables, result_07_02),
        paths=write_paths,
        references=str(reference.references),
    )
    section = _section(write_paths.report_file)
    lines = section.split("\n")

    assert lines[1].endswith(f" {intro}"), lines[1]
    assert "admits the SAS evidence" not in section
    expected_group = next(line for line in lines if line.startswith("- Expected: "))
    unexpected_group = next(line for line in lines if line.startswith("- Unexpected: "))
    if unread is None:
        assert "not evaluated" not in expected_group + unexpected_group
    else:
        assert expected_group == f"- Expected: not evaluated: {unread}"
        assert unexpected_group == f"- Unexpected: not evaluated: {unread}"
    authorization = next(line for line in lines if line.startswith("- Authorization: "))
    assert authorization.startswith("- Authorization: `request`")
    assert authorization.endswith(f"Licensing note (Project Guide): {_LICENSING_TEXT}")

    committed = (repo_paths.repo_root / REPORT_RELATIVE).read_text(encoding="utf-8")
    pinned_02 = _pinned_quantities(committed, PROGRAM_07_02)
    pinned_07 = _pinned_quantities(committed, schemas.PROGRAM_07_07)
    assert (len(pinned_02), len(pinned_07)) == (14, 17)
    for number, text in enumerate(pinned_02, start=1):
        assert sum(line.startswith(f"| {number} | {text} | ") for line in lines) == 1, text
        assert sum(line.startswith(f"| {text} | ") for line in lines) == 1, text
    for text in pinned_07:
        assert f"- {text}" in lines, text

    coverage = {
        int(line.split(" | ")[0][2:]): line
        for line in lines
        if re.match(r"\| \d+ \| ", line)
    }
    for number in (1, 2):
        assert "()" not in coverage[number], coverage[number]
    if branch == "external_store_absent":
        store = "no external evidence store was supplied"
        for number in (1, 2):
            assert "per-stratum counts unavailable; not admitted: " + store in coverage[number]
            assert f"| BLOCKED: {store}" in coverage[number]
        reasons = [quantity.not_evaluated_reason or "" for quantity in result.quantities]
        assert [reason.startswith(store) for reason in reasons] == [True, True] + [False] * 12
        assert set(reasons[2:]) == {"the references were not admitted"}


def _strict_json(data: bytes) -> Any:
    """``data`` parsed as strict JSON, refusing the NaN, Infinity and -Infinity extensions."""

    def refuse(token: str) -> None:
        raise AssertionError(f"non-standard JSON constant {token}")

    return json.loads(data, parse_constant=refuse)


def test_undefined_share_is_a_dash_in_text_and_null_in_json(
    reference: ReferenceFixture,
    monkeypatch: pytest.MonkeyPatch,
    capsys: pytest.CaptureFixture[str],
    tmp_path: Path,
) -> None:
    """The share bit-identical of a discrete entry (#1, #3, #4, #13), which has no matched finite
    numeric cell, prints ``-`` and is null in ``--json``; a numeric entry prints its
    ``<bit-identical>/<finite matched>`` and gives the share with both counts (AAP 0.6.2)."""
    reference.install_seam(monkeypatch)
    target = tmp_path / "share.json"
    code, out, err = _cli([*_reference_argv(reference), "--json", str(target)], capsys)
    assert code == 0, "\n".join(out + err)
    payload = _strict_json(target.read_bytes())
    printed = [line for line in out if line.startswith("quantity: ")]
    assert len(printed) == len(payload["quantities"]) == 14
    for number, (line, item) in enumerate(zip(printed, payload["quantities"], strict=True), 1):
        assert line.startswith(f"quantity: {item['quantity']} expected="), line
        if number in (1, 3, 4, 13):
            assert " bit_identical_share=- " in line, line
            assert (item["bit_identical"], item["finite_matched"]) == (0, 0)
            assert item["bit_identical_share"] is None
        else:
            assert item["finite_matched"] > 0, item
            share = f"{item['bit_identical']}/{item['finite_matched']}"
            assert f" bit_identical_share={share} " in line, line
            assert item["bit_identical_share"] == item["bit_identical"] / item["finite_matched"]


@pytest.mark.parametrize(
    ("python_value", "sas_value", "max_abs", "max_rel"),
    [
        pytest.param(1.7e308, -1.7e308, None, 2.0, id="absolute_beyond_float64"),
        pytest.param(1e308, 5e-324, 1e308, None, id="relative_beyond_float64"),
        pytest.param(1.5, 0.0, 1.5, None, id="sas_zero"),
        pytest.param(1.5, 1.25, 0.25, 0.2, id="finite"),
    ],
)
def test_differences_of_finite_operands_never_overflow(
    python_value: float, sas_value: float, max_abs: float | None, max_rel: float | None
) -> None:
    """The absolute and relative differences of two finite float64 values are exact and rounded
    once: a maximum beyond the float64 range is undefined, ``-`` in text and null in strict JSON,
    never ``inf``; a SAS 0 leaves the relative difference undefined (AAP 0.6.2, 0.6.4)."""
    entry = qualify.COVERAGE_MAP[4]
    assert entry.number == 5 and not entry.discrete
    stats = qualify._Stats(entry, 1)
    pattern = int(np.float64(sas_value).view(np.uint64))
    stats.numeric(qualify._DIFFERS, python_value, pattern)
    quantity = stats.result()
    assert (quantity.max_abs, quantity.max_rel) == (max_abs, max_rel)
    assert (quantity.differing, quantity.bit_identical, quantity.finite_matched) == (1, 0, 1)

    line = qualify._quantity_line(quantity)
    for name, value in (("max_abs", max_abs), ("max_rel", max_rel)):
        assert f" {name}={'-' if value is None else repr(value)} " in line, line
    result = qualify.QualificationResult(
        verdict="FAIL (numeric)",
        exit_code=1,
        row="10",
        reasons=(),
        quantities=(quantity,),
        totals=qualify.Totals(1, 1, 1, 0, quantity.max_ulp),
        release=None,
        bridge=None,
        references_label="none admitted",
        tolerance_result=None,
        criteria=(),
    )
    item = _strict_json(qualify._json_payload(result))["quantities"][0]
    assert (item["max_abs"], item["max_rel"], item["bit_identical_share"]) == (
        max_abs,
        max_rel,
        0.0,
    )


# --- The run record (AAP 0.5.1, 0.8.3) ------------------------------------------------------------


@pytest.mark.parametrize(
    ("value", "text", "refused"),
    [
        pytest.param("q7", "login refused for q7", True, id="word"),
        pytest.param("q7", "user=q7;", True, id="punctuated"),
        pytest.param("q7", "wpct_q7", True, id="underscore"),
        pytest.param("q7", "q7-01", True, id="hyphen"),
        pytest.param("q7", "the q7x file and the xq7 table", False, id="inside_words"),
        pytest.param("XS-01-001", "subject XS-01-001 was read", True, id="subject"),
        pytest.param("XS-01-001", "XS-01-0010 is another subject", False, id="longer_subject"),
    ],
)
def test_protected_values_are_matched_as_whole_tokens(
    reference: ReferenceFixture, value: str, text: str, refused: bool
) -> None:
    """A secret or subject value of any length is refused wherever it stands as a token, and the
    refusal never shows it; the same characters inside a longer word are another value."""
    record = json.loads(reference.run_record("capture").read_text(encoding="utf-8"))
    record["gate"]["reason"] = text
    for protected in ({"secrets": (value,)}, {"subject_values": (value,)}):
        if refused:
            with pytest.raises(ValueError, match="holds a secret or a subject value") as raised:
                qualify.validate_run_record(record, **protected)
            assert value not in str(raised.value)
        else:
            assert qualify.validate_run_record(record, **protected).gate_reason == text


def _record_with(record: Mapping[str, Any], path: Sequence[str | int], value: object) -> bytes:
    """The JSON bytes of a deep copy of ``record`` with the item at ``path`` set to ``value``."""
    mutated: Any = copy.deepcopy(dict(record))
    target = mutated
    for step in path[:-1]:
        target = target[step]
    target[path[-1]] = value
    return json.dumps(mutated).encode("utf-8")


#: A close-out command whose exit code no process exit status can have.
_SIGNALLED_COMMAND = {
    "argv": ["python", "-m", "wpct", "reproduce"],
    "exit_code": -1,
    "summary": [],
    "nodes": [],
}


@pytest.mark.parametrize(
    ("encode", "environment", "phrase"),
    [
        pytest.param(
            lambda record: _record_with(record, ("schema_version",), 1.0),
            {},
            "invalid run record: schema_version is not the integer 1",
            id="schema_version_float",
        ),
        pytest.param(
            lambda record: _record_with(record, ("schema_version",), True),
            {},
            "invalid run record: schema_version is not the integer 1",
            id="schema_version_boolean",
        ),
        pytest.param(
            lambda record: _record_with(record, ("attempts", 0, "role"), "other"),
            {},
            "attempts[1].role is not probe, final, control or baseline",
            id="attempt_role",
        ),
        pytest.param(
            lambda record: _record_with(record, ("attempts", 0, "exit_code"), 7),
            {},
            "attempts[1].exit_code is not an integer from 0 to 2",
            id="attempt_exit_code",
        ),
        pytest.param(
            lambda record: _record_with(record, ("attempts", 0, "exit_code"), "0"),
            {},
            "attempts[1].exit_code is not an integer from 0 to 2",
            id="attempt_exit_code_text",
        ),
        pytest.param(
            lambda record: _record_with(record, ("baseline", 0, "exit_code"), 256),
            {},
            "baseline[1].exit_code is not an integer from 0 to 255",
            id="baseline_exit_code",
        ),
        pytest.param(
            lambda record: _record_with(record, ("baseline", 0, "exit_code"), 0.0),
            {},
            "baseline[1].exit_code is not an integer from 0 to 255",
            id="baseline_exit_code_float",
        ),
        pytest.param(
            lambda record: _record_with(record, ("closeout", "commands"), [_SIGNALLED_COMMAND]),
            {},
            "closeout.commands[1].exit_code is not an integer from 0 to 255",
            id="closeout_exit_code",
        ),
        pytest.param(
            lambda record: _record_with(record, ("gate", "reason"), "login refused for q7"),
            {"SODA_USER": "q7"},
            "invalid run record: a string holds a secret or a subject value",
            id="short_user",
        ),
        pytest.param(
            lambda record: _record_with(record, ("baseline", 0, "summary"), ["x9: rejected"]),
            {"SODA_PASSWORD": "x9"},
            "invalid run record: a string holds a secret or a subject value",
            id="short_password",
        ),
        pytest.param(
            lambda record: b"{ not json\n",
            {},
            "the run record is not valid JSON: Expecting property name enclosed in double quotes:"
            " line 1 column 3",
            id="malformed_json",
        ),
        pytest.param(
            lambda record: b'{"schema_version": 1, "gate": "open',
            {},
            "the run record is not valid JSON: Unterminated string starting at: line 1 column 31",
            id="truncated",
        ),
        pytest.param(
            lambda record: b"",
            {},
            "the run record is not valid JSON: Expecting value: line 1 column 1",
            id="empty_file",
        ),
        pytest.param(
            lambda record: b'{"schema_version": 1, "schema_version": 1}',
            {},
            "the run record is not valid JSON: it repeats a key",
            id="repeated_key",
        ),
        pytest.param(
            lambda record: b'{"schema_version": NaN}',
            {},
            "the run record is not valid JSON: it holds the non-finite number NaN",
            id="non_finite_number",
        ),
        pytest.param(
            lambda record: b'{"gate": "\xff"}',
            {},
            "the run record is not valid JSON: it is not UTF-8 text at byte 10",
            id="not_utf8",
        ),
        pytest.param(
            lambda record: b"[" * 100_000,
            {},
            "the run record is not valid JSON: it nests too deeply",
            id="nested_too_deeply",
        ),
    ],
)
def test_invalid_run_record_stops_report_mode(
    reference: ReferenceFixture,
    monkeypatch: pytest.MonkeyPatch,
    capsys: pytest.CaptureFixture[str],
    tmp_path: Path,
    repo_paths: RepoPaths,
    file_state: Callable[[str | Path], Any],
    encode: Callable[[Mapping[str, Any]], bytes],
    environment: Mapping[str, str],
    phrase: str,
) -> None:
    """An invalid run record stops ``--report`` before any other work: one stderr line naming the
    run record and the field but never a protected value, exit 2, nothing on stdout and the
    report unwritten (AAP 0.4.5, 0.8.3)."""
    record = json.loads(reference.run_record("capture").read_text(encoding="utf-8"))
    record["attempts"] = [{"id": "probe-01", "role": "probe", "exit_code": 0, "reasons": []}]
    # A tested revision other than HEAD, so not even a record the validator wrongly passed could
    # lead to a report write.
    record["closeout"]["tested_sha"] = "0" * 40
    assert qualify.validate_run_record(record).attempts[0]["role"] == "probe"
    path = reference.run_dir / "invalid_run_record.json"
    path.write_bytes(encode(record))
    for name, value in environment.items():
        monkeypatch.setenv(name, value)
    empty = tmp_path / "empty-references"
    empty.mkdir()
    report = file_state(repo_paths.report_file)
    argv = ["--program", PROGRAM_07_02, "--references", str(empty), "--report"]

    code, out, err = _cli([*argv, "--run-record", str(path)], capsys)

    assert (code, out, len(err)) == (2, [], 1), err
    assert err[0].startswith("python -m wpct qualify: error: "), err
    assert phrase in err[0], err
    assert not any(value in err[0] for value in environment.values()), err
    assert file_state(repo_paths.report_file) == report


def test_an_unbounded_integer_field_is_named_without_a_bound(
    reference_template: ReferenceFixture,
) -> None:
    """A wrong-typed integer field that has no bound, the manifest's ``log.syscc``, is reported as
    not an integer, with no bound of ``None`` in the reason."""
    manifest = copy.deepcopy(reference_template.manifest)
    manifest["log"]["syscc"] = "0"

    reasons = qualify.validate_manifest(manifest)

    assert [reason.text for reason in reasons] == ["manifest.json: log.syscc is not an integer"]


# --- Success criteria and replay (AAP 0.2.1, 0.4.4, 0.7.1, 0.7.3) ---------------------------------

#: The step-0 drift results AAP 0.2.1 pins, as ``reproduce`` and pytest print them.
_PINNED_REPRODUCE = (
    "WPCT-F.07.02: PASS 61, FAIL 0, NOT COMPARED 14; outputs in python/wpct/outputs/WPCT-F.07.02"
)
_PINNED_SUITE = "795 passed, 7 skipped in 48.69s"
_REPRODUCE_ARGV = ("python", "-m", "wpct", "reproduce")
_SUITE_ARGV = ("python", "-m", "pytest", "-p", "no:cacheprovider")
_EXPORTS_ARGV = ("python", "-m", "pytest", "tests/test_sas_exports.py", "-rA")
_CLEANUP_ARGV = ("git", "worktree", "remove", "--force", "<HOME>/wpct-closeout")
_COMMITTED_REFERENCE_NODE = "tests/test_qualify.py::test_committed_reference_manifest_matches"
_TOLERANCE_COUNTS = {"PASS": 61, "FAIL": 0, "NOT COMPARED": 14}
_BLOCKED_REPLAY = {
    "argv": [
        "python",
        "-m",
        "wpct",
        "qualify",
        "--program",
        PROGRAM_07_02,
        "--references",
        "$WPCT_EMPTY_REFERENCES",
    ],
    "exit_code": 2,
    "summary": ["verdict: BLOCKED"],
}


def _export_node(file_name: str) -> str:
    return f"tests/test_sas_exports.py::test_d01_02_05_to_09_sas_export_equivalence[{file_name}]"


def _command(
    argv: Sequence[str],
    *summary: str,
    exit_code: int = 0,
    nodes: Sequence[tuple[str, str]] | None = None,
) -> dict[str, Any]:
    """A recorded command: its argument list, exit code and summary lines, and for a test run its
    ``(node ID, outcome)`` pairs."""
    command: dict[str, Any] = {"argv": list(argv), "exit_code": exit_code, "summary": list(summary)}
    if nodes is not None:
        command["nodes"] = [{"node_id": node, "outcome": outcome} for node, outcome in nodes]
    return command


def _exports_07_07(outcome: str) -> list[tuple[str, str]]:
    return [
        (_export_node(name), outcome)
        for name in schemas.SAS_EXPORT_FILES
        if name.startswith("WPCT-F.07.07_")
    ]


def _bare_result(
    verdict: str,
    exit_code: int,
    row: str,
    *,
    tolerance: Mapping[str, int] | None = None,
    release: tuple[str, str] | None = None,
) -> qualify.QualificationResult:
    """A result without quantities, enough for the criteria and the replay lines: a row from 0 to
    5 stands on an admission reason, so nothing is admitted."""
    admission = row in ("0", "1", "2", "3", "4", "5")
    return qualify.QualificationResult(
        verdict=verdict,
        exit_code=exit_code,
        row=row,
        reasons=(
            (qualify.Reason("blocked", "synthetic admission failure", row),) if admission else ()
        ),
        quantities=(),
        totals=qualify.Totals(expected=0, matched=0, differing=0, matched_missing=0, max_ulp=None),
        release=release,
        bridge=None,
        references_label="none admitted" if admission else "synthetic",
        tolerance_result=tolerance,
        criteria=(),
    )


def _closeout_record(
    reference: ReferenceFixture,
    closeout: str | None,
    *,
    commands: Sequence[Mapping[str, Any]] = (),
    **entries: Any,
) -> qualify.RunRecord:
    """The fixture's validated run record under a ``capture`` gate, with the close-out ``closeout``
    decision, ``commands`` and the named close-out entries."""
    path = reference.run_record("capture", closeout=closeout)
    record = json.loads(path.read_text(encoding="utf-8"))
    record["closeout"]["commands"] = [dict(command) for command in commands]
    record["closeout"].update(entries)
    return qualify.validate_run_record(record)


def _criterion(
    result: qualify.QualificationResult, record: qualify.RunRecord | None, name: str
) -> qualify.Criterion:
    by_name = {criterion.name: criterion for criterion in qualify._criteria(result, record, None)}
    return by_name[name]


@pytest.mark.parametrize(
    ("baseline", "status", "phrases"),
    [
        pytest.param(
            [_command(_REPRODUCE_ARGV, _PINNED_REPRODUCE), _command(_SUITE_ARGV, _PINNED_SUITE)],
            "met",
            (
                f"python -m wpct reproduce: exit 0; {_PINNED_REPRODUCE}",
                f"python -m pytest: exit 0; {_PINNED_SUITE}",
            ),
            id="pinned",
        ),
        pytest.param(
            [
                _command(_REPRODUCE_ARGV, "WPCT-F.07.02: PASS 60, FAIL 1, NOT COMPARED 14"),
                _command(_SUITE_ARGV, _PINNED_SUITE),
            ],
            "not met",
            (
                (
                    "python -m wpct reproduce: exit 0; WPCT-F.07.02: PASS 60, FAIL 1, NOT COMPARED "
                    "14 (drift: the pinned result is exit 0 with WPCT-F.07.02: PASS 61, FAIL 0, "
                    "NOT COMPARED 14)"
                ),
            ),
            id="reproduce_counts_changed_exit_0",
        ),
        pytest.param(
            [
                _command(_REPRODUCE_ARGV, _PINNED_REPRODUCE),
                _command(_SUITE_ARGV, "796 passed, 6 skipped in 50.01s"),
            ],
            "not met",
            (
                (
                    "python -m pytest: exit 0; 796 passed, 6 skipped in 50.01s (drift: the pinned "
                    "result is exit 0 with 795 passed, 7 skipped)"
                ),
            ),
            id="suite_counts_changed_exit_0",
        ),
        pytest.param(
            [
                _command(_REPRODUCE_ARGV, _PINNED_REPRODUCE),
                _command(_SUITE_ARGV, "1 failed, 794 passed, 7 skipped in 49.20s", exit_code=1),
            ],
            "not met",
            ("python -m pytest: exit 1; 1 failed, 794 passed, 7 skipped in 49.20s (drift",),
            id="suite_failed",
        ),
        pytest.param(
            [_command(_REPRODUCE_ARGV, _PINNED_REPRODUCE)],
            "not met",
            ("python -m pytest is recorded 0 times in the baseline, not once",),
            id="suite_missing",
        ),
        pytest.param(
            [
                _command(_REPRODUCE_ARGV, _PINNED_REPRODUCE),
                _command(_REPRODUCE_ARGV, _PINNED_REPRODUCE),
                _command(_SUITE_ARGV, _PINNED_SUITE),
            ],
            "not met",
            ("python -m wpct reproduce is recorded 2 times in the baseline, not once",),
            id="reproduce_repeated",
        ),
        pytest.param(
            [
                _command((*_REPRODUCE_ARGV, "--sas-exports", "elsewhere"), _PINNED_REPRODUCE),
                _command(_SUITE_ARGV, _PINNED_SUITE),
            ],
            "not met",
            ("python -m wpct reproduce is recorded 0 times in the baseline, not once",),
            id="reproduce_of_other_exports",
        ),
        pytest.param(
            [],
            "not met",
            (
                (
                    "python -m wpct reproduce is recorded 0 times in the baseline, not once; "
                    "python -m pytest is recorded 0 times in the baseline, not once"
                ),
            ),
            id="empty",
        ),
        pytest.param(None, "not recorded", ("no run record was supplied",), id="no_run_record"),
    ],
)
def test_no_drift_needs_both_pinned_results(
    reference: ReferenceFixture,
    baseline: list[dict[str, Any]] | None,
    status: str,
    phrases: Sequence[str],
) -> None:
    """No drift is met only when the baseline records ``reproduce`` and the suite once each, both
    exiting 0 with the pinned 61/0/14 and 795/7; any other record is not met, and its detail
    quotes the recorded summaries (AAP 0.2.1, 0.7.1)."""
    record = None
    if baseline is not None:
        data = json.loads(reference.run_record("capture").read_text(encoding="utf-8"))
        data["baseline"] = baseline
        record = qualify.validate_run_record(data)

    criterion = _criterion(_bare_result("BLOCKED", 2, "0"), record, "No drift before changes")

    assert (criterion.status, criterion.source) == (status, "recorded"), criterion.detail
    for phrase in phrases:
        assert phrase in criterion.detail, criterion.detail


_FULL_REPLAY = {
    **_BLOCKED_REPLAY,
    "argv": [
        *_BLOCKED_REPLAY["argv"][:-1],
        "reference/sas_exports/golden/WPCT-F.07.02",
        "--external-evidence",
        "$WPCT_EXTERNAL_EVIDENCE",
    ],
}


@pytest.mark.parametrize(
    ("closeout", "replay", "tolerance", "status", "phrase"),
    [
        pytest.param(
            "blocked",
            _BLOCKED_REPLAY,
            _TOLERANCE_COUNTS,
            "met",
            "BLOCKED, exit 2; tolerance result PASS 61, FAIL 0, NOT COMPARED 14; recorded "
            "close-out python -m wpct qualify --program WPCT-F.07.02 --references "
            "$WPCT_EMPTY_REFERENCES: exit 2; verdict: BLOCKED",
            id="recorded_exit_matches",
        ),
        pytest.param(
            None,
            _FULL_REPLAY,
            _TOLERANCE_COUNTS,
            "met",
            "recorded close-out python -m wpct qualify --program WPCT-F.07.02 --references "
            "reference/sas_exports/golden/WPCT-F.07.02 --external-evidence "
            "$WPCT_EXTERNAL_EVIDENCE: exit 2; verdict: BLOCKED",
            id="full_form_matches",
        ),
        pytest.param(
            "blocked",
            None,
            _TOLERANCE_COUNTS,
            "not met",
            "not met: the exit code of the close-out qualify command is not recorded",
            id="not_recorded",
        ),
        pytest.param(
            "blocked",
            {**_BLOCKED_REPLAY, "exit_code": 0},
            _TOLERANCE_COUNTS,
            "not met",
            "its exit 0 differs from the computed exit 2",
            id="exit_differs",
        ),
        pytest.param(
            "blocked",
            {**_BLOCKED_REPLAY, "summary": ["verdict: EXACT PASS"]},
            _TOLERANCE_COUNTS,
            "not met",
            "it does not record exactly the computed line verdict: BLOCKED",
            id="verdict_differs",
        ),
        pytest.param(
            "blocked",
            {**_BLOCKED_REPLAY, "argv": [*_BLOCKED_REPLAY["argv"], "--report"]},
            _TOLERANCE_COUNTS,
            "not met",
            "the recorded command is not a verdict-only qualify run of WPCT-F.07.02",
            id="report_command",
        ),
        pytest.param(
            "blocked",
            _FULL_REPLAY,
            _TOLERANCE_COUNTS,
            "not met",
            "it is not the BLOCKED-form replay of the branch that ran",
            id="full_form_on_blocked_branch",
        ),
        pytest.param(
            None,
            _BLOCKED_REPLAY,
            _TOLERANCE_COUNTS,
            "not met",
            "it is not the full-form replay of the branch that ran",
            id="blocked_form_on_full_branch",
        ),
        pytest.param(
            "blocked",
            _BLOCKED_REPLAY,
            None,
            "not met",
            "not met: the tolerance result is unavailable",
            id="tolerance_unavailable",
        ),
    ],
)
def test_verdict_criterion_compares_the_recorded_close_out_exit(
    reference: ReferenceFixture,
    closeout: str | None,
    replay: Mapping[str, Any] | None,
    tolerance: Mapping[str, int] | None,
    status: str,
    phrase: str,
) -> None:
    """The verdict criterion is met only when the close-out's recorded verdict-only replay, in the
    form of the branch that ran, exited with the computed exit code and printed the computed
    verdict line; a missing observation is never a match (AAP 0.7.1, 0.7.3)."""
    entries = {} if replay is None else {"verdict_replay": copy.deepcopy(dict(replay))}
    record = _closeout_record(reference, closeout, **entries)
    result = _bare_result("BLOCKED", 2, "0", tolerance=tolerance)

    criterion = _criterion(
        result,
        record,
        "One verdict, with the tolerance result beside it, and qualify exiting to match",
    )

    assert (criterion.status, criterion.source) == (status, "computed"), criterion.detail
    assert phrase in criterion.detail, criterion.detail


_SUITE_NAME = "The existing suite passes; the four 07.07 export cases keep their skips"


@pytest.mark.parametrize(
    ("commands", "status", "phrase"),
    [
        pytest.param(
            [
                _command(
                    _SUITE_ARGV, "864 passed, 8 skipped in 119.16s", nodes=_exports_07_07("skipped")
                ),
                _command(_REPRODUCE_ARGV, _PINNED_REPRODUCE, nodes=[]),
            ],
            "met",
            "WPCT-F.07.07 export cases: WPCT-F.07.07_advs_min.csv skipped, "
            "WPCT-F.07.07_css_anadata.csv skipped, WPCT-F.07.07_css_stats.csv skipped, "
            "WPCT-F.07.07_parameter_estimates.csv skipped",
            id="skips_kept",
        ),
        pytest.param(
            [
                _command(
                    _SUITE_ARGV,
                    "865 passed, 7 skipped in 119.16s",
                    nodes=[
                        *(node for node in _exports_07_07("skipped") if "advs_min" not in node[0]),
                        (_export_node("WPCT-F.07.07_advs_min.csv"), "passed"),
                    ],
                ),
            ],
            "not met",
            "WPCT-F.07.07_advs_min.csv passed",
            id="a_07_07_case_ran",
        ),
        pytest.param(
            [
                _command(_SUITE_ARGV, "864 passed", nodes=_exports_07_07("skipped")),
                _command(_SUITE_ARGV, "864 passed", nodes=_exports_07_07("skipped")),
            ],
            "not met",
            "the pytest suite command is recorded 2 times, not once",
            id="suite_repeated",
        ),
        pytest.param(
            [
                _command(_SUITE_ARGV, "864 passed, 8 skipped", nodes=_exports_07_07("skipped")),
                _command(
                    _REPRODUCE_ARGV,
                    "WPCT-F.07.02: PASS 60, FAIL 1, NOT COMPARED 14",
                    exit_code=1,
                    nodes=[],
                ),
            ],
            "not met",
            "2 close-out commands recorded, 1 with a non-zero exit",
            id="reproduce_failed",
        ),
    ],
)
def test_existing_suite_criterion_reads_the_suite_command(
    reference: ReferenceFixture,
    commands: Sequence[Mapping[str, Any]],
    status: str,
    phrase: str,
) -> None:
    """The existing-suite criterion reads the one recorded pytest suite command: every close-out
    command exits 0 and each 07.07 export case is recorded once, skipped (AAP 0.7.1)."""
    record = _closeout_record(reference, "blocked", commands=commands)

    criterion = _criterion(_bare_result("BLOCKED", 2, "0"), record, _SUITE_NAME)

    assert (criterion.status, criterion.source) == (status, "recorded"), criterion.detail
    assert phrase in criterion.detail, criterion.detail


_AGGREGATE_PASS = _command(
    _EXPORTS_ARGV,
    "18 passed, 5 skipped in 30.00s",
    nodes=[
        (_export_node("WPCT-F.07.02_css_stats.csv"), "passed"),
        (_export_node("WPCT-F.07.02_parameter_estimates.csv"), "passed"),
        (_export_node("WPCT-F.07.02_css_anadata.csv"), "skipped"),
    ],
)
_SUBJECT_ARGV = ("python", "-m", "pytest", _export_node("WPCT-F.07.02_css_anadata.csv"))
_SUBJECT_PASS = _command(
    _SUBJECT_ARGV,
    "1 passed",
    nodes=[(_export_node("WPCT-F.07.02_css_anadata.csv"), "passed")],
)
_CLEANUP = _command(_CLEANUP_ARGV)


@pytest.mark.parametrize(
    ("closeout", "entries", "status", "phrases"),
    [
        pytest.param(
            "blocked",
            {},
            "not met",
            (
                (
                    "0 of 3 run: the branch ended BLOCKED, so no accepted capture produced "
                    "committed references and no external store holds the subject case"
                ),
            ),
            id="blocked_branch",
        ),
        pytest.param(
            "blocked",
            {"aggregate_pass": _AGGREGATE_PASS, "cleanup": _CLEANUP},
            "not met",
            (
                "an export pass recorded on a BLOCKED branch is disregarded",
                "cleanup git worktree remove --force <HOME>/wpct-closeout: exit 0",
            ),
            id="pass_on_a_blocked_branch",
        ),
        pytest.param(
            None,
            {"aggregate_pass": _AGGREGATE_PASS, "subject_pass": _SUBJECT_PASS, "cleanup": _CLEANUP},
            "met",
            (
                (
                    "aggregate pass python -m pytest tests/test_sas_exports.py -rA: exit 0; "
                    "WPCT-F.07.02_css_stats.csv passed, WPCT-F.07.02_parameter_estimates.csv "
                    "passed, WPCT-F.07.02_css_anadata.csv skipped"
                ),
                (
                    "subject pass python -m pytest tests/test_sas_exports.py::"
                    "test_d01_02_05_to_09_sas_export_equivalence[WPCT-F.07.02_css_anadata.csv]: "
                    "exit 0; WPCT-F.07.02_css_anadata.csv passed"
                ),
                "cleanup git worktree remove --force <HOME>/wpct-closeout: exit 0",
            ),
            id="both_passes",
        ),
        pytest.param(
            None,
            {
                "aggregate_pass": _command(
                    _EXPORTS_ARGV,
                    nodes=[
                        (_export_node("WPCT-F.07.02_css_stats.csv"), "passed"),
                        (_export_node("WPCT-F.07.02_css_stats.csv"), "passed"),
                        (_export_node("WPCT-F.07.02_css_anadata.csv"), "skipped"),
                    ],
                ),
                "subject_pass": _SUBJECT_PASS,
                "cleanup": _CLEANUP,
            },
            "not met",
            (
                (
                    "WPCT-F.07.02_css_stats.csv passed and passed, "
                    "WPCT-F.07.02_parameter_estimates.csv not recorded"
                ),
            ),
            id="repeated_case",
        ),
        pytest.param(
            None,
            {
                "aggregate_pass": _AGGREGATE_PASS,
                "subject_pass": _command(
                    _EXPORTS_ARGV,
                    nodes=[
                        (_export_node("WPCT-F.07.02_css_anadata.csv"), "passed"),
                        (_export_node("WPCT-F.07.02_css_stats.csv"), "passed"),
                    ],
                ),
                "cleanup": _CLEANUP,
            },
            "not met",
            ("2 cases recorded, not the subject case alone",),
            id="subject_case_not_alone",
        ),
        pytest.param(
            None,
            {"aggregate_pass": _AGGREGATE_PASS, "cleanup": _CLEANUP},
            "not met",
            ("subject pass: not recorded",),
            id="subject_pass_missing",
        ),
        pytest.param(
            None,
            {"aggregate_pass": _AGGREGATE_PASS, "subject_pass": _SUBJECT_PASS},
            "not met",
            ("cleanup: not recorded",),
            id="cleanup_missing",
        ),
        pytest.param(
            None,
            {
                "aggregate_pass": _AGGREGATE_PASS,
                "subject_pass": _SUBJECT_PASS,
                "cleanup": _command(_CLEANUP_ARGV, exit_code=128),
            },
            "not met",
            ("cleanup git worktree remove --force <HOME>/wpct-closeout: exit 128",),
            id="cleanup_failed",
        ),
    ],
)
def test_export_passes_are_recorded_apart(
    reference: ReferenceFixture,
    closeout: str | None,
    entries: Mapping[str, Any],
    status: str,
    phrases: Sequence[str],
) -> None:
    """The three 07.02 export cases are met only by an aggregate pass (the loader cases passed,
    the subject case skipped), a subject pass of the subject case alone and a cleanup, each
    recorded apart with exit 0 and each case once; on a BLOCKED branch the criterion is not met
    and names its reason (AAP 0.4.4, 0.7.4)."""
    record = _closeout_record(reference, closeout, **copy.deepcopy(dict(entries)))

    criterion = _criterion(
        _bare_result("BLOCKED", 2, "0"),
        record,
        "The three 07.02 export cases pass against the committed references",
    )

    assert (criterion.status, criterion.source) == (status, "recorded"), criterion.detail
    for phrase in phrases:
        assert phrase in criterion.detail, criterion.detail


#: The refusals of a recorded export pass or cleanup other than its AAP 0.4.4 command.
_AGGREGATE_REFUSED = (
    "aggregate pass: the recorded command is not python -m pytest tests/test_sas_exports.py -rA "
    "(only -p no:cacheprovider, -q, -v, -r<chars> and --basetemp may be added)"
)
_SUBJECT_REFUSED = (
    "subject pass: the recorded command is not python -m pytest tests/test_sas_exports.py::"
    "test_d01_02_05_to_09_sas_export_equivalence[WPCT-F.07.02_css_anadata.csv] (only -p "
    "no:cacheprovider, -q, -v, -r<chars> and --basetemp may be added)"
)
_CLEANUP_REFUSED = "cleanup: the recorded command is not git worktree remove --force <worktree>"


def _with_argv(command: Mapping[str, Any], *argv: str) -> dict[str, Any]:
    """``command`` with the argument list ``argv`` and its outcomes unchanged."""
    return {**copy.deepcopy(dict(command)), "argv": list(argv)}


@pytest.mark.parametrize(
    ("closeout", "entries", "status", "phrases"),
    [
        pytest.param(
            None,
            {
                "aggregate_pass": _with_argv(
                    _AGGREGATE_PASS,
                    "<HOME>/.venvs/wpct/bin/python",
                    "-m",
                    "pytest",
                    "-p",
                    "no:cacheprovider",
                    "-q",
                    "tests/test_sas_exports.py",
                    "-rA",
                    "--basetemp=/tmp/wpct-c0/pytest",
                ),
                "subject_pass": _with_argv(
                    _SUBJECT_PASS,
                    "python3.10",
                    "-m",
                    "pytest",
                    "-v",
                    "-rfE",
                    "--basetemp",
                    "/tmp/wpct-c0/pytest",
                    _export_node("WPCT-F.07.02_css_anadata.csv"),
                ),
                "cleanup": _with_argv(
                    _CLEANUP,
                    "/usr/bin/git",
                    "worktree",
                    "remove",
                    "--force",
                    "<HOME>/wpct-c0/closeout",
                ),
            },
            "met",
            (
                (
                    "aggregate pass <HOME>/.venvs/wpct/bin/python -m pytest -p no:cacheprovider -q "
                    "tests/test_sas_exports.py -rA --basetemp=/tmp/wpct-c0/pytest: exit 0"
                ),
                "cleanup /usr/bin/git worktree remove --force <HOME>/wpct-c0/closeout: exit 0",
            ),
            id="allowed_flags",
        ),
        pytest.param(
            None,
            {
                "aggregate_pass": _with_argv(
                    _AGGREGATE_PASS,
                    "python",
                    "-m",
                    "pytest",
                    "tests/test_sas_exports.py",
                    "-rs",
                    "-rfA",
                )
            },
            "met",
            ("aggregate pass python -m pytest tests/test_sas_exports.py -rs -rfA: exit 0",),
            id="aggregate_last_report_lists_all",
        ),
        *(
            pytest.param(
                None,
                {"aggregate_pass": _with_argv(_AGGREGATE_PASS, *argv)},
                "not met",
                (_AGGREGATE_REFUSED,),
                id=case,
            )
            for case, argv in (
                ("aggregate_k", (*_EXPORTS_ARGV, "-k", "css_stats or parameter_estimates")),
                (
                    "aggregate_node",
                    ("python", "-m", "pytest", _export_node("WPCT-F.07.02_css_stats.csv"), "-rA"),
                ),
                ("aggregate_without_rA", ("python", "-m", "pytest", "tests/test_sas_exports.py")),
                ("aggregate_rA_overridden", (*_EXPORTS_ARGV, "-rfE")),
                ("aggregate_rA_cleared", (*_EXPORTS_ARGV[:4], "-rAN")),
                (
                    "aggregate_deselect",
                    (*_EXPORTS_ARGV, "--deselect", "tests/test_sas_exports.py::test_other"),
                ),
                (
                    "aggregate_other_plugin",
                    ("python", "-m", "pytest", "-p", "xdist", "tests/test_sas_exports.py", "-rA"),
                ),
                ("aggregate_console_script", ("pytest", "tests/test_sas_exports.py", "-rA")),
                ("aggregate_basetemp_without_value", (*_EXPORTS_ARGV, "--basetemp")),
                ("aggregate_basetemp_empty", (*_EXPORTS_ARGV, "--basetemp=")),
            )
        ),
        *(
            pytest.param(
                None,
                {"subject_pass": _with_argv(_SUBJECT_PASS, *argv)},
                "not met",
                (_SUBJECT_REFUSED,),
                id=case,
            )
            for case, argv in (
                ("subject_whole_module", _EXPORTS_ARGV),
                (
                    "subject_k",
                    ("python", "-m", "pytest", "tests/test_sas_exports.py", "-k", "css_anadata"),
                ),
                ("subject_node_and_module", (*_SUBJECT_ARGV, "tests/test_sas_exports.py")),
                ("subject_node_twice", (*_SUBJECT_ARGV, _SUBJECT_ARGV[-1])),
            )
        ),
        *(
            pytest.param(
                None,
                {"cleanup": _with_argv(_CLEANUP, *argv)},
                "not met",
                (_CLEANUP_REFUSED,),
                id=case,
            )
            for case, argv in (
                ("cleanup_prune", ("git", "worktree", "prune")),
                ("cleanup_without_force", ("git", "worktree", "remove", "<HOME>/wpct-closeout")),
                ("cleanup_empty_path", ("git", "worktree", "remove", "--force", "")),
                ("cleanup_option_as_path", ("git", "worktree", "remove", "--force", "--force")),
                (
                    "cleanup_extra_argument",
                    ("git", "worktree", "remove", "--force", "<HOME>/wpct-closeout", "<HOME>/x"),
                ),
            )
        ),
        pytest.param(
            "blocked",
            {"cleanup": _with_argv(_CLEANUP, "git", "worktree", "prune")},
            "not met",
            (
                (
                    "0 of 3 run: the branch ended BLOCKED, so no accepted capture produced "
                    "committed references and no external store holds the subject case, and "
                    "neither the aggregate pass nor the subject pass ran"
                ),
                f"cleanup git worktree prune: exit 0; {_CLEANUP_REFUSED}",
            ),
            id="cleanup_on_a_blocked_branch",
        ),
    ],
)
def test_export_pass_commands_are_checked(
    reference: ReferenceFixture,
    closeout: str | None,
    entries: Mapping[str, Any],
    status: str,
    phrases: Sequence[str],
) -> None:
    """Each export pass and the cleanup count only under their AAP 0.4.4 commands, whatever nodes
    and exit codes they record: the aggregate pass selects the whole export module with every
    outcome listed as ``-rA`` lists it, the subject pass the subject case's node alone, and the
    cleanup is ``git worktree remove --force`` of a worktree; only options that select no test may
    be added. Each entry replaces its counterpart in passes that otherwise meet the criterion."""
    nominal = {
        "aggregate_pass": _AGGREGATE_PASS,
        "subject_pass": _SUBJECT_PASS,
        "cleanup": _CLEANUP,
    }
    record = _closeout_record(reference, closeout, **copy.deepcopy({**nominal, **entries}))

    criterion = _criterion(
        _bare_result("BLOCKED", 2, "0"),
        record,
        "The three 07.02 export cases pass against the committed references",
    )

    assert (criterion.status, criterion.source) == (status, "recorded"), criterion.detail
    for phrase in phrases:
        assert phrase in criterion.detail, criterion.detail
    assert ("the recorded command is not" in criterion.detail) == (status == "not met")



#: Nodes of other tests whose IDs share words or a prefix with the committed-reference test's, as
#: a close-out suite records them; the criterion reads none of them.
_COMMITTED_REFERENCE_DECOYS = (
    *(
        (f"tests/test_qualify.py::test_committed_reference_skip_names_its_reason[{case}]", "passed")
        for case in ("blocked_branch", "not_blocked", "passed")
    ),
    ("tests/test_qualify.py::test_committed_reference_manifest_matches_elsewhere", "failed"),
)


@pytest.mark.parametrize(
    ("closeout", "node", "outcome", "status", "phrase"),
    [
        pytest.param(
            "blocked",
            _COMMITTED_REFERENCE_NODE,
            "skipped",
            "not met",
            "committed-reference test: skipped; it skips because the accepted-capture criterion "
            "is not met: no accepted capture produced committed references",
            id="blocked_branch",
        ),
        pytest.param(
            None,
            _COMMITTED_REFERENCE_NODE,
            "skipped",
            "not met",
            "committed-reference test: skipped; it skips for want of committed references, "
            "although the branch did not end BLOCKED",
            id="not_blocked",
        ),
        pytest.param(
            None,
            _COMMITTED_REFERENCE_NODE,
            "passed",
            "met",
            "committed-reference test: passed",
            id="passed",
        ),
        pytest.param(
            None,
            f"{_COMMITTED_REFERENCE_NODE}[golden]",
            "passed",
            "met",
            "committed-reference test: passed",
            id="parameterized_node",
        ),
    ],
)
def test_committed_reference_skip_names_its_reason(
    reference: ReferenceFixture,
    closeout: str | None,
    node: str,
    outcome: str,
    status: str,
    phrase: str,
) -> None:
    """A skipped committed-reference test is not met, and its detail names why it skipped; the
    criterion reads only the committed-reference test's own node or parameterized nodes, never
    another test's whose ID shares its words or prefix (AAP 0.7.1, 0.7.4)."""
    suite = _command(
        _SUITE_ARGV, "5 passed", nodes=[*_COMMITTED_REFERENCE_DECOYS, (node, outcome)]
    )
    record = _closeout_record(reference, closeout, commands=[suite])

    criterion = _criterion(
        _bare_result("BLOCKED", 2, "0"),
        record,
        "The committed-reference test checks the manifest's hashes, row counts and keys",
    )

    assert (criterion.status, criterion.detail) == (status, phrase)


_CONTRACT_NODE = (
    "reference/sas_capture/test_sas_capture_contract.py::"
    "test_s02_trn_03_mod_01_mod_02_capture_launcher_exports_07_02_contract"
)
_INTEGRITY_NODE = "tests/test_sources_unchanged.py::test_s02_trn_01_read_only_input_unchanged"


def _integrity_nodes(count: int) -> list[tuple[str, str]]:
    return [(f"{_INTEGRITY_NODE}[source_{index:02d}.sas]", "passed") for index in range(count)]


#: Nodes of other tests whose IDs contain the contract module's or the source-integrity test's
#: name; the contract criterion reads none of them.
_CONTRACT_DECOYS = (
    (
        "tests/test_qualify.py::test_decoy[reference/sas_capture/test_sas_capture_contract.py]",
        "failed",
    ),
    ("tests/test_qualify.py::test_s02_trn_01_read_only_input_unchanged_decoy", "passed"),
    (f"{_INTEGRITY_NODE}_elsewhere[source_36.sas]", "passed"),
)
#: Nodes outside the synthetic checker module whose IDs begin with its path; the synthetic
#: criterion reads none of them.
_SYNTHETIC_DECOYS = (
    ("tests/test_qualify.py_decoy.py::test_decoy", "failed"),
    ("tests/test_qualify.pyi::test_decoy", "passed"),
)


@pytest.mark.parametrize(
    ("name", "nodes", "status", "detail"),
    [
        pytest.param(
            "The launcher contract test and the 36 source-integrity checks pass",
            [*_CONTRACT_DECOYS, (_CONTRACT_NODE, "passed"), *_integrity_nodes(36)],
            "met",
            "contract cases passed: 1; source-integrity checks passed: 36 of 36",
            id="contract_met",
        ),
        pytest.param(
            "The launcher contract test and the 36 source-integrity checks pass",
            [*_CONTRACT_DECOYS, (_CONTRACT_NODE, "passed"), *_integrity_nodes(35)],
            "not met",
            "contract cases passed: 1; source-integrity checks passed: 35 of 36",
            id="integrity_short",
        ),
        pytest.param(
            "The launcher contract test and the 36 source-integrity checks pass",
            [*_CONTRACT_DECOYS, *_integrity_nodes(36)],
            "not met",
            "contract cases passed: 0; source-integrity checks passed: 36 of 36",
            id="contract_absent",
        ),
        pytest.param(
            "The synthetic cases prove the verdict and exit-code rules",
            [
                *_SYNTHETIC_DECOYS,
                ("tests/test_qualify.py::test_synthetic_case", "passed"),
                ("tests/test_qualify.py::test_parameterized_case[row_10]", "passed"),
                (_COMMITTED_REFERENCE_NODE, "failed"),
            ],
            "met",
            "2 synthetic checker cases passed (synthetic data proves the checker only)",
            id="synthetic_without_committed_reference",
        ),
        pytest.param(
            "The synthetic cases prove the verdict and exit-code rules",
            [
                *_SYNTHETIC_DECOYS,
                ("tests/test_qualify.py::test_synthetic_case", "passed"),
                ("tests/test_qualify.py::test_parameterized_case[row_10]", "failed"),
            ],
            "not met",
            "1 synthetic checker case passed (synthetic data proves the checker only)",
            id="synthetic_failed",
        ),
    ],
)
def test_recorded_test_criteria_read_only_their_tests_nodes(
    reference: ReferenceFixture,
    name: str,
    nodes: Sequence[tuple[str, str]],
    status: str,
    detail: str,
) -> None:
    """The contract criterion reads the contract module's nodes and the source-integrity test's
    parameterized nodes, and the synthetic criterion reads the checker module's nodes other than
    the committed-reference test's, never another test's node whose ID contains their names or
    extends their path (AAP 0.7.1)."""
    suite = _command(_SUITE_ARGV, "1 passed", nodes=nodes)
    record = _closeout_record(reference, None, commands=[suite])

    criterion = _criterion(_bare_result("BLOCKED", 2, "0"), record, name)

    assert (criterion.status, criterion.source, criterion.detail) == (status, "recorded", detail)


@pytest.mark.parametrize(
    ("entries", "phrase"),
    [
        pytest.param(
            {"report_replay": _BLOCKED_REPLAY}, "closeout has 1 unknown key", id="unknown"
        ),
        pytest.param(
            {"verdict_replay": {**_BLOCKED_REPLAY, "nodes": []}},
            "closeout.verdict_replay has 1 unknown key",
            id="replay_with_nodes",
        ),
        pytest.param(
            {"aggregate_pass": _command(_EXPORTS_ARGV)},
            "closeout.aggregate_pass lacks nodes",
            id="pass_without_nodes",
        ),
        pytest.param(
            {"subject_pass": None}, "closeout.subject_pass is not an object", id="pass_null"
        ),
        pytest.param(
            {"cleanup": {**_CLEANUP, "exit_code": "0"}},
            "closeout.cleanup.exit_code is not an integer",
            id="cleanup_exit_text",
        ),
    ],
)
def test_close_out_entries_are_validated(
    reference: ReferenceFixture, entries: Mapping[str, Any], phrase: str
) -> None:
    """The close-out's export passes, cleanup and verdict-only replay are optional, but a recorded
    one must have the command schema: a pass with its nodes, the others without (AAP 0.5.1)."""
    record = json.loads(reference.run_record("capture").read_text(encoding="utf-8"))
    record["closeout"].update(copy.deepcopy(dict(entries)))

    with pytest.raises(ValueError, match=re.escape(phrase)):
        qualify.validate_run_record(record)


@pytest.mark.parametrize(
    ("closeout", "replay", "result", "present", "absent"),
    [
        pytest.param(
            "blocked",
            _BLOCKED_REPLAY,
            _bare_result("BLOCKED", 2, "0"),
            (
                (
                    "- Verdict-only replay, offline: from `python/wpct/` at the tested revision, "
                    "with `WPCT_EMPTY_REFERENCES` set to a new, empty directory outside the "
                    "checkout, run `python -m wpct qualify --program WPCT-F.07.02 --references "
                    '"$WPCT_EMPTY_REFERENCES"`. It needs no run record, opens no SAS session and '
                    "is expected to print `verdict: BLOCKED` and exit 2 (row 1)."
                ),
                (
                    "- Its close-out run, recorded before this report was generated: `python -m "
                    "wpct qualify --program WPCT-F.07.02 --references $WPCT_EMPTY_REFERENCES` "
                    "exited 2 and printed `verdict: BLOCKED` (recorded)."
                ),
                "the full form stops at row 1",
                (
                    "- Report replay, the reader's check of this report: in a worktree at the "
                    "tested revision, from `python/wpct/`, with `WPCT_EMPTY_REFERENCES` set to a "
                    "new, empty directory outside the checkout and `WPCT_RUN_RECORD` set to the "
                    "run record this report was generated from, kept outside the checkout, whose "
                    "`closeout.tested_sha` is that revision, run `python -m wpct qualify "
                    '--program WPCT-F.07.02 --references "$WPCT_EMPTY_REFERENCES" --run-record '
                    '"$WPCT_RUN_RECORD" --report`'
                ),
            ),
            ("(row 5)", "WPCT_EXTERNAL_EVIDENCE"),
            id="blocked_form_recorded",
        ),
        pytest.param(
            None,
            None,
            _bare_result(
                "EXACT PASS",
                0,
                "13",
                tolerance=_TOLERANCE_COUNTS,
                release=("9.04.01M9P060525", "15.4"),
            ),
            (
                (
                    "`python -m wpct qualify --program WPCT-F.07.02 --references "
                    "reference/sas_exports/golden/WPCT-F.07.02 --external-evidence "
                    '"$WPCT_EXTERNAL_EVIDENCE"`'
                ),
                (
                    "is expected to print `verdict: EXACT PASS [SAS 9.04.01M9P060525; SAS/STAT "
                    "15.4]` and exit 0."
                ),
                "- Its close-out run is not recorded in the run record",
                "this full-form replay of the committed references gives BLOCKED (row 5)",
                (
                    '--external-evidence "$WPCT_EXTERNAL_EVIDENCE" --run-record '
                    '"$WPCT_RUN_RECORD" --report`'
                ),
            ),
            ("WPCT_EMPTY_REFERENCES", "stops at row 1", "(recorded)"),
            id="full_form_not_recorded",
        ),
        pytest.param(
            None,
            None,
            _bare_result("BLOCKED", 2, "3"),
            ('--external-evidence "$WPCT_EXTERNAL_EVIDENCE"', "(row 5)"),
            ("WPCT_EMPTY_REFERENCES",),
            id="full_form_branch_not_admitted",
        ),
    ],
)
def test_replay_lines_follow_the_branch(
    reference: ReferenceFixture,
    closeout: str | None,
    replay: Mapping[str, Any] | None,
    result: qualify.QualificationResult,
    present: Sequence[str],
    absent: Sequence[str],
) -> None:
    """The replay commands are those of the branch the run record names, each with what its
    variables must point to; the verdict-only replay carries its recorded close-out outcome, the
    report replay is the reader's check, and the row-5 note stands only with the full form
    (AAP 0.6.7, 0.7.3)."""
    entries = {} if replay is None else {"verdict_replay": copy.deepcopy(dict(replay))}
    record = _closeout_record(reference, closeout, **entries)

    text = "\n".join(qualify._replay_lines(result, record))

    for phrase in present:
        assert phrase in text, text
    for phrase in absent:
        assert phrase not in text, text


# --- --json (AAP 0.4.3) ---------------------------------------------------------------------------


def _sas_mean_one_bit(fixture: ReferenceFixture) -> float:
    """Flip the lowest bit of SAS's first ``css_stats`` mean in its HEX16 file, the baseline
    counterpart and the native frame alike, so the folder is still admitted and that one cell is
    1 ULP from the production run's mean, with no evidence record; return the absolute
    difference."""
    python = float(fixture.python_tables["css_stats"]["mean"].iat[0])
    sas = _from_bits(_bits(python) ^ 1)
    fixture.set_hex_cell("final", "css_stats", _stats_key(fixture), "mean", _bits(sas))

    def alter(native: _Native) -> None:
        native.frame.loc[0, "mean"] = sas

    fixture.set_native("final", "css_stats", alter)
    fixture.reseal()
    return abs(python - sas)


#: A ``quantity`` line of an evaluated quantity, with the fields of AAP 0.6.4 in their order.
_SHOWN_QUANTITY = re.compile(
    r"quantity: (?P<quantity>.+) expected=(?P<expected>\d+) matched=(?P<matched>\d+) "
    r"differing=(?P<differing>\d+) bit_identical_share=(?P<share>\d+/\d+|-) "
    r"max_ulp=(?P<max_ulp>\S+) max_abs=(?P<max_abs>\S+) max_rel=(?P<max_rel>\S+) "
    r"matched_missing=(?P<matched_missing>\d+)"
)


def _shown_value(text: str) -> object:
    """A statistic as stdout prints it, read back: ``-`` stands for JSON's null, and any other
    text must be a JSON number, so a non-finite or rounded display cannot equal the JSON."""
    return None if text == "-" else json.loads(text)


def test_json_output_is_created_exclusively(
    reference: ReferenceFixture,
    monkeypatch: pytest.MonkeyPatch,
    capsys: pytest.CaptureFixture[str],
    tmp_path: Path,
    file_state: Callable[[str | Path], Any],
) -> None:
    """``--json`` writes one JSON object with the content stdout prints and the tolerance result;
    an existing file is refused, never replaced (AAP 0.4.3, 0.6.4).

    One SAS cell is 1 ULP from the production run's, so stdout carries a release label, a maximum
    ULP distance, defined and undefined statistics and a numeric reason. Each stdout line has its
    JSON counterpart with the same value, ``-`` standing for null."""
    reference.install_seam(monkeypatch)
    difference = _sas_mean_one_bit(reference)
    target = tmp_path / "q.json"
    argv = [*_reference_argv(reference), "--json", str(target)]

    code, out, err = _cli(argv, capsys)
    assert code == _FAIL, "\n".join(out + err)
    payload = json.loads(target.read_text(encoding="ascii"))
    assert payload["program"] == PROGRAM_07_02
    assert payload["verdict"] == _NUMERIC
    assert payload["release"] == {"sysvlong": _SYSVLONG, "sas_stat_release": _SAS_STAT}
    assert payload["residue_threshold_ulps"] == 4
    assert payload["bridge"] == "match"
    assert (payload["differing_cells"], payload["max_ulp_distance"]) == (1, 1)
    totals = ("expected_cells", "matched_cells", "differing_cells", "matched_missing_cells")
    label = payload["release"]
    release = f"[SAS {label['sysvlong']}; SAS/STAT {label['sas_stat_release']}]"
    maximum = payload["max_ulp_distance"]
    assert out[:10] == [
        f"program: {payload['program']}",
        f"verdict: {payload['verdict']} {release}",
        f"residue_threshold_ulps: {payload['residue_threshold_ulps']}",
        f"bridge: {payload['bridge']}",
        f"references: {payload['references']}",
        *(f"{name}: {payload[name]}" for name in totals),
        f"max_ulp_distance: {'-' if maximum is None else maximum}",
    ], "\n".join(out)

    quantities = [line for line in out if line.startswith("quantity: ")]
    shown = [_SHOWN_QUANTITY.fullmatch(line) for line in quantities]
    assert all(shown) and len(shown) == len(payload["quantities"]), "\n".join(quantities)
    for match, item in zip(shown, payload["quantities"]):
        assert match is not None and item["evaluated"] is True
        assert match["quantity"] == item["quantity"]
        for name in ("expected", "matched", "differing", "matched_missing"):
            assert int(match[name]) == item[name], (item["quantity"], name)
        for name in ("max_ulp", "max_abs", "max_rel"):
            value = _shown_value(match[name])
            assert (value, type(value)) == (item[name], type(item[name])), (item["quantity"], name)
        if match["share"] == "-":
            assert (item["bit_identical_share"], item["finite_matched"]) == (None, 0), item
        else:
            identical, finite = (int(part) for part in match["share"].split("/"))
            assert (identical, finite) == (item["bit_identical"], item["finite_matched"]), item
            assert item["bit_identical_share"] == identical / finite, item
    assert [item["quantity"] for item in payload["quantities"]] == [
        entry.report_id for entry in qualify.COVERAGE_MAP
    ]
    mean = next(item for item in payload["quantities"] if item["quantity_id"] == "css_stats.mean")
    assert (mean["differing"], mean["max_ulp"], mean["max_abs"]) == (1, 1, difference)
    assert any(item["bit_identical_share"] is None for item in payload["quantities"])

    reasons = [line for line in out if line.startswith("reason: ")]
    assert reasons == [
        f"reason: {reason['kind']}: {' '.join(reason['text'].split())}"
        for reason in payload["reasons"]
    ]
    numeric = [reason for reason in payload["reasons"] if reason["kind"] == "numeric"]
    assert len(numeric) == 1 and numeric[0]["row"] == "10", payload["reasons"]
    assert "no valid evidence record" in numeric[0]["text"]
    assert len(out) == 10 + len(quantities) + len(reasons), "\n".join(out)
    # The loader CSVs echo the Python run with 15 significant digits, inside every tolerance.
    assert set(payload["tolerance_result"]) == {compare.PASS, compare.FAIL, compare.NOT_COMPARED}
    assert payload["tolerance_result"][compare.FAIL] == 0

    before = file_state(target)
    code, out, err = _cli(argv, capsys)
    assert code == _STOP
    assert err and "cannot write --json" in err[-1]
    assert file_state(target) == before


@pytest.mark.parametrize(
    "destination",
    ["inside_references", "inside_external_evidence", "report_file", "run_record", "below_link"],
)
def test_json_destination_refused(
    destination: str,
    reference: ReferenceFixture,
    monkeypatch: pytest.MonkeyPatch,
    capsys: pytest.CaptureFixture[str],
    tmp_path: Path,
    write_paths: RepoPaths,
    repo_paths: RepoPaths,
    file_state: Callable[[str | Path], Any],
) -> None:
    """A ``--json`` destination inside either reference store, at the report or the run record,
    or below a parent that is a link exits 2 with a stderr message and creates nothing."""
    reference.install_seam(monkeypatch)
    checkout_report = file_state(repo_paths.report_file)
    argv = _reference_argv(reference)
    created = None
    if destination == "inside_references":
        target = reference.references / "q.json"
    elif destination == "inside_external_evidence":
        target = reference.external / "q.json"
    elif destination == "report_file":
        target = repo_paths.report_file
    elif destination == "run_record":
        target = reference.run_record("capture")
        argv += ["--report", "--run-record", str(target)]
        monkeypatch.setattr(qualify, "RepoPaths", SimpleNamespace(checkout=lambda: write_paths))
    else:
        real = tmp_path / "real"
        real.mkdir()
        (tmp_path / "linked").symlink_to(real, target_is_directory=True)
        target = tmp_path / "linked" / "q.json"
        created = real / "q.json"
    before = file_state(target) if target.exists() else None

    code, out, err = _cli([*argv, "--json", str(target)], capsys)

    assert code == _STOP, "\n".join(out + err)
    assert err and err[-1].startswith("python -m wpct qualify: error:")
    if before is None:
        assert not os.path.lexists(target)
    else:
        assert file_state(target) == before
    if created is not None:
        assert not created.exists()
    assert not write_paths.report_file.exists()
    assert file_state(repo_paths.report_file) == checkout_report


def _refuse_call(what: str) -> Callable[..., Any]:
    """A stand-in that fails the test when ``what`` runs after the command line was refused."""

    def refuse(*_args: Any, **_kwargs: Any) -> Any:
        raise AssertionError(f"{what} ran although the command line was refused")

    return refuse


@pytest.mark.parametrize(
    ("destination", "phrase"),
    [
        ("existing_file", "the file exists and is never replaced"),
        ("existing_directory", "the path names a directory, not a file"),
        ("trailing_slash", "the path names a directory, not a file"),
        ("missing_parent", "the parent directory cannot be opened safely"),
        ("dot_dot", "the path steps through '..'"),
    ],
)
def test_json_destination_refused_before_the_run(
    destination: str,
    phrase: str,
    tmp_path: Path,
    monkeypatch: pytest.MonkeyPatch,
    capsys: pytest.CaptureFixture[str],
    file_state: Callable[[str | Path], Any],
) -> None:
    """A ``--json`` destination the descriptor walk or the exclusive create would refuse is refused
    before the run: one stderr line, exit 2, no verdict on stdout, and nothing created or changed.
    A path ending in ``/`` names a directory and never becomes a file."""
    monkeypatch.setattr(qualify, "run_python", _refuse_call("the production driver"))
    base = tmp_path / "out"
    (base / "sub").mkdir(parents=True)
    existing = base / "existing.json"
    existing.write_text("keep\n", encoding="ascii")
    target = {
        "existing_file": str(existing),
        "existing_directory": str(base / "sub"),
        "trailing_slash": f"{base / 'new'}/",
        "missing_parent": str(base / "absent" / "q.json"),
        "dot_dot": f"{base / 'sub'}/../q.json",
    }[destination]
    entries, below, kept = file_state(base), file_state(base / "sub"), file_state(existing)

    code, out, err = _cli(
        ["--program", PROGRAM_07_02, "--references", str(tmp_path / "refs"), "--json", target],
        capsys,
    )

    assert code == 2, "\n".join(out + err)
    assert out == []
    assert len(err) == 1, err
    assert err[0].startswith("python -m wpct qualify: error: cannot write --json:")
    assert phrase in err[0]
    assert file_state(base) == entries
    assert file_state(base / "sub") == below
    assert file_state(existing) == kept


@pytest.mark.parametrize("spelling", ["./q.json", "sub/./q.json", "sub//q.json"])
def test_json_destination_with_dot_components_is_created(
    spelling: str,
    tmp_path: Path,
    monkeypatch: pytest.MonkeyPatch,
    capsys: pytest.CaptureFixture[str],
) -> None:
    """A ``.`` or empty component is not ``..``: a ``--json`` PATH spelled with one is created at
    the path it names, with no stderr error."""
    folder = _corrupted_references(tmp_path)
    work = tmp_path / "work"
    (work / "sub").mkdir(parents=True)
    monkeypatch.chdir(work)

    code, out, err = _cli(
        ["--program", PROGRAM_07_02, "--references", str(folder), "--json", spelling], capsys
    )

    assert code == 2, "\n".join(out + err)
    assert "verdict: BLOCKED" in out
    assert not [line for line in err if "error:" in line]
    payload = json.loads(Path(os.path.normpath(work / spelling)).read_text(encoding="ascii"))
    assert payload["verdict"] == "BLOCKED"
    assert payload["exit_code"] == 2


@pytest.mark.parametrize(
    "argv",
    [
        pytest.param(["--json", ""], id="json_empty"),
        pytest.param(["--json", "  "], id="json_blank"),
        pytest.param(["--evidence", ""], id="evidence_empty"),
        pytest.param(["--run-record", ""], id="run_record_empty"),
        pytest.param(["--report", "--run-record", ""], id="report_run_record_empty"),
    ],
)
def test_empty_option_value_is_a_usage_error(
    argv: list[str],
    tmp_path: Path,
    monkeypatch: pytest.MonkeyPatch,
    capsys: pytest.CaptureFixture[str],
) -> None:
    """An empty or blank ``--json``, ``--evidence`` or ``--run-record`` value is never taken as
    absent or as the working directory: it is a usage error before any work, one stderr line
    naming the option, exit 2 and nothing on stdout."""
    monkeypatch.setattr(qualify, "run_python", _refuse_call("the production driver"))
    monkeypatch.chdir(tmp_path)

    code, out, err = _cli(
        ["--program", PROGRAM_07_02, "--references", str(tmp_path), *argv], capsys
    )

    assert code == 2
    assert out == []
    assert err == [f"python -m wpct qualify: error: {argv[-2]} must not be empty"]
    assert sorted(os.listdir(tmp_path)) == []


@pytest.mark.parametrize(
    ("source", "verdict", "code"),
    [
        ("option", "BLOCKED", 2),
        ("environment", "BLOCKED", 2),
        ("working_directory", "EXACT PASS", 0),
    ],
)
def test_empty_external_evidence_supplies_no_store(
    source: str,
    verdict: str,
    code: int,
    reference: ReferenceFixture,
    monkeypatch: pytest.MonkeyPatch,
    capsys: pytest.CaptureFixture[str],
) -> None:
    """An empty ``--external-evidence`` or ``$WPCT_EXTERNAL_EVIDENCE`` supplies no store, so full
    admission is BLOCKED (row 5), as the full-form replay requires where the store is unavailable;
    the working directory, here the store itself and admitted when named as ``.``, is never read in
    its place."""
    reference.install_seam(monkeypatch)
    monkeypatch.chdir(reference.external)
    argv = ["--program", PROGRAM_07_02, "--references", str(reference.references)]
    if source == "option":
        argv += ["--external-evidence", ""]
    elif source == "environment":
        monkeypatch.setenv("WPCT_EXTERNAL_EVIDENCE", "")
    else:
        argv += ["--external-evidence", "."]

    exit_code, out, err = _cli(argv, capsys)

    assert exit_code == code, "\n".join(out + err)
    assert out[1].startswith(f"verdict: {verdict}")
    supplied = [
        line
        for line in out
        if line.startswith("reason: ") and "no external evidence store was supplied" in line
    ]
    assert len(supplied) == (0 if code == 0 else 1), out
    assert all(line.startswith("reason: blocked: ") for line in supplied)


@pytest.mark.parametrize("option", ["--references", "--external-evidence"])
@pytest.mark.parametrize("placement", ["holds_report", "is_report", "apart"])
def test_report_destination_inside_a_reference_store_is_refused(
    option: str,
    placement: str,
    tmp_path: Path,
    monkeypatch: pytest.MonkeyPatch,
    capsys: pytest.CaptureFixture[str],
    write_paths: RepoPaths,
    repo_paths: RepoPaths,
    file_state: Callable[[str | Path], Any],
) -> None:
    """``qualify`` never writes into either reference store: in report mode a store that holds or
    is the report file is refused before any work, with one stderr line and exit 2, while a store
    apart from it lets the command go on to read the run record."""
    checkout_report = file_state(repo_paths.report_file)
    reached = "the run-record reader was reached"

    def read_run_record(*_args: Any, **_kwargs: Any) -> Any:
        raise ValueError(reached)

    monkeypatch.setattr(qualify, "RepoPaths", SimpleNamespace(checkout=lambda: write_paths))
    monkeypatch.setattr(qualify, "run_python", _refuse_call("the production driver"))
    monkeypatch.setattr(qualify, "read_run_record", read_run_record)
    store = {
        "holds_report": write_paths.write_root,
        "is_report": write_paths.report_file,
        "apart": tmp_path / "store",
    }[placement]
    argv = ["--program", PROGRAM_07_02, "--references", str(tmp_path / "references")]
    if option == "--references":
        argv[-1] = str(store)
    else:
        argv += ["--external-evidence", str(store)]

    code, out, err = _cli([*argv, "--report", "--run-record", str(tmp_path / "rr.json")], capsys)

    assert code == 2
    assert out == []
    expected = reached if placement == "apart" else f"the report destination lies inside {option}"
    assert err == [f"python -m wpct qualify: error: {expected}"]
    assert not os.path.lexists(write_paths.report_file)
    assert file_state(repo_paths.report_file) == checkout_report


@pytest.mark.parametrize(
    ("case", "message"),
    [
        pytest.param(
            "references_hold_report",
            "the report destination lies inside --references",
            id="references_hold_report",
        ),
        pytest.param(
            "external_store_is_report",
            "the report destination lies inside --external-evidence",
            id="external_store_is_report",
        ),
        pytest.param(
            "no_run_record",
            "the report needs a validated run record (--run-record), and none was given",
            id="no_run_record",
        ),
        pytest.param(
            "unvalidated_run_record",
            "invalid run record: schema_version is not the integer 1",
            id="unvalidated_run_record",
        ),
        pytest.param(
            "subject_in_run_record",
            "invalid run record: a string holds a secret or a subject value",
            id="subject_in_run_record",
        ),
        pytest.param(
            "other_revision",
            "HEAD differs from the run record's tested revision",
            id="other_revision",
        ),
        pytest.param("no_tested_sha", _NO_TESTED_REVISION, id="no_tested_sha"),
    ],
)
def test_report_writer_refuses_unmet_preconditions_before_it_opens_anything(
    case: str,
    message: str,
    reference: ReferenceFixture,
    monkeypatch: pytest.MonkeyPatch,
    write_paths: RepoPaths,
    repo_paths: RepoPaths,
    result_07_02: ProgramResult,
    file_state: Callable[[str | Path], Any],
) -> None:
    """``write_qualification_report`` holds every caller, not only the command line, to the
    preconditions of ``--report``: a report file inside either store, a missing or unvalidated
    run record, one holding a subject value of the admitted store, or one whose tested revision is
    not ``HEAD`` is an ``OutputPathError`` naming the precondition, raised before the existing
    sections are rendered, a private copy is made or the destination is vetted or opened, so an
    earlier report and the write root's entries stay as they were (AAP 0.4.5, 0.6.4, 0.8.3)."""
    reference.install_seam(monkeypatch)
    checkout_report = file_state(repo_paths.report_file)
    path = reference.run_record("capture")
    data = json.loads(path.read_text(encoding="utf-8"))
    if case == "subject_in_run_record":
        data["gate"]["reason"] = f"synthetic run record naming {min(_subject_values(reference))}"
        path.write_text(json.dumps(data, indent=2, sort_keys=True) + "\n", encoding="utf-8")
    result = _run(reference, run_record=path)
    record: qualify.RunRecord | None = qualify.read_run_record(path)
    references, external = str(reference.references), str(reference.external)
    if case == "references_hold_report":
        references = str(write_paths.write_root)
    elif case == "external_store_is_report":
        external = str(write_paths.report_file)
    elif case == "no_run_record":
        record = None
    elif case == "unvalidated_run_record":
        record = qualify.RunRecord(MappingProxyType({**data, "schema_version": 2}))
    elif case in ("other_revision", "no_tested_sha"):
        tested = "0" * 40 if case == "other_revision" else None
        record = qualify.validate_run_record(
            json.loads(_record_with(data, ("closeout", "tested_sha"), tested))
        )
    write_paths.report_file.parent.mkdir(parents=True)
    write_paths.report_file.write_bytes(b"# An earlier report\n")
    kept, entries = file_state(write_paths.report_file), _entries(write_paths.write_root)
    for name in (
        "_existing_sections",
        "_private_copies",
        "vet_fixed_destination",
        "open_fixed_destination",
    ):
        monkeypatch.setattr(qualify, name, _refuse_call(f"qualify.{name}"))

    with pytest.raises(qualify.OutputPathError) as refused:
        qualify.write_qualification_report(
            result,
            record,
            (reference.python_tables, result_07_02),
            paths=write_paths,
            references=references,
            external_evidence=external,
        )

    assert refused.value.reason == message
    assert file_state(write_paths.report_file) == kept
    assert _entries(write_paths.write_root) == entries
    assert file_state(repo_paths.report_file) == checkout_report


@pytest.mark.parametrize("earlier_report", [False, True], ids=["no_earlier_report", "earlier"])
@pytest.mark.parametrize("ran_with", ["no_run_record", "clean_run_record"])
def test_report_writer_checks_the_run_record_it_writes_for_subject_values(
    ran_with: str,
    earlier_report: bool,
    reference: ReferenceFixture,
    monkeypatch: pytest.MonkeyPatch,
    write_paths: RepoPaths,
    repo_paths: RepoPaths,
    result_07_02: ProgramResult,
    file_state: Callable[[str | Path], Any],
) -> None:
    """The run record ``write_qualification_report`` writes from is checked itself against the
    subject values of the store the run admitted (``result.protected``), whatever record the run
    was given: after a run with no record or with a clean one, a schema-valid record naming a
    subject value is the ``OutputPathError`` the command line gives for it, raised before anything
    is rendered, copied, vetted or opened, so no report file is created and an earlier one keeps
    its bytes (AAP 0.4.5, 0.8.3)."""
    reference.install_seam(monkeypatch)
    checkout_report = file_state(repo_paths.report_file)
    clean = reference.run_record("capture")
    result = _run(reference, run_record=None if ran_with == "no_run_record" else clean)
    _assert_outcome(result, _EXACT, _PASS, row="13")
    assert result.run_record_problem is None
    subject = min(_subject_values(reference))
    data = json.loads(clean.read_text(encoding="utf-8"))
    data["gate"]["reason"] = f"synthetic run record naming {subject}"
    record = qualify.validate_run_record(data)
    write_paths.report_file.parent.mkdir(parents=True)
    if earlier_report:
        write_paths.report_file.write_bytes(b"# An earlier report\n")
        kept = file_state(write_paths.report_file)
    entries = _entries(write_paths.write_root)
    for name in (
        "_existing_sections",
        "_private_copies",
        "vet_fixed_destination",
        "open_fixed_destination",
    ):
        monkeypatch.setattr(qualify, name, _refuse_call(f"qualify.{name}"))

    with pytest.raises(qualify.OutputPathError) as refused:
        qualify.write_qualification_report(
            result,
            record,
            (reference.python_tables, result_07_02),
            paths=write_paths,
            references=str(reference.references),
            external_evidence=str(reference.external),
        )

    assert refused.value.reason == "invalid run record: a string holds a secret or a subject value"
    assert subject not in str(refused.value)
    if earlier_report:
        assert file_state(write_paths.report_file) == kept
    else:
        assert not os.path.lexists(write_paths.report_file)
    assert _entries(write_paths.write_root) == entries
    assert file_state(repo_paths.report_file) == checkout_report


def test_report_writer_writes_from_a_clean_run_record_the_run_was_not_given(
    reference: ReferenceFixture,
    monkeypatch: pytest.MonkeyPatch,
    write_paths: RepoPaths,
    repo_paths: RepoPaths,
    result_07_02: ProgramResult,
    file_state: Callable[[str | Path], Any],
) -> None:
    """A clean run record still stands behind a report when the run was given none: the writer's
    own check of it against the admitted store's subject values passes, and the report carries
    the verdict and no subject value (AAP 0.4.5, 0.8.3)."""
    reference.install_seam(monkeypatch)
    checkout_report = file_state(repo_paths.report_file)
    result = _run(reference)
    _assert_outcome(result, _EXACT, _PASS, row="13")

    report = qualify.write_qualification_report(
        result,
        qualify.read_run_record(reference.run_record("capture")),
        (reference.python_tables, result_07_02),
        paths=write_paths,
        references=str(reference.references),
        external_evidence=str(reference.external),
    )

    assert report == write_paths.report_file.resolve()
    assert f"- Verdict: **{_EXACT}**" in _section(write_paths.report_file)
    text = write_paths.report_file.read_text(encoding="utf-8")
    assert not [value for value in _subject_values(reference) if value in text]
    assert file_state(repo_paths.report_file) == checkout_report


# --- Output destinations in a sandbox checkout (AAP 0.4.3, 0.6.4) --------------------------------


def _sandbox_checkout(root: Path) -> RepoPaths:
    """A stand-in checkout at ``root`` that is its own write root, as ``RepoPaths.checkout`` gives
    for the real one, holding the directories a destination's parent needs: ``python/wpct``,
    ``python/wpct/outputs/sub`` and ``python/wpct/reports``. ``qualify`` runs against it in place of
    the checkout, so a destination rule that fails can never write into the real checkout."""
    paths = RepoPaths(repo_root=root, write_root=root)
    (paths.outputs_dir / "sub").mkdir(parents=True)
    paths.report_file.parent.mkdir()
    return paths


@pytest.mark.parametrize(
    ("destination", "message"),
    [
        pytest.param(
            "python/wpct/q.json",
            "the --json destination lies inside the checkout outside python/wpct/outputs/",
            id="checkout_outside_outputs",
        ),
        pytest.param(
            "python/wpct/reports/q.json",
            "the --json destination lies inside the checkout outside python/wpct/outputs/",
            id="checkout_reports_directory",
        ),
        pytest.param(
            "python/wpct/reports/equivalence_report.md",
            "the --json destination is the report file",
            id="report_file",
        ),
        pytest.param(
            "python/wpct/outputs/sub/../q.json",
            "cannot write --json: refusing to write python/wpct/outputs/sub/../q.json (resolves to "
            "python/wpct/outputs/q.json): the path steps through '..'",
            id="parent_step_into_outputs",
        ),
    ],
)
def test_json_destination_in_a_sandbox_checkout_is_refused_by_its_own_rule(
    destination: str,
    message: str,
    tmp_path: Path,
    monkeypatch: pytest.MonkeyPatch,
    capsys: pytest.CaptureFixture[str],
    repo_paths: RepoPaths,
    file_state: Callable[[str | Path], Any],
) -> None:
    """A fresh ``--json`` name in the checkout is refused by the rule that names it, never by the
    exclusive create: outside ``python/wpct/outputs/``, at the report file while no report exists,
    and through a ``..`` component although the path it spells lies in ``outputs/`` (AAP 0.4.3).
    Each refusal comes before the run: exit 2, one stderr line, nothing on stdout, and the
    sandbox checkout lists the same entries."""
    sandbox = _sandbox_checkout(tmp_path / "checkout")
    monkeypatch.setattr(qualify, "RepoPaths", SimpleNamespace(checkout=lambda: sandbox))
    monkeypatch.setattr(qualify, "run_python", _refuse_call("the production driver"))
    checkout_report = file_state(repo_paths.report_file)
    entries = _entries(sandbox.repo_root)
    target = sandbox.repo_root / destination
    assert not os.path.lexists(os.path.normpath(target))
    argv = ["--program", PROGRAM_07_02, "--references", str(tmp_path / "references")]

    code, out, err = _cli([*argv, "--json", str(target)], capsys)

    assert (code, out, err) == (_STOP, [], [f"python -m wpct qualify: error: {message}"])
    assert _entries(sandbox.repo_root) == entries
    assert file_state(repo_paths.report_file) == checkout_report


def test_json_destination_below_the_sandbox_outputs_is_created_exclusively(
    tmp_path: Path,
    monkeypatch: pytest.MonkeyPatch,
    capsys: pytest.CaptureFixture[str],
    repo_paths: RepoPaths,
    file_state: Callable[[str | Path], Any],
) -> None:
    """A fresh ``--json`` name below ``python/wpct/outputs/`` of the checkout is the one place in
    it that is accepted: the run goes on and the file is created there, a regular file holding the
    verdict with the permissions of a mode-0644 create under this process's umask. The same
    command again is refused before the run, because the name exists, and the file is kept as it
    was (AAP 0.4.3)."""
    probe = tmp_path / "mode_0644_probe"
    os.close(os.open(probe, os.O_WRONLY | os.O_CREAT | os.O_EXCL, 0o644))
    sandbox = _sandbox_checkout(tmp_path / "checkout")
    monkeypatch.setattr(qualify, "RepoPaths", SimpleNamespace(checkout=lambda: sandbox))
    checkout_report = file_state(repo_paths.report_file)
    target = sandbox.outputs_dir / "q.json"
    folder = _corrupted_references(tmp_path)
    argv = ["--program", PROGRAM_07_02, "--references", str(folder), "--json", str(target)]

    code, out, err = _cli(argv, capsys)

    assert code == _STOP, "\n".join(out + err)
    assert f"verdict: {_BLOCKED}" in out
    assert not [line for line in err if "error:" in line], err
    assert target.is_file() and not target.is_symlink()
    assert target.stat().st_mode & 0o7777 == probe.stat().st_mode & 0o7777
    payload = json.loads(target.read_text(encoding="ascii"))
    assert (payload["verdict"], payload["exit_code"]) == (_BLOCKED, _STOP)
    kept, entries = file_state(target), _entries(sandbox.repo_root)
    monkeypatch.setattr(qualify, "run_python", _refuse_call("the production driver"))

    code, out, err = _cli(argv, capsys)

    assert (code, out) == (_STOP, [])
    assert err == [
        (
            "python -m wpct qualify: error: cannot write --json: refusing to write "
            "python/wpct/outputs/q.json (resolves to python/wpct/outputs/q.json): the file exists "
            "and is never replaced"
        )
    ]
    assert file_state(target) == kept
    assert _entries(sandbox.repo_root) == entries
    assert file_state(repo_paths.report_file) == checkout_report


@pytest.mark.parametrize("run_record", ["present", "absent"])
def test_json_destination_at_the_run_record_is_refused_by_its_own_rule(
    run_record: str,
    reference: ReferenceFixture,
    tmp_path: Path,
    monkeypatch: pytest.MonkeyPatch,
    capsys: pytest.CaptureFixture[str],
    write_paths: RepoPaths,
    repo_paths: RepoPaths,
    file_state: Callable[[str | Path], Any],
) -> None:
    """``--json`` naming the ``--run-record`` file is refused by its own rule, whether that file
    exists or, for a run record the reader took from elsewhere, does not, so the exclusive create
    cannot stand in for it (AAP 0.4.3): exit 2, one stderr line, nothing on stdout, and nothing
    is created or changed."""
    present = reference.run_record("capture")
    if run_record == "present":
        target = present
    else:
        record = qualify.read_run_record(present)
        target = reference.run_dir / "absent_run_record.json"
        monkeypatch.setattr(qualify, "read_run_record", lambda *_args, **_kwargs: record)
    monkeypatch.setattr(qualify, "RepoPaths", SimpleNamespace(checkout=lambda: write_paths))
    monkeypatch.setattr(qualify, "run_python", _refuse_call("the production driver"))
    checkout_report = file_state(repo_paths.report_file)
    entries, kept = _entries(reference.run_dir), file_state(present)
    argv = ["--program", PROGRAM_07_02, "--references", str(tmp_path / "references")]

    code, out, err = _cli(
        [*argv, "--json", str(target), "--report", "--run-record", str(target)], capsys
    )

    assert (code, out, err) == (
        _STOP,
        [],
        ["python -m wpct qualify: error: the --json destination is the run record"],
    )
    assert _entries(reference.run_dir) == entries
    assert file_state(present) == kept
    assert not os.path.lexists(write_paths.report_file)
    assert file_state(repo_paths.report_file) == checkout_report


@pytest.mark.parametrize("option", ["--references", "--external-evidence"])
@pytest.mark.parametrize(
    "placement", ["report_directory", "linked_report_directory", "inside_report_directory"]
)
def test_report_destination_is_refused_where_a_store_holds_its_directory(
    option: str,
    placement: str,
    tmp_path: Path,
    monkeypatch: pytest.MonkeyPatch,
    capsys: pytest.CaptureFixture[str],
    write_paths: RepoPaths,
    repo_paths: RepoPaths,
    file_state: Callable[[str | Path], Any],
) -> None:
    """A store that is the report's directory, also when named through a link to it, holds the
    report destination, so report mode is refused before any work with the message naming the
    store's option: exit 2, one stderr line, nothing on stdout, and nothing is created in the
    write root or the store. A store inside the report's directory holds no report destination,
    so the command goes on to read the run record (AAP 0.6.4)."""
    checkout_report = file_state(repo_paths.report_file)
    reached = "the run-record reader was reached"

    def read_run_record(*_args: Any, **_kwargs: Any) -> Any:
        raise ValueError(reached)

    monkeypatch.setattr(qualify, "RepoPaths", SimpleNamespace(checkout=lambda: write_paths))
    monkeypatch.setattr(qualify, "run_python", _refuse_call("the production driver"))
    monkeypatch.setattr(qualify, "read_run_record", read_run_record)
    directory = write_paths.report_file.parent
    directory.mkdir(parents=True)
    store = {
        "report_directory": directory,
        "linked_report_directory": tmp_path / "linked_store",
        "inside_report_directory": directory / "store",
    }[placement]
    if placement == "linked_report_directory":
        store.symlink_to(directory, target_is_directory=True)
    elif placement == "inside_report_directory":
        store.mkdir()
    argv = ["--program", PROGRAM_07_02, "--references", str(tmp_path / "references")]
    if option == "--references":
        argv[-1] = str(store)
    else:
        argv += ["--external-evidence", str(store)]
    entries = _entries(write_paths.write_root)

    code, out, err = _cli([*argv, "--report", "--run-record", str(tmp_path / "rr.json")], capsys)

    refused = placement != "inside_report_directory"
    expected = f"the report destination lies inside {option}" if refused else reached
    assert (code, out, err) == (_STOP, [], [f"python -m wpct qualify: error: {expected}"])
    assert _entries(write_paths.write_root) == entries
    assert not os.path.lexists(write_paths.report_file)
    assert file_state(repo_paths.report_file) == checkout_report


# --- Private copies and errors no reason covers (AAP 0.4.3, 0.6.4, 0.8.3) -------------------------

_COPIES_INSIDE = (
    "the temporary directory for qualify's private copies lies inside the checkout, --references "
    "or --external-evidence"
)


def _entries(root: Path) -> list[str]:
    """Every entry below ``root`` as sorted relative paths, links not followed."""
    return sorted(
        os.path.relpath(os.path.join(directory, name), root)
        for directory, directories, files in os.walk(root)
        for name in (*directories, *files)
    )


def _errors(err: Sequence[str]) -> list[str]:
    """The stderr lines of ``qualify`` itself, without the production run's logged warnings."""
    return [line for line in err if not line.startswith("WARNING: ")]


def _no_probe() -> str:
    raise AssertionError("tempfile.gettempdir() probes a candidate directory by writing into it")


@pytest.mark.parametrize("placement", ["the_directory", "below_it", "through_a_link"])
def test_private_copies_are_never_placed_inside_a_protected_directory(
    placement: str, tmp_path: Path, monkeypatch: pytest.MonkeyPatch
) -> None:
    """A temporary directory that lies, links resolved, in a protected directory (the checkout or
    a reference store) is refused before anything is written there, without ``tempfile``'s write
    probe; one outside holds the copies, which ``close`` removes (AAP 0.6.4, 0.8.3)."""
    protected = tmp_path / "store"
    (protected / "below").mkdir(parents=True)
    outside = tmp_path / "outside"
    outside.mkdir()
    candidate = {"the_directory": protected, "below_it": protected / "below"}.get(placement)
    if candidate is None:
        candidate = tmp_path / "link"
        candidate.symlink_to(protected / "below", target_is_directory=True)
    monkeypatch.setattr(qualify.tempfile, "tempdir", None)
    monkeypatch.setattr(qualify.tempfile, "gettempdir", _no_probe)
    monkeypatch.setenv("TMPDIR", str(candidate))
    before = _entries(protected)

    with pytest.raises(qualify.OutputPathError, match=re.escape(_COPIES_INSIDE)):
        qualify._PrivateCopies((protected,))
    assert _entries(protected) == before

    monkeypatch.setenv("TMPDIR", str(outside))
    copies = qualify._PrivateCopies((protected,))
    copy = copies.write("external", "css_anadata.sas7bdat", b"private bytes")
    assert copies.root.parent == outside and copy.read_bytes() == b"private bytes"
    copies.close()
    copies.close()
    assert _entries(outside) == [] and _entries(protected) == before


def _without_memory_files(monkeypatch: pytest.MonkeyPatch) -> None:
    """Make ``sealed_memory_file`` see a platform without ``os.memfd_create``."""
    monkeypatch.delattr(qualify.os, "memfd_create")


#: Why ``sealed_memory_file`` refuses a platform without ``os.memfd_create``.
_NO_MEMORY_FILES = (
    "this platform has no memfd_create, so verified bytes cannot be parsed without a named file"
)


def test_a_sealed_memory_file_holds_exactly_its_bytes(
    tmp_path: Path, monkeypatch: pytest.MonkeyPatch
) -> None:
    """``sealed_memory_file`` yields a ``/proc/self/fd`` path that reads exactly the bytes given,
    sealed against every write, resize and further seal, and closes it when the context ends;
    nothing is written to the temporary directory (AAP 0.6.4, 0.8.3)."""
    scratch = tmp_path / "scratch"
    scratch.mkdir()
    monkeypatch.setattr(qualify.tempfile, "tempdir", str(scratch))
    data = b"verified \x00 bytes\n" * 4096
    seals = fcntl.F_SEAL_SEAL | fcntl.F_SEAL_SHRINK | fcntl.F_SEAL_GROW | fcntl.F_SEAL_WRITE

    with qualify.sealed_memory_file(data, "wpct-native.sas7bdat") as path:
        assert path.startswith("/proc/self/fd/")
        descriptor = int(path.rsplit("/", 1)[1])
        assert Path(path).read_bytes() == data
        assert fcntl.fcntl(descriptor, fcntl.F_GET_SEALS) & seals == seals
        with pytest.raises(PermissionError):
            os.write(descriptor, b"x")
        with pytest.raises(PermissionError):
            os.ftruncate(descriptor, 0)

    with pytest.raises(OSError):
        os.fstat(descriptor)
    assert _entries(scratch) == []


def test_without_memory_files_no_verified_bytes_stand_in_a_named_file(
    reference: ReferenceFixture,
    monkeypatch: pytest.MonkeyPatch,
    capsys: pytest.CaptureFixture[str],
    tmp_path: Path,
    repo_paths: RepoPaths,
) -> None:
    """Where the platform has no ``memfd_create``, ``sealed_memory_file`` has no named-file
    fallback: it refuses before anything is written, so the bridge refuses a listing and a run
    that must parse a native file ends with one stderr line and exit 2. The temporary directory
    stays empty and neither store changes, so verified evidence never stands in a named file
    (AAP 0.4.5, 0.6.4, 0.8.3)."""
    reference.install_seam(monkeypatch)
    texts = {
        role: reference.path(reference.row("final", role, "text")).read_bytes().decode("latin-1")
        for role in ("program_log", "program_listing")
    }
    scratch = tmp_path / "scratch"
    scratch.mkdir()
    monkeypatch.setattr(qualify.tempfile, "tempdir", str(scratch))
    monkeypatch.setenv("TMPDIR", str(scratch))
    before = (_entries(reference.references), _entries(reference.external))
    _without_memory_files(monkeypatch)

    with (
        pytest.raises(OSError, match=f"^{re.escape(_NO_MEMORY_FILES)}$"),
        qualify.sealed_memory_file(b"verified bytes", "wpct-native.sas7bdat"),
    ):
        raise AssertionError("no path is given without memory files")
    with pytest.raises(OSError, match=f"^{re.escape(_NO_MEMORY_FILES)}$"):
        qualify.compute_bridge(texts["program_log"], texts["program_listing"], paths=repo_paths)
    code, out, err = _cli(_reference_argv(reference), capsys)

    assert code == _STOP and out == [], "\n".join(out + err)
    assert _errors(err) == [
        f"python -m wpct qualify: error: qualification stopped: OSError: {_NO_MEMORY_FILES}"
    ], err
    assert "Traceback" not in "\n".join(err)
    assert _entries(scratch) == []
    assert (_entries(reference.references), _entries(reference.external)) == before


def test_native_and_bridge_reads_write_no_temporary_file(
    reference: ReferenceFixture,
    monkeypatch: pytest.MonkeyPatch,
    tmp_path: Path,
    repo_paths: RepoPaths,
) -> None:
    """Admission parses every native file, the subject-level ones included, and both bridge texts
    from sealed memory files: with ``$TMPDIR`` and ``tempfile.tempdir`` at an empty directory, a
    nominal run gives EXACT PASS, makes no temporary directory and leaves that directory empty,
    and each of the three parsers reads every file but the shipped ones through
    ``/proc/self/fd`` (AAP 0.6.4, 0.8.3)."""
    reference.install_seam(monkeypatch)
    scratch = tmp_path / "scratch"
    scratch.mkdir()
    monkeypatch.setattr(qualify.tempfile, "tempdir", str(scratch))
    monkeypatch.setenv("TMPDIR", str(scratch))
    made: list[object] = []
    real_mkdtemp = qualify.tempfile.mkdtemp

    def mkdtemp(*args: Any, **kwargs: Any) -> str:
        made.append(kwargs.get("dir"))
        return real_mkdtemp(*args, **kwargs)

    read: list[tuple[str, str]] = []

    def recorded(name: str, reader: Callable[..., Any]) -> Callable[..., Any]:
        def wrapper(path: str | os.PathLike[str], *args: Any, **kwargs: Any) -> Any:
            read.append((name, os.fspath(path)))
            return reader(path, *args, **kwargs)

        return wrapper

    monkeypatch.setattr(qualify.tempfile, "mkdtemp", mkdtemp)
    monkeypatch.setattr(qualify, "_read_native", recorded("native", qualify._read_native))
    for name in ("parse_log_checkpoints", "parse_glm_listing"):
        reader = getattr(qualify.sas_reference, name)
        monkeypatch.setattr(qualify.sas_reference, name, recorded(name, reader))

    result = _run(reference)

    _assert_outcome(result, _EXACT, _PASS, row="13")
    assert made == [] and _entries(scratch) == []
    unshipped = [
        (name, path)
        for name, path in read
        if not Path(path).is_relative_to(repo_paths.repo_root)
    ]
    assert {name for name, _path in unshipped} == {
        "native", "parse_log_checkpoints", "parse_glm_listing"
    }, read
    assert all(path.startswith("/proc/self/fd/") for _name, path in unshipped), unshipped


@pytest.mark.parametrize(
    ("data", "error"),
    [
        pytest.param(b"", "ReadstatError: Unable to read from file", id="empty"),
        pytest.param(
            b"not a SAS data set\n" * 64,
            "ReadstatError: Invalid file, or file has unsupported features",
            id="garbage",
        ),
        pytest.param(None, "PyreadstatError: File <path> does not exist!", id="missing"),
    ],
)
def test_the_native_reader_reports_bytes_that_do_not_parse_as_input_data(
    data: bytes | None, error: str, tmp_path: Path
) -> None:
    """The real ``_read_native`` turns pyreadstat's refusal of what it reads, bytes that are no
    SAS data set or no file at all, into ``InputDataError`` naming the reader's error and never
    the path, so callers report the file and never a tool failure (AAP 0.4.3, 0.6.3)."""
    with contextlib.ExitStack() as stack:
        if data is None:
            path = str(tmp_path / "absent.sas7bdat")
        else:
            path = stack.enter_context(qualify.sealed_memory_file(data, "wpct-native.sas7bdat"))
        with pytest.raises(qualify.InputDataError) as caught:
            qualify._read_native(path)
    assert str(caught.value) == f"the native file does not parse: {error}"
    assert path not in str(caught.value)


@pytest.mark.parametrize(
    "failure",
    [ImportError("No module named 'pyreadstat'"), RuntimeError("the reader broke")],
    ids=["import_error", "runtime_error"],
)
def test_a_native_reader_failure_is_a_tool_failure_never_an_unreadable_file(
    failure: Exception,
    reference: ReferenceFixture,
    monkeypatch: pytest.MonkeyPatch,
    capsys: pytest.CaptureFixture[str],
) -> None:
    """A native reader that fails otherwise than by ``InputDataError``, such as a pyreadstat that
    cannot be imported, is qualify's own failure, never an unreadable file: admission raises it,
    naming the file and the failure, instead of giving a reason, and the command ends with one
    stderr line and exit 2, never a traceback (AAP 0.6.4)."""

    def broken(path: str | os.PathLike[str]) -> qualify.NativeTable:
        raise failure

    monkeypatch.setattr(qualify, "_read_native", broken)
    stated = f"cannot be read: {type(failure).__name__}: {failure}"

    with pytest.raises(RuntimeError, match="^the committed native file ") as caught:
        qualify.admit_references(reference.references, external_evidence=reference.external)
    assert stated in str(caught.value) and caught.value.__cause__ is failure

    code, out, err = _cli(_reference_argv(reference), capsys)

    assert code == _STOP and out == [], "\n".join(out + err)
    errors = _errors(err)
    assert len(errors) == 1 and errors[0].startswith(
        "python -m wpct qualify: error: qualification stopped: RuntimeError: the committed native "
        "file "
    ), errors
    assert stated in errors[0] and "Traceback" not in "\n".join(err)


@pytest.mark.parametrize(
    ("store", "table"), [("committed", "css_stats"), ("external", "css_anadata")]
)
def test_a_native_reader_failure_names_the_file_by_its_binding_never_its_listed_name(
    store: str,
    table: str,
    reference: ReferenceFixture,
    monkeypatch: pytest.MonkeyPatch,
    capsys: pytest.CaptureFixture[str],
) -> None:
    """A native file whose listed name holds a subject value of the external store, read by a
    reader that cannot be imported, stops the run with one stderr line and exit 2 that names the
    file by the label of the index row binding it, never by that name: the name is unvalidated
    manifest or index text, met before the store's subject values are known. A committed file is
    first read while the committed files are counted, before the index is read, so its failure
    waits for the index; an external one is read once the index is (AAP 0.6.4, 0.8.3)."""
    subject = min(_subject_values(reference))
    row = reference.row("final", table, "sas7bdat")
    listed = row["path"]
    renamed = f"{subject}_{listed}"
    reference.path(row).rename(reference.path(row).with_name(renamed))
    if store == "committed":
        reference.file_meta[renamed] = reference.file_meta.pop(listed)
        for meta in reference.file_meta.values():
            if meta["native"] == listed:
                meta["native"] = renamed
    row["path"] = renamed
    reference.reseal()
    failing = _sha256(reference.path(row).read_bytes())
    failure = ImportError("No module named 'pyreadstat'")
    registry = reference.native_registry

    def read_native(path: str | os.PathLike[str]) -> qualify.NativeTable:
        digest = _sha256(Path(path).read_bytes())
        if digest == failing:
            raise failure
        entry = registry.get(digest)
        if entry is None:
            raise qualify.InputDataError("the synthetic seam holds no native frame for these bytes")
        return entry.table()

    monkeypatch.setattr(qualify, "_read_native", read_native)
    message = (
        f"the {store} native file (final {table} sas7bdat) cannot be read: ImportError: {failure}"
    )

    with pytest.raises(RuntimeError) as caught:
        qualify.admit_references(reference.references, external_evidence=reference.external)
    assert str(caught.value) == message and caught.value.__cause__ is failure

    code, out, err = _cli(_reference_argv(reference), capsys)

    assert code == _STOP and out == [], "\n".join(out + err)
    assert _errors(err) == [
        f"python -m wpct qualify: error: qualification stopped: RuntimeError: {message}"
    ], err
    assert not [line for line in err for value in _subject_values(reference) if value in line]


@pytest.mark.parametrize(
    ("area", "bound", "subjects_known", "listed", "cause", "stated"),
    [
        pytest.param(
            "golden", True, False, "{subject}_css_stats.sas7bdat", "No module named 'pyreadstat'",
            "the committed native file (final css_stats sas7bdat) cannot be read: ImportError: "
            "No module named 'pyreadstat'",
            id="bound",
        ),
        pytest.param(
            "golden", False, True, "css_stats.sas7bdat", "No module named 'pyreadstat'",
            "the committed native file css_stats.sas7bdat cannot be read: ImportError: No module "
            "named 'pyreadstat'",
            id="plain_path_once_subjects_are_known",
        ),
        pytest.param(
            "golden", False, False, "css_stats.sas7bdat", "No module named 'pyreadstat'",
            "a committed native file cannot be read: ImportError: No module named 'pyreadstat'",
            id="plain_path_before_subjects_are_known",
        ),
        pytest.param(
            "external",
            False,
            True,
            "{subject}_css_anadata.sas7bdat",
            "No module named 'pyreadstat'",
            "an external native file cannot be read: ImportError: No module named 'pyreadstat'",
            id="path_holding_a_subject_value",
        ),
        pytest.param(
            "external", False, True, "raw/../css_anadata.sas7bdat", "No module named 'pyreadstat'",
            "an external native file cannot be read: ImportError: No module named 'pyreadstat'",
            id="path_that_is_not_plain",
        ),
        pytest.param(
            "external", True, True, "css_anadata.sas7bdat", "the reader met {subject}",
            "the external native file (final css_anadata sas7bdat) cannot be read: ImportError",
            id="failure_text_holding_a_subject_value",
        ),
    ],
)
def test_a_native_reader_failure_names_its_file_only_by_trusted_text(
    area: str,
    bound: bool,
    subjects_known: bool,
    listed: str,
    cause: str,
    stated: str,
    reference: ReferenceFixture,
    repo_paths: RepoPaths,
) -> None:
    """A native reader's tool failure names its file by the label of the validated index row that
    binds it; else by its path, only once the store's subject values are known and when the path
    is plain and holds none of them; else as a committed or external native file. It keeps the
    failure's class, and its text unless that holds a protected value (AAP 0.6.4, 0.8.3)."""
    subject = min(_subject_values(reference))
    path = listed.format(subject=subject)
    admitter = qualify._Admitter(
        reference.references,
        reference.external,
        scope="full",
        evidence_path=None,
        run_record=None,
        paths=repo_paths,
    )
    admitter.protected = qualify.ProtectedValues.of((), _subject_values(reference))
    admitter.subjects_known = subjects_known
    if bound:
        table = "css_stats" if area == "golden" else "css_anadata"
        row = qualify._IndexRow(
            role=table,
            run="final",
            attempt_id="capture-01",
            table=table,
            format="sas7bdat",
            stratum="",
            path=path,
            bytes=1,
            sha256="0" * 64,
            raw_sha256="",
            rows=1,
            committed=area == "golden",
        )
        admitter.index_rows[row.identity] = row

    error = admitter._reader_failure_error(area, path, ImportError(cause.format(subject=subject)))

    assert type(error) is RuntimeError and str(error) == stated



#: Runs the ODA driver's ``_parse_native`` (the driver's path is argv[1]) in a fresh interpreter,
#: so the test process never imports the driver. ``parse`` holds, per case, what it gives for the
#: same bytes with the real reader (``garbage``) and with seams that raise ``InputDataError``,
#: ``ImportError`` or ``RuntimeError``. ``boundary`` runs ``main`` for a probe whose attempt
#: setup is stubbed and whose execution counts a native file's rows under the ``ImportError``
#: seam, so the driver's own exit boundary decides the code.
_PARSE_NATIVE_SCRIPT = r"""
import contextlib, importlib.util, io, json, sys
from types import SimpleNamespace

spec = importlib.util.spec_from_file_location("oda_driver", sys.argv[1])
driver = importlib.util.module_from_spec(spec)
sys.modules["oda_driver"] = driver
spec.loader.exec_module(driver)
qualify = driver.qualify
real = qualify._read_native
failures = {
    "refused": qualify.InputDataError("the native file does not parse"),
    "import_error": ImportError("No module named 'pyreadstat'"),
    "runtime_error": RuntimeError("the reader broke"),
}


def seam(case):
    def read_native(path):
        with open(path, "rb") as handle:
            if handle.read() != b"native bytes":
                raise AssertionError("the seam read other bytes than those hashed")
        raise failures[case]

    return read_native


parse = {}
for case in ("garbage", *failures):
    qualify._read_native = real if case == "garbage" else seam(case)
    try:
        value = driver._parse_native("css_anadata.sas7bdat", b"native bytes")
        parse[case] = {"outcome": "none" if value is None else "table"}
    except Exception as exc:
        parse[case] = {
            "outcome": "raised",
            "class": type(exc).__name__,
            "message": str(exc),
            "cause": type(exc.__cause__).__name__,
        }

qualify._read_native = seam("import_error")
record = {
    "status": "running", "reasons": [], "exit_code": None, "finished_utc": None,
    "role": "probe", "attempt_id": "probe-01", "conditions": [], "stage": None,
}
closed = SimpleNamespace(close=lambda: None)
run = SimpleNamespace(
    record=record, redactor=driver._Redactor("", "", "/home/synthetic"), write=lambda: None,
    control=None, baseline=None, attempt=closed, root=closed,
)
driver._start = lambda args, argv, repo: run
driver._create_layout = lambda attempt: None
driver._execute = lambda run: driver._table_rows("css_anadata.sas7bdat", b"native bytes")
out, err = io.StringIO(), io.StringIO()
with contextlib.redirect_stdout(out), contextlib.redirect_stderr(err):
    code = driver.main(["--mode", "probe", "--work-dir", sys.argv[2], "--attempt-id", "probe-01"])
boundary = {
    "code": code,
    "status": record["status"],
    "recorded": record["exit_code"],
    "stdout": out.getvalue().splitlines(),
    "stderr": err.getvalue().splitlines(),
}
print(json.dumps({"parse": parse, "boundary": boundary}))
"""
_DRIVER_IMPORT_FAILURE = (
    "RuntimeError: the native file css_anadata.sas7bdat cannot be read: ImportError: No module "
    "named 'pyreadstat'"
)


@pytest.fixture(scope="module")
def parsed_natives(repo_paths: RepoPaths, tmp_path_factory: pytest.TempPathFactory) -> Any:
    """Every case of ``_PARSE_NATIVE_SCRIPT``, run once in one fresh interpreter."""
    driver = repo_paths.project_dir / "reference" / "sas_capture" / "oda_driver.py"
    work_root = tmp_path_factory.mktemp("parse-native") / "work"
    completed = subprocess.run(
        [sys.executable, "-c", _PARSE_NATIVE_SCRIPT, str(driver), str(work_root)],
        cwd=repo_paths.project_dir,
        env={**_subprocess_env(), "PYTHONDONTWRITEBYTECODE": "1"},
        stdin=subprocess.DEVNULL,
        capture_output=True,
        text=True,
        timeout=_SUBPROCESS_TIMEOUT,
        check=False,
    )
    assert completed.returncode == 0, completed.stderr
    return json.loads(completed.stdout)


@pytest.mark.parametrize(
    ("case", "expected"),
    [
        pytest.param("garbage", {"outcome": "none"}, id="garbage"),
        pytest.param("refused", {"outcome": "none"}, id="refused"),
        pytest.param(
            "import_error",
            {
                "outcome": "raised",
                "class": "RuntimeError",
                "message": _DRIVER_IMPORT_FAILURE.removeprefix("RuntimeError: "),
                "cause": "ImportError",
            },
            id="import_error",
        ),
        pytest.param(
            "runtime_error",
            {
                "outcome": "raised",
                "class": "RuntimeError",
                "message": (
                    "the native file css_anadata.sas7bdat cannot be read: RuntimeError: the "
                    "reader broke"
                ),
                "cause": "RuntimeError",
            },
            id="runtime_error",
        ),
    ],
)
def test_oda_driver_parse_native_refuses_only_bytes_that_do_not_parse(
    case: str, expected: dict[str, str], parsed_natives: Any
) -> None:
    """The driver's ``_parse_native`` gives ``None``, a capture condition, only for bytes the
    reader refuses with ``InputDataError``, the real reader's garbage included; every other
    reader failure is raised as a tool failure naming the file and its class (AAP 0.5.5)."""
    assert parsed_natives["parse"][case] == expected


def test_oda_driver_native_reader_failure_exits_2_never_1(parsed_natives: Any) -> None:
    """A native reader failure while an attempt is decided is the driver's own failure: the
    attempt is refused with exit 2, never rejected with exit 1, and stderr holds one redacted line
    naming the file and the failure (AAP 0.5.5)."""
    boundary = parsed_natives["boundary"]
    assert (boundary["code"], boundary["recorded"], boundary["status"]) == (2, 2, "refused")
    assert boundary["stdout"] == [f"{PROGRAM_07_02} probe attempt probe-01: refused (exit 2)"]
    assert boundary["stderr"] == [f"oda_driver: error: {_DRIVER_IMPORT_FAILURE}"]


@pytest.mark.parametrize("writer", ["private_copy", "exclusive_create"])
def test_a_new_files_descriptor_is_closed_when_it_cannot_be_wrapped(
    writer: str, tmp_path: Path, monkeypatch: pytest.MonkeyPatch
) -> None:
    """When ``os.fdopen`` cannot take the raw descriptor of a file just created, the writer closes
    the descriptor before the error propagates, so none leaks (AAP 0.4.3, 0.8.3)."""
    taken: list[int] = []

    def refuse(descriptor: int, *args: Any, **kwargs: Any) -> Any:
        taken.append(descriptor)
        raise MemoryError("no file object")

    monkeypatch.setattr(qualify.tempfile, "tempdir", str(tmp_path))
    copies = qualify._PrivateCopies((tmp_path / "store",))
    with monkeypatch.context() as patch:
        patch.setattr(qualify.os, "fdopen", refuse)
        with pytest.raises(MemoryError):
            if writer == "private_copy":
                copies.write("external", "css_anadata.sas7bdat", b"private bytes")
            else:
                qualify.create_exclusive(tmp_path / "q.json", b"{}\n")
    copies.close()
    assert len(taken) == 1
    with pytest.raises(OSError):
        os.fstat(taken[0])


def test_a_failed_removal_of_the_private_copies_names_the_directory(
    tmp_path: Path, monkeypatch: pytest.MonkeyPatch
) -> None:
    """Private copies of the hash-verified loader CSVs, the only copies qualify makes, that cannot
    be removed when their context ends raise ``OSError`` naming the directory to remove, never a
    copy's contents (AAP 0.4.5, 0.8.3)."""
    scratch = tmp_path / "scratch"
    scratch.mkdir()
    monkeypatch.setattr(qualify.tempfile, "tempdir", str(scratch))
    real_rmtree = shutil.rmtree

    def refuse(path: str | os.PathLike[str], *args: Any, **kwargs: Any) -> None:
        raise PermissionError(13, "Permission denied", os.fspath(path))

    with monkeypatch.context() as patch:
        patch.setattr(qualify.shutil, "rmtree", refuse)
        with (
            pytest.raises(OSError) as caught,
            qualify._private_copies((tmp_path / "store",)) as copies,
        ):
            copies.write("loader", f"{PROGRAM_07_02}_css_stats.csv", b"private loader bytes")
    left = sorted(scratch.iterdir())
    for directory in left:
        real_rmtree(directory)

    assert len(left) == 1, left
    assert str(caught.value) == (
        f"the private copies in {left[0]} cannot be removed (Permission denied); remove that "
        "directory"
    )


@pytest.mark.parametrize("memory_files", ["sealed", "unavailable"])
@pytest.mark.parametrize("folder", ["admitted", "absent"])
def test_no_usable_temporary_directory_stops_only_a_run_that_needs_copies(
    folder: str,
    memory_files: str,
    reference: ReferenceFixture,
    monkeypatch: pytest.MonkeyPatch,
    capsys: pytest.CaptureFixture[str],
    tmp_path: Path,
) -> None:
    """Native files and the bridge texts are parsed from sealed memory files and never copied, so
    a run without ``--json`` or ``--report`` asks for no temporary directory: an admitted folder
    keeps its EXACT PASS when none can be made. Where the platform has no sealed memory files, a
    folder refused before any native file is read keeps its verdict, and a run that must parse
    one stops with one redacted stderr line and exit 2, never a traceback, still asking for no
    temporary directory (AAP 0.6.4, 0.8.3)."""
    reference.install_seam(monkeypatch)
    if memory_files == "unavailable":
        _without_memory_files(monkeypatch)
    asked: list[object] = []

    def full(*args: Any, **kwargs: Any) -> str:
        asked.append(kwargs.get("dir"))
        raise OSError(28, "No space left on device")

    monkeypatch.setattr(qualify.tempfile, "mkdtemp", full)
    if folder == "admitted":
        argv = _reference_argv(reference)
    else:
        argv = ["--program", PROGRAM_07_02, "--references", str(tmp_path / "absent")]

    code, out, err = _cli(argv, capsys)

    assert "Traceback" not in "\n".join(err) and asked == []
    if folder == "absent":
        assert code == 2, "\n".join(out + err)
        assert "verdict: BLOCKED" in out and _errors(err) == []
    elif memory_files == "sealed":
        assert code == 0, "\n".join(out + err)
        assert f"verdict: {_EXACT} [SAS {_SYSVLONG}; SAS/STAT {_SAS_STAT}]" in out
        assert _errors(err) == []
    else:
        assert code == 2 and out == [], "\n".join(out + err)
        assert _errors(err) == [
            f"python -m wpct qualify: error: qualification stopped: OSError: {_NO_MEMORY_FILES}"
        ]


@pytest.mark.parametrize("memory_files", ["sealed", "unavailable"])
@pytest.mark.parametrize("store", ["references", "external_evidence", "checkout"])
def test_a_temporary_directory_inside_a_store_is_refused_before_any_copy(
    store: str,
    memory_files: str,
    reference: ReferenceFixture,
    monkeypatch: pytest.MonkeyPatch,
    capsys: pytest.CaptureFixture[str],
    repo_paths: RepoPaths,
) -> None:
    """``$TMPDIR`` inside ``--references``, ``--external-evidence`` or the checkout never holds a
    copy, so neither store changes (AAP 0.6.4, 0.8.3). Native files and the bridge texts are
    parsed from sealed memory files, so the run never uses it and gives EXACT PASS. Where the
    platform has no sealed memory files, the run stops with one stderr line and exit 2 at the
    first native file, before anything is written anywhere."""
    reference.install_seam(monkeypatch)
    if memory_files == "unavailable":
        _without_memory_files(monkeypatch)
    temporary = {
        "references": reference.references,
        "external_evidence": reference.external,
        "checkout": repo_paths.project_dir,
    }[store]
    monkeypatch.setattr(qualify.tempfile, "tempdir", None)
    monkeypatch.setenv("TMPDIR", str(temporary))
    before = (_entries(reference.references), _entries(reference.external))

    code, out, err = _cli(_reference_argv(reference), capsys)

    errors = _errors(err)
    if memory_files == "sealed":
        assert code == 0 and errors == [], "\n".join(out + err)
        assert f"verdict: {_EXACT} [SAS {_SYSVLONG}; SAS/STAT {_SAS_STAT}]" in out
    else:
        assert code == 2 and out == [], "\n".join(out + err)
        assert errors == [
            f"python -m wpct qualify: error: qualification stopped: OSError: {_NO_MEMORY_FILES}"
        ], errors
    assert (_entries(reference.references), _entries(reference.external)) == before


@pytest.mark.parametrize("route", ["json", "report"])
@pytest.mark.parametrize("store", ["references", "external_evidence"])
def test_loader_csv_copies_are_never_placed_inside_a_store(
    route: str,
    store: str,
    reference: ReferenceFixture,
    monkeypatch: pytest.MonkeyPatch,
    capsys: pytest.CaptureFixture[str],
    tmp_path: Path,
    write_paths: RepoPaths,
    result_07_02: ProgramResult,
) -> None:
    """The private copies of the admitted loader CSVs, for the ``--json`` tolerance result and the
    report's existing sections, are refused in a temporary directory inside either store, as
    admission's copies are, even when ``$TMPDIR`` moves there after admission (AAP 0.4.5, 0.8.3)."""
    reference.install_seam(monkeypatch)
    temporary = {"references": reference.references, "external_evidence": reference.external}[store]
    before = (_entries(reference.references), _entries(reference.external))

    def into_the_store() -> None:
        monkeypatch.setattr(qualify.tempfile, "tempdir", None)
        monkeypatch.setenv("TMPDIR", str(temporary))

    if route == "json":
        admit = qualify.run_qualification

        def admitted_then_moved(*args: Any, **kwargs: Any) -> qualify.QualificationResult:
            result = admit(*args, **kwargs)
            into_the_store()
            return result

        monkeypatch.setattr(qualify, "run_qualification", admitted_then_moved)
        target = tmp_path / "q.json"
        code, out, err = _cli([*_reference_argv(reference), "--json", str(target)], capsys)
        assert code == 2 and out == [], "\n".join(out + err)
        errors = _errors(err)
        assert len(errors) == 1 and errors[0].startswith(
            "python -m wpct qualify: error: qualification stopped: OutputPathError:"
        ), errors
        assert _COPIES_INSIDE in errors[0] and not os.path.lexists(target)
    else:
        path = reference.run_record("capture")
        result = _run(reference, run_record=path)
        assert result.loader_csvs and not os.path.lexists(write_paths.report_file)
        into_the_store()
        with pytest.raises(qualify.OutputPathError, match=re.escape(_COPIES_INSIDE)):
            qualify.write_qualification_report(
                result,
                qualify.read_run_record(path),
                (reference.python_tables, result_07_02),
                paths=write_paths,
                references=str(reference.references),
                external_evidence=str(reference.external),
            )
        assert not os.path.lexists(write_paths.report_file)
    assert (_entries(reference.references), _entries(reference.external)) == before


def test_bridge_reads_never_raise_an_uncontrolled_error(
    reference: ReferenceFixture,
    reference_template: ReferenceFixture,
    monkeypatch: pytest.MonkeyPatch,
    capsys: pytest.CaptureFixture[str],
    repo_paths: RepoPaths,
    tmp_path: Path,
) -> None:
    """A bridge text outside Latin-1 is a bridge problem, and a capture log that cannot be read
    back from its sealed memory file is qualify's own I/O failure: one stderr line and exit 2
    (AAP 0.6.4, 0.6.6)."""
    row = reference_template.row("final", "program_listing", "text")
    listing = reference_template.path(row).read_bytes().decode("latin-1")
    log_row = reference_template.row("final", "program_log", "text")
    log = reference_template.path(log_row).read_bytes().decode("latin-1")
    assert qualify.compute_bridge(f"{log}\u0100\n", listing, paths=repo_paths) == (
        None,
        ("the program log or listing holds a character outside Latin-1",),
    )

    reference.install_seam(monkeypatch)
    parse = qualify.sas_reference.parse_log_checkpoints

    def unreadable(path: str | os.PathLike[str], *args: Any, **kwargs: Any) -> Any:
        # The shipped 2016 log of the self-check is read as it is; the capture's log is gone.
        if not Path(path).is_relative_to(repo_paths.repo_root):
            path = tmp_path / "gone" / "program.log"
        return parse(path, *args, **kwargs)

    monkeypatch.setattr(qualify.sas_reference, "parse_log_checkpoints", unreadable)
    code, out, err = _cli(_reference_argv(reference), capsys)

    assert code == 2 and out == [], "\n".join(out + err)
    errors = _errors(err)
    assert len(errors) == 1 and errors[0].startswith(
        "python -m wpct qualify: error: qualification stopped: InputDataError: reference log not "
        "found:"
    ), errors


def test_a_tolerance_comparison_that_raises_leaves_only_the_tolerance_result_unavailable(
    reference: ReferenceFixture,
    monkeypatch: pytest.MonkeyPatch,
    capsys: pytest.CaptureFixture[str],
    tmp_path: Path,
) -> None:
    """The tolerance result never changes the verdict: a comparison that raises on what it reads
    leaves it null in ``--json`` and the verdict and exit as computed (AAP 0.4.5)."""
    reference.install_seam(monkeypatch)

    def broken(*args: Any, **kwargs: Any) -> Any:
        raise ValueError("the exports cannot be compared")

    monkeypatch.setattr(qualify.compare, "compare_program", broken)
    target = tmp_path / "q.json"

    code, out, err = _cli([*_reference_argv(reference), "--json", str(target)], capsys)

    assert code == 0, "\n".join(out + err)
    assert "verdict: EXACT PASS" in "\n".join(out) and _errors(err) == []
    assert json.loads(target.read_text(encoding="ascii"))["tolerance_result"] is None


@pytest.mark.parametrize(
    ("option", "row"),
    [
        pytest.param("--references", "1", id="references"),
        pytest.param("--external-evidence", "5", id="external_evidence"),
    ],
)
def test_a_store_path_that_loops_gives_its_verdict_not_a_traceback(
    option: str,
    row: str,
    reference: ReferenceFixture,
    monkeypatch: pytest.MonkeyPatch,
    capsys: pytest.CaptureFixture[str],
    tmp_path: Path,
) -> None:
    """A ``--references`` or ``--external-evidence`` path that is a symlink loop, checked against
    ``--json``, is refused by admission with its row's reason, BLOCKED and exit 2; the JSON is
    written and no traceback reaches stderr (AAP 0.4.3, 0.6.4)."""
    reference.install_seam(monkeypatch)
    loop = tmp_path / "loop"
    loop.symlink_to(loop)
    argv = _reference_argv(reference)
    argv[argv.index(option) + 1] = str(loop)
    target = tmp_path / "q.json"

    code, out, err = _cli([*argv, "--json", str(target)], capsys)

    assert code == 2, "\n".join(out + err)
    assert out[1].startswith("verdict: BLOCKED") and _errors(err) == [], "\n".join(out + err)
    assert json.loads(target.read_text(encoding="ascii"))["row"] == row


def test_a_run_record_path_that_loops_is_a_run_record_error(tmp_path: Path) -> None:
    """A run-record path that is a symlink loop is refused as unreadable, a ``ValueError`` that
    ``--report`` turns into one stderr line and exit 2, never a ``RuntimeError`` (AAP 0.8.3)."""
    loop = tmp_path / "loop"
    loop.symlink_to(loop)

    with pytest.raises(ValueError, match="^the run record cannot be read: RuntimeError$"):
        qualify.read_run_record(loop)


@pytest.mark.parametrize(
    ("make", "name"),
    [
        pytest.param(lambda text: OSError(5, text), "OSError", id="io"),
        pytest.param(ValueError, "ValueError", id="parser"),
        pytest.param(OverflowError, "OverflowError", id="number"),
        pytest.param(RuntimeError, "RuntimeError", id="path"),
        pytest.param(qualify.InputDataError, "InputDataError", id="input"),
        pytest.param(
            lambda text: qualify.OutputPathError("/w/q.json", "/w/q.json", text),
            "OutputPathError",
            id="destination",
        ),
    ],
)
def test_an_error_no_step_translates_is_one_redacted_stderr_line(
    make: Callable[[str], Exception],
    name: str,
    reference: ReferenceFixture,
    monkeypatch: pytest.MonkeyPatch,
    capsys: pytest.CaptureFixture[str],
) -> None:
    """An I/O, path or parser error that escapes every step ends ``qualify`` with exactly one
    stderr line, the local home redacted, and exit 2 (AAP 0.6.4)."""
    reference.install_seam(monkeypatch)
    home = os.path.expanduser("~")
    error = make(f"a step failed in {home}/wpct-work")

    def escape(*args: Any, **kwargs: Any) -> Any:
        raise error

    monkeypatch.setattr(qualify, "run_qualification", escape)

    code, out, err = _cli(_reference_argv(reference), capsys)

    assert code == 2 and out == [], "\n".join(out + err)
    errors = _errors(err)
    assert len(errors) == 1 and errors[0].startswith(
        f"python -m wpct qualify: error: qualification stopped: {name}:"
    ), errors
    assert "a step failed in <HOME>/wpct-work" in errors[0] and f"{home}/" not in errors[0]


# --- The SAS boundary (AAP 0.4.2, 0.6.4) ---------------------------------------------------------


@pytest.mark.parametrize(
    ("module", "absent"),
    [
        pytest.param(
            "wpct.programs.wpct_f_07_02",
            ("wpct.qualify", "wpct.sas_reference", "wpct.compare", "saspy"),
            id="production_entry_point",
        ),
        pytest.param("wpct.qualify", ("saspy", "oda_driver"), id="checker"),
    ],
)
def test_sas_boundary_in_a_fresh_interpreter(
    module: str, absent: tuple[str, ...], repo_paths: RepoPaths
) -> None:
    """Importing the production entry point loads neither the checker, the reference readers nor
    saspy; importing the checker loads neither saspy nor the ODA driver."""
    code = (
        "import importlib, json, sys; importlib.import_module(sys.argv[1]); "
        "print(json.dumps(sorted(sys.modules)))"
    )
    completed = subprocess.run(
        [sys.executable, "-c", code, module],
        cwd=repo_paths.project_dir,
        env={**_subprocess_env(), "PYTHONDONTWRITEBYTECODE": "1"},
        stdin=subprocess.DEVNULL,
        capture_output=True,
        text=True,
        timeout=_SUBPROCESS_TIMEOUT,
        check=True,
    )
    loaded = json.loads(completed.stdout)

    for name in absent:
        if "." in name:
            hits = [entry for entry in loaded if entry == name or entry.startswith(f"{name}.")]
        else:
            hits = [entry for entry in loaded if name in entry.split(".")]
        assert hits == [], f"importing {module} loads {hits}"


def test_oda_driver_reaches_qualify_only_through_its_declared_api(repo_paths: RepoPaths) -> None:
    """The ODA driver, read as text and never imported, names no qualify attribute outside
    ``qualify.__all__`` but the native seam ``_read_native``, the one seam tests replace, which the
    driver therefore looks up at each call (AAP 0.4.3, 0.6.3, 0.8.4). Code and docstrings alike,
    every check, parser, git helper and value it shares with qualify is a declared one, reached
    as ``qualify.<name>`` after ``from wpct import qualify``."""
    driver = repo_paths.project_dir / "reference" / "sas_capture" / "oda_driver.py"
    source = driver.read_text(encoding="utf-8")
    used = set(re.findall(r"\bqualify\.([A-Za-z_][A-Za-z0-9_]*)", source))

    bypasses = r"from wpct\.qualify import|import wpct\.qualify|getattr\(\s*qualify\b"
    assert re.findall(bypasses, source) == []
    assert sorted(name for name in used if name.startswith("_")) == ["_read_native"]
    assert sorted(
        name for name in used if not name.startswith("_") and name not in qualify.__all__
    ) == []


# --- The ODA driver's worker teardown (AAP 0.5.5) ------------------------------------------------

#: Runs the ODA driver's ``_WorkerTree`` (the driver's path is argv[1]) in a fresh interpreter, so
#: the test process never imports the driver, against a stand-in clock and a stand-in tree of one
#: member: nothing real is signalled, reaped or waited for. Each case of argv[2] names the signal
#: that ends the member (null: no signal ends it and no wait reaps it), the tree methods called in
#: turn, and the stand-in second from which a /proc read first fails, cutting a stop short as an
#: exception does in supervision (null: never). Per case it prints every signal sent with its
#: second, what each call returned (the survivors' pids, null, or "raised") and the second the
#: last call ended.
_TEARDOWN_SCRIPT = r"""
import importlib.util, json, signal, sys

spec = importlib.util.spec_from_file_location("oda_driver", sys.argv[1])
driver = importlib.util.module_from_spec(spec)
sys.modules["oda_driver"] = driver
spec.loader.exec_module(driver)


class Clock:
    now = 0.0

    @classmethod
    def monotonic(cls):
        return cls.now

    @classmethod
    def sleep(cls, seconds):
        if seconds <= 0:
            raise AssertionError(f"slept {seconds} s")
        cls.now += seconds


driver.time = Clock
outcomes = {}
for name, (ends, steps, fails_at) in json.loads(sys.argv[2]).items():
    Clock.now = 0.0
    tree = driver._WorkerTree()
    member = driver._Process(pid=4242, ppid=tree.owner, pgrp=4242, start=1)
    state = {"gone": False, "failed": fails_at is None}
    sent = []

    def members():
        if not state["failed"] and Clock.now >= fails_at:
            state["failed"] = True
            raise OSError("the process table /proc cannot be read")
        return [] if state["gone"] else [member]

    def send(sig):
        sent.append([signal.Signals(sig).name, round(Clock.now, 6)])
        if ends is not None and sig in (signal.Signals[ends], signal.SIGKILL):
            state["gone"] = True

    tree.members, tree.signal, tree.reap = members, send, lambda: None
    tree.process = object()
    results = []
    for step in steps:
        try:
            result = getattr(tree, step)()
        except OSError:
            result = "raised"
        results.append([found.pid for found in result] if isinstance(result, list) else result)
    outcomes[name] = {"sent": sent, "results": results, "ended": round(Clock.now, 6)}
print(json.dumps(outcomes))
"""
#: The stand-in teardowns: what ends the one member, the calls in the order supervision makes
#: them (``stop`` after an expired deadline or an interruption, ``sweep`` after the worker's own
#: exit, ``stop`` again when an exception cut the first short, ``close`` last), and when a /proc
#: read first fails.
_TEARDOWN_CASES = MappingProxyType(
    {
        "deadline_unreapable": (None, ("stop", "close"), None),
        "deadline_sigterm_ignored": ("SIGKILL", ("stop", "close"), None),
        "deadline_cooperative": ("SIGTERM", ("stop", "close"), None),
        "stop_cut_short": (None, ("stop", "stop", "close"), 10),
        "exit_unreapable": (None, ("sweep", "close"), None),
        "exit_cooperative": ("SIGKILL", ("sweep", "close"), None),
        "close_alone": (None, ("close",), None),
    }
)


@pytest.fixture(scope="module")
def worker_teardowns(repo_paths: RepoPaths) -> dict[str, Any]:
    """Every stand-in teardown of ``_TEARDOWN_CASES``, run once in one fresh interpreter."""
    driver = repo_paths.project_dir / "reference" / "sas_capture" / "oda_driver.py"
    completed = subprocess.run(
        [sys.executable, "-c", _TEARDOWN_SCRIPT, str(driver), json.dumps(dict(_TEARDOWN_CASES))],
        cwd=repo_paths.project_dir,
        env={**_subprocess_env(), "PYTHONDONTWRITEBYTECODE": "1"},
        stdin=subprocess.DEVNULL,
        capture_output=True,
        text=True,
        timeout=_SUBPROCESS_TIMEOUT,
        check=False,
    )
    assert completed.returncode == 0, completed.stderr
    return json.loads(completed.stdout)


@pytest.mark.parametrize(
    ("case", "sent", "results", "ended"),
    [
        pytest.param(
            "deadline_unreapable",
            [["SIGTERM", 0], ["SIGKILL", 30], ["SIGKILL", 60]],
            [[4242], None],
            60,
            id="deadline_unreapable",
        ),
        pytest.param(
            "deadline_sigterm_ignored",
            [["SIGTERM", 0], ["SIGKILL", 30]],
            [[], None],
            30,
            id="deadline_sigterm_ignored",
        ),
        pytest.param(
            "deadline_cooperative", [["SIGTERM", 0]], [[], None], 0, id="deadline_cooperative"
        ),
        pytest.param(
            "stop_cut_short",
            [["SIGTERM", 0], ["SIGKILL", 30], ["SIGKILL", 60]],
            ["raised", [4242], None],
            60,
            id="stop_cut_short",
        ),
        pytest.param(
            "exit_unreapable",
            [["SIGKILL", 0], ["SIGKILL", 60]],
            [[4242], None],
            60,
            id="exit_unreapable",
        ),
        pytest.param("exit_cooperative", [["SIGKILL", 0]], [[], None], 0, id="exit_cooperative"),
        pytest.param("close_alone", [["SIGKILL", 0]], [None], 30, id="close_alone"),
    ],
)
def test_oda_driver_worker_teardown_keeps_one_deadline(
    case: str,
    sent: list[list[Any]],
    results: list[Any],
    ended: float,
    worker_teardowns: dict[str, Any],
) -> None:
    """The stop, the sweep and the close of the worker's tree share one teardown deadline (AAP
    0.5.5): after an expired deadline, SIGTERM, SIGKILL 30 s later and nothing waited past 60 s
    after the SIGTERM; after the worker's own exit, SIGKILL and at most the 60 s teardown deadline.
    A close waits only for what is left of it (alone, it reaps for at most 30 s after its
    SIGKILL), a stop resumed after an exception keeps it, a cooperative tree ends at once, and the
    members left at the deadline are the survivors."""
    assert worker_teardowns[case] == {"sent": sent, "results": results, "ended": ended}


# --- Redaction of stdout, stderr, logging and report text (AAP 0.4.5, 0.5.8, 0.6.4) -------------

#: Synthetic stand-ins for the ``SODA_USER`` and ``SODA_PASSWORD`` values and the local home, set
#: in the test's own environment only.
_SYNTHETIC_USER = "synthetic-user-q14"
_SYNTHETIC_PASSWORD = "synthetic-pass-q14"
_SYNTHETIC_HOME = "/home/synthetic"
_WITHHELD_TEXT = "(text not shown: it holds a secret or a subject value)"
_SCANNED_TEXT = "(text not shown: its log fails the subject scan)"
_SUBJECT_SCAN = "the committed file fails the subject scan its index row records as passed"


def _synthetic_identity(monkeypatch: pytest.MonkeyPatch) -> None:
    monkeypatch.setenv("SODA_USER", _SYNTHETIC_USER)
    monkeypatch.setenv("SODA_PASSWORD", _SYNTHETIC_PASSWORD)
    monkeypatch.setenv("HOME", _SYNTHETIC_HOME)


@pytest.mark.parametrize(
    ("text", "values", "expected"),
    [
        pytest.param(
            "/srv/afile/root1 and /tmp/root/y",
            {"home": "/root"},
            "/srv/afile/root1 and /tmp/root/y",
            id="home_inside_other_segments",
        ),
        pytest.param(
            "'/root' /root/x /root. /root.bak ./root",
            {"home": "/root"},
            "'<HOME>' <HOME>/x <HOME>. /root.bak ./root",
            id="home_at_path_boundaries",
        ),
        pytest.param(
            "/root/oda-c1/a1 /root/oda-c10 /root/x",
            {"home": "/root", "work_root": "/root/oda-c1"},
            "<WORK_ROOT>/a1 <HOME>/oda-c10 <HOME>/x",
            id="work_root_below_home",
        ),
        pytest.param(
            "/home/u1/x /home/u10", {"oda_home": "/home/u1"}, "<ODA_HOME>/x /home/u10", id="oda_home"
        ),
        pytest.param(
            "user ab12, ab12-01, wpct_ab12, xab12, ab123",
            {"user": "ab12"},
            "user <SODA_USER>, <SODA_USER>-01, wpct_<SODA_USER>, xab12, ab123",
            id="user_as_a_token",
        ),
        pytest.param("/tmp/x", {"home": "/"}, "/tmp/x", id="root_directory_skipped"),
    ],
)
def test_redaction_replaces_a_value_only_where_it_stands_whole(
    text: str, values: dict[str, str], expected: str
) -> None:
    """The rule of AAP 0.5.8 replaces the three directories at path boundaries and the user value
    at word boundaries, longest first in one pass, so ``/root1`` stays ``/root1``; the result still
    passes consistent substitution against the raw text."""
    redacted = qualify.redact(text, **{"user": None, **values})

    assert redacted == expected
    assert qualify.consistent_substitution(redacted, text)


@pytest.mark.parametrize(
    ("root", "sibling"),
    [
        pytest.param("/srv/wpct-checkout-a", "/srv/wpct-checkout-a1/x", id="outside_home"),
        pytest.param(
            f"{_SYNTHETIC_HOME}/worktrees/wpct-checkout-b",
            "<HOME>/worktrees/wpct-checkout-b1/x",
            id="below_home",
        ),
    ],
)
def test_a_message_names_checkout_paths_relative_to_the_checkout(
    root: str, sibling: str, monkeypatch: pytest.MonkeyPatch
) -> None:
    """A carried message prints a path below the checkout relative to it and the checkout itself
    as ``.``, so every checkout of a revision renders the same text (AAP 0.4.5); the password, the
    user and the home take their tokens (AAP 0.5.8)."""
    _synthetic_identity(monkeypatch)
    paths = RepoPaths(repo_root=Path(root), write_root=Path(root))
    message = (
        f"InputDataError: {PROGRAM_07_02}: input dataset not found: {root}/{_ADVS_RELATIVE}; "
        f"checkout '{root}'; sibling {root}1/x; home {_SYNTHETIC_HOME}/x; "
        f"login {_SYNTHETIC_USER}:{_SYNTHETIC_PASSWORD}"
    )

    assert qualify._environment_redact(message, paths) == (
        f"InputDataError: {PROGRAM_07_02}: input dataset not found: {_ADVS_RELATIVE}; "
        f"checkout '.'; sibling {sibling}; home <HOME>/x; login <SODA_USER>:<SODA_PASSWORD>"
    )


def test_a_failed_python_run_carries_a_relative_masked_message(
    monkeypatch: pytest.MonkeyPatch, repo_paths: RepoPaths
) -> None:
    """The row-6 message ``run_python`` carries into stdout and the report's fallback names the
    input relative to the checkout and never holds the password (AAP 0.4.5, 0.5.8)."""
    monkeypatch.setenv("SODA_PASSWORD", _SYNTHETIC_PASSWORD)

    def fail(_config: object, paths: RepoPaths) -> ProgramResult:
        raise qualify.InputDataError(
            f"{PROGRAM_07_02}: input dataset not found: {paths.input_xpt(PROGRAM_07_02)} "
            f"({_SYNTHETIC_PASSWORD})"
        )

    monkeypatch.setattr(wpct_f_07_02, "run", fail)

    failure, program_result = qualify.run_python(repo_paths)

    assert program_result is None
    assert failure == qualify.PythonRunFailure(
        "error",
        f"InputDataError: {PROGRAM_07_02}: input dataset not found: {_ADVS_RELATIVE} "
        "(<SODA_PASSWORD>)",
    )


#: A synthetic secret holding each character that quoting or escaping rewrites: a backslash, both
#: quotes, a line break, a tab, a C0 control and two non-ASCII characters. Every run of ASCII
#: letters and digits in it has four characters, so a fragment of any escaped form is found.
_ESCAPING_SECRET = "zQ7k\\vR2x\"mW4j'pL9s\nhT3d\tbN8f\x01cY5w\u00e9gK4u\u20acuJ6q"
#: Where an argument value would stand in the argument lists below.
_VALUE = "{value}"
_REFERENCES = "{references}"


def _value_forms(value: str) -> set[str]:
    """Each text form ``value`` can take in a diagnostic: as typed; quoted by ``repr``, ``ascii``
    or JSON with and without ASCII escapes, inside the quotes; escaped by ``unicode_escape``; and
    every run of four or more ASCII letters and digits, which all of those forms keep."""
    forms = {
        value,
        repr(value)[1:-1],
        ascii(value)[1:-1],
        json.dumps(value)[1:-1],
        json.dumps(value, ensure_ascii=False)[1:-1],
        value.encode("unicode_escape").decode("ascii"),
    }
    return forms | set(re.findall(r"[A-Za-z0-9]{4,}", value))


def _assert_value_free(line: str, value: str) -> None:
    """``line`` holds no form of ``value``, not even a redaction token in its place."""
    shown = [form for form in sorted(_value_forms(value)) if form in line]
    assert shown == [], f"the usage error shows {shown!r} of the argument value: {line!r}"
    assert "<SODA_PASSWORD>" not in line and "<SODA_USER>" not in line, line


@pytest.mark.parametrize("variable", ["SODA_PASSWORD", "SODA_USER"])
@pytest.mark.parametrize(
    ("arguments", "shown"),
    [
        pytest.param(
            ["--program", _VALUE, "--references", _REFERENCES],
            f"--program accepts only {PROGRAM_07_02}",
            id="invalid_program",
        ),
        pytest.param(
            ["--program", PROGRAM_07_02, "--references", _REFERENCES, _VALUE],
            "unrecognized arguments: 1 not shown",
            id="unrecognized_argument",
        ),
        pytest.param(
            ["--program", PROGRAM_07_02, "--references", _REFERENCES, f"--bogus={_VALUE}", "--x"],
            "unrecognized arguments: 2 not shown",
            id="unrecognized_options",
        ),
        pytest.param(
            ["--program", PROGRAM_07_02, "--references", _REFERENCES, f"--report={_VALUE}"],
            "argument --report: ignored explicit argument (it takes no value)",
            id="value_of_a_flag",
        ),
        pytest.param(
            ["--program", PROGRAM_07_02, "--references", _REFERENCES, f"-h{_VALUE}"],
            "argument -h/--help: ignored explicit argument (it takes no value)",
            id="value_joined_to_a_short_flag",
        ),
    ],
)
def test_a_usage_error_never_shows_an_argument_value(
    arguments: list[str],
    shown: str,
    variable: str,
    tmp_path: Path,
    monkeypatch: pytest.MonkeyPatch,
    capsys: pytest.CaptureFixture[str],
) -> None:
    """A usage error names the option and the kind of error and leaves out the value given, which
    may be a credential typed by mistake: argparse's quoted and escaped forms of it are no more
    shown than the value itself. One stderr line, nothing on stdout, exit 2 (AAP 0.5.8, 0.6.4)."""
    monkeypatch.setenv(variable, _ESCAPING_SECRET)
    monkeypatch.setattr(qualify, "run_python", _refuse_call("the production driver"))
    argv = [
        part.replace(_VALUE, _ESCAPING_SECRET).replace(_REFERENCES, str(tmp_path))
        for part in arguments
    ]

    code, out, err = _cli(argv, capsys)

    assert (code, out, err) == (_STOP, [], [f"python -m wpct qualify: error: {shown}"])
    _assert_value_free(err[0], _ESCAPING_SECRET)


#: The driver's options, the only text an ambiguous-option diagnostic may list.
_DRIVER_AMBIGUOUS = r"ambiguous option \(could match (?:--[a-z-]+, )+--[a-z-]+\)"


@pytest.mark.parametrize("variable", ["SODA_PASSWORD", "SODA_USER"])
@pytest.mark.parametrize(
    ("arguments", "shown"),
    [
        pytest.param(
            ["--mode", _VALUE],
            re.escape("argument --mode: invalid choice (choose from probe, control, instrumented)"),
            id="invalid_choice",
        ),
        pytest.param(
            ["--mode", "probe", "--timeout-seconds", _VALUE],
            re.escape("argument --timeout-seconds: invalid int value"),
            id="invalid_int",
        ),
        pytest.param(
            ["--mode", "probe", f"--stage-only={_VALUE}"],
            re.escape("argument --stage-only: ignored explicit argument (it takes no value)"),
            id="value_of_a_flag",
        ),
        pytest.param(["--mode", "probe", f"--={_VALUE}"], _DRIVER_AMBIGUOUS, id="ambiguous"),
        pytest.param(
            ["--mode", "probe", _VALUE],
            re.escape("unrecognized arguments: 1 not shown"),
            id="unrecognized_argument",
        ),
        pytest.param(
            ["--mode", "probe", f"--bogus={_VALUE}"],
            re.escape("unrecognized arguments: 1 not shown"),
            id="unrecognized_option",
        ),
    ],
)
def test_a_driver_usage_error_never_shows_an_argument_value(
    arguments: list[str], shown: str, variable: str, repo_paths: RepoPaths
) -> None:
    """The ODA driver's usage errors follow the same rule, run as the operator runs the driver,
    in a subprocess whose only SAS OnDemand variable is the synthetic value: one stderr line
    with the driver's prefix, nothing on stdout, exit 2, and no form of the value (AAP 0.5.5)."""
    completed = subprocess.run(
        [
            sys.executable,
            "reference/sas_capture/oda_driver.py",
            *(part.replace(_VALUE, _ESCAPING_SECRET) for part in arguments),
        ],
        cwd=repo_paths.project_dir,
        env={**_subprocess_env(), variable: _ESCAPING_SECRET, "PYTHONDONTWRITEBYTECODE": "1"},
        stdin=subprocess.DEVNULL,
        capture_output=True,
        encoding="utf-8",
        errors="backslashreplace",
        timeout=_SUBPROCESS_TIMEOUT,
        check=False,
    )

    lines = completed.stderr.splitlines()
    assert (completed.returncode, completed.stdout, len(lines)) == (_STOP, "", 1), lines
    assert re.fullmatch(f"oda_driver: usage error: {shown}", lines[0]), lines[0]
    _assert_value_free(lines[0], _ESCAPING_SECRET)


def test_an_error_line_masks_the_password_in_a_failing_path(
    monkeypatch: pytest.MonkeyPatch, capsys: pytest.CaptureFixture[str]
) -> None:
    """An I/O message naming a path that holds the password or the user value shows their
    tokens, and a line break in it cannot start a second line (AAP 0.5.8, 0.6.4)."""
    _synthetic_identity(monkeypatch)

    code = qualify._fail(
        "cannot write --json: [Errno 2] No such file or directory: "
        f"'/srv/{_SYNTHETIC_PASSWORD}/{_SYNTHETIC_USER}/out.json'\r\nforged"
    )

    assert code == 2
    assert capsys.readouterr().err == (
        "python -m wpct qualify: error: cannot write --json: [Errno 2] No such file or directory: "
        "'/srv/<SODA_PASSWORD>/<SODA_USER>/out.json' forged\n"
    )


def test_a_run_record_holding_a_subject_value_stops_before_any_output(
    reference: ReferenceFixture,
    monkeypatch: pytest.MonkeyPatch,
    capsys: pytest.CaptureFixture[str],
    write_paths: RepoPaths,
    repo_paths: RepoPaths,
    file_state: Callable[[str | Path], Any],
    tmp_path: Path,
) -> None:
    """A run record that holds a subject value of the admitted store is invalid (AAP 0.8.3): the
    run ends with one stderr line and exit 2 before stdout, ``--json`` with its recorded criteria,
    or the report is written."""
    reference.install_seam(monkeypatch)
    path = reference.run_record("capture")
    record = json.loads(path.read_text(encoding="utf-8"))
    record["gate"]["reason"] = f"synthetic run record naming {min(_subject_values(reference))}"
    path.write_text(json.dumps(record, indent=2, sort_keys=True) + "\n", encoding="utf-8")
    target = tmp_path / "qualify.json"
    checkout_report = file_state(repo_paths.report_file)
    assert not write_paths.report_file.exists()
    monkeypatch.setattr(qualify, "RepoPaths", SimpleNamespace(checkout=lambda: write_paths))

    code, out, err = _cli(
        [
            *_reference_argv(reference),
            "--json",
            str(target),
            "--report",
            "--run-record",
            str(path),
        ],
        capsys,
    )

    assert (code, out) == (2, []), "\n".join(out + err)
    assert _errors(err) == [
        (
            "python -m wpct qualify: error: invalid run record: a string holds a secret or a "
            "subject value"
        )
    ]
    assert not target.exists()
    assert not write_paths.report_file.exists()
    assert file_state(repo_paths.report_file) == checkout_report


def test_each_stdout_value_stays_on_its_key_line(
    reference: ReferenceFixture,
    monkeypatch: pytest.MonkeyPatch,
    capsys: pytest.CaptureFixture[str],
) -> None:
    """A line break, a line separator or another control character in a printed value, such as an
    admitted ``--references`` path as given, becomes a space and every other character is kept,
    so stdout keeps one ``key: value`` line each and no value forges another (AAP 0.6.4)."""
    reference.install_seam(monkeypatch)
    result = _run(reference)
    _assert_outcome(result, _EXACT, _PASS, row="13")
    forged = replace(
        result,
        references_label=(
            "/srv/odd  dir\nreason: warning: forged line\r\x1b[2K\u2028reason: warning: forged too"
        ),
        reasons=(*result.reasons, qualify._warning("two\nlines\x00")),
    )

    qualify._print_result(forged)

    lines = capsys.readouterr().out.splitlines()
    assert len(lines) == 10 + len(forged.quantities) + len(forged.reasons)
    assert lines[4] == (
        "references: /srv/odd  dir reason: warning: forged line  [2K reason: warning: forged too"
    )
    assert lines[-1] == "reason: warning: two lines"
    assert not [line for line in lines if line.startswith("reason: warning: forged")]


def test_production_record_keys_never_reach_qualify_logging(
    reference: ReferenceFixture,
    result_07_02: ProgramResult,
    write_paths: RepoPaths,
    caplog: pytest.LogCaptureFixture,
) -> None:
    """The existing sections run WPCT-F.07.07, whose ``wpct.derivation`` warnings name records by
    ``STUDYID`` and ``USUBJID``: inside ``qualify`` each is withheld and one warning counts them
    without any key (AAP 0.6.4), and the logger behaves as before once ``qualify`` is done, as
    ``reproduce`` relies on (AAP 0.10.2)."""
    caplog.set_level(logging.WARNING)

    text, _comparisons, problem = qualify._existing_sections(
        (reference.python_tables, result_07_02), None, write_paths
    )

    assert problem is None and text is not None
    records = [(record.name, record.getMessage()) for record in caplog.records]
    assert not [name for name, _message in records if name.startswith("wpct.derivation")]
    counts = [message for name, message in records if name == "wpct.qualify"]
    assert len(counts) == 1, records
    assert re.fullmatch(
        rf"{schemas.PROGRAM_07_07}: (?:1 wpct\.derivation message withheld, as it names|"
        r"(?:[2-9]|[1-9]\d+) wpct\.derivation messages withheld, as they name) records by their "
        r"keys",
        counts[0],
    ), counts
    shown = "\n".join(message for _name, message in records)
    assert "USUBJID" not in shown
    assert not any(value in shown for value in _subject_values(reference))
    caplog.clear()
    logging.getLogger("wpct.derivation").warning("synthetic record after qualify")
    assert [record.getMessage() for record in caplog.records] == ["synthetic record after qualify"]


def _protected_warning(
    value: Callable[[ReferenceFixture], str],
) -> Callable[[ReferenceFixture], str]:
    """A session-log warning naming ``value``, in the committed log and its raw copy alike."""

    def mutate(fixture: ReferenceFixture) -> str:
        protected = value(fixture)
        fixture.edit_text(
            "final", "session_log", lambda text: f"WARNING: synthetic, naming {protected}\n{text}"
        )
        fixture.reseal()
        return protected

    return mutate


def _studyid_column(fixture: ReferenceFixture) -> str:
    """A committed table CSV with a ``STUDYID`` column, its index and manifest resealed."""
    path = fixture.path(fixture.row("final", "css_stats", "csv"))
    header, records = _read_csv(path)
    _index_column("STUDYID")(header, records)
    _write_csv(path, header, records)
    fixture.reseal()
    return "STUDYID"


@pytest.mark.parametrize(
    ("mutate", "secret", "binding", "warned"),
    [
        pytest.param(
            _protected_warning(lambda fixture: min(_subject_values(fixture))),
            False,
            "final session_log text",
            True,
            id="subject_value_in_a_log",
        ),
        pytest.param(
            _protected_warning(lambda _fixture: _SYNTHETIC_PASSWORD),
            True,
            "final session_log text",
            True,
            id="secret_value_in_a_log",
        ),
        pytest.param(_studyid_column, False, "final css_stats csv", False, id="subject_column"),
    ],
)
def test_the_index_subject_scan_is_backed_by_a_scan(
    mutate: Callable[[ReferenceFixture], str],
    secret: bool,
    binding: str,
    warned: bool,
    reference: ReferenceFixture,
    monkeypatch: pytest.MonkeyPatch,
    write_paths: RepoPaths,
) -> None:
    """Admission scans every bound committed file itself rather than trusting the index's
    ``subject_scan`` label: a subject value, a secret value or a ``STUDYID`` column is a row-5
    reason naming the binding, and no warning line of a log that fails the scan reaches the
    reasons or the report's Warnings: each stands as a note that its log fails the subject scan
    (AAP 0.5.8, 0.6.4, 0.7.3)."""
    reference.install_seam(monkeypatch)
    if secret:
        monkeypatch.setenv("SODA_PASSWORD", _SYNTHETIC_PASSWORD)
    protected = mutate(reference)

    result = _run(reference)

    _assert_outcome(result, _BLOCKED, _STOP, row="5", phrase=f"{binding}: {_SUBJECT_SCAN}")
    reasons = "\n".join(reason.text for reason in result.reasons)
    section = qualify._qualification_section(result, None, None, [], write_paths, "references")
    if warned:
        assert result.warnings_unexpected == (_SCANNED_TEXT,)
        assert f"unexpected capture warning: {_SCANNED_TEXT}" in reasons
        assert f"- Unexpected: {_SCANNED_TEXT}" in section
        assert protected not in reasons and protected not in section


#: A non-ASCII subject identifier and a non-ASCII stand-in for the ``SODA_USER`` value: the
#: Latin-1 view of their UTF-8 bytes is other characters, which a check of the value alone misses.
_UTF8_SUBJECT = "01-701-\u00c41015"
_UTF8_USER = "synthetic-\u00e9-q14"
_PATH_WITHHELD = "path is not shown: it holds a secret or a subject value)"


@pytest.mark.parametrize(
    ("value", "forms"),
    [
        pytest.param(
            _UTF8_SUBJECT,
            {b"01-701-\xc3\x841015", b"01-701-\xc41015", b"01-701-\\u00c41015"},
            id="latin1_representable",
        ),
        pytest.param("01-\u03a9", {b"01-\xce\xa9", b"01-\\u03a9"}, id="beyond_latin1"),
        pytest.param('a"b\\', {b'a"b\\', b'a\\"b\\\\'}, id="json_escapes"),
        pytest.param("", set(), id="empty"),
    ],
)
def test_protected_value_forms_are_every_byte_form(value: str, forms: set[bytes]) -> None:
    """A protected value is sought as its UTF-8 bytes, its Latin-1 bytes where it has them, and
    the JSON string with and without ``ensure_ascii``; an empty value is never sought (AAP 0.5.8).
    """
    assert qualify.protected_value_forms(value) == forms


@pytest.mark.parametrize(
    ("data", "secrets", "subjects", "held"),
    [
        pytest.param(
            "WARNING: naming 01-701-\u00c3\u00841015",
            (),
            (_UTF8_SUBJECT,),
            True,
            id="subject_utf8_in_a_latin1_view",
        ),
        pytest.param(
            b"WARNING: naming 01-701-\xc3\x841015", (), (_UTF8_SUBJECT,), True, id="subject_bytes"
        ),
        pytest.param(
            '"cause": "01-701-\\u00c41015"', (), (_UTF8_SUBJECT,), True, id="subject_json_escape"
        ),
        pytest.param("WARNING: naming 01-701-1015", (), (_UTF8_SUBJECT,), False, id="other_value"),
        pytest.param(
            "login synthetic-\u00c3\u00a9-q14 refused",
            (_UTF8_USER,),
            (),
            True,
            id="secret_utf8_in_a_latin1_view",
        ),
        pytest.param("user ab refused", ("ab",), (), True, id="short_secret_whole"),
        pytest.param("wpct_ab", ("ab",), (), True, id="short_secret_after_underscore"),
        pytest.param("about", ("ab",), (), False, id="short_secret_inside_a_word"),
    ],
)
def test_a_protected_value_is_held_in_any_byte_form(
    data: str | bytes, secrets: tuple[str, ...], subjects: tuple[str, ...], held: bool
) -> None:
    """The one output check finds a subject value in any byte form wherever it stands, also in
    the Latin-1 view of a UTF-8 line, and a secret value in any byte form where it stands as a
    whole token (AAP 0.5.8, 0.6.4)."""
    assert qualify.holds_protected_value(data, secrets=secrets, subjects=subjects) is held


def _utf8_subject(monkeypatch: pytest.MonkeyPatch) -> str:
    """Admit ``_UTF8_SUBJECT`` as one more subject value of the external store."""
    admit = qualify._Admitter._subject_values

    def subject_values(self: qualify._Admitter) -> None:
        admit(self)
        self.subject_values = self.subject_values | {_UTF8_SUBJECT}
        self.protected = qualify.ProtectedValues.of(qualify._secret_values(), self.subject_values)

    monkeypatch.setattr(qualify._Admitter, "_subject_values", subject_values)
    return _UTF8_SUBJECT


def _utf8_user(monkeypatch: pytest.MonkeyPatch) -> str:
    monkeypatch.setenv("SODA_USER", _UTF8_USER)
    return _UTF8_USER


@pytest.mark.parametrize(
    "protect",
    [pytest.param(_utf8_subject, id="subject_value"), pytest.param(_utf8_user, id="secret_value")],
)
def test_a_utf8_protected_value_in_a_warning_line_is_not_shown(
    protect: Callable[[pytest.MonkeyPatch], str],
    reference: ReferenceFixture,
    monkeypatch: pytest.MonkeyPatch,
    capsys: pytest.CaptureFixture[str],
    write_paths: RepoPaths,
) -> None:
    """A warning line holding a non-ASCII subject identifier or ``SODA_USER`` value as UTF-8
    bytes fails its log's subject scan, and no output shows the value or the Latin-1 characters
    its bytes read as: the line stands as a note in the reasons, the report and stdout (AAP 0.5.8,
    0.6.4, 0.7.3)."""
    reference.install_seam(monkeypatch)
    value = protect(monkeypatch)
    viewed = value.encode("utf-8").decode("latin-1")
    reference.edit_text(
        "final", "session_log", lambda text: f"WARNING: synthetic, naming {viewed}\n{text}"
    )
    reference.reseal()

    result = _run(reference)
    code, out, err = _cli(_reference_argv(reference), capsys)

    phrase = f"final session_log text: {_SUBJECT_SCAN}"
    _assert_outcome(result, _BLOCKED, _STOP, row="5", phrase=phrase)
    assert result.warnings_unexpected == (_SCANNED_TEXT,)
    section = qualify._qualification_section(result, None, None, [], write_paths, "references")
    assert f"- Unexpected: {_SCANNED_TEXT}" in section
    assert code == _STOP, "\n".join(out + err)
    assert f"reason: warning: unexpected capture warning: {_SCANNED_TEXT}" in out, "\n".join(out)
    shown = [section, *(reason.text for reason in result.reasons), *out, *err]
    assert not [text for text in shown if value in text or viewed in text]


def _subject_in_a_log_note(reference: ReferenceFixture, monkeypatch: pytest.MonkeyPatch) -> None:
    """A NOTE line of the final session log names a subject value; its warnings name none."""
    subject = min(_subject_values(reference))
    reference.edit_text("final", "session_log", lambda text: f"NOTE: synthetic, {subject}\n{text}")
    reference.reseal()


def _escaped_subject_in_a_cause(
    reference: ReferenceFixture, monkeypatch: pytest.MonkeyPatch
) -> None:
    """A triage cause names ``_UTF8_SUBJECT`` as the ASCII escape a JSON writer gives it."""
    _utf8_subject(monkeypatch)
    row = reference.finding("css_stats.mean", _stratum_label(*qualify.STRATA[0]), 4, "logic")
    row["cause"] = "synthetic cause naming 01-701-\\u00c41015"
    reference.add_triage_findings([row])


@pytest.mark.parametrize(
    ("mutate", "binding", "hidden", "note"),
    [
        pytest.param(
            _subject_in_a_log_note,
            "final session_log text",
            _preflight_warning(),
            f"- Expected: {_SCANNED_TEXT}",
            id="warnings_of_a_log",
        ),
        pytest.param(
            _escaped_subject_in_a_cause,
            "final triage_findings csv",
            "synthetic cause naming",
            "No triage finding is admitted.",
            id="findings_of_a_triage_file",
        ),
    ],
)
def test_no_text_of_a_file_failing_the_subject_scan_is_shown(
    mutate: Callable[[ReferenceFixture, pytest.MonkeyPatch], None],
    binding: str,
    hidden: str,
    note: str,
    reference: ReferenceFixture,
    monkeypatch: pytest.MonkeyPatch,
    capsys: pytest.CaptureFixture[str],
    write_paths: RepoPaths,
) -> None:
    """Once a committed file fails the subject scan, none of its text reaches an output, even text
    that holds no protected value itself: the warnings of a log stand as notes, and the findings
    of a triage file are not admitted (AAP 0.5.8, 0.6.4, 0.7.3)."""
    reference.install_seam(monkeypatch)
    mutate(reference, monkeypatch)

    result = _run(reference)
    code, out, err = _cli(_reference_argv(reference), capsys)

    _assert_outcome(result, _BLOCKED, _STOP, row="5", phrase=f"{binding}: {_SUBJECT_SCAN}")
    assert result.findings == ()
    section = qualify._qualification_section(result, None, None, [], write_paths, "references")
    assert note in section.splitlines()
    assert code == _STOP, "\n".join(out + err)
    shown = [section, *(reason.text for reason in result.reasons), *out, *err]
    assert not [text for text in shown if hidden in text]


def test_a_path_holding_a_secret_value_is_not_shown(
    reference: ReferenceFixture,
    monkeypatch: pytest.MonkeyPatch,
    capsys: pytest.CaptureFixture[str],
    tmp_path: Path,
    write_paths: RepoPaths,
    result_07_02: ProgramResult,
) -> None:
    """The ``--references`` path that holds the ``SODA_USER`` value is withheld by its role,
    saying generically why: stdout, ``--json`` and the report never show the value (AAP 0.5.5,
    0.5.8, 0.6.4, 0.7.3). A committed file name holding it fails the scan of the manifest and the
    index that list it (:func:`test_the_manifest_and_the_index_are_subject_scanned`)."""
    reference.install_seam(monkeypatch)
    monkeypatch.setenv("SODA_USER", _SYNTHETIC_USER)
    moved = tmp_path / f"golden-{_SYNTHETIC_USER}"
    reference.references.rename(moved)
    reference.references = moved
    label = f"(the --references {_PATH_WITHHELD}"
    target = tmp_path / "result.json"

    code, out, err = _cli([*_reference_argv(reference), "--json", str(target)], capsys)
    record = reference.run_record("capture")
    result = _run(reference, run_record=record)
    qualify.write_qualification_report(
        result,
        qualify.read_run_record(record),
        (reference.python_tables, result_07_02),
        paths=write_paths,
        references=str(reference.references),
    )

    _assert_outcome(result, _EXACT, _PASS, row="13")
    assert code == _PASS, "\n".join(out + err)
    payload = json.loads(target.read_text(encoding="ascii"))
    assert f"references: {label}" in out and payload["references"] == label
    report = write_paths.report_file.read_text(encoding="utf-8")
    committed_paths = [path for path, _digest in result.committed_files]
    assert "- References: the --references directory (outside the checkout)" in report
    shown = [report, target.read_text(encoding="ascii"), *committed_paths, *out, *err]
    assert not [text for text in shown if _SYNTHETIC_USER in text]


_MANIFEST_SCAN = "manifest.json: the committed file fails the subject scan"
_INDEX_SCAN = "the evidence index: the committed file fails the subject scan"


def _secret_in_a_manifest_command(reference: ReferenceFixture) -> str:
    """The manifest alone names the ``SODA_USER`` value, in one of its recorded commands."""
    reference.manifest["commands"].append(f"synthetic command run by {_SYNTHETIC_USER}")
    reference.write_manifest()
    return _SYNTHETIC_USER


def _subject_in_an_external_name(reference: ReferenceFixture) -> str:
    """The index alone names a subject value: the bare name of an external file, which only the
    index binds (K17), carries it."""
    subject = min(_subject_values(reference))
    row = reference.row("final", "launcher_uploaded", "text")
    renamed = f"{subject}_{row['path']}"
    reference.path(row).rename(reference.external / renamed)
    row["path"] = renamed
    reference.reseal()
    return subject


def _in_a_committed_name(
    value: Callable[[ReferenceFixture], str],
) -> Callable[[ReferenceFixture], str]:
    """A committed file name holds ``value``, so the manifest and the index that list it hold it
    too, while the file's own bytes do not."""

    def mutate(reference: ReferenceFixture) -> str:
        protected = value(reference)
        sums = reference.row("final", "summary_sums", "csv")
        renamed = f"{protected}_{sums['path']}"
        (reference.references / sums["path"]).rename(reference.references / renamed)
        reference.file_meta[renamed] = reference.file_meta.pop(sums["path"])
        sums["path"] = renamed
        reference.reseal()
        return protected

    return mutate


@pytest.mark.parametrize(
    ("mutate", "failing"),
    [
        pytest.param(_secret_in_a_manifest_command, (_MANIFEST_SCAN,), id="secret_in_the_manifest"),
        pytest.param(_subject_in_an_external_name, (_INDEX_SCAN,), id="subject_in_the_index"),
        pytest.param(
            _in_a_committed_name(lambda _fixture: _SYNTHETIC_USER),
            (_MANIFEST_SCAN, _INDEX_SCAN),
            id="secret_in_a_committed_name",
        ),
        pytest.param(
            _in_a_committed_name(lambda fixture: min(_subject_values(fixture))),
            (_MANIFEST_SCAN, _INDEX_SCAN),
            id="subject_in_a_committed_name",
        ),
    ],
)
def test_the_manifest_and_the_index_are_subject_scanned(
    mutate: Callable[[ReferenceFixture], str],
    failing: tuple[str, ...],
    reference: ReferenceFixture,
    monkeypatch: pytest.MonkeyPatch,
    capsys: pytest.CaptureFixture[str],
    tmp_path: Path,
    write_paths: RepoPaths,
    result_07_02: ProgramResult,
) -> None:
    """``manifest.json`` and the evidence index are committed files of the folder that no index
    row lists, and admission scans them as it scans every bound file: a secret value or a subject
    value in either is a row-5 reason naming the file, never the value, and nothing read from the
    failing file is shown (the manifest's release, digest and capture revision; the index's files
    and subject evidence), so stdout, ``--json`` and the report never hold the value (AAP 0.5.1,
    0.5.8, 0.6.4, 0.7.3)."""
    reference.install_seam(monkeypatch)
    monkeypatch.setenv("SODA_USER", _SYNTHETIC_USER)
    value = mutate(reference)
    target = tmp_path / "result.json"

    code, out, err = _cli([*_reference_argv(reference), "--json", str(target)], capsys)
    record = reference.run_record("capture")
    result = _run(reference, run_record=record)
    qualify.write_qualification_report(
        result,
        qualify.read_run_record(record),
        (reference.python_tables, result_07_02),
        paths=write_paths,
        references=str(reference.references),
    )

    _assert_outcome(result, _BLOCKED, _STOP, row="5")
    assert [(reason.row, reason.text) for reason in result.reasons] == [
        ("5", text) for text in failing
    ]
    assert code == _STOP, "\n".join(out + err)
    assert [line for line in out if line.startswith("reason: ")] == [
        f"reason: blocked: {text}" for text in failing
    ], "\n".join(out)
    payload = json.loads(target.read_text(encoding="ascii"))
    report = write_paths.report_file.read_text(encoding="utf-8")
    manifest_failed = _MANIFEST_SCAN in failing
    release = "" if manifest_failed else f" [SAS {_SYSVLONG}; SAS/STAT {_SAS_STAT}]"
    assert f"verdict: {_BLOCKED}{release}" in out, "\n".join(out)
    assert (payload["release"] is None) is manifest_failed
    assert (result.manifest_sha256 is None) is manifest_failed
    assert (result.capture_revision is None) is manifest_failed
    assert ("No manifest was admitted." in report.splitlines()) is manifest_failed
    index_failed = _INDEX_SCAN in failing
    assert (result.committed_files == () and result.external_files == ()) is index_failed
    assert (result.subject_evidence is None) is index_failed
    shown = [report, target.read_text(encoding="ascii"), *out, *err]
    assert not [text for text in shown if value in text]


#: Runs the ODA driver's ``_offending_records`` (the driver's path is argv[1]) in a fresh
#: interpreter, so the test process never imports the driver. Each case of argv[2] gives the log
#: lines (written as UTF-8 and read as ``_Attempt.text`` reads them), the subject values passed and
#: those the redactor holds; it prints each case's quoted records.
_OFFENDING_SCRIPT = r"""
import importlib.util, json, sys

spec = importlib.util.spec_from_file_location("oda_driver", sys.argv[1])
driver = importlib.util.module_from_spec(spec)
sys.modules["oda_driver"] = driver
spec.loader.exec_module(driver)

outcomes = {}
for name, case in json.loads(sys.argv[2]).items():
    redactor = driver._Redactor(case["user"], case["password"], "/home/synthetic")
    redactor = redactor.with_subjects(case["redactor_subjects"])
    raw = "".join(f"{line}\n" for line in case["lines"]).encode("utf-8")
    text = redactor.data(raw).decode("latin-1")
    numbers = driver.qualify.error_lines(text)
    records = driver._offending_records("program", text, numbers, redactor, case["subjects"])
    outcomes[name] = list(records)
print(json.dumps(outcomes))
"""
_RECORD_LINES = (f"ERROR: value {_UTF8_SUBJECT} rejected", "ERROR: synthetic plain failure")
_OFFENDING_CASES = MappingProxyType(
    {
        "subject_given": (_RECORD_LINES, [_UTF8_SUBJECT], []),
        "subject_of_the_redactor": (_RECORD_LINES, [], [_UTF8_SUBJECT]),
        "password": ((f"ERROR: login {_SYNTHETIC_PASSWORD} refused",), [], []),
        "count_kept": (
            tuple(f"ERROR: {_UTF8_SUBJECT} at {n}" for n in range(7)),
            [],
            [_UTF8_SUBJECT],
        ),
    }
)
_NOT_QUOTED = "(not quoted: it holds a secret or a subject value)"


@pytest.fixture(scope="module")
def offending_records(repo_paths: RepoPaths) -> dict[str, list[str]]:
    """Every case of ``_OFFENDING_CASES``, run once in one fresh interpreter."""
    driver = repo_paths.project_dir / "reference" / "sas_capture" / "oda_driver.py"
    cases = {
        name: {
            "lines": list(lines),
            "subjects": subjects,
            "redactor_subjects": held,
            "user": _SYNTHETIC_USER,
            "password": _SYNTHETIC_PASSWORD,
        }
        for name, (lines, subjects, held) in _OFFENDING_CASES.items()
    }
    completed = subprocess.run(
        [sys.executable, "-c", _OFFENDING_SCRIPT, str(driver), json.dumps(cases)],
        cwd=repo_paths.project_dir,
        env={**_subprocess_env(), "PYTHONDONTWRITEBYTECODE": "1"},
        stdin=subprocess.DEVNULL,
        capture_output=True,
        text=True,
        timeout=_SUBPROCESS_TIMEOUT,
        check=False,
    )
    assert completed.returncode == 0, completed.stderr
    return json.loads(completed.stdout)


@pytest.mark.parametrize(
    ("case", "expected"),
    [
        pytest.param(
            "subject_given",
            [
                f"the program log, line 1: {_NOT_QUOTED}",
                "the program log, line 2: ERROR: synthetic plain failure",
            ],
            id="subject_given",
        ),
        pytest.param(
            "subject_of_the_redactor",
            [
                f"the program log, line 1: {_NOT_QUOTED}",
                "the program log, line 2: ERROR: synthetic plain failure",
            ],
            id="subject_of_the_redactor",
        ),
        pytest.param(
            "password", [f"the program log, line 1: {_NOT_QUOTED}"], id="password"
        ),
        pytest.param(
            "count_kept",
            [
                *(f"the program log, line {n}: {_NOT_QUOTED}" for n in range(1, 6)),
                "the program log: 2 more such lines are not quoted",
            ],
            id="count_kept",
        ),
    ],
)
def test_oda_driver_quotes_no_record_holding_a_protected_value(
    case: str, expected: list[str], offending_records: dict[str, list[str]]
) -> None:
    """The driver's condition diagnostics quote an offending log record only when its bytes hold
    no ``SODA_USER`` or ``SODA_PASSWORD`` value and no subject value in any byte form; a withheld
    record keeps its line number and its count (AAP 0.5.5, 0.5.8)."""
    assert offending_records[case] == expected


#: Runs the ODA driver's ``_instrumented_conditions`` (the driver's path is argv[1]) for a baseline
#: attempt in a fresh interpreter, so the test process never imports the driver. The JSON file at
#: argv[2] gives each case's baseline tables: each native file's columns, frame and markers, read
#: as ``qualify._read_native`` returns them, and its HEX16 text. The stand-in attempt holds those
#: and empty logs beside a capability probe record of two agreeing byte readers, so every condition
#: is judged; it prints each case's conditions with their problems.
_BASELINE_CONDITIONS_SCRIPT = r"""
import importlib.util, json, math, sys

import pandas as pd

spec = importlib.util.spec_from_file_location("oda_driver", sys.argv[1])
driver = importlib.util.module_from_spec(spec)
sys.modules["oda_driver"] = driver
spec.loader.exec_module(driver)
qualify = driver.qualify


class Attempt:
    hex_table = driver._Attempt.hex_table

    def __init__(self, role, attempt_id, texts, raw, natives):
        self.role, self.attempt_id, self.record = role, attempt_id, {}
        self.texts, self.raw, self.natives = texts, raw, natives

    def text(self, name):
        return self.texts.get(name)

    def native(self, table):
        return self.natives.get(table)

    def upload(self, name):
        return None


def native(entry):
    columns = tuple(qualify.NativeColumn(*column) for column in entry["columns"])
    data = {}
    for column in columns:
        values = entry["frame"][column.name]
        if column.type == "num":
            data[column.name] = [math.nan if value is None else float(value) for value in values]
        else:
            data[column.name] = [str(value) for value in values]
    markers = {name: tuple(values) for name, values in entry["markers"].items()}
    return qualify.NativeTable(pd.DataFrame(data), markers, columns)


names = (
    driver._SESSION_LOG,
    driver._CAPTURE_LOG,
    driver._CAPTURE_LST,
    driver._HEX16_LOG,
    driver._STAGED_DIFF,
    driver._SETTINGS_DIFF,
)
texts = {name: "" for name in names}
texts[driver._SETUP_LOG] = "NOTE: (WPCT ODA) PEEKCLONG=3ff0000000000000 RB8=3ff0000000000000\n"
control = Attempt("control", "control-01", {}, {}, {})
with open(sys.argv[2], encoding="utf-8") as handle:
    cases = json.load(handle)
outcomes = {}
for case, tables in cases.items():
    raw = {driver._hex16_name(table): entry["hex16"].encode("ascii") for table, entry in tables.items()}
    natives = {table: native(entry) for table, entry in tables.items()}
    baseline = Attempt("baseline", "baseline-01", texts, raw, natives)
    conditions = driver._instrumented_conditions(baseline, control, None)
    outcomes[case] = {condition.name: list(condition.problems) for condition in conditions}
print(json.dumps(outcomes))
"""
#: The baseline tables of a baseline attempt's HEX16 job (AAP 0.5.4).
_BASELINE_TABLES = ("css_stats", "parameter_estimates", "css_anadata")
_BaselinePair = tuple[_Native, list[str], list[list[str]]]


def _baseline_extra_column(pairs: dict[str, _BaselinePair]) -> None:
    """An undeclared numeric ``css_stats`` column, in the native file and the HEX16 file alike."""
    native, header, records = pairs["css_stats"]
    numbers = [float(position + 1) for position in range(len(native.frame))]
    native.frame["WPCT_EXTRA"] = numbers
    native.markers["WPCT_EXTRA"] = [None] * len(numbers)
    native.columns.append(qualify.NativeColumn("WPCT_EXTRA", "num", 8))
    header.append("WPCT_EXTRA")
    for record, number in zip(records, numbers, strict=True):
        record.append(_hex16(_bits(number)))


def _baseline_wrong_type(pairs: dict[str, _BaselinePair]) -> None:
    """The ``parameter_estimates`` ``Parameter`` text stored as numbers in both files alike."""
    native, header, records = pairs["parameter_estimates"]
    _numbers_in_native("Parameter")(native)
    _numbers_in_hex16("Parameter")(header, records)


def _baseline_key_as_text(pairs: dict[str, _BaselinePair]) -> None:
    """The ``css_stats`` numeric key ``ATPTN`` stored as text that is no number in both files."""
    native, header, records = pairs["css_stats"]
    _text_in_native("ATPTN")(native)
    _text_in_hex16("ATPTN")(header, records)


def _baseline_other_stratum(pairs: dict[str, _BaselinePair]) -> None:
    """One ``css_stats`` row of the first stratum moved, under a fresh visit, into the second, in
    both files alike: the total rows hold, the rows per stratum do not."""
    native, header, records = pairs["css_stats"]
    (paramcd, atptn), visit = qualify.STRATA[1], 9999.0
    position = int(np.flatnonzero(_stratum_mask(native.frame, *qualify.STRATA[0]))[0])
    for column, value in (("PARAMCD", paramcd), ("ATPTN", atptn), ("AVISITN", visit)):
        native.frame.loc[position, column] = value
        if isinstance(value, str):
            records[position][header.index(column)] = value
            continue
        records[position][header.index(column)] = _int_text(value)
        records[position][header.index(f"{column}_hex16")] = _hex16(_bits(value))


def _baseline_entry(native: _Native, header: list[str], records: list[list[str]]) -> dict[str, Any]:
    frame = {
        str(name): [
            None if isinstance(value, float) and math.isnan(value) else value
            for value in native.frame[name].tolist()
        ]
        for name in native.frame.columns
    }
    return {
        "columns": [[column.name, column.type, column.length] for column in native.columns],
        "frame": frame,
        "markers": {name: list(values) for name, values in native.markers.items()},
        "hex16": _csv_bytes(header, records).decode("ascii"),
    }


@pytest.fixture
def baseline_conditions(
    reference: ReferenceFixture, repo_paths: RepoPaths, tmp_path: Path
) -> dict[str, dict[str, list[str]]]:
    """The driver's conditions of a nominal baseline, built from the fixture's final native files
    and baseline HEX16 files, and of each of its mutations, run once in one fresh interpreter."""
    mutations = {
        "nominal": None,
        "extra_column": _baseline_extra_column,
        "wrong_type": _baseline_wrong_type,
        "key_as_text": _baseline_key_as_text,
        "other_stratum": _baseline_other_stratum,
    }
    cases = {}
    for case, mutate in mutations.items():
        pairs: dict[str, _BaselinePair] = {}
        for table in _BASELINE_TABLES:
            native = reference.native(reference.row("final", table, "sas7bdat")).copy()
            header, records = _read_csv(reference.path(reference.row("baseline", table, "hex16")))
            pairs[table] = (native, header, records)
        if mutate is not None:
            mutate(pairs)
        cases[case] = {table: _baseline_entry(*pair) for table, pair in pairs.items()}
    payload = tmp_path / "baseline_cases.json"
    payload.write_text(json.dumps(cases), encoding="utf-8")
    driver = repo_paths.project_dir / "reference" / "sas_capture" / "oda_driver.py"
    completed = subprocess.run(
        [sys.executable, "-c", _BASELINE_CONDITIONS_SCRIPT, str(driver), str(payload)],
        cwd=repo_paths.project_dir,
        env={**_subprocess_env(), "PYTHONDONTWRITEBYTECODE": "1"},
        stdin=subprocess.DEVNULL,
        capture_output=True,
        text=True,
        timeout=_SUBPROCESS_TIMEOUT,
        check=False,
    )
    assert completed.returncode == 0, completed.stderr
    return json.loads(completed.stdout)


def test_oda_driver_baseline_conditions_hold_its_tables_to_the_reference_shapes(
    baseline_conditions: dict[str, dict[str, list[str]]],
) -> None:
    """A baseline's native and HEX16 files that agree with each other but depart from
    ``REFERENCE_TABLES`` (an undeclared column, a wrongly typed column, rows in the wrong stratum)
    are not accepted: the driver's ``shapes`` condition, qualify's one Shapes rule (AAP 0.5.6),
    names the table and the departure, counting a column the table does not declare rather than
    naming it, while every other condition judges them as it judges the nominal baseline, whose
    ``shapes`` condition holds. The native cross-check refuses a wrongly typed pair before it
    reads a key by its declared type, with the same problem, and never raises, even for a numeric
    key stored as text that is no number."""
    nominal = baseline_conditions["nominal"]
    assert nominal["shapes"] == []
    typed = "parameter_estimates: column Parameter is stored as num, not as the declared char"
    text = "css_stats: column ATPTN is stored as char, not as the declared num"
    expected = {
        "extra_column": ("css_stats: 1 stored column is not a declared column", {}),
        "wrong_type": (typed, {"native cross-check": [typed]}),
        "key_as_text": (text, {"native cross-check": [text]}),
        "other_stratum": ("css_stats: its rows per stratum differ from the pinned strata", {}),
    }
    for case, (problem, refused) in expected.items():
        conditions = baseline_conditions[case]
        assert conditions["shapes"] == [problem], (case, conditions["shapes"])
        assert {name: found for name, found in conditions.items() if name != "shapes"} == {
            name: refused.get(name, found) for name, found in nominal.items() if name != "shapes"
        }, case


#: Runs the ODA driver's staging description (the driver's path is argv[1]) in a fresh
#: interpreter, so the test process never imports the driver: ``_stage_entries`` over one stand-in
#: attempt serving as the final, control and baseline runs, whose every download is one line of
#: text and whose external native tables hold their reference columns, with the triage outputs of
#: argv[2] and a stand-in for each table file; then ``_manifest`` of those entries and of the
#: evidence index they give, with the log, listing and bridge readings stood in. It prints, for
#: each committed CSV that is no SAS table, its staged text and the ``columns`` its manifest entry
#: declares.
_METADATA_SCRIPT = r"""
import collections, importlib.util, json, sys, types

spec = importlib.util.spec_from_file_location("oda_driver", sys.argv[1])
driver = importlib.util.module_from_spec(spec)
sys.modules["oda_driver"] = driver
spec.loader.exec_module(driver)
qualify = driver.qualify


class Downloads:
    @staticmethod
    def get(name, default=None):
        return b"synthetic text\n"


class Attempt:
    attempt_id = "20250101T000000Z"
    raw = Downloads()
    redactor = types.SimpleNamespace(data=lambda raw: raw)
    record = {
        "started_utc": "2025-01-01T00:00:00Z",
        "finished_utc": "2025-01-01T00:10:00Z",
        "git_sha_tested": "0" * 40,
        "inputs": {"launcher_sha256": "0" * 64},
    }

    def native(self, table):
        spec = qualify.REFERENCE_TABLES["glm_input" if table.startswith("glm_input_") else table]
        return types.SimpleNamespace(
            columns=[
                qualify.NativeColumn(column.name, column.type, 8 if column.type == "num" else 200)
                for column in spec.columns
            ]
        )

    def text(self, name):
        return ""


def table_entry(binding, attempt, final):
    path = f"{binding.run}/{binding.table}{binding.stratum}.{binding.format}"
    return driver._Entry(binding, attempt.attempt_id, path, b"")


driver._table_entry = table_entry
driver._verified_settings_copy = lambda final: b"synthetic settings copy\n"
driver._environment = lambda text: collections.defaultdict(str)
driver._warnings = lambda capture, control: types.SimpleNamespace(expected=())
driver._performed_commands = lambda final, current: []
driver._hostname = lambda text: "synthetic-host"
qualify.compute_bridge = lambda program, listing, paths: (types.SimpleNamespace(as_manifest=dict), ())
qualify.completion_record = lambda text: types.SimpleNamespace(syscc=0)
qualify.validate_manifest = lambda manifest: ()

final = Attempt()
triage = {name: text.encode("ascii") for name, text in json.loads(sys.argv[2]).items()}
entries = driver._stage_entries(final, final, final, triage)
for entry in entries:
    entry.staged = (len(entry.data), driver._sha256(entry.data))
    if entry.raw is not None:
        entry.raw_staged = (len(entry.raw), driver._sha256(entry.raw))
index = driver._csv_bytes(qualify.EVIDENCE_INDEX_COLUMNS, [entry.index_row() for entry in entries])
manifest, reasons = driver._manifest(final, final, entries, index, [])
if manifest is None:
    raise SystemExit("; ".join(reason.text for reason in reasons))
staged = {entry.path: entry.data for entry in entries}
staged[driver._EVIDENCE_INDEX] = index
metadata = (driver._EVIDENCE_INDEX, driver._EXTERNAL_COLUMNS, driver._FINDINGS_CSV)
print(json.dumps({
    entry["path"]: {"data": staged[entry["path"]].decode("ascii"), "columns": entry["columns"]}
    for entry in manifest["files"]
    if entry["committed"] and entry["path"] in metadata
}))
"""


def test_oda_driver_declares_the_manifest_columns_of_metadata_csvs_as_admission_checks_them(
    repo_paths: RepoPaths,
) -> None:
    """The driver declares ``evidence_index.csv``, ``external_columns.csv`` and
    ``triage_findings.csv`` in its manifest with :func:`qualify.metadata_csv_columns` of the bytes
    it stages, the declaration admission holds each file to: char, as long as the longest value,
    the header row not counted, so a column whose values are all shorter than its name is declared
    as wide as its values (AAP 0.5.8, 0.6.3)."""
    driver = repo_paths.project_dir / "reference" / "sas_capture" / "oda_driver.py"
    finding = dict.fromkeys(qualify.TRIAGE_FINDINGS_COLUMNS, "")
    finding.update(
        quantity_id="css_stats.mean",
        paramcd="DIABP",
        atptn="815",
        stage="4",
        outcome="numeric",
        cause="a synthetic cause",
        revision="0" * 40,
        attempts="0",
        cells="1",
        detail="1 cell",
    )
    columns = qualify.TRIAGE_FINDINGS_COLUMNS
    triage = {
        _EVIDENCE_NAME: "[]\n",
        _FINDINGS_NAME: _csv_bytes(columns, [[finding[c] for c in columns]]).decode("ascii"),
    }
    completed = subprocess.run(
        [sys.executable, "-c", _METADATA_SCRIPT, str(driver), json.dumps(triage)],
        cwd=repo_paths.project_dir,
        env={**_subprocess_env(), "PYTHONDONTWRITEBYTECODE": "1"},
        stdin=subprocess.DEVNULL,
        capture_output=True,
        text=True,
        timeout=_SUBPROCESS_TIMEOUT,
        check=False,
    )
    assert completed.returncode == 0, completed.stderr
    declared = json.loads(completed.stdout)

    assert sorted(declared) == sorted((_INDEX_NAME, _CATALOG_NAME, _FINDINGS_NAME))
    assert declared[_FINDINGS_NAME]["data"] == triage[_FINDINGS_NAME]
    for path, staged in declared.items():
        assert staged["columns"] == qualify.metadata_csv_columns(staged["data"].encode("ascii")), path
        assert any(column["length"] < len(column["name"]) for column in staged["columns"]), path


# --- Committed references (AAP 0.7.2) ------------------------------------------------------------


def _key_tuples(names: Sequence[str], columns: Sequence[str], records: Iterator[Sequence[Any]]):
    positions = [[column.upper() for column in columns].index(name.upper()) for name in names]
    return [
        tuple(str(record[position]).rstrip(" ") for position in positions) for record in records
    ]


def test_committed_reference_manifest_matches(repo_paths: RepoPaths) -> None:
    """When WPCT-F.07.02 references are committed, committed-scope validation gives no reason,
    and every committed manifest entry's size, SHA-256, row count and key uniqueness match its
    file, checked here independently: CSV and HEX16 files with ``csv``, native files through the
    real ``qualify._read_native``."""
    golden = repo_paths.sas_exports_dir / "golden" / PROGRAM_07_02
    if not (golden / "manifest.json").exists():
        pytest.skip(_NO_COMMITTED_REFERENCES)

    assert qualify.validate_references(golden, scope="committed") == ()
    manifest = json.loads((golden / "manifest.json").read_text(encoding="utf-8"))
    for entry in manifest["files"]:
        if not entry["committed"]:
            continue
        path = golden / entry["path"]
        data = path.read_bytes()
        assert (len(data), _sha256(data)) == (entry["bytes"], entry["sha256"]), entry["path"]
        if entry["format"] == "sas7bdat":
            frame = qualify._read_native(path).frame
            columns = [str(column) for column in frame.columns]
            keys = _key_tuples(entry["keys"], columns, frame.itertuples(index=False))
        else:
            header, records = _read_csv(path)
            keys = _key_tuples(entry["keys"], header, iter(records))
        assert len(keys) == entry["rows"], entry["path"]
        assert len(set(keys)) == len(keys), f"{entry['path']}: a key is duplicated"
