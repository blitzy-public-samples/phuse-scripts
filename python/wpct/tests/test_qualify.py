"""Tests of ``python -m wpct qualify``, the full-precision WPCT-F.07.02 checker (AAP 0.6, 0.7.2).

Unit under test: ``wpct.qualify`` (``run_qualification``, ``validate_references``, ``main``,
``ulp_distance`` and ``write_qualification_report``), reached directly and through the
``qualify`` pre-dispatch of ``wpct.__main__.main``.

Synthetic data tests the checker only and never counts as SAS evidence (AAP 0.1.2). Every
SAS-side table, intermediate, HEX16 pattern, log, listing and diff of the reference fixture is
generated from one base: the default run's own in-memory frames, the shipped 2016 log and listing,
and the repository's program, launcher and RUNBOOK at ``HEAD``. The missing-value patterns of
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
- A run record whose gate decided ``blocked`` gives BLOCKED without opening ``--references``.
- Also checked: the committed-scope validation subset, the CLI reachability, the unchanged
  ``reproduce`` command, the deterministic report with its fallback and BLOCKED forms, the
  exclusive ``--json`` writer and its refusals, and the SAS boundary of the production entry
  point and of the checker.
- When ``python/wpct/reference/sas_exports/golden/WPCT-F.07.02/manifest.json`` is committed, its
  hashes, row counts and keys match and committed-scope validation returns no reason; otherwise
  that test skips, naming the accepted-capture criterion.

Write policy (AAP 0.8.3): nothing is written into the checkout. Fixtures and outputs go under
pytest's ``tmp_path``, reports only through the ``write_paths`` fixture, and the checkout report is
proved unchanged with ``file_state`` wherever a refused write could have reached it. The session
frames of ``conftest.py`` are copied before any mutation. No test imports saspy or the ODA driver,
opens a network connection or reads a credential: the SAS OnDemand and evidence variables are
removed from the environment of every test and subprocess.
"""

from __future__ import annotations

import argparse
import builtins
import copy
import csv
import hashlib
import importlib.metadata
import io
import json
import math
import os
import re
import shutil
import subprocess
import sys
from collections.abc import Callable, Iterator, Mapping, Sequence
from dataclasses import dataclass, field
from pathlib import Path
from types import MappingProxyType, SimpleNamespace
from typing import Any

import numpy as np
import pandas as pd
import pytest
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
_TABLE_FORMATS = ("sas7bdat", "csv", "hex16")
_GIT_SKIP = "git is not available; the reference fixture binds git_sha_tested to HEAD"
_NO_COMMITTED_REFERENCES = "accepted-capture criterion not met: no committed references"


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
        header = [name for name, _ in self.columns]
        rows = [
            [
                _number_text(self.frame[name].iat[row], self.codes[name][row])
                if kind == "num"
                else str(self.frame[name].iat[row])
                for name, kind in self.columns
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
        levels = sorted(set(data[treatment].to_numpy(dtype="float64")))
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
    """``git cat-file blob HEAD:<relative>``, read-only."""
    git = shutil.which("git")
    assert git is not None, _GIT_SKIP
    completed = subprocess.run(
        [git, "-C", str(repo_root), "cat-file", "blob", f"HEAD:{relative}"],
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


def _included_body(log_lines: Sequence[str]) -> tuple[int, list[str]]:
    """The 2016 log from its first echoed source line, each echo in the ``%include / source2``
    form (``<n>  +<source>``) that opens the program region; and the 0-based start line."""
    start = next(number for number, line in enumerate(log_lines) if re.match(r"\d+ ", line))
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


def _with_instrumentation(
    body: list[str], start: int, stats: pd.DataFrame, after_line: int
) -> list[str]:
    """``body`` with one capture append step after the first DATASETS step that follows the 2016
    log line ``after_line``; its records name only reserved objects, so they are excluded."""
    position = after_line - 1 - start
    while not body[position].startswith("NOTE: PROCEDURE DATASETS used (Total process time):"):
        position += 1
    position += 1
    while body[position].startswith(("      real time", "      cpu time")):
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


def _product_status(prefix: str) -> list[str]:
    return [
        f"NOTE: ({prefix}) SYSVLONG={_SYSVLONG} SYSSCP=LIN X64 SYSSCPL=Linux SYSENCODING=utf-8",
        f"NOTE: ({prefix}) ENCODING=UTF-8 LOCALE=EN_US",
        "For Base SAS Software ...",
        f"   Image version information: {_SYSVLONG}",
        "For SAS/STAT ...",
        f"   Custom version information: {_SAS_STAT}",
        "",
    ]


def _session_log(run: str, anchors: int, lines_staged: int, warning: str) -> list[str]:
    """A launcher session log: settings, the staged-copy record and one completion record."""
    attempt = _ATTEMPTS[run]
    work = f"{_ODA_ROOT}/{attempt}/work"
    return [
        _attempt_record(attempt),
        f"NOTE: (WPCT CAPTURE) WPCT_REPO={_ODA_ROOT}/{attempt}/repo",
        f"NOTE: (WPCT CAPTURE) WPCT_WORKDIR={work}",
        f"NOTE: (WPCT CAPTURE) WPCT_CSVDIR={work}/csv",
        f"NOTE: (WPCT CAPTURE) WPCT_ENCODING=latin1 WPCT_NUMFMT={_NUMFMT}",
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
_INDEX_KEYS = ("role", "run", "table", "format", "stratum")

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
            table = role if file_format in _TABLE_FORMATS else ""
        identity = (role, run, table, file_format, stratum)
        found = [row for row in self.index if tuple(row[key] for key in _INDEX_KEYS) == identity]
        assert len(found) == 1, f"{identity}: {len(found)} index rows"
        return found[0]

    def has_row(self, run: str, role: str, file_format: str, *, table: str) -> bool:
        identity = (role, run, table, file_format, "")
        return any(tuple(row[key] for key in _INDEX_KEYS) == identity for row in self.index)

    def path(self, row: Mapping[str, str]) -> Path:
        return (self.references if row["committed"] == "true" else self.external) / row["path"]

    def raw_path(self, row: Mapping[str, str]) -> Path:
        return self.external / "raw" / Path(row["path"]).name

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
        formats: Sequence[str] = _TABLE_FORMATS,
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
                native = names["sas7bdat"] if "sas7bdat" in formats else None
                self.file_meta[relative] = {
                    "format": file_format,
                    "keys": list(table.spec.key),
                    "native": native if file_format != "hex16" else None,
                }

    def add_text(self, run: str, role: str, text: str) -> None:
        """Commit a redacted text artefact and keep its raw copy in the external store."""
        relative = _TEXT_PATHS[(run, role)]
        (self.references / relative).write_bytes(text.encode("latin-1"))
        raw = self.external / "raw" / Path(relative).name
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
        """A table file's SAS columns from its native frame; any other CSV's header columns as
        text as wide as their longest cell."""
        if meta["native"] is not None:
            native = self.native_registry[_sha256((self.references / meta["native"]).read_bytes())]
            return [
                {"name": column.name, "type": column.type, "length": column.length}
                for column in native.columns
            ]
        header, records = _read_csv(self.references / relative)
        return [
            {
                "name": name,
                "type": "char",
                "length": max([len(record[position]) for record in records] + [1]),
            }
            for position, name in enumerate(header)
        ]

    def reseal(self) -> None:
        """Recompute every index row and manifest entry from the files; write the index, then
        the manifest."""
        for row in self.index:
            data = self.path(row).read_bytes()
            row["bytes"] = str(len(data))
            row["sha256"] = _sha256(data)
            in_table = row["format"] in _TABLE_FORMATS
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
            if row["committed"] == "false" and row["format"] in _TABLE_FORMATS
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
        bytes in ``native_registry``; bytes it does not hold raise, so no native read goes
        unnoticed."""
        registry = self.native_registry

        def read_native(path: str | os.PathLike[str]) -> qualify.NativeTable:
            entry = registry.get(_sha256(Path(path).read_bytes()))
            if entry is None:
                raise LookupError("the synthetic seam holds no native frame for these bytes")
            return entry.table()

        monkeypatch.setattr(qualify, "_read_native", read_native)


def _requirement_versions(requirements: Path) -> dict[str, str]:
    """Each package pinned in ``requirements.txt`` with its installed version."""
    versions = {}
    for line in requirements.read_text(encoding="utf-8").splitlines():
        name = line.split("#", 1)[0].strip().split("==", 1)[0].strip()
        if name:
            versions[name] = importlib.metadata.version(name)
    return versions


def _build_template(
    root: Path, result: ProgramResult, repo_paths: RepoPaths, head: str
) -> ReferenceFixture:
    """Generate the nominal reference folder and external store under ``root``.

    Every SAS-side value is generated from ``result``'s frames and the repository's files, so the
    fixture is bit-identical to the Python outcome on every compared cell. Synthetic data tests
    the checker only and never counts as SAS evidence.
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
        (_INDEX_NAME, list(_INDEX_KEYS)),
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
    instrumentation_diff = _runbook_diff(_git_blob(repo, _RUNBOOK_RELATIVE)).decode("latin-1")

    log_lines = _lines(repo_paths.log_file(PROGRAM_07_02).read_bytes().decode("latin-1"))
    start, body = _included_body(log_lines)
    merged_stats = next(
        spec.line
        for spec in sas_reference.LOG_CHECKPOINT_MAP[PROGRAM_07_02]
        if (spec.SAS_DATASET, spec.OCCURRENCE) == ("CSS_STATS", 2)
    )
    returned = "NOTE: (WPCT CAPTURE) The staged copy returned; the capture library is checked next."
    capture_log = [
        *_product_status("WPCT CAPTURE"),
        *_with_instrumentation(body, start, stats, merged_stats),
        returned,
    ]
    baseline_log = [*_product_status("WPCT CAPTURE"), *body, returned]
    control_root = f"{_ODA_ROOT}/{_ATTEMPTS['control']}"
    control_log = [
        *_product_status("WPCT ODA"),
        (
            f"NOTE: (WPCT ODA) SASAUTOS=WPCTAUTO: {control_root}/repo/whitepapers/utilities, "
            "then the session's autocall directories."
        ),
        "",
        *body,
        "NOTE: (WPCT ODA) Control epilogue: OBS is not 0, CONTINUE is 1 and SYSERR is at most 4.",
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
                "saspy_version": "synthetic fixture: no saspy session was opened",
                "iom_host_configured": "synthetic fixture: no IOM host",
            },
        },
        "python": {
            "version": "Python " + ".".join(str(part) for part in sys.version_info[:3]),
            "dependencies": _requirement_versions(repo_paths.project_dir / "requirements.txt"),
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
    ``tmp_path/external``; the Python outcome is a deep copy of the default run's frames. The
    synthetic data tests the checker only and never counts as SAS evidence.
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
        native_registry=dict(template.native_registry),
        index=copy.deepcopy(template.index),
        file_meta=copy.deepcopy(template.file_meta),
        manifest=copy.deepcopy(template.manifest),
        head=template.head,
    )


@pytest.fixture(scope="session")
def reference_template(
    tmp_path_factory: pytest.TempPathFactory, result_07_02: ProgramResult, repo_paths: RepoPaths
) -> ReferenceFixture:
    """The nominal fixture, generated once per session; tests use copies of it.

    Session scope; returns a ``ReferenceFixture`` under pytest's temporary storage. It skips, as
    ``test_sources_unchanged.py`` does, when git cannot give ``HEAD``, which it binds as
    ``git_sha_tested``.
    """
    root = repo_paths.repo_root
    if not provenance.git_available(root):
        pytest.skip(_GIT_SKIP)
    head = provenance.head_commit(root)
    if head == provenance.UNAVAILABLE:
        pytest.skip(_GIT_SKIP)
    return _build_template(
        tmp_path_factory.mktemp("qualify_template"), result_07_02, repo_paths, head
    )


@pytest.fixture
def reference(tmp_path: Path, reference_template: ReferenceFixture) -> ReferenceFixture:
    """A private copy of the nominal fixture under ``tmp_path``, free to mutate."""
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

    _assert_outcome(result, qualify.EXACT_PASS, qualify.EXIT_PASS, row="13")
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

    assert code == qualify.EXIT_PASS, "\n".join(out + err)
    assert out[:5] == [
        f"program: {PROGRAM_07_02}",
        f"verdict: {qualify.EXACT_PASS} [SAS {_SYSVLONG}; SAS/STAT {_SAS_STAT}]",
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


def _move_mean(fixture: ReferenceFixture, steps: int) -> None:
    frame = fixture.python_tables["css_stats"]
    frame.loc[0, "mean"] = _moved(float(frame["mean"].iat[0]), steps)


def _with_mean_record(steps: int, **record: Any) -> Callable[[ReferenceFixture, _Context], None]:
    """Move the first ``mean`` by ``steps`` ULPs and commit one record for it."""

    def mutate(fixture: ReferenceFixture, _context: _Context) -> None:
        _move_mean(fixture, steps)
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


def _listing_token(fixture: ReferenceFixture, context: _Context) -> None:
    """Change one printed estimate in the capture and control listings, which control agreement
    compares line for line, and record the bridge the checker must recompute."""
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
    bridge = fixture.manifest["bridge"]
    fixture.manifest["bridge"] = {
        "status": "mismatch",
        "log_counts_matched": bridge["log_counts_matched"],
        "listing_cells_matched": bridge["listing_cells_matched"] - 1,
        "mismatches": [f"lst:{spec.PARAMCD}/{_int_text(spec.ATPTN)}/{row.PARAMETER}/ESTIMATE"],
    }
    fixture.reseal()


_EXACT, _RESIDUE = qualify.EXACT_PASS, qualify.RESIDUE_PASS
_LOGIC, _NUMERIC, _BLOCKED = qualify.FAIL_LOGIC, qualify.FAIL_NUMERIC, qualify.BLOCKED
_PASS, _FAIL, _STOP = qualify.EXIT_PASS, qualify.EXIT_FAIL, qualify.EXIT_BLOCKED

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
            "unknown keys notes",
        ),
        id="malformed_manifest_unknown_key",
    ),
    pytest.param(
        _Case(_manifest_edit(_bump_rows), _BLOCKED, _STOP, "3", "row count differs"),
        id="row_count",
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
            "lines beginning ERROR",
        ),
        id="partial_capture_program_error",
    ),
    pytest.param(
        _Case(_control_count, _BLOCKED, _STOP, "4", "differ from the control's"),
        id="control_disagreement",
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
            "keys are duplicated",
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
            _python_edit("css_stats", _duplicate_python_key), _LOGIC, _FAIL, "7", "duplicated keys"
        ),
        id="python_duplicate_key",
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
            _identical_cell_record,
            _EXACT,
            _PASS,
            "13",
            "do not differ",
            stdout=(
                (
                    "reason: warning: 1 evidence records name cells that do not differ and are "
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


def test_gate_blocked_report_never_opens_a_present_folder(
    reference: ReferenceFixture,
    monkeypatch: pytest.MonkeyPatch,
    capsys: pytest.CaptureFixture[str],
    write_paths: RepoPaths,
    repo_paths: RepoPaths,
    file_state: Callable[[str | Path], Any],
) -> None:
    """Row 0: in report mode a run record whose gate decided ``blocked`` gives BLOCKED, exit 2,
    and ``--references`` is never opened, though a valid folder stands there."""
    reference.install_seam(monkeypatch)
    record = reference.run_record("blocked")
    checkout_report = file_state(repo_paths.report_file)
    folder = os.path.realpath(reference.references)
    touched: list[str] = []
    called: list[str] = []

    def note(path: str | None) -> None:
        if _under(path, folder):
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

    assert code == qualify.EXIT_BLOCKED, "\n".join(out + err)
    assert f"verdict: {qualify.BLOCKED}" in out
    assert "references: none admitted" in out
    assert touched == [] and called == []
    section = write_paths.report_file.read_text(encoding="utf-8").split(_QUALIFICATION_TITLE, 1)[1]
    assert f"**{qualify.BLOCKED}**" in section and "- References: none admitted" in section
    assert file_state(repo_paths.report_file) == checkout_report
    result = _run(reference, run_record=record)
    _assert_outcome(
        result, qualify.BLOCKED, qualify.EXIT_BLOCKED, row="0", phrase="decided blocked"
    )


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
    _assert_outcome(
        result, qualify.BLOCKED, qualify.EXIT_BLOCKED, row="5", phrase="external evidence store"
    )


def _corrupted_references(tmp_path: Path) -> Path:
    folder = tmp_path / "corrupted"
    folder.mkdir()
    (folder / "manifest.json").write_bytes(b"{ this is not JSON\n")
    return folder


def test_cli_main_dispatches_qualify(tmp_path: Path, capsys: pytest.CaptureFixture[str]) -> None:
    """``wpct.__main__.main(["qualify", ...])`` reaches the checker: BLOCKED, exit 2."""
    folder = _corrupted_references(tmp_path)
    code, out, err = _cli(["--program", PROGRAM_07_02, "--references", str(folder)], capsys)

    assert code == qualify.EXIT_BLOCKED, "\n".join(out + err)
    assert f"verdict: {qualify.BLOCKED}" in out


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

    assert completed.returncode == qualify.EXIT_BLOCKED, completed.stdout + completed.stderr
    assert f"verdict: {qualify.BLOCKED}" in completed.stdout.splitlines()


def test_qualify_accepts_only_wpct_f_07_02(
    tmp_path: Path, capsys: pytest.CaptureFixture[str]
) -> None:
    """Another ``--program`` is a usage error: one stderr line, exit 2, nothing on stdout."""
    code, out, err = _cli(
        ["--program", schemas.PROGRAM_07_07, "--references", str(tmp_path)], capsys
    )

    assert code == qualify.EXIT_BLOCKED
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
    sections, then the qualification section with its verdict and residue bound, and neither a
    temporary path nor a subject value."""
    reference.install_seam(monkeypatch)
    checkout_report = file_state(repo_paths.report_file)
    path = reference.run_record("capture")
    record = qualify.read_run_record(path)
    result = _run(reference, run_record=path)
    _assert_outcome(result, qualify.EXACT_PASS, qualify.EXIT_PASS, row="13")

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
    assert f"- Verdict: **{qualify.EXACT_PASS}**" in section
    assert "`residue_threshold_ulps: 4`" in section
    assert str(tmp_path_factory.getbasetemp()) not in text
    assert not any(value in section for value in _subject_values(reference))
    assert file_state(repo_paths.report_file) == checkout_report


def test_report_carries_the_sections_when_the_python_run_fails(
    reference: ReferenceFixture,
    monkeypatch: pytest.MonkeyPatch,
    write_paths: RepoPaths,
    repo_paths: RepoPaths,
) -> None:
    """With a Python run that raised, the existing sections are carried byte for byte from the
    committed report at ``HEAD``, labelled as carried, and the verdict is FAIL (logic)."""
    reference.install_seam(monkeypatch)
    path = reference.run_record("capture")
    record = qualify.read_run_record(path)
    failure = qualify.PythonRunFailure("error", "RuntimeError: synthetic failure")
    result = _run(reference, python_tables=failure, run_record=path)
    _assert_outcome(result, qualify.FAIL_LOGIC, qualify.EXIT_FAIL, row="6")

    qualify.write_qualification_report(
        result, record, (failure, None), paths=write_paths, references=str(reference.references)
    )

    text = write_paths.report_file.read_text(encoding="utf-8")
    head_report = _git_blob(repo_paths.repo_root, REPORT_RELATIVE.as_posix()).decode("utf-8")
    carried = _without_qualification_section(head_report).rstrip("\n")
    assert text.startswith(f"{carried}\n\n{_QUALIFICATION_TITLE}\n")
    section = _section(write_paths.report_file)
    assert "carried byte for byte" in section
    assert f"- Verdict: **{qualify.FAIL_LOGIC}**" in section


def test_report_of_a_rejected_folder_under_a_blocked_gate(
    reference: ReferenceFixture,
    monkeypatch: pytest.MonkeyPatch,
    write_paths: RepoPaths,
    result_07_02: ProgramResult,
    tolerances: compare.Tolerances,
    listing_tables: Mapping[str, tuple[sas_reference.ListingTable, ...]],
) -> None:
    """A present but rejected folder (one HEX16 byte changed) under a run record whose gate is
    ``blocked`` still gets a report: BLOCKED, with no reference admitted."""
    reference.install_seam(monkeypatch)
    _hex16_byte(reference, _Context(tolerances, listing_tables))
    path = reference.run_record("blocked")
    result = _run(reference, run_record=path)
    _assert_outcome(result, qualify.BLOCKED, qualify.EXIT_BLOCKED, row="0")

    qualify.write_qualification_report(
        result,
        qualify.read_run_record(path),
        (reference.python_tables, result_07_02),
        paths=write_paths,
        references=str(reference.references),
    )

    section = _section(write_paths.report_file)
    assert f"- Verdict: **{qualify.BLOCKED}**" in section
    assert "- References: none admitted" in section


# --- --json (AAP 0.4.3) ---------------------------------------------------------------------------


def test_json_output_is_created_exclusively(
    reference: ReferenceFixture,
    monkeypatch: pytest.MonkeyPatch,
    capsys: pytest.CaptureFixture[str],
    tmp_path: Path,
    file_state: Callable[[str | Path], Any],
) -> None:
    """``--json`` writes one JSON object with the printed content and the tolerance result; an
    existing file is refused, never replaced."""
    reference.install_seam(monkeypatch)
    target = tmp_path / "q.json"
    argv = [*_reference_argv(reference), "--json", str(target)]

    code, out, err = _cli(argv, capsys)
    assert code == qualify.EXIT_PASS, "\n".join(out + err)
    payload = json.loads(target.read_text(encoding="ascii"))
    assert payload["program"] == PROGRAM_07_02
    assert payload["verdict"] == qualify.EXACT_PASS
    assert payload["residue_threshold_ulps"] == 4
    assert payload["bridge"] == "match"
    assert f"references: {payload['references']}" in out
    for name in ("expected_cells", "matched_cells", "differing_cells", "matched_missing_cells"):
        assert f"{name}: {payload[name]}" in out
    assert [item["quantity"] for item in payload["quantities"]] == [
        entry.report_id for entry in qualify.COVERAGE_MAP
    ]
    # The loader CSVs echo the Python run with 15 significant digits, inside every tolerance.
    assert set(payload["tolerance_result"]) == {compare.PASS, compare.FAIL, compare.NOT_COMPARED}
    assert payload["tolerance_result"][compare.FAIL] == 0

    before = file_state(target)
    code, out, err = _cli(argv, capsys)
    assert code == qualify.EXIT_BLOCKED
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

    assert code == qualify.EXIT_BLOCKED, "\n".join(out + err)
    assert err and err[-1].startswith("python -m wpct qualify: error:")
    if before is None:
        assert not os.path.lexists(target)
    else:
        assert file_state(target) == before
    if created is not None:
        assert not created.exists()
    assert not write_paths.report_file.exists()
    assert file_state(repo_paths.report_file) == checkout_report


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
