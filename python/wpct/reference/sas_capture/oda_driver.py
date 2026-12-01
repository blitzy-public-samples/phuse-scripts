"""SAS OnDemand capture driver for WPCT-F.07.02: probe, control and instrumented runs, and staging.

Run from ``python/wpct/``::

    python reference/sas_capture/oda_driver.py --mode probe --work-dir "$WPCT_ODA_WORK" --attempt-id probe-01
    python reference/sas_capture/oda_driver.py --mode control --input ../../data/adam/cdisc/advs.xpt \
        --work-dir "$WPCT_ODA_WORK" --attempt-id control-01
    python reference/sas_capture/oda_driver.py --mode instrumented --input ../../data/adam/cdisc/advs.xpt \
        --work-dir "$WPCT_ODA_WORK" --attempt-id baseline-01 --control-attempt-id control-01
    python reference/sas_capture/oda_driver.py --mode instrumented --input ../../data/adam/cdisc/advs.xpt \
        --work-dir "$WPCT_ODA_WORK" --attempt-id capture-01 --control-attempt-id control-01 \
        --baseline-attempt-id baseline-01
    python reference/sas_capture/oda_driver.py --mode instrumented --stage-only \
        --work-dir "$WPCT_ODA_WORK" --attempt-id capture-01

This script is the only code that talks to SAS. No ``wpct`` module imports it, and saspy is imported
only by the worker process (:func:`_worker_main`), so ``--help``, ``--stage-only`` and every
precondition run without saspy. Every check of a capture is a function of :mod:`wpct.qualify`, the
shared component; this script owns the session and its supervision, the transfers and their
hashing, the control copy, the settings copy, the HEX16 job, redaction with the secret and subject
scans, and staging. Promotion into the checkout is an operator step and never done here.

Exit status
-----------
``probe``: 0 when the probe job ends with ``Probe finished with SYSCC=0``, has no ERROR line and its
GLM step read 2 observations; 1 when SAS ran and one of those fails; 2 for a refused precondition, a
connection, authentication or transfer failure, a lost session or a timeout.
``control``: 0 when the control run is accepted, 1 when SAS ran and it is not, 2 as for ``probe``.
``instrumented``: 0 only when every capture-acceptance condition holds (and, for the final capture,
the stage is admitted); 1 when SAS ran and the capture is rejected; 2 as for ``control`` and for an
unusable control or baseline binding. ``--stage-only``: 0 when the stage is rebuilt, 2 otherwise.

Every local write goes below ``--work-dir``, outside the checkout, through directory descriptors that
follow no link; files are created exclusively. Every text written is scanned for the
``SODA_PASSWORD`` value, and every redacted text and record for the ``SODA_USER`` value as well; a
hit withholds the file and exits 2. Messages are redacted before they reach stderr. POSIX only.
"""

from __future__ import annotations

import argparse
import csv
import datetime as _datetime
import hashlib
import importlib.metadata
import io
import json
import os
import platform
import re
import secrets
import select
import shlex
import shutil
import signal
import stat
import subprocess
import sys
import tempfile
import time
from collections.abc import Callable, Iterable, Mapping, Sequence
from dataclasses import dataclass, field
from pathlib import Path
from typing import TYPE_CHECKING, Any

if TYPE_CHECKING:
    from typing_extensions import Self

# Run as a script from python/wpct/: the package is importable once python/wpct leads sys.path.
_PROJECT_DIR = Path(__file__).resolve().parents[2]
if not sys.path or sys.path[0] != str(_PROJECT_DIR):
    sys.path.insert(0, str(_PROJECT_DIR))

from wpct import provenance, qualify
from wpct.errors import InputDataError, OutputPathError, message_path
from wpct.paths import RepoPaths

# --- Contract constants ---------------------------------------------------------------------------

PROGRAM = qualify.PROGRAM
EXIT_OK, EXIT_REJECTED, EXIT_REFUSED = 0, 1, 2

_ATTEMPT_ID = re.compile(r"[A-Za-z0-9][A-Za-z0-9_-]{0,63}")
#: A SAS-side path the generated code and the launcher's settings guard accept: absolute, and free
#: of quotation marks, macro triggers, separators and ``.`` or ``..`` segments.
_SAS_PATH = re.compile(r"/[A-Za-z0-9_+@~-]+(?:/[A-Za-z0-9_+@~.-]+)*")
_WORKER_FLAG = "--internal-worker"
_REQUIRED_ENV = ("SODA_USER", "SODA_PASSWORD", "SODA_IOM_HOST")
_SECRET_ENV = ("SODA_USER", "SODA_PASSWORD")
_CONFIG_NAME = "oda"
_IOM_PORT = 8591
_SESSION_ENCODING = "utf-8"
_AUTHKEY = "oda"
_MIN_JAVA_UPDATE = 162
_SASPY_FIRST_INSTALL = ">=5.0,<6"
#: ``BEST16.`` writes at most 16 significant digits, the CSV contract of the committed references.
_NUMFMT = "BEST16."

# Deadlines of the supervised worker, in seconds.
_CONNECT_SECONDS = 120
_TRANSFER_SECONDS = 600
_TEARDOWN_SECONDS = 60
_GAP_SECONDS = 60
_KILL_GRACE_SECONDS = 30
_REAP_SECONDS = 30
_DEFAULT_JOB_SECONDS = 3600
_JAVA_SECONDS = 30

# Repository-relative inputs, bound to HEAD before any upload.
_PROGRAM_SAS = f"whitepapers/WPCT/{PROGRAM}.sas"
_MACRO_SAS = tuple(f"whitepapers/utilities/{name}.sas" for name in qualify.LAUNCHER_MACROS)
_LAUNCHER = f"python/wpct/reference/sas_capture/{PROGRAM}_capture.sas"
_RUNBOOK = "python/wpct/reference/sas_capture/RUNBOOK.md"
_REQUIREMENTS = "python/wpct/requirements.txt"
_REQUIREMENTS_SAS = "python/wpct/reference/sas_capture/requirements-sas.txt"

# Names inside one attempt directory.
_JOB_SPEC = "job.json"
_WORKER_LOG = "worker.log"
_WORKER_RESULT = "worker_result.json"
_CAPTURE_RESULT = "capture_result.json"
_SOURCE, _UPLOAD, _TRANSFER, _DOWNLOAD, _TRIAGE, _STAGE = (
    "source",
    "upload",
    "transfer",
    "download",
    "triage",
    "stage",
)
_TOKEN_FILE = ".sas_parent_token"
_SAS_TOKEN_FILE = ".wpct_parent"

# Files of an attempt's download/ folder, by origin: SAS-side downloads, session logs and diffs.
_SETUP_LOG = f"{PROGRAM}_setup.log"
_PROBE_LOG = f"{PROGRAM}_probe.log"
_SESSION_LOG = f"{PROGRAM}_session.log"
_HEX16_LOG = f"{PROGRAM}_hex16.log"
_CAPTURE_LOG = f"{PROGRAM}_capture.log"
_CAPTURE_LST = f"{PROGRAM}_capture.lst"
_STAGED_SAS = f"{PROGRAM}_staged.sas"
_STAGED_DIFF = f"{PROGRAM}_staged.diff"
_SETTINGS_DIFF = f"{PROGRAM}_launcher_settings.diff"
_INSTRUMENTATION_DIFF = f"{PROGRAM}_launcher_instrumentation.diff"
_COLUMNS_CSV = f"{PROGRAM}_columns.csv"
_CONTROL_SAS = f"{PROGRAM}_control.sas"
_CONTROL_SESSION_LOG = f"{PROGRAM}_control_session.log"
_CONTROL_LOG = f"{PROGRAM}_control.log"
_CONTROL_LST = f"{PROGRAM}_control.lst"
_CONTROL_DIFF = f"{PROGRAM}_control_staged.diff"
_SETTINGS_SAS = f"{PROGRAM}_capture.sas"
_UPLOADED_LAUNCHER = f"{PROGRAM}_capture.uploaded.sas"
_LOADER_TABLES = ("css_anadata", "css_stats", "parameter_estimates")


def _hex16_name(table: str) -> str:
    return f"{PROGRAM}_{table}.hex16.csv"


def _csv_name(table: str) -> str:
    return f"{PROGRAM}_{table}.csv"


def _native_name(table: str) -> str:
    """The file SAS on Linux writes for ``wpctcap.<table>``: the member name in lower case."""
    return f"{table.lower()}.sas7bdat"


def _bindings(
    run: str | None = None, *, fmt: str | None = None
) -> tuple[qualify.EvidenceBinding, ...]:
    return tuple(
        binding
        for binding in qualify.REQUIRED_EVIDENCE
        if (run is None or binding.run == run) and (fmt is None or binding.format == fmt)
    )


#: Every captured table of a final run: the 12 committed aggregates, css_anadata and the two
#: per-stratum GLM inputs, as the evidence bindings name them, with their stratum labels.
_FINAL_TABLES: tuple[tuple[str, str, str], ...] = tuple(
    (binding.role, binding.table, binding.stratum) for binding in _bindings("final", fmt="hex16")
)
_BASELINE_TABLES: tuple[tuple[str, str, str], ...] = tuple(
    (binding.role, binding.table, binding.stratum) for binding in _bindings("baseline", fmt="hex16")
)
#: The intermediates the HEX16 job exports as CSV; the launcher exports the three contract tables.
_HEX16_JOB_CSV_TABLES: tuple[str, ...] = tuple(
    binding.table
    for binding in _bindings("final", fmt="csv")
    if binding.committed and binding.table and binding.table not in _LOADER_TABLES
)


def _spec(role: str) -> qualify.ReferenceTable:
    return qualify.REFERENCE_TABLES[role]


# --- Small utilities ------------------------------------------------------------------------------


def _utc_now() -> str:
    return _datetime.datetime.now(_datetime.timezone.utc).strftime("%Y-%m-%dT%H:%M:%SZ")


def _utc_attempt_id() -> str:
    return _datetime.datetime.now(_datetime.timezone.utc).strftime("%Y%m%dT%H%M%SZ")


def _sha256(data: bytes) -> str:
    return hashlib.sha256(data).hexdigest()


def _json_bytes(value: object) -> bytes:
    return (json.dumps(value, indent=2, sort_keys=True, ensure_ascii=True) + "\n").encode("ascii")


def _refuse(message: str) -> InputDataError:
    """A refused precondition or verification (exit 2); the caller raises it."""
    return InputDataError(message)


@dataclass(frozen=True)
class _Redactor:
    """The one redaction rule, the secret scans and the subject scan values of a run.

    ``user`` and ``password`` are the ``SODA_USER`` and ``SODA_PASSWORD`` values; ``oda_home`` the
    session's home, ``work_root`` the resolved local work root and ``home`` the local home. The
    values are used only to redact and to scan; none is ever written.
    """

    user: str
    password: str
    home: str
    work_root: str | None = None
    oda_home: str | None = None
    subject_values: frozenset[str] = frozenset()

    @property
    def account(self) -> str | None:
        """The SAS account the login resolves to: the last segment of the session's home."""
        if not self.oda_home:
            return None
        account = self.oda_home.rstrip("/").rsplit("/", 1)[-1]
        return account if len(account) >= 4 else None

    def text(self, text: str) -> str:
        text = qualify.redact(
            text, user=self.user, oda_home=self.oda_home, work_root=self.work_root, home=self.home
        )
        # SAS prints the login's account on its own as well, in the file NOTEs of FILE statements
        # ("Owner Name=<account>,Group Name=oda,"). It is the login identity as SAS shows it, and
        # qualify's REDACTION_TOKENS hold no other identity token, so it takes <SODA_USER>; the
        # session home is replaced first, and consistent substitution still holds for every file
        # that does not also print the SODA_USER value itself (checked when staging).
        if self.account:
            text = re.sub(
                rf"(?<![A-Za-z0-9]){re.escape(self.account)}(?![A-Za-z0-9])", "<SODA_USER>", text
            )
        return text

    def data(self, data: bytes) -> bytes:
        """Redact bytes through their Latin-1 view, so every other byte is kept as it is."""
        return self.text(data.decode("latin-1")).encode("latin-1")

    def message(self, text: object) -> str:
        """A one-line, redacted message: the password masked, control characters escaped."""
        shown = self.text(str(text))
        if self.password:
            shown = shown.replace(self.password, "<SODA_PASSWORD>")
        return message_path(shown)

    def password_hit(self, data: bytes) -> bool:
        if not self.password:
            return False
        return any(form in data for form in _encodings(self.password))

    def identity_hits(self, data: bytes) -> list[str]:
        """The identities a redacted text still holds: the user, the session home or its user."""
        found = []
        if self.password_hit(data):
            found.append("SODA_PASSWORD")
        values = {"SODA_USER": self.user}
        if self.oda_home:
            values["the session home"] = self.oda_home
        if self.account:
            values["the session account"] = self.account
        for name, value in values.items():
            if value and any(form in data for form in _encodings(value)):
                found.append(name)
        return found

    def subject_hits(self, data: bytes) -> int:
        return sum(1 for value in self.subject_values if value.encode("latin-1") in data)

    def with_session(self, oda_home: str | None) -> _Redactor:
        return _Redactor(
            self.user, self.password, self.home, self.work_root, oda_home, self.subject_values
        )

    def with_subjects(self, values: Iterable[str]) -> _Redactor:
        kept = frozenset(value for value in values if value)
        return _Redactor(self.user, self.password, self.home, self.work_root, self.oda_home, kept)


def _encodings(value: str) -> set[bytes]:
    forms = {value.encode("utf-8")}
    try:
        forms.add(value.encode("latin-1"))
    except UnicodeEncodeError:
        pass
    return forms


def _environment_redactor(work_root: str | None = None) -> _Redactor:
    return _Redactor(
        user=os.environ.get("SODA_USER", ""),
        password=os.environ.get("SODA_PASSWORD", ""),
        home=os.path.expanduser("~"),
        work_root=work_root,
    )


# --- Writes through directory descriptors that follow no link --------------------------------------

_DIR_FLAGS = os.O_RDONLY | os.O_DIRECTORY | os.O_NOFOLLOW | os.O_CLOEXEC
_CREATE_FLAGS = os.O_WRONLY | os.O_CREAT | os.O_EXCL | os.O_NOFOLLOW | os.O_CLOEXEC
_READ_FLAGS = os.O_RDONLY | os.O_NOFOLLOW | os.O_CLOEXEC | os.O_NONBLOCK
_DIR_MODE = 0o700
_RECORD_MODE = 0o600
_STAGE_MODE = 0o644


class _Dir:
    """An open directory, reached from ``/`` one component at a time without following a link.

    ``path`` is the absolute path the descriptor was opened through; saspy, which opens paths
    itself, is only ever given paths below a directory this run created.
    """

    def __init__(self, descriptor: int, path: str) -> None:
        self.fd = descriptor
        self.path = path

    @classmethod
    def open(cls, path: str) -> _Dir:
        absolute = os.path.abspath(path)
        parts = [part for part in absolute.split("/") if part]
        descriptor = os.open("/", os.O_RDONLY | os.O_DIRECTORY | os.O_CLOEXEC)
        try:
            for part in parts:
                child = os.open(part, _DIR_FLAGS, dir_fd=descriptor)
                os.close(descriptor)
                descriptor = child
        except OSError:
            os.close(descriptor)
            raise
        return cls(descriptor, absolute)

    def close(self) -> None:
        if self.fd >= 0:
            os.close(self.fd)
            self.fd = -1

    def __enter__(self) -> Self:
        return self

    def __exit__(self, *_: object) -> None:
        self.close()

    def join(self, name: str) -> str:
        return f"{self.path.rstrip('/')}/{name}"

    def mkdir(self, name: str) -> _Dir:
        """Create the subdirectory ``name`` (mode 0700); an existing name is refused."""
        _check_name(name)
        os.mkdir(name, _DIR_MODE, dir_fd=self.fd)
        return self.child(name)

    def child(self, name: str) -> _Dir:
        _check_name(name)
        return _Dir(os.open(name, _DIR_FLAGS, dir_fd=self.fd), self.join(name))

    def subdir(self, relative: str, *, create: bool = False) -> _Dir:
        """The directory ``relative`` below this one, each missing level created when asked."""
        current = _Dir(os.dup(self.fd), self.path)
        try:
            for part in relative.split("/"):
                try:
                    nxt = current.child(part)
                except FileNotFoundError:
                    if not create:
                        raise
                    nxt = current.mkdir(part)
                current.close()
                current = nxt
        except BaseException:
            current.close()
            raise
        return current

    def exists(self, name: str) -> bool:
        try:
            os.stat(name, dir_fd=self.fd, follow_symlinks=False)
        except FileNotFoundError:
            return False
        return True

    def create(self, name: str, data: bytes, mode: int = _RECORD_MODE) -> None:
        """Create the file ``name`` holding ``data``; an existing name or a link is refused."""
        _check_name(name)
        try:
            descriptor = os.open(name, _CREATE_FLAGS, mode, dir_fd=self.fd)
        except FileExistsError as exc:
            raise OutputPathError(self.join(name), self.join(name), "the file exists") from exc
        try:
            os.fchmod(descriptor, mode)
            view = memoryview(data)
            while view:
                written = os.write(descriptor, view)
                view = view[written:]
            os.fsync(descriptor)
        finally:
            os.close(descriptor)

    def replace(self, name: str, data: bytes, mode: int = _RECORD_MODE) -> None:
        """Write ``name`` through a fresh temporary file in this directory and ``os.replace``."""
        temporary = f".{name}.{secrets.token_hex(8)}.tmp"
        self.create(temporary, data, mode)
        try:
            os.replace(temporary, name, src_dir_fd=self.fd, dst_dir_fd=self.fd)
        except OSError:
            os.unlink(temporary, dir_fd=self.fd)
            raise

    def read(self, name: str) -> bytes:
        """The bytes of the regular file ``name``; a link or a special file is refused."""
        _check_name(name)
        descriptor = os.open(name, _READ_FLAGS, dir_fd=self.fd)
        try:
            info = os.fstat(descriptor)
            if not stat.S_ISREG(info.st_mode):
                raise _refuse(f"{name} is not a regular file")
            os.set_blocking(descriptor, True)
            chunks = []
            while True:
                chunk = os.read(descriptor, 1 << 20)
                if not chunk:
                    return b"".join(chunks)
                chunks.append(chunk)
        finally:
            os.close(descriptor)

    def unlink(self, name: str) -> None:
        _check_name(name)
        os.unlink(name, dir_fd=self.fd)

    def rename(self, name: str, new_name: str) -> None:
        """Rename ``name`` to ``new_name`` in this directory; an existing ``new_name`` is refused."""
        _check_name(name)
        _check_name(new_name)
        if self.exists(new_name):
            raise OutputPathError(self.join(new_name), self.join(new_name), "the name exists")
        os.rename(name, new_name, src_dir_fd=self.fd, dst_dir_fd=self.fd)


def _check_name(name: str) -> None:
    if not name or "/" in name or name in (".", "..") or "\0" in name:
        raise _refuse(f"{message_path(name)!r} is not a plain file name")


def _write_tree(top: _Dir, relative: str, data: bytes, mode: int) -> None:
    """Create ``relative`` (POSIX, below ``top``), each missing directory level made 0700."""
    head, _, name = relative.rpartition("/")
    if not head:
        top.create(name, data, mode)
        return
    with top.subdir(head, create=True) as parent:
        parent.create(name, data, mode)


def _read_tree(top: _Dir, relative: str) -> bytes:
    head, _, name = relative.rpartition("/")
    if not head:
        return top.read(name)
    with top.subdir(head) as parent:
        return parent.read(name)


# --- Preconditions: environment, login entry, pins, git binding, input ------------------------------


def _require_environment(names: Sequence[str]) -> dict[str, str]:
    """The values of ``names``; an unset or empty variable is refused by its name only."""
    values = {name: os.environ.get(name, "") for name in names}
    missing = [name for name, value in values.items() if not value]
    if missing:
        raise _refuse(f"environment variable {', '.join(missing)} is not set")
    return values


def _check_authinfo() -> None:
    """``~/.authinfo`` must be a regular file of mode 600. It is never read."""
    path = os.path.expanduser("~/.authinfo")
    try:
        info = os.lstat(path)
    except FileNotFoundError:
        raise _refuse("~/.authinfo does not exist") from None
    if not stat.S_ISREG(info.st_mode) or stat.S_IMODE(info.st_mode) != 0o600:
        raise _refuse("~/.authinfo is not a regular file of mode 600")


def _requirement_lines(data: bytes) -> list[str]:
    lines = []
    for raw in data.decode("utf-8").splitlines():
        line = raw.split("#", 1)[0].strip()
        if line:
            lines.append(line)
    return lines


def _check_pins(repo: RepoPaths) -> dict[str, str]:
    """Every pin of requirements.txt and requirements-sas.txt against the installed versions.

    An exact pin must equal the installed version; the first-install line ``saspy>=5.0,<6`` must
    contain it. Returns the name-to-version map the manifest records as ``python.dependencies``.
    """
    from packaging.requirements import InvalidRequirement, Requirement

    versions: dict[str, str] = {}
    problems: list[str] = []
    for relative in (_REQUIREMENTS, _REQUIREMENTS_SAS):
        data = qualify.read_contained(repo.repo_root, relative)
        for line in _requirement_lines(data):
            try:
                requirement = Requirement(line)
            except InvalidRequirement:
                problems.append(f"{relative} holds a line that is not a requirement")
                continue
            try:
                installed = importlib.metadata.version(requirement.name)
            except importlib.metadata.PackageNotFoundError:
                problems.append(f"{requirement.name} is pinned in {relative} but not installed")
                continue
            exact = [spec for spec in requirement.specifier if spec.operator == "=="]
            if exact and str(requirement.specifier) != f"=={installed}":
                problems.append(
                    f"{requirement.name} {installed} differs from its pin {requirement.specifier}"
                )
            elif not exact and (
                str(requirement.specifier) != str(Requirement(f"x{_SASPY_FIRST_INSTALL}").specifier)
                or not requirement.specifier.contains(installed, prereleases=True)
            ):
                problems.append(
                    f"{requirement.name} {installed} is outside {_SASPY_FIRST_INSTALL}, the only "
                    "range pin allowed"
                )
            versions[requirement.name] = installed
    if problems:
        raise _refuse("; ".join(problems))
    return dict(sorted(versions.items()))


def _python_version() -> str:
    return f"Python {platform.python_version()}"


def _bound_paths(repo: RepoPaths) -> list[str]:
    """Every file a capture uploads, executes or reads for a check, repository-relative."""
    root = repo.repo_root.resolve()
    driver = Path(__file__).resolve().relative_to(root).as_posix()
    package = (repo.project_dir / "wpct").resolve()
    modules = sorted(
        {
            Path(module.__file__).resolve().relative_to(root).as_posix()
            for module in list(sys.modules.values())
            if getattr(module, "__file__", None)
            and Path(module.__file__).resolve().is_relative_to(package)
        }
    )
    return [
        _PROGRAM_SAS,
        *_MACRO_SAS,
        _advs_relative(repo),
        _LAUNCHER,
        driver,
        _REQUIREMENTS_SAS,
        _RUNBOOK,
        _REQUIREMENTS,
        *modules,
    ]


def _advs_relative(repo: RepoPaths) -> str:
    return repo.input_xpt(PROGRAM).relative_to(repo.repo_root).as_posix()


def _bind_to_head(repo: RepoPaths) -> str:
    """Bind every file of :func:`_bound_paths` to ``HEAD``; return the ``HEAD`` commit."""
    reasons = qualify.verify_tracked_at_head(_bound_paths(repo), repo.repo_root)
    if reasons:
        raise _refuse("git binding refused: " + "; ".join(reason.text for reason in reasons))
    head = provenance.head_commit(repo.repo_root)
    if head == provenance.UNAVAILABLE:
        raise _refuse("the HEAD commit is unavailable")
    return head


def _source_files(repo: RepoPaths, *, launcher: bool) -> dict[str, bytes]:
    """The verified bytes a capture uploads (and the committed launcher), by repository path."""
    wanted = [_PROGRAM_SAS, *_MACRO_SAS, _advs_relative(repo)]
    if launcher:
        wanted.append(_LAUNCHER)
    files = {}
    for relative in wanted:
        data = qualify.read_contained(repo.repo_root, relative)
        if _sha256(data) != qualify.blob_sha256("HEAD", relative, repo.repo_root):
            raise _refuse(f"{relative} changed after it was bound to HEAD")
        files[relative] = data
    return files


def _input_digests(files: Mapping[str, bytes], repo: RepoPaths) -> dict[str, Any]:
    return {
        "advs_xpt_sha256": _sha256(files[_advs_relative(repo)]),
        "program_sha256": _sha256(files[_PROGRAM_SAS]),
        "macros": {
            name: _sha256(files[path])
            for name, path in zip(qualify.LAUNCHER_MACROS, _MACRO_SAS, strict=True)
        },
    }


def _check_input(path: str, repo: RepoPaths) -> None:
    """``--input`` must hold exactly the bytes of ``data/adam/cdisc/advs.xpt`` at ``HEAD``."""
    absolute = Path(os.path.abspath(path))
    try:
        data = qualify.read_contained(absolute.parent, absolute.name)
    except (FileNotFoundError, InputDataError, OSError):
        raise _refuse("--input is not a readable regular file reached without links") from None
    expected = qualify.blob_sha256("HEAD", _advs_relative(repo), repo.repo_root)
    if expected is None or _sha256(data) != expected:
        raise _refuse(f"--input is not {_advs_relative(repo)} as committed at HEAD")


# --- The local work root and the attempt directory -------------------------------------------------


def _validate_id(value: str, what: str) -> str:
    if not isinstance(value, str) or not _ATTEMPT_ID.fullmatch(value):
        raise _refuse(f"{what} must match ^[A-Za-z0-9][A-Za-z0-9_-]{{0,63}}$")
    return value


def _inside(path: Path, root: Path) -> bool:
    return path == root or path.is_relative_to(root)


def _prepare_root(path: str, repo: RepoPaths) -> _Dir:
    """Create (when absent) and verify the local work root; return it opened without links.

    The root must lie outside the checkout, and the checkout outside it; the current user must
    own it; it must have no group or other write bit; no component of its path may be a link. A
    root that would lie inside the checkout is refused before anything is created.
    """
    absolute = Path(os.path.abspath(path))
    checkout = repo.repo_root.resolve()
    planned = Path(os.path.realpath(absolute))
    if _inside(planned, checkout) or _inside(checkout, planned):
        raise _refuse("--work-dir must lie outside the checkout, and the checkout outside it")
    if not _ATTEMPT_ID.fullmatch(absolute.name):
        raise _refuse(
            "the basename of --work-dir names the SAS-side folder, so it must match "
            "^[A-Za-z0-9][A-Za-z0-9_-]{0,63}$"
        )
    current = Path("/")
    for part in absolute.parts[1:-1]:
        current = current / part
        try:
            if stat.S_ISLNK(os.lstat(current).st_mode):
                raise _refuse("a component of --work-dir is a symbolic link")
        except FileNotFoundError:
            break
    if not os.path.lexists(absolute):
        os.makedirs(absolute, mode=_DIR_MODE)
    current = Path("/")
    for part in absolute.parts[1:]:
        current = current / part
        if stat.S_ISLNK(os.lstat(current).st_mode):
            raise _refuse("a component of --work-dir is a symbolic link")
    resolved = absolute.resolve()
    if resolved != absolute or _inside(resolved, checkout) or _inside(checkout, resolved):
        raise _refuse("--work-dir must lie outside the checkout, and the checkout outside it")
    try:
        root = _Dir.open(str(absolute))
    except OSError:
        raise _refuse(
            "--work-dir cannot be opened as a directory without following links"
        ) from None
    info = os.fstat(root.fd)
    if info.st_uid != os.getuid():
        root.close()
        raise _refuse("--work-dir is not owned by the current user")
    if info.st_mode & (stat.S_IWGRP | stat.S_IWOTH):
        root.close()
        raise _refuse("--work-dir is writable by its group or by others")
    return root


def _open_attempt(root: _Dir, attempt_id: str) -> _Dir:
    """An existing attempt directory of ``root``, opened without following a link."""
    try:
        return root.child(_validate_id(attempt_id, "the attempt identifier"))
    except FileNotFoundError:
        raise _refuse(f"attempt {attempt_id} does not exist below --work-dir") from None
    except OSError:
        raise _refuse(f"attempt {attempt_id} is a link or not a directory") from None


def _create_attempt(root: _Dir, attempt_id: str) -> _Dir:
    """A fresh attempt directory with its subfolders; an existing one is never reused."""
    try:
        attempt = root.mkdir(attempt_id)
    except FileExistsError:
        raise _refuse(
            f"attempt {attempt_id} exists below --work-dir; an attempt is never reused"
        ) from None
    for name in (_SOURCE, _UPLOAD, _TRANSFER, _DOWNLOAD, _TRIAGE):
        attempt.mkdir(name).close()
    return attempt


# --- The control copy, the settings copy and their diffs -------------------------------------------

#: The anchor texts of lines 85 and 126 that the launcher's staged-copy writer checks
#: [WPCT-F.07.02_capture.sas:1416-1417]; the control copy replaces the same two lines.
_ANCHORS = {85: "%util_access_test_data(advs, local=)", 126: "%let outputs_folder = ;"}
_SETTINGS_START = "USER SETTINGS: the only block to edit"
_SETTINGS_END = "end of USER SETTINGS"
_SETTING = re.compile(r"^(%let (wpct_\w+)\s*=\s*)(.*?)(\s*;.*)$", re.DOTALL)


def _program_lines(program: bytes) -> list[str]:
    """The original's records as SAS INPUT reads them, one trailing CR removed from each."""
    lines = program.decode("latin-1").split("\n")
    if lines and lines[-1] == "":
        lines.pop()
    return [line.removesuffix("\r") for line in lines]


def _lines_text(lines: Sequence[str]) -> str:
    # Every record ends in LF, as SAS PUT writes the staged copy, the last one included: the
    # original has no newline after its last line, which would otherwise show as a diff hunk.
    return "".join(f"{line}\n" for line in lines)


def _sas_path(path: str) -> str:
    """``path`` when the generated SAS code and the launcher's settings guard can hold it."""
    if not _SAS_PATH.fullmatch(path) or any(part in (".", "..") for part in path.split("/")):
        raise _refuse("a SAS-side path holds characters the generated SAS code cannot quote")
    return path


def _control_copy(program: bytes, attempt_remote: str) -> bytes:
    """The original with lines 85 and 126 replaced as the launcher replaces them in its copy.

    Line 85 reads the uploaded ADVS transport file, line 126 writes the box plots to
    ``<attempt>/control/pdf``. Each keeps its indentation and loses its trailing comment, as the
    launcher's writer does [WPCT-F.07.02_capture.sas:1428-1435,1537-1542].
    """
    lines = _program_lines(program)
    replacements = {
        85: f"%util_access_test_data(advs, local={_sas_path(attempt_remote)}/repo/data/adam/cdisc/) ;",
        126: f"%let outputs_folder = {_sas_path(attempt_remote)}/control/pdf;",
    }
    for number, new in replacements.items():
        line = lines[number - 1] if len(lines) >= number else ""
        if not line.strip().startswith(_ANCHORS[number]):
            raise _refuse(f"line {number} of {_PROGRAM_SAS} does not hold its anchor text")
        indent = len(line) - len(line.lstrip(" "))
        lines[number - 1] = line[:indent] + new
    return _lines_text(lines).encode("latin-1")


def _copy_diff(program: bytes, copy: bytes, copy_name: str) -> bytes:
    """The zero-context diff of the CR-stripped original against a staged or control copy."""
    return qualify.unified_diff(
        _lines_text(_program_lines(program)),
        copy.decode("latin-1"),
        f"a/{_PROGRAM_SAS}",
        f"b/{copy_name}",
    ).encode("latin-1")


def _settings_copy(launcher: bytes, attempt_remote: str) -> bytes:
    """The committed launcher with only the values of ``wpct_repo``, ``wpct_workdir`` and
    ``wpct_numfmt`` filled in its USER SETTINGS block; each line keeps its trailing comment.
    """
    lines = launcher.decode("latin-1").split("\n")
    start = next((n for n, line in enumerate(lines) if _SETTINGS_START in line), None)
    end = next((n for n, line in enumerate(lines) if _SETTINGS_END in line), None)
    if start is None or end is None or end <= start:
        raise _refuse("the launcher has no USER SETTINGS block")
    values = {
        "wpct_repo": f"{_sas_path(attempt_remote)}/repo",
        "wpct_workdir": f"{_sas_path(attempt_remote)}/work",
        "wpct_numfmt": _NUMFMT,
    }
    filled: set[str] = set()
    for number in range(start, end):
        match = _SETTING.match(lines[number])
        if match is None or match[2] not in values:
            continue
        if match[2] in filled:
            raise _refuse(f"the launcher's settings block sets {match[2]} twice")
        lines[number] = f"{match[1]}{values[match[2]]}{match[4]}"
        filled.add(match[2])
    if filled != set(values):
        raise _refuse("the launcher's settings block lacks wpct_repo, wpct_workdir or wpct_numfmt")
    uploaded = "\n".join(lines).encode("latin-1")
    # The admission check of the settings copy, applied before the upload.
    problems = qualify._settings_problems(
        launcher, uploaded, qualify.launcher_settings_diff(launcher, uploaded), _NUMFMT
    )
    if problems:
        raise _refuse("the settings copy is refused: " + "; ".join(problems))
    return uploaded


# --- Generated SAS code ---------------------------------------------------------------------------


def _q(path: str) -> str:
    """A double-quoted SAS literal of a checked SAS-side path."""
    return f'"{_sas_path(path)}"'


def _setup_code() -> str:
    """The session's first job: notes on (SAS OnDemand starts with NONOTES), then its facts."""
    return (
        "options notes;\n"
        "%put NOTE: (WPCT ODA) HOME=%sysget(HOME);\n"
        "%put NOTE: (WPCT ODA) SYSVLONG=&sysvlong SYSENCODING=&sysencoding "
        "SYSHOSTNAME=&syshostname;\n"
        "%put NOTE: (WPCT ODA) ENCODING=%sysfunc(getoption(encoding)) "
        "LOCALE=%sysfunc(getoption(locale));\n"
        "%put NOTE: (WPCT ODA) OBS=%sysfunc(getoption(obs)) SYSCC=&syscc;\n"
    )


def _parent_code(oda_home: str, base: str, token: str | None) -> str:
    """Create the SAS-side parent when absent, write or read its ``.wpct_parent`` token."""
    parent = f"{_sas_path(oda_home)}/{_validate_id(base, 'the work root basename')}"
    token_path = f"{parent}/{_SAS_TOKEN_FILE}"
    lines = [
        "data _null_;",
        "  length _wpct_made $1024;",
        f"  if fileexist({_q(parent)}) then put 'NOTE: (WPCT ODA) PARENT=exists';",
        "  else do;",
        f"    _wpct_made = dcreate('{base}', {_q(oda_home)});",
        "    if _wpct_made = ' ' then put 'NOTE: (WPCT ODA) PARENT=failed';",
        "    else put 'NOTE: (WPCT ODA) PARENT=created ' _wpct_made;",
        "  end;",
        "run;",
    ]
    if token is not None:
        if not re.fullmatch(r"[0-9a-f]{32}", token):
            raise _refuse("the SAS-side parent token is malformed")
        lines += [
            "data _null_;",
            f"  _wpct_rc = filename('_wpctpt', {_q(token_path)});",
            "  _wpct_fid = fopen('_wpctpt', 'O');",
            "  if _wpct_fid > 0 then do;",
            f"    _wpct_rc = fput(_wpct_fid, '{token}');",
            "    _wpct_rc = fwrite(_wpct_fid);",
            "    _wpct_rc = fclose(_wpct_fid);",
            "    put 'NOTE: (WPCT ODA) TOKEN=written';",
            "  end;",
            "  else put 'NOTE: (WPCT ODA) TOKEN=unwritable';",
            "  _wpct_rc = filename('_wpctpt');",
            "run;",
        ]
    lines += [
        "data _null_;",
        "  length _wpct_line $64;",
        f"  _wpct_rc = filename('_wpctpt', {_q(token_path)});",
        "  _wpct_fid = fopen('_wpctpt', 'I');",
        "  if _wpct_fid > 0 then do;",
        "    if fread(_wpct_fid) = 0 then _wpct_rc = fget(_wpct_fid, _wpct_line, 64);",
        "    _wpct_rc = fclose(_wpct_fid);",
        "    put 'NOTE: (WPCT ODA) TOKEN=' _wpct_line;",
        "  end;",
        "  else put 'NOTE: (WPCT ODA) TOKEN=absent';",
        "  _wpct_rc = filename('_wpctpt');",
        "run;",
    ]
    return "\n".join(lines) + "\n"


def _directories_code(base_path: str, relatives: Sequence[str]) -> str:
    """Create each directory below ``base_path`` with DCREATE, parents first; report each."""
    lines = ["data _null_;", "  length _wpct_made $1024;"]
    for relative in relatives:
        parent, _, name = f"{base_path}/{relative}".rpartition("/")
        _validate_id(name, "a SAS-side folder name")
        full = f"{parent}/{name}"
        lines += [
            f"  if fileexist({_q(full)}) then put 'NOTE: (WPCT ODA) DIR {relative}=exists';",
            "  else do;",
            f"    _wpct_made = dcreate('{name}', {_q(parent)});",
            f"    put 'NOTE: (WPCT ODA) DIR {relative}=' _wpct_made;",
            "  end;",
        ]
    lines.append("run;")
    return "\n".join(lines) + "\n"


def _capability_code(sample_remote: str, *, peek: bool) -> str:
    """Probe HASHING_FILE (and PEEKCLONG/ADDRLONG) once; a lockdown block shows as ERROR here.

    The probe runs in its own plumbing job, never in a log capture acceptance reads. SYSCC, OBS
    and REPLACE are restored afterwards, so a blocked function reaches neither the launcher's
    status record nor its syntax-check guard, should the session enter syntax-check mode.
    """
    lines = [
        (
            "%put NOTE: (WPCT ODA) Capability probe: an ERROR line below shows a function this "
            "session blocks. SYSCC, OBS and REPLACE are restored after the probe.;"
        ),
        "%let wpct_oda_cap_obs = %sysfunc(getoption(obs));",
        "%let wpct_oda_cap_replace = %sysfunc(getoption(replace));",
        "data _null_;",
        "  length _wpct_h $64;",
        f"  _wpct_rc = filename('_wpcthf', {_q(sample_remote)});",
        "  _wpct_h = hashing_file('SHA256', '_wpcthf');",
        "  put 'NOTE: (WPCT ODA) HASHING_FILE=' _wpct_h;",
        "  _wpct_rc = filename('_wpcthf');",
        "run;",
    ]
    if peek:
        lines += [
            "data _null_;",
            "  length _wpct_p _wpct_r $16;",
            "  _wpct_x = 1;",
            "  _wpct_p = put(peekclong(addrlong(_wpct_x), 8), $hex16.);",
            "  _wpct_r = put(put(_wpct_x, rb8.), $hex16.);",
            "  put 'NOTE: (WPCT ODA) PEEKCLONG=' _wpct_p 'RB8=' _wpct_r;",
            "run;",
        ]
    lines += [
        "options obs=&wpct_oda_cap_obs &wpct_oda_cap_replace;",
        "%let syscc = 0;",
        "%put NOTE: (WPCT ODA) OBS=%sysfunc(getoption(obs)) SYSCC=&syscc;",
    ]
    return "\n".join(lines) + "\n"


def _hash_code(paths: Sequence[str]) -> str:
    """SAS-side SHA-256 of each file with HASHING_FILE, one ``SHA256 <n>=`` record each."""
    lines = ["data _null_;", "  length _wpct_h $64;"]
    for number, path in enumerate(paths, start=1):
        lines += [
            f"  _wpct_rc = filename('_wpcthf', {_q(path)});",
            "  _wpct_h = hashing_file('SHA256', '_wpcthf');",
            f"  put 'NOTE: (WPCT ODA) SHA256 {number}=' _wpct_h;",
            "  _wpct_rc = filename('_wpcthf');",
        ]
    lines.append("run;")
    return "\n".join(lines) + "\n"


def _size_code(paths: Sequence[str]) -> str:
    """SAS-side byte size of each file (FINFO), one ``SIZE <n>=`` record each, blank if absent."""
    lines = ["data _null_;", "  length _wpct_size $32;"]
    for number, path in enumerate(paths, start=1):
        lines += [
            "  _wpct_size = ' ';",
            f"  _wpct_rc = filename('_wpctsz', {_q(path)});",
            "  _wpct_fid = fopen('_wpctsz', 'I', 1, 'B');",
            "  if _wpct_fid > 0 then do;",
            "    _wpct_size = finfo(_wpct_fid, 'File Size (bytes)');",
            "    _wpct_rc = fclose(_wpct_fid);",
            "  end;",
            f"  put 'NOTE: (WPCT ODA) SIZE {number}=' _wpct_size;",
            "  _wpct_rc = filename('_wpctsz');",
        ]
    lines.append("run;")
    return "\n".join(lines) + "\n"


def _probe_code() -> str:
    """One job: the release, PROC PRODUCT_STATUS, a two-row PROC GLM and its own status record."""
    return (
        "%put NOTE: (WPCT ODA) SYSVLONG=&SYSVLONG SYSENCODING=&SYSENCODING "
        "SYSHOSTNAME=&SYSHOSTNAME;\n"
        "proc product_status;\nrun;\n"
        "data work._wpct_probe;\n  x = 1; y = 1; output;\n  x = 2; y = 3; output;\nrun;\n"
        "ods output nobs=work._wpct_probe_nobs;\n"
        "proc glm data=work._wpct_probe plots=none;\n  model y = x;\nrun; quit;\n"
        "data _null_;\n  set work._wpct_probe_nobs;\n"
        "  put 'NOTE: (WPCT ODA) Probe GLM ' Label +(-1) '=' N;\nrun;\n"
        "proc datasets library=work memtype=data nolist nodetails;\n"
        "  delete _wpct_probe _wpct_probe_nobs;\nquit;\n"
        "%put NOTE: (WPCT ODA) Probe finished with SYSCC=&SYSCC;\n"
    )


#: The control job. The preamble puts the session in the state the launcher's ``%wpct_prepare``
#: leaves it in before the staged copy runs, so the control and capture program logs can agree
#: record for record: the log redirect, the ODS reset, the environment record, the SAS-supplied
#: autocall macros the launcher compiles, the single fileref WPCTAUTO built as the launcher builds
#: it [WPCT-F.07.02_capture.sas:1186-1362], the 15 repository macros compiled with NOSOURCE2,
#: NOSYNTAXCHECK and the WORK template store. The epilogue is a WPCT_-named macro, like
#: ``%wpct_finish``: its first statements are MPRINT lines, so the program region of both logs
#: ends the same way, and its halt checks are the launcher's [WPCT-F.07.02_capture.sas:1610-1633].
_CONTROL_JOB = r"""options mprint;
%macro wpct_oda_control_prepare;
  %global wpct_oda_ok wpct_oda_syntaxcheck wpct_oda_sasdirs wpct_oda_rc;
  %local wpct_oda_t wpct_oda_i wpct_oda_mac;
  %let wpct_oda_ok = 1;
  %let wpct_oda_sasdirs = ;
  %let wpct_oda_syntaxcheck = %sysfunc(getoption(syntaxcheck));
  filename wpctctl dummy;
  proc printto log="@ATTEMPT@/control/@CONTROL_LOG@" print="@ATTEMPT@/control/@CONTROL_LST@" new;
  run;
  ods output clear;
  ods _all_ close;
  ods listing gpath="@ATTEMPT@/control";
  %put NOTE: (WPCT ODA) SYSVLONG=&sysvlong SYSSCP=&sysscp SYSSCPL=&sysscpl SYSENCODING=&sysencoding;
  %put NOTE: (WPCT ODA) ENCODING=%sysfunc(getoption(encoding)) LOCALE=%sysfunc(getoption(locale));
  proc product_status;
  run;
  %let wpct_oda_t = %qtrim(%str(a  ))_%qleft(%str(  a))_%datatyp(1);
  %if %superq(wpct_oda_t) ne a_a_NUMERIC %then %do;
    %put ERROR: (WPCT ODA) The SAS-supplied autocall macros QTRIM, QLEFT and DATATYP did not resolve.;
    %let wpct_oda_ok = 0;
  %end;
  data _null_;
    length _wpct_opt _wpct_src _wpct_inner _wpct_raw _wpct_tok _wpct_path _wpct_dirs $32767
           _wpct_q _wpct_sq _wpct_dq $1 _wpct_ref $8;
    _wpct_sq = byte(39);
    _wpct_dq = byte(34);
    _wpct_dirs = ' ';
    _wpct_over = 0;
    _wpct_opt = getoption('sasautos');
    _wpct_olen = lengthn(_wpct_opt);
    _wpct_opos = 1;
    if _wpct_olen >= 32767 then _wpct_over = 1;
    do while (_wpct_opos <= _wpct_olen and not _wpct_over);
      _wpct_src = _wpct_opt;
      _wpct_slen = _wpct_olen;
      _wpct_pos = _wpct_opos;
      link _wpct_token;
      _wpct_opos = _wpct_pos;
      if _wpct_got then do;
        _wpct_cnt = 0;
        if _wpct_tq then do;
          if _wpct_closed and lengthn(_wpct_tok) > 0 then do;
            _wpct_path = _wpct_tok;
            link _wpct_carry;
          end;
        end;
        else if prxmatch('/^[A-Za-z_][A-Za-z0-9_]{0,7}$/', trim(_wpct_tok)) then do;
          _wpct_ref = upcase(_wpct_tok);
          _wpct_dsid = open('sashelp.vextfl');
          if _wpct_dsid > 0 then do;
            _wpct_fnum = varnum(_wpct_dsid, 'fileref');
            _wpct_xnum = varnum(_wpct_dsid, 'xpath');
            if _wpct_fnum > 0 and _wpct_xnum > 0 then do while (fetch(_wpct_dsid) = 0);
              if upcase(getvarc(_wpct_dsid, _wpct_fnum)) = _wpct_ref then do;
                _wpct_path = getvarc(_wpct_dsid, _wpct_xnum);
                link _wpct_carry;
              end;
            end;
            _wpct_rc = close(_wpct_dsid);
          end;
          if _wpct_cnt = 0 and not _wpct_over then do;
            _wpct_inner = left(pathname(_wpct_ref, 'F'));
            if char(_wpct_inner, 1) = '(' then do;
              _wpct_src = _wpct_inner;
              _wpct_slen = lengthn(_wpct_inner);
              _wpct_pos = 1;
              do while (_wpct_pos <= _wpct_slen and not _wpct_over);
                link _wpct_token;
                if _wpct_got and (_wpct_closed or not _wpct_tq) then do;
                  _wpct_path = _wpct_tok;
                  link _wpct_carry;
                end;
              end;
            end;
            else do;
              _wpct_path = strip(_wpct_inner);
              link _wpct_carry;
            end;
          end;
        end;
      end;
    end;
    if _wpct_over then put 'ERROR: (WPCT ODA) The SASAUTOS directories cannot be held in WPCTAUTO.';
    else call symputx('wpct_oda_sasdirs', _wpct_dirs, 'G');
    if _wpct_over then call symputx('wpct_oda_ok', '0', 'G');
    return;
  _wpct_token:
    _wpct_got = 0;
    _wpct_tq = 0;
    _wpct_closed = 0;
    _wpct_tok = ' ';
    _wpct_raw = ' ';
    do while (_wpct_pos <= _wpct_slen);
      if indexc(char(_wpct_src, _wpct_pos), ' ,()') = 0 then leave;
      _wpct_pos = _wpct_pos + 1;
    end;
    if _wpct_pos <= _wpct_slen then do;
      _wpct_got = 1;
      _wpct_beg = _wpct_pos;
      _wpct_q = char(_wpct_src, _wpct_pos);
      if _wpct_q = _wpct_sq or _wpct_q = _wpct_dq then do;
        _wpct_tq = 1;
        _wpct_pos = _wpct_pos + 1;
        do while (_wpct_pos <= _wpct_slen and not _wpct_closed);
          if char(_wpct_src, _wpct_pos) ne _wpct_q then _wpct_pos = _wpct_pos + 1;
          else if _wpct_pos < _wpct_slen and char(_wpct_src, _wpct_pos + 1) = _wpct_q then _wpct_pos = _wpct_pos + 2;
          else do;
            _wpct_closed = 1;
            _wpct_pos = _wpct_pos + 1;
          end;
        end;
        _wpct_raw = substr(_wpct_src, _wpct_beg, _wpct_pos - _wpct_beg);
        if _wpct_closed then _wpct_tok = dequote(_wpct_raw);
      end;
      else do;
        do while (_wpct_pos <= _wpct_slen);
          if indexc(char(_wpct_src, _wpct_pos), ' ,()', _wpct_sq, _wpct_dq) then leave;
          _wpct_pos = _wpct_pos + 1;
        end;
        _wpct_raw = substr(_wpct_src, _wpct_beg, _wpct_pos - _wpct_beg);
        _wpct_tok = _wpct_raw;
      end;
    end;
    return;
  _wpct_carry:
    if lengthn(_wpct_path) > 0 then do;
      if lengthn(_wpct_dirs) + lengthn(_wpct_path) + countc(_wpct_path, _wpct_sq) + 3 > 32767 then _wpct_over = 1;
      else do;
        _wpct_dirs = catx(' ', _wpct_dirs, quote(trim(_wpct_path), _wpct_sq));
        _wpct_cnt = _wpct_cnt + 1;
      end;
    end;
    return;
  run;
  %if &wpct_oda_ok = 1 %then %do;
    filename wpctauto ("@ATTEMPT@/repo/whitepapers/utilities" &wpct_oda_sasdirs);
    %if &sysfilrc ne 0 %then %do;
      %put ERROR: (WPCT ODA) The FILENAME statement for WPCTAUTO ended with SYSFILRC=&sysfilrc..;
      %let wpct_oda_ok = 0;
    %end;
  %end;
  %if &wpct_oda_ok = 1 %then %do;
    options mautosource sasautos=wpctauto;
    %put NOTE: (WPCT ODA) SASAUTOS=%qsysfunc(getoption(sasautos)) with WPCTAUTO=%qsysfunc(pathname(wpctauto));
    %let wpct_oda_t = @MACROS@;
    %do wpct_oda_i = 1 %to %sysfunc(countw(&wpct_oda_t, %str( )));
      %let wpct_oda_mac = %scan(&wpct_oda_t, &wpct_oda_i, %str( ));
      %include "@ATTEMPT@/repo/whitepapers/utilities/&wpct_oda_mac..sas" / nosource2;
      %if not %sysmacexist(&wpct_oda_mac) %then %do;
        %put ERROR: (WPCT ODA) Compiling the repository macro &wpct_oda_mac failed, so the control copy does not run.;
        %let wpct_oda_ok = 0;
      %end;
    %end;
  %end;
  %if &wpct_oda_ok = 1 %then %do;
    filename wpctctl "@ATTEMPT@/control/@CONTROL_SAS@";
    options nosyntaxcheck;
    ods path (prepend) work.templat(update);
    %put NOTE: (WPCT ODA) Running the control copy. ERROR lines from lines 76 and 82 of the original count against the control.;
  %end;
%mend wpct_oda_control_prepare;
%macro wpct_oda_control_finish;
  %local wpct_oda_halt;
  %let wpct_oda_rc = &syserr;
  options &wpct_oda_syntaxcheck;
  ods path (remove) work.templat;
  %let wpct_oda_halt = ;
  %if &wpct_oda_ok ne 1 %then %let wpct_oda_halt = the control preamble failed;
  %else %if "%sysfunc(getoption(obs))" = "0" %then %let wpct_oda_halt = the program left SAS in syntax-check mode (OBS=0);
  %else %if not %symexist(continue) %then %let wpct_oda_halt = the program did not set its halting symbol CONTINUE;
  %else %if %superq(continue) ne 1 %then %let wpct_oda_halt = CONTINUE=%superq(continue);
  %else %if &wpct_oda_rc > 4 %then %let wpct_oda_halt = the last step of the program ended with SYSERR=&wpct_oda_rc;
  %put NOTE: (WPCT ODA) The control copy returned. The control checks follow in the session log.;
  proc printto;
  run;
  %if %length(&wpct_oda_halt) > 0 %then %put ERROR: (WPCT ODA) Control halted: &wpct_oda_halt..;
  %else %put NOTE: (WPCT ODA) Control finished with SYSCC=&syscc..;
%mend wpct_oda_control_finish;
%wpct_oda_control_prepare
%include wpctctl / source2;
%wpct_oda_control_finish
"""


def _control_job_code(attempt_remote: str) -> str:
    return (
        _CONTROL_JOB.replace("@ATTEMPT@", _sas_path(attempt_remote))
        .replace("@CONTROL_LOG@", _CONTROL_LOG)
        .replace("@CONTROL_LST@", _CONTROL_LST)
        .replace("@CONTROL_SAS@", _CONTROL_SAS)
        .replace("@MACROS@", " ".join(qualify.LAUNCHER_MACROS))
    )


def _launcher_job_code(attempt_remote: str) -> str:
    """Include the uploaded settings copy at level 1 without SOURCE2.

    With SOURCE2 the launcher's own trailing lines would be echoed into its program log, opening
    the program region before ``NOTE: %INCLUDE (level 2) file WPCTRUN is file ...``, a record no
    control can have. Without it, the staged copy's first echoed line opens the region in both
    logs, as in a batch run of the launcher (RUNBOOK run step 4).
    """
    return f'%include "{_sas_path(attempt_remote)}/{_SETTINGS_SAS}";\n'


#: The macros of the HEX16 job. ``%wpct_oda_hex16`` writes one HEX16 file: the key columns first as
#: text (character keys without trailing blanks, numeric keys as exact integer text), then the 16
#: lowercase hex digits of every other numeric column, then ``<KEY>_hex16`` for each numeric key.
#: The stored bytes are read with ``put(x, RB8.)`` and, where the session allows it, also with
#: ``PEEKCLONG(ADDRLONG(x), 8)``; they are written most significant byte first, after the byte
#: order is established from the value 1. ``HEX16.`` is never used: it prints a marker, not the
#: bits, for a missing value. ``%wpct_oda_replica`` refits one stratum's PROC GLM on its saved input
#: with the recorded WHERE, CLASS and MODEL texts plus XPX and INVERSE. The session runs with
#: VALIDVARNAME=ANY, under which the XPX and InvXPX columns are named after the parameters
#: (``TRTPN 54``); the replica creates them under V7 (``TRTPN_54``), so every column has a name the
#: blank-separated column lists of ``%wpct_oda_hex16`` and ``%wpct_export_csv`` can hold. A column
#: name that is no V7 name still refuses its HEX16 file rather than splitting it.
_HEX16_MACROS = r"""options notes mprint;
%global wpct_oda_ok wpct_oda_le wpct_oda_peek;
%let wpct_oda_ok = 1;
%let wpct_oda_peek = @PEEK@;
data _null_;
  length _wpct_r $16;
  _wpct_r = put(put(1, rb8.), $hex16.);
  if _wpct_r = '000000000000F03F' then call symputx('wpct_oda_le', '1', 'G');
  else if _wpct_r = '3FF0000000000000' then call symputx('wpct_oda_le', '0', 'G');
  else do;
    call symputx('wpct_oda_le', ' ', 'G');
    call symputx('wpct_oda_ok', '0', 'G');
    put 'ERROR: (WPCT ODA) RB8. writes the value 1 in neither byte order of its IEEE-754 pattern.';
  end;
  put 'NOTE: (WPCT ODA) RB8. writes the value 1 as ' _wpct_r +(-1) '.';
run;
%macro wpct_oda_hex16(data=, file=, keys=);
  %local dsid nk i j name iskey ok knames ktypes cols header rc;
  %let ok = 1;
  %if %length(&wpct_oda_le) = 0 %then %do;
    %put ERROR: (WPCT ODA) The byte order is unknown, so the HEX16 file of &data is not written.;
    %let wpct_oda_ok = 0;
    %return;
  %end;
  %let dsid = %sysfunc(open(&data, i));
  %if &dsid = 0 %then %do;
    %put ERROR: (WPCT ODA) Cannot open &data, so its HEX16 file is not written.;
    %let wpct_oda_ok = 0;
    %return;
  %end;
  %let nk = %sysfunc(countw(&keys, %str( )));
  %let knames = ;
  %let ktypes = ;
  %let header = ;
  %do i = 1 %to &nk;
    %let j = %sysfunc(varnum(&dsid, %scan(&keys, &i, %str( ))));
    %if &j = 0 %then %do;
      %put ERROR: (WPCT ODA) &data has no key column %scan(&keys, &i, %str( )), so its HEX16 file is not written.;
      %let ok = 0;
    %end;
    %else %do;
      %let name = %sysfunc(varname(&dsid, &j));
      %let knames = &knames &name;
      %let ktypes = &ktypes %sysfunc(vartype(&dsid, &j));
      %if &i = 1 %then %let header = &name;
      %else %let header = &header,&name;
    %end;
  %end;
  %let cols = ;
  %do j = 1 %to %sysfunc(attrn(&dsid, nvars));
    %let name = %sysfunc(varname(&dsid, &j));
    %if not %sysfunc(nvalid(%superq(name), v7)) %then %do;
      %put ERROR: (WPCT ODA) &data has a column whose name is no V7 SAS name, so its HEX16 file is not written.;
      %let ok = 0;
    %end;
    %let iskey = 0;
    %do i = 1 %to &nk;
      %if %qupcase(%scan(&keys, &i, %str( ))) = %qupcase(&name) %then %let iskey = 1;
    %end;
    %if %sysfunc(vartype(&dsid, &j)) = N and &iskey = 0 %then %do;
      %let cols = &cols &name;
      %let header = &header,&name;
    %end;
  %end;
  %let rc = %sysfunc(close(&dsid));
  %if &ok ne 1 %then %do;
    %let wpct_oda_ok = 0;
    %return;
  %end;
  %do i = 1 %to &nk;
    %if %scan(&ktypes, &i, %str( )) = N %then %do;
      %let cols = &cols %scan(&knames, &i, %str( ));
      %let header = &header,%scan(&knames, &i, %str( ))_hex16;
    %end;
  %end;
  data _null_;
    file "&file" lrecl=32767;
    length _wpct_rec _wpct_fld $32767 _wpct_raw _wpct_hex $16;
    if _n_ = 1 then put "&header";
    set &data;
    _wpct_rlen = 0;
    %do i = 1 %to &nk;
      %let name = %scan(&knames, &i, %str( ));
      %if &i > 1 %then %do;
        _wpct_fld = ',';
        _wpct_flen = 1;
        link _wpct_add;
      %end;
      %if %scan(&ktypes, &i, %str( )) = C %then %do;
        _wpct_flen = lengthn(&name);
        if _wpct_flen > 0 then do;
          _wpct_fld = substr(&name, 1, _wpct_flen);
          if indexc(_wpct_fld, ',"', '0D0A'x) then do;
            _wpct_fld = '"' || trimn(tranwrd(substr(&name, 1, _wpct_flen), '"', '""')) || '"';
            _wpct_flen = lengthn(_wpct_fld);
          end;
        end;
      %end;
      %else %do;
        if missing(&name) or &name ne round(&name, 1) or abs(&name) >= 2**53 then do;
          putlog "ERROR: (WPCT ODA) Row " _n_ "of &data has a numeric key &name that is not integer-valued.";
          call symputx('wpct_oda_ok', '0', 'G');
        end;
        _wpct_fld = strip(put(&name, 32.));
        _wpct_flen = lengthn(_wpct_fld);
      %end;
      link _wpct_add;
    %end;
    %do i = 1 %to %sysfunc(countw(&cols, %str( )));
      %let name = %scan(&cols, &i, %str( ));
      _wpct_raw = put(put(&name, rb8.), $hex16.);
      %if &wpct_oda_peek = 1 %then %do;
        if peekclong(addrlong(&name), 8) ne put(&name, rb8.) then do;
          putlog "ERROR: (WPCT ODA) Row " _n_ "of &data: PEEKCLONG and RB8. read other bytes of &name..";
          call symputx('wpct_oda_ok', '0', 'G');
        end;
      %end;
      %if &wpct_oda_le = 1 %then %do;
        _wpct_hex = lowcase(cats(substr(_wpct_raw, 15, 2), substr(_wpct_raw, 13, 2),
                                 substr(_wpct_raw, 11, 2), substr(_wpct_raw, 9, 2),
                                 substr(_wpct_raw, 7, 2), substr(_wpct_raw, 5, 2),
                                 substr(_wpct_raw, 3, 2), substr(_wpct_raw, 1, 2)));
      %end;
      %else %do;
        _wpct_hex = lowcase(_wpct_raw);
      %end;
      _wpct_fld = cats(',', _wpct_hex);
      _wpct_flen = 17;
      link _wpct_add;
    %end;
    put _wpct_rec $varying32767. _wpct_rlen;
    return;
  _wpct_add:
    if _wpct_flen > 0 then do;
      if _wpct_rlen + _wpct_flen > 32767 then do;
        putlog "ERROR: (WPCT ODA) A HEX16 record of &data is longer than 32767 bytes.";
        call symputx('wpct_oda_ok', '0', 'G');
        stop;
      end;
      substr(_wpct_rec, _wpct_rlen + 1, _wpct_flen) = _wpct_fld;
      _wpct_rlen = _wpct_rlen + _wpct_flen;
    end;
    return;
  run;
  %if &syserr > 4 %then %do;
    %put ERROR: (WPCT ODA) Writing the HEX16 file of &data failed (SYSERR=&syserr).;
    %let wpct_oda_ok = 0;
  %end;
  %else %put NOTE: (WPCT ODA) Wrote the HEX16 file of &data..;
%mend wpct_oda_hex16;
%macro wpct_oda_replica(paramcd=, atptn=);
  %local where class model n validvarname;
  %let n = 0;
  data _null_;
    set wpctcap.glm_nobs (where=(PARAMCD = "&paramcd" and ATPTN = &atptn));
    call symputx('where', strip(WPCT_WHERE), 'L');
    call symputx('class', strip(WPCT_CLASS), 'L');
    call symputx('model', strip(WPCT_MODEL), 'L');
    call symputx('n', _n_, 'L');
  run;
  %if &n = 0 %then %do;
    %put ERROR: (WPCT ODA) glm_nobs records no WHERE, CLASS and MODEL texts for &paramcd/&atptn, so the replica fit does not run.;
    %let wpct_oda_ok = 0;
    %return;
  %end;
  %if %index(%superq(model), /) = 0 %then %let model = %superq(model) /;
  %let validvarname = %sysfunc(getoption(validvarname));
  options validvarname=v7;
  ods listing close;
  ods output parameterestimates=work._wpct_rpe xpx=work._wpct_rxpx invxpx=work._wpct_rinv;
  proc glm data=wpctcap.glm_input_&paramcd._&atptn plots=none;
    where %unquote(&where);
    class %unquote(&class);
    model %unquote(&model) xpx inverse;
  run; quit;
  ods listing;
  options validvarname=&validvarname;
  data work._wpct_rpe;
    length PARAMCD $8 ATPTN 8;
    PARAMCD = "&paramcd";
    ATPTN = &atptn;
    set work._wpct_rpe;
  run;
  %wpct_append(base=wpctcap.glm_replica_estimates, data=work._wpct_rpe, rc=&syserr)
  data work._wpct_rxpx;
    length PARAMCD $8 ATPTN 8;
    PARAMCD = "&paramcd";
    ATPTN = &atptn;
    set work._wpct_rxpx;
  run;
  %wpct_append(base=wpctcap.glm_xpx, data=work._wpct_rxpx, rc=&syserr)
  data work._wpct_rinv;
    length PARAMCD $8 ATPTN 8;
    PARAMCD = "&paramcd";
    ATPTN = &atptn;
    set work._wpct_rinv;
  run;
  %wpct_append(base=wpctcap.glm_invxpx, data=work._wpct_rinv, rc=&syserr)
  %if &wpct_capfail ne 0 %then %do;
    %put ERROR: (WPCT ODA) The replica fit of &paramcd/&atptn was not captured.;
    %let wpct_oda_ok = 0;
  %end;
%mend wpct_oda_replica;
%macro wpct_oda_csv(table=, rows=);
  %local vars;
  %let vars = ;
  %if not %sysmacexist(wpct_export_csv) %then %do;
    %put ERROR: (WPCT ODA) The macro WPCT_EXPORT_CSV of the launcher is not compiled, so no CSV of &table is written.;
    %let wpct_oda_ok = 0;
    %return;
  %end;
  proc sql noprint;
    select name into :vars separated by ' ' from dictionary.columns
      where libname = 'WPCTCAP' and memname = "%upcase(&table)" order by varnum;
  quit;
  %if %length(&vars) = 0 %then %do;
    %put ERROR: (WPCT ODA) wpctcap.&table has no columns, so its CSV is not written.;
    %let wpct_oda_ok = 0;
    %return;
  %end;
  %let wpct_ok = 1;
  %wpct_export_csv(data=wpctcap.&table, file=@PROGRAM@_&table..csv, rows=&rows, vars=&vars)
  %if &wpct_ok ne 1 %then %do;
    %put ERROR: (WPCT ODA) The CSV of wpctcap.&table was not written.;
    %let wpct_oda_ok = 0;
  %end;
%mend wpct_oda_csv;
%macro wpct_oda_end;
  %if &wpct_oda_ok ne 1 %then
    %put ERROR: (WPCT ODA) The HEX16 job did not write every file. See the ERROR lines above.;
  %put NOTE: (WPCT ODA) HEX16 job finished with SYSCC=&syscc;
%mend wpct_oda_end;
"""

#: ``decoder_check``: 33 labelled values built in SAS from their labels, the five finite values and
#: the 28 SAS missing codes, so the decoder table is verified on the release that runs.
_DECODER_STEP = (
    "data wpctcap.decoder_check;\n"
    "  length LABEL $3 VALUE 8;\n"
    "  drop _wpct_zero;\n"
    "  _wpct_zero = 0;\n"
    "  LABEL = '1'; VALUE = 1; output;\n"
    "  LABEL = '-1'; VALUE = -1; output;\n"
    "  LABEL = '0'; VALUE = _wpct_zero; output;\n"
    "  LABEL = '-0'; VALUE = -_wpct_zero; output;\n"
    "  LABEL = '0.1'; VALUE = 0.1; output;\n"
    "  LABEL = '.'; VALUE = .; output;\n"
    "  LABEL = '._'; VALUE = ._; output;\n"
    + "".join(
        f"  LABEL = '.{letter}'; VALUE = .{letter}; output;\n"
        for letter in "ABCDEFGHIJKLMNOPQRSTUVWXYZ"
    )
    + "run;\n"
)

_CATALOG_STEP = r"""proc sql;
  create table work._wpct_columns as
    select libname, memname, name, type, length, varnum from dictionary.columns
    where libname = 'WPCTCAP' order by memname, varnum;
quit;
data _null_;
  file "@HEXDIR@/@COLUMNS@" lrecl=32767;
  set work._wpct_columns;
  length _wpct_line $1024;
  if _n_ = 1 then put 'libname,memname,name,type,length';
  _wpct_line = catx(',', libname, memname, name, type, put(length, 12. -l));
  put _wpct_line;
run;
proc datasets library=work memtype=data nolist nodetails;
  delete _wpct_columns;
quit;
"""


def _hex16_job_code(
    attempt_remote: str, role: str, *, peek: bool, cardinality: qualify.Cardinality
) -> str:
    """The HEX16 job of a baseline or final run, submitted after the launcher in its session."""
    hexdir = f"{_sas_path(attempt_remote)}/hex16"
    final = role == "final"
    parts = [_HEX16_MACROS.replace("@PEEK@", "1" if peek else "0").replace("@PROGRAM@", PROGRAM)]
    if final:
        for paramcd, atptn in qualify.STRATA:
            parts.append(f"%wpct_oda_replica(paramcd={paramcd}, atptn={int(atptn)})\n")
        parts.append(_DECODER_STEP)
    for role_name, table, _stratum in _FINAL_TABLES if final else _BASELINE_TABLES:
        keys = " ".join(_spec(role_name).key)
        parts.append(
            f"%wpct_oda_hex16(data=wpctcap.{table}, file={hexdir}/{_hex16_name(table)}, "
            f"keys={keys})\n"
        )
    if final:
        parts.append(
            f"%let wpct_action = write;\n%let wpct_csvdir = {hexdir};\noptions missing='.';\n"
        )
        for table in _HEX16_JOB_CSV_TABLES:
            rows = _spec(table).expected_rows(cardinality)
            parts.append(f"%wpct_oda_csv(table={table}, rows={rows})\n")
    parts.append(_CATALOG_STEP.replace("@HEXDIR@", hexdir).replace("@COLUMNS@", _COLUMNS_CSV))
    parts.append("%put NOTE: (WPCT ODA) SYSHOSTNAME=&syshostname;\n%wpct_oda_end\n")
    return "".join(parts)


# --- Reading the driver's and the launcher's records from SAS logs ---------------------------------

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
_SAS_STAT = re.compile(r"^For SAS/STAT \.\.\.")
_CUSTOM_VERSION = re.compile(r"^\s+Custom version information: (?P<release>\S+)")
_COMPLETION_SYSCC = re.compile(r"^NOTE: \(WPCT CAPTURE\) Capture finished with SYSCC=(\d+):")
_CONTROL_SYSCC = re.compile(r"^NOTE: \(WPCT ODA\) Control finished with SYSCC=(\d+)\.")


def _log_lines(text: str) -> list[str]:
    return qualify._text_lines(text)


def _oda_values(text: str, key: str) -> list[str]:
    """Every value of the driver's ``NOTE: (WPCT ODA) <key>=<value>`` records, in log order."""
    pattern = re.compile(rf"^NOTE: \(WPCT ODA\) {re.escape(key)}=(.*)$")
    return [match[1].strip() for line in _log_lines(text) if (match := pattern.match(line))]


def _oda_value(text: str, key: str) -> str | None:
    values = _oda_values(text, key)
    return values[-1] if values else None


def _environment(text: str) -> dict[str, str | None]:
    """The release, encodings, locale and settings a log's environment record states."""
    found: dict[str, str | None] = {
        "sysvlong": None,
        "sysencoding": None,
        "encoding": None,
        "locale": None,
        "wpct_encoding": None,
        "wpct_numfmt": None,
        "sas_stat_release": None,
    }
    lines = _log_lines(text)
    for line in lines:
        for pattern in (_ENV_RELEASE, _ENV_OPTIONS, _ENV_SETTINGS):
            match = pattern.match(line)
            if match:
                for key, value in match.groupdict().items():
                    found[key] = found[key] or value
    for number, line in enumerate(lines):
        if _SAS_STAT.match(line) and number + 1 < len(lines):
            match = _CUSTOM_VERSION.match(lines[number + 1])
            if match and found["sas_stat_release"] is None:
                found["sas_stat_release"] = match["release"]
    return found


def _completion_syscc(session_log: str, pattern: re.Pattern[str] = _COMPLETION_SYSCC) -> int | None:
    """The SYSCC of the last completion record: the launcher's, or the control epilogue's."""
    values = [match[1] for line in _log_lines(session_log) if (match := pattern.match(line))]
    return int(values[-1]) if values else None


# --- The worker: the only process that opens a SAS session -----------------------------------------


class _Events:
    """One JSON object per line on the event pipe the supervising parent reads."""

    def __init__(self, descriptor: int) -> None:
        self.fd = descriptor

    def emit(self, **event: object) -> None:
        data = (json.dumps(event, sort_keys=True) + "\n").encode("utf-8")
        view = memoryview(data)
        while view:
            view = view[os.write(self.fd, view) :]


@dataclass
class _Transfer:
    """One uploaded or downloaded file: its local digest and how the SAS side confirmed it."""

    name: str
    remote: str
    sha256: str
    bytes: int
    remote_sha256: str | None
    remote_bytes: int | None
    method: str

    def record(self, redactor: _Redactor) -> dict[str, Any]:
        return {
            "name": self.name,
            "remote": redactor.text(self.remote),
            "sha256": self.sha256,
            "bytes": self.bytes,
            "remote_sha256": self.remote_sha256,
            "remote_bytes": self.remote_bytes,
            "method": self.method,
        }


class _Worker:
    """Runs one attempt's SAS work and records it below the attempt directory.

    The parent supervises every operation through the event pipe; each operation is announced
    before it starts and confirmed when it ends, so the parent can bound it.
    """

    def __init__(self, spec: Mapping[str, Any], events: _Events) -> None:
        self.spec = spec
        self.events = events
        self.role: str = spec["role"]
        self.redactor = _environment_redactor(spec["root"])
        self.attempt = _Dir.open(spec["attempt_dir"])
        self.download = self.attempt.child(_DOWNLOAD)
        self.transfer = self.attempt.child(_TRANSFER)
        self.upload_dir = self.attempt.child(_UPLOAD)
        self.source = self.attempt.child(_SOURCE)
        self.sas: Any = None
        self.setup_logs: list[str] = []
        self.counter = 0
        self.oda_home: str | None = None
        self.remote_attempt: str | None = None
        self.hashing_file = False
        self.peek = False
        self.uploads: list[_Transfer] = []
        self.files: dict[str, dict[str, Any]] = {}
        self.jobs: dict[str, float] = {}
        self.facts: dict[str, Any] = {}

    # --- supervised operations ----------------------------------------------------------------

    def op(self, name: str, func: Callable[..., Any], *args: Any) -> Any:
        self.events.emit(event="start", op=name)
        started = time.monotonic()
        try:
            value = func(*args)
        except BaseException as exc:
            self.events.emit(
                event="end",
                op=name,
                ok=False,
                seconds=round(time.monotonic() - started, 3),
                error=self.redactor.message(f"{type(exc).__name__}: {exc}"),
            )
            raise
        seconds = round(time.monotonic() - started, 3)
        self.events.emit(event="end", op=name, ok=True, seconds=seconds)
        if name.startswith("submit:"):
            self.jobs[name[len("submit:") :]] = seconds
        return value

    def submit(self, job: str, code: str) -> dict[str, str]:
        result = self.op(f"submit:{job}", self.sas.submit, code, "TEXT")
        if not isinstance(result, dict) or getattr(self.sas, "SASpid", None) is None:
            raise _refuse(f"the SAS session was lost during the {job} job")
        return {"LOG": str(result.get("LOG", "")), "LST": str(result.get("LST", ""))}

    def plumbing(self, job: str, code: str) -> str:
        """A job of the driver's own: its log goes to the attempt's setup log."""
        log = self.submit(job, code)["LOG"]
        self.setup_logs.append(log)
        return log

    def save_text(self, name: str, text: str) -> None:
        self.save(name, text.encode("utf-8"), origin="session")

    def save(
        self, name: str, data: bytes, *, origin: str, transfer: _Transfer | None = None
    ) -> None:
        if self.redactor.password_hit(data):
            raise _refuse(f"{name} holds the SODA_PASSWORD value and is withheld")
        self.download.create(name, data)
        entry: dict[str, Any] = {"sha256": _sha256(data), "bytes": len(data), "origin": origin}
        if transfer is not None:
            entry.update(transfer.record(self.redactor))
            entry.pop("name")
        self.files[name] = entry

    # --- configuration and session ------------------------------------------------------------

    def check_config(self) -> None:
        """The saspy configuration ``oda``, read without connecting (K9): no override is passed."""
        from saspy.sasbase import SASconfig

        config = SASconfig(cfgname=_CONFIG_NAME)
        oda = getattr(config.SAScfg, _CONFIG_NAME, None)
        if not isinstance(oda, dict):
            raise _refuse(f"the saspy configuration {_CONFIG_NAME} is not a dictionary")
        problems = []
        if oda.get("iomport") != _IOM_PORT:
            problems.append(f"iomport is not {_IOM_PORT}")
        if str(oda.get("encoding", "")).lower() != _SESSION_ENCODING:
            problems.append(f"encoding is not {_SESSION_ENCODING}")
        if oda.get("authkey") != _AUTHKEY:
            problems.append(f"authkey is not {_AUTHKEY}")
        hosts = oda.get("iomhost")
        hosts = [hosts] if isinstance(hosts, str) else list(hosts or [])
        if os.environ.get("SODA_IOM_HOST") not in hosts:
            problems.append("SODA_IOM_HOST is not one of its iomhost entries")
        java = str(oda.get("java", ""))
        executable = java if os.path.isabs(java) else (shutil.which(java) or "")
        if not executable or not os.access(executable, os.X_OK):
            problems.append("java does not name an executable")
        if problems:
            raise _refuse(
                f"the saspy configuration {_CONFIG_NAME} is refused: {'; '.join(problems)}"
            )
        completed = subprocess.run(
            [executable, "-version"],
            stdin=subprocess.DEVNULL,
            capture_output=True,
            timeout=_JAVA_SECONDS,
            check=False,
        )
        output = (completed.stderr or completed.stdout).decode("utf-8", "replace").splitlines()
        line = output[0].strip() if output else ""
        if not _java_supported(line):
            raise _refuse("java is older than 1.8.0_162, which SAS OnDemand needs")
        self.facts["java_version"] = line
        self.facts["config_lock_down"] = bool(config.cfgopts.get("lock_down", True))
        self.events.emit(event="info", op="config", java_version=line)

    def connect(self) -> None:
        import saspy

        def open_session() -> Any:
            return saspy.SASsession(cfgname=_CONFIG_NAME)

        self.sas = self.op("connect", open_session)
        if getattr(self.sas, "SASpid", None) is None:
            raise _refuse("the SAS session did not open")

    def teardown(self) -> None:
        if self.sas is not None and getattr(self.sas, "SASpid", None) is not None:
            self.op("teardown", self.sas.endsas)
        self.sas = None

    def setup(self) -> str:
        log = self.plumbing("setup", _setup_code())
        home = _oda_value(log, "HOME")
        if home is None:
            raise _refuse("the session reported no HOME")
        self.oda_home = _sas_path(home.rstrip("/"))
        self.redactor = self.redactor.with_session(self.oda_home)
        facts = {}
        release = next((m for line in _log_lines(log) if (m := _ENV_RELEASE.match(line))), None)
        options = next((m for line in _log_lines(log) if (m := _ENV_OPTIONS.match(line))), None)
        if release is not None:
            facts.update(sysvlong=release["sysvlong"], sysencoding=release["sysencoding"])
        if options is not None:
            facts.update(encoding=options["encoding"], locale=options["locale"])
        facts["syshostname"] = _hostname(log)
        self.facts.update(facts)
        if str(facts.get("sysencoding", "")).lower() != _SESSION_ENCODING:
            raise _refuse(f"the session encoding is not {_SESSION_ENCODING}")
        expected = self.spec.get("expected_environment")
        if expected and any(facts.get(key) != value for key, value in expected.items()):
            raise _refuse(
                "this session's SYSVLONG, SYSENCODING, ENCODING or LOCALE differs from the bound "
                "control's"
            )
        return log

    # --- the SAS-side layout --------------------------------------------------------------------

    def layout(self, folders: Sequence[str]) -> None:
        """Bind the SAS-side parent by its token, then create the fresh attempt folder tree."""
        assert self.oda_home is not None
        base = self.spec["basename"]
        parent = f"{self.oda_home}/{base}"
        root = _Dir.open(self.spec["root"])
        try:
            local_token = (
                root.read(_TOKEN_FILE).decode("ascii").strip() if root.exists(_TOKEN_FILE) else None
            )
            log = self.plumbing("parent", _parent_code(self.oda_home, base, None))
            state = _oda_value(log, "PARENT") or ""
            if state.startswith("created "):
                if state.split(" ", 1)[1].rstrip("/") != parent:
                    raise _refuse("DCREATE created the SAS-side parent at another path")
                token = secrets.token_hex(16)
                log = self.plumbing("parent token", _parent_code(self.oda_home, base, token))
                if _oda_value(log, "TOKEN") != token:
                    raise _refuse("the SAS-side parent token could not be written and read back")
                root.replace(_TOKEN_FILE, f"{token}\n".encode("ascii"))
            elif state == "exists":
                remote_token = _oda_value(log, "TOKEN")
                if not local_token or remote_token != local_token:
                    raise _refuse("SAS-side parent unverified")
            else:
                raise _refuse("the SAS-side parent folder cannot be created")
        finally:
            root.close()
        attempt_id = self.spec["attempt_id"]
        self.remote_attempt = f"{parent}/{attempt_id}"
        relatives = [attempt_id, *(f"{attempt_id}/{folder}" for folder in folders)]
        log = self.plumbing("folders", _directories_code(parent, relatives))
        for relative in relatives:
            made = (_oda_value(log, f"DIR {relative}") or "").rstrip("/")
            if made != f"{parent}/{relative}" or not made.startswith(f"{self.oda_home}/"):
                raise _refuse(
                    f"the SAS-side folder {relative} existed or could not be created; an attempt "
                    "folder is never reused"
                )

    def remote(self, relative: str) -> str:
        assert self.remote_attempt is not None
        return f"{self.remote_attempt}/{relative}"

    # --- transfers --------------------------------------------------------------------------------

    def scratch(self, stem: str) -> str:
        self.counter += 1
        return f"{self.counter:03d}-{stem}"

    def fetch(self, remote: str, label: str) -> bytes:
        """Download one SAS-side file through a fresh transfer name; return its bytes."""
        name = self.scratch(Path(remote).name)
        result = self.op(f"download:{label}", self.sas.download, self.transfer.join(name), remote)
        if not isinstance(result, dict) or not result.get("Success"):
            if self.transfer.exists(name):
                self.transfer.unlink(name)
            raise _refuse(f"the download of {label} failed")
        try:
            return self.transfer.read(name)
        finally:
            self.transfer.unlink(name)

    def probe_capabilities(self, sample_remote: str, sample_sha256: str, *, peek: bool) -> None:
        log = self.plumbing("capabilities", _capability_code(sample_remote, peek=peek))
        if (_oda_value(log, "OBS") or "").split(" ")[0] in ("", "0"):
            raise _refuse("the capability probe left the session in syntax-check mode")
        digest = (_oda_value(log, "HASHING_FILE") or "").lower()
        self.hashing_file = digest == sample_sha256
        peeked = _oda_value(log, "PEEKCLONG") or ""
        bytes_read = peeked.split(" RB8=")
        self.peek = peek and len(bytes_read) == 2 and bytes_read[0] == bytes_read[1] != ""
        self.facts["capabilities"] = {"hashing_file": self.hashing_file, "peekclong": self.peek}

    def remote_digests(self, remotes: Sequence[str]) -> list[str | None]:
        if not self.hashing_file or not remotes:
            return [None] * len(remotes)
        log = self.plumbing("digests", _hash_code(remotes))
        return [
            (value.lower() if re.fullmatch(r"[0-9A-Fa-f]{64}", value or "") else None)
            for value in (_oda_value(log, f"SHA256 {n}") for n in range(1, len(remotes) + 1))
        ]

    def remote_sizes(self, remotes: Sequence[str]) -> list[int | None]:
        if not remotes:
            return []
        log = self.plumbing("sizes", _size_code(remotes))
        sizes: list[int | None] = []
        for number in range(1, len(remotes) + 1):
            value = _oda_value(log, f"SIZE {number}") or ""
            sizes.append(int(value) if value.isdigit() else None)
        return sizes

    def upload_files(self, files: Sequence[tuple[str, bytes, str]]) -> None:
        """Upload ``(label, bytes, remote)`` triples, each confirmed on the SAS side.

        The SAS-side SHA-256 comes from HASHING_FILE when the session allows it; otherwise each file
        is downloaded back and hashed locally (AAP 0.5.2). A mismatch is refused.
        """
        for label, data, remote in files:
            name = self.scratch(Path(remote).name)
            self.transfer.create(name, data)
            try:
                result = self.op(
                    f"upload:{label}", self.sas.upload, self.transfer.join(name), remote, False
                )
            finally:
                self.transfer.unlink(name)
            if not isinstance(result, dict) or not result.get("Success"):
                raise _refuse(f"the upload of {label} failed")
            if not self.uploads and not self.facts.get("capabilities"):
                self.probe_capabilities(remote, _sha256(data), peek=self.role != "control")
            self.uploads.append(_Transfer(label, remote, _sha256(data), len(data), None, None, ""))
        remotes = [transfer.remote for transfer in self.uploads]
        digests = self.remote_digests(remotes)
        sizes = self.remote_sizes(remotes)
        for transfer, digest, size in zip(self.uploads, digests, sizes, strict=True):
            if digest is None:
                digest = _sha256(self.fetch(transfer.remote, f"verify:{transfer.name}"))
                transfer.method = "downloaded back"
            else:
                transfer.method = "HASHING_FILE"
            transfer.remote_sha256 = digest
            transfer.remote_bytes = size
            if digest != transfer.sha256 or size != transfer.bytes:
                raise _refuse(
                    f"the SAS-side copy of {transfer.name} differs from the bytes uploaded"
                )

    def download_files(self, wanted: Sequence[tuple[str, str]]) -> list[str]:
        """Download each present ``(local name, remote path)``; return the names found absent.

        Each file's SAS-side size is read first; its SHA-256 comes from HASHING_FILE when the
        session allows it, otherwise from a second, independent download. Any disagreement with the
        local bytes is refused.
        """
        sizes = self.remote_sizes([remote for _, remote in wanted])
        present = [
            (name, remote, size)
            for (name, remote), size in zip(wanted, sizes, strict=True)
            if size is not None
        ]
        digests = self.remote_digests([remote for _, remote, _ in present])
        for (name, remote, size), digest in zip(present, digests, strict=True):
            data = self.fetch(remote, name)
            method = "HASHING_FILE"
            if digest is None:
                digest = _sha256(self.fetch(remote, f"second:{name}"))
                method = "second download"
            transfer = _Transfer(name, remote, _sha256(data), len(data), digest, size, method)
            if digest != transfer.sha256 or size != transfer.bytes:
                raise _refuse(f"the download of {name} does not match its SAS-side file")
            self.save(name, data, origin="download", transfer=transfer)
        return [name for (name, _), size in zip(wanted, sizes, strict=True) if size is None]

    # --- records ------------------------------------------------------------------------------------

    def record(self, status: str) -> dict[str, Any]:
        return {
            "status": status,
            "oda_home_known": self.oda_home is not None,
            "uploads": [transfer.record(self.redactor) for transfer in self.uploads],
            "files": dict(sorted(self.files.items())),
            "jobs": dict(self.jobs),
            "facts": self.facts,
        }

    def checkpoint(self, status: str) -> None:
        """Write the attempt's capture_result.json as it stands (temp file plus os.replace)."""
        record = dict(self.spec["record"])
        record.update(self.record(status))
        _write_record(self.attempt, _CAPTURE_RESULT, record, self.redactor)

    def finish(self, status: str) -> None:
        if self.setup_logs:
            self.save_text(_SETUP_LOG, "\n".join(self.setup_logs))
            self.setup_logs = []
        _write_record(self.attempt, _WORKER_RESULT, self.record(status), self.redactor)


_HOSTNAME = re.compile(r"^NOTE: \(WPCT ODA\) .*\bSYSHOSTNAME=(?P<host>\S+)")


def _hostname(text: str) -> str | None:
    """The last ``SYSHOSTNAME=`` the driver's records in ``text`` state."""
    hosts = [match["host"] for line in _log_lines(text) if (match := _HOSTNAME.match(line))]
    return hosts[-1] if hosts else None


_JAVA_VERSION = re.compile(
    r'version "(?P<major>\d+)(?:\.(?P<minor>\d+))?(?:\.(?P<patch>\d+))?(?:_(?P<update>\d+))?'
)


def _java_supported(line: str) -> bool:
    """Whether a ``java -version`` line names Java 1.8.0_162 or later."""
    match = _JAVA_VERSION.search(line)
    if match is None:
        return False
    major, minor, update = (int(match[key] or 0) for key in ("major", "minor", "update"))
    if major >= 9:
        return True
    return major == 1 and (minor > 8 or (minor == 8 and update >= _MIN_JAVA_UPDATE))


def _write_record(
    directory: _Dir, name: str, record: Mapping[str, Any], redactor: _Redactor
) -> None:
    """Write a JSON record (mode 0600); one that would hold an identity or secret is withheld."""
    data = _json_bytes(record)
    hits = redactor.identity_hits(data)
    if hits:
        raise _refuse(f"{name} would hold {', '.join(hits)} and is withheld")
    directory.replace(name, data, _RECORD_MODE)


def _repo_folders() -> list[str]:
    """The SAS-side ``repo/`` folders the uploaded files need, parents first."""
    folders: list[str] = []
    for relative in (_PROGRAM_SAS, _MACRO_SAS[0], _advs_relative(RepoPaths.checkout())):
        parts = ["repo", *relative.split("/")[:-1]]
        for depth in range(1, len(parts) + 1):
            folder = "/".join(parts[:depth])
            if folder not in folders:
                folders.append(folder)
    return folders


def _repo_uploads(worker: _Worker) -> list[tuple[str, bytes, str]]:
    """The 17 repository files, program first, as ``(label, bytes, remote path)``."""
    relatives = [_PROGRAM_SAS, *_MACRO_SAS, _advs_relative(RepoPaths.checkout())]
    return [
        (relative, _read_tree(worker.source, relative), worker.remote(f"repo/{relative}"))
        for relative in relatives
    ]


def _instrumented_downloads(role: str) -> list[tuple[str, str]]:
    """``(local name, path below the attempt folder)`` of every file a run of ``role`` keeps."""
    items = [
        (_CAPTURE_LOG, f"work/{_CAPTURE_LOG}"),
        (_CAPTURE_LST, f"work/{_CAPTURE_LST}"),
        (_STAGED_SAS, f"work/{_STAGED_SAS}"),
    ]
    for _role, table, _stratum in _FINAL_TABLES if role == "final" else _BASELINE_TABLES:
        items.append((_native_name(table), f"work/capture/{_native_name(table)}"))
        items.append((_hex16_name(table), f"hex16/{_hex16_name(table)}"))
    for table in _LOADER_TABLES:
        items.append((_csv_name(table), f"work/csv/{_csv_name(table)}"))
    if role == "final":
        for table in _HEX16_JOB_CSV_TABLES:
            items.append((_csv_name(table), f"hex16/{_csv_name(table)}"))
    items.append((_COLUMNS_CSV, f"hex16/{_COLUMNS_CSV}"))
    return items


def _worker_probe(worker: _Worker) -> None:
    worker.check_config()
    worker.connect()
    worker.setup()
    result = worker.submit("probe", _probe_code())
    worker.save_text(_PROBE_LOG, result["LOG"])


def _worker_control(worker: _Worker) -> None:
    worker.check_config()
    worker.connect()
    worker.setup()
    worker.layout([*_repo_folders(), "control"])
    assert worker.remote_attempt is not None
    program = _read_tree(worker.source, _PROGRAM_SAS)
    copy = _control_copy(program, worker.remote_attempt)
    problems = qualify.check_staged_diff(
        _copy_diff(program, copy, _CONTROL_SAS).decode("latin-1"), "control"
    )
    if problems:
        raise _refuse("the control copy is refused: " + "; ".join(problems))
    worker.upload_dir.create(_CONTROL_SAS, copy)
    worker.upload_files(
        [*_repo_uploads(worker), ("control copy", copy, worker.remote(f"control/{_CONTROL_SAS}"))]
    )
    worker.checkpoint("uploaded")
    result = worker.submit("control", _control_job_code(worker.remote_attempt))
    worker.save_text(_CONTROL_SESSION_LOG, result["LOG"])
    worker.download_files(
        [
            (_CONTROL_LOG, worker.remote(f"control/{_CONTROL_LOG}")),
            (_CONTROL_LST, worker.remote(f"control/{_CONTROL_LST}")),
        ]
    )
    worker.checkpoint("downloaded")


def _worker_instrumented(worker: _Worker) -> None:
    worker.check_config()
    worker.connect()
    worker.setup()
    worker.layout(_repo_folders())
    assert worker.remote_attempt is not None
    settings = _settings_copy(_read_tree(worker.source, _LAUNCHER), worker.remote_attempt)
    worker.upload_dir.create(_SETTINGS_SAS, settings)
    worker.upload_files(
        [*_repo_uploads(worker), ("settings copy", settings, worker.remote(_SETTINGS_SAS))]
    )
    worker.checkpoint("uploaded")
    result = worker.submit("launcher", _launcher_job_code(worker.remote_attempt))
    worker.save_text(_SESSION_LOG, result["LOG"])
    log = worker.plumbing("hex16 folder", _directories_code(worker.remote_attempt, ["hex16"]))
    if (_oda_value(log, "DIR hex16") or "").rstrip("/") != worker.remote("hex16"):
        raise _refuse("the SAS-side hex16 folder existed or could not be created")
    code = _hex16_job_code(
        worker.remote_attempt,
        worker.role,
        peek=worker.peek,
        cardinality=qualify.pinned_cardinality(RepoPaths.checkout()),
    )
    worker.save_text(_HEX16_LOG, worker.submit("hex16", code)["LOG"])
    worker.download_files(
        [(name, worker.remote(relative)) for name, relative in _instrumented_downloads(worker.role)]
    )
    worker.checkpoint("downloaded")


_WORKER_FLOWS: Mapping[str, Callable[[_Worker], None]] = {
    "probe": _worker_probe,
    "control": _worker_control,
    "instrumented": _worker_instrumented,
}


def _worker_main(spec_path: str, descriptor: int) -> int:
    """The worker process: run the attempt's SAS work, always closing the session."""
    os.set_inheritable(descriptor, False)
    events = _Events(descriptor)
    redactor = _environment_redactor()
    try:
        absolute = Path(spec_path)
        spec = json.loads(qualify.read_contained(absolute.parent, absolute.name))
        worker = _Worker(spec, events)
    except BaseException as exc:  # noqa: BLE001 - every failure is reported on the pipe
        events.emit(event="error", message=redactor.message(f"{type(exc).__name__}: {exc}"))
        return EXIT_REFUSED
    status, code = "failed", EXIT_REFUSED
    try:
        _WORKER_FLOWS[spec["mode"]](worker)
        status, code = "completed", EXIT_OK
    except BaseException as exc:  # noqa: BLE001 - the session is closed whatever failed
        events.emit(event="error", message=worker.redactor.message(f"{type(exc).__name__}: {exc}"))
    finally:
        try:
            worker.teardown()
        except BaseException as exc:  # noqa: BLE001
            events.emit(event="error", message=worker.redactor.message(f"teardown: {exc}"))
            status, code = "failed", EXIT_REFUSED
        try:
            worker.finish(status)
        except BaseException as exc:  # noqa: BLE001
            events.emit(event="error", message=worker.redactor.message(f"record: {exc}"))
            code = EXIT_REFUSED
    return code


# --- Supervision: deadlines on every worker operation (parent side) -------------------------------


@dataclass
class _Supervision:
    """What the parent observed of one worker run."""

    exit_code: int | None = None
    timed_out: str | None = None
    operations: list[dict[str, Any]] = field(default_factory=list)
    errors: list[str] = field(default_factory=list)
    info: dict[str, Any] = field(default_factory=dict)


def _deadline(op: str, job_seconds: int) -> float:
    if op == "connect":
        return _CONNECT_SECONDS
    if op == "teardown":
        return _TEARDOWN_SECONDS
    if op.startswith(("upload:", "download:")):
        return _TRANSFER_SECONDS
    if op.startswith("submit:"):
        return job_seconds
    return _GAP_SECONDS


def _stop(process: subprocess.Popen) -> None:
    """SIGTERM to the worker's process group, SIGKILL 30 s later, then reap for at most 30 s."""
    for sig, grace in ((signal.SIGTERM, _KILL_GRACE_SECONDS), (signal.SIGKILL, _REAP_SECONDS)):
        try:
            os.killpg(process.pid, sig)
        except ProcessLookupError:
            break
        try:
            process.wait(timeout=grace)
        except subprocess.TimeoutExpired:
            continue
        if sig == signal.SIGTERM:
            # The worker is gone; its SAS client (Java) may not be, so the group is killed too.
            try:
                os.killpg(process.pid, signal.SIGKILL)
            except ProcessLookupError:
                pass
            break


def _supervise(attempt: _Dir, job_seconds: int) -> _Supervision:
    """Run the worker on the attempt's job spec and enforce the deadline of every operation."""
    seen = _Supervision()
    read_end, write_end = os.pipe()
    log_fd = os.open(_WORKER_LOG, _CREATE_FLAGS, _RECORD_MODE, dir_fd=attempt.fd)
    try:
        process = subprocess.Popen(
            [
                sys.executable,
                str(Path(__file__).resolve()),
                _WORKER_FLAG,
                attempt.join(_JOB_SPEC),
                str(write_end),
            ],
            stdin=subprocess.DEVNULL,
            stdout=log_fd,
            stderr=log_fd,
            pass_fds=(write_end,),
            start_new_session=True,
            cwd=str(_PROJECT_DIR),
        )
    finally:
        os.close(write_end)
        os.close(log_fd)
    buffer = b""
    current: str | None = None
    last = "the start of the worker"
    deadline = time.monotonic() + _GAP_SECONDS
    try:
        while True:
            remaining = deadline - time.monotonic()
            if remaining <= 0:
                seen.timed_out = current or f"the gap after {last}"
                _stop(process)
                return seen
            ready, _, _ = select.select([read_end], [], [], min(remaining, 5.0))
            if not ready:
                continue
            chunk = os.read(read_end, 65536)
            if not chunk:
                break
            buffer += chunk
            while b"\n" in buffer:
                line, buffer = buffer.split(b"\n", 1)
                try:
                    event = json.loads(line.decode("utf-8"))
                except (UnicodeDecodeError, ValueError):
                    seen.errors.append("the worker wrote an unreadable event")
                    continue
                kind, op = event.get("event"), str(event.get("op", ""))
                now = time.monotonic()
                if kind == "start":
                    current = op
                    deadline = now + _deadline(op, job_seconds)
                elif kind == "end":
                    seen.operations.append(
                        {
                            "op": op,
                            "ok": bool(event.get("ok")),
                            "seconds": event.get("seconds"),
                            "error": event.get("error"),
                        }
                    )
                    current, last = None, op
                    deadline = now + _GAP_SECONDS
                elif kind == "error":
                    seen.errors.append(str(event.get("message", "")))
                elif kind == "info":
                    seen.info.update({k: v for k, v in event.items() if k not in ("event", "op")})
        try:
            seen.exit_code = process.wait(timeout=_GAP_SECONDS)
        except subprocess.TimeoutExpired:
            seen.timed_out = f"the exit of the worker after {last}"
            _stop(process)
        else:
            # Nothing of the worker's group may outlive the attempt.
            try:
                os.killpg(process.pid, signal.SIGKILL)
            except ProcessLookupError:
                pass
        return seen
    finally:
        os.close(read_end)


# --- An attempt's verified files, and capture acceptance through wpct.qualify ----------------------


@dataclass(frozen=True)
class _Condition:
    """One acceptance condition with the problems qualify found; none means it holds."""

    name: str
    problems: tuple[str, ...]

    @property
    def ok(self) -> bool:
        return not self.problems

    def record(self) -> dict[str, Any]:
        return {"name": self.name, "ok": self.ok, "reasons": list(self.problems)}


class _Attempt:
    """An attempt's capture_result.json and download/ files, each re-hashed on reading.

    The session home is read back from the attempt's own raw setup log, so a later run can redact
    the attempt's texts without a session.
    """

    def __init__(self, root: _Dir, attempt_id: str) -> None:
        self.attempt_id = _validate_id(attempt_id, "a bound attempt identifier")
        self.directory = _open_attempt(root, attempt_id)
        try:
            self.record: dict[str, Any] = json.loads(self.directory.read(_CAPTURE_RESULT))
            listed = self.record.get("files")
            if not isinstance(listed, dict):
                raise _refuse(f"attempt {attempt_id} records no files")
            self.raw: dict[str, bytes] = {}
            with self.directory.child(_DOWNLOAD) as download:
                for name, entry in listed.items():
                    data = download.read(name)
                    if _sha256(data) != entry.get("sha256") or len(data) != entry.get("bytes"):
                        raise _refuse(f"{name} of attempt {attempt_id} differs from its record")
                    self.raw[name] = data
        except (OSError, ValueError, InputDataError) as exc:
            self.directory.close()
            if isinstance(exc, InputDataError):
                raise
            raise _refuse(f"attempt {attempt_id} cannot be read: {type(exc).__name__}") from None
        setup = self.raw.get(_SETUP_LOG, b"").decode("latin-1")
        home = _oda_value(setup, "HOME")
        self.redactor = _environment_redactor(root.path).with_session(
            home.rstrip("/") if home else None
        )

    @property
    def role(self) -> str:
        return str(self.record.get("role", ""))

    def path(self, name: str) -> str:
        return f"{self.directory.join(_DOWNLOAD)}/{name}"

    def text(self, name: str) -> str | None:
        """The redacted text of a downloaded file, as it would be committed (Latin-1 view)."""
        data = self.raw.get(name)
        return None if data is None else self.redactor.data(data).decode("latin-1")

    def upload(self, name: str) -> bytes | None:
        with self.directory.child(_UPLOAD) as upload:
            return upload.read(name) if upload.exists(name) else None

    def source(self, relative: str) -> bytes:
        with self.directory.child(_SOURCE) as source:
            return _read_tree(source, relative)

    def native(self, table: str) -> qualify.NativeTable | None:
        if _native_name(table) not in self.raw:
            return None
        try:
            return qualify._read_native(self.path(_native_name(table)))
        except Exception:  # noqa: BLE001 - an unreadable native file is a reported condition
            return None

    def hex_table(self, role: str, table: str) -> tuple[qualify.HexTable | None, tuple[str, ...]]:
        data = self.raw.get(_hex16_name(table))
        if data is None:
            return None, (f"{_hex16_name(table)} is missing",)
        return qualify.parse_hex16_file(data, _spec(role).key)

    def close(self) -> None:
        self.directory.close()


def _control_conditions(control: _Attempt) -> list[_Condition]:
    """Control acceptance (AAP 0.5.6), recomputed from the control's own logs and listing."""
    names = (_CONTROL_SESSION_LOG, _CONTROL_LOG, _CONTROL_LST, _CONTROL_DIFF)
    texts = {name: control.text(name) for name in names}
    missing = tuple(f"{name} is missing" for name, text in texts.items() if text is None)
    if missing:
        return [_Condition("control files", missing)]
    return [
        _Condition("control files", ()),
        _Condition(
            "control staged copy", qualify.check_staged_diff(texts[_CONTROL_DIFF], "control")
        ),
        _Condition(
            "control acceptance",
            qualify.control_accepted(
                texts[_CONTROL_SESSION_LOG],
                texts[_CONTROL_LOG],
                texts[_CONTROL_LST],
                paths=RepoPaths.checkout(),
            ),
        ),
        _Condition("control environment", _environment_problems(texts[_CONTROL_LOG])),
    ]


def _environment_problems(program_log: str) -> tuple[str, ...]:
    environment = _environment(program_log)
    missing = [
        key for key in ("sysvlong", "sysencoding", "encoding", "locale") if not environment[key]
    ]
    problems = (
        [f"the program log's environment record lacks {', '.join(missing)}"] if missing else []
    )
    if str(environment["sysencoding"] or "").lower() != _SESSION_ENCODING:
        problems.append(f"SYSENCODING is not {_SESSION_ENCODING}")
    return tuple(problems)


def _numeric_columns(role: str, header: Sequence[str]) -> list[str]:
    """The CSV columns qualify counts digits in: numeric in the reference table shape."""
    spec = _spec(role)
    return [
        name
        for name in header
        if spec.column_type(name) == "num"
        or (spec.extra_numeric and spec.column_type(name) is None)
    ]


def _role_tables(role: str) -> tuple[tuple[str, str, str], ...]:
    return _FINAL_TABLES if role == "final" else _BASELINE_TABLES


def _catalog(data: bytes | None) -> dict[str, list[qualify.NativeColumn]]:
    """The HEX16 job's ``dictionary.columns`` export, by upper-cased member name."""
    columns: dict[str, list[qualify.NativeColumn]] = {}
    if data is None:
        return columns
    header, records = qualify._parse_csv(data)
    for record in records:
        value = dict(zip(header, record, strict=True))
        columns.setdefault(value["memname"].upper(), []).append(
            qualify.NativeColumn(value["name"], value["type"], int(value["length"]))
        )
    return columns


def _instrumented_conditions(
    capture: _Attempt, control: _Attempt, baseline: _Attempt | None
) -> list[_Condition]:
    """Every capture-acceptance condition of a baseline or final run (AAP 0.5.6), via qualify."""
    role = capture.role
    conditions: list[_Condition] = []
    names = (_SESSION_LOG, _CAPTURE_LOG, _CAPTURE_LST, _HEX16_LOG, _STAGED_DIFF, _SETTINGS_DIFF)
    texts = {name: capture.text(name) for name in names}
    missing = [name for name, text in texts.items() if text is None]
    conditions.append(
        _Condition("logs, listing and diffs", tuple(f"{n} is missing" for n in missing))
    )
    if missing:
        return conditions
    session, program, listing, hex16 = (
        texts[_SESSION_LOG],
        texts[_CAPTURE_LOG],
        texts[_CAPTURE_LST],
        texts[_HEX16_LOG],
    )
    conditions.append(_Condition("completion", qualify.completion_status(session)))
    errors = {
        name: len(qualify.error_lines(text))
        for name, text in (("session", session), ("program", program), ("HEX16", hex16))
    }
    conditions.append(
        _Condition(
            "no ERROR lines",
            tuple(
                f"{count} lines beginning ERROR stand in the {name} log"
                for name, count in errors.items()
                if count
            ),
        )
    )
    conditions.append(
        _Condition(
            "no row-count warnings",
            tuple(
                f"the {name} log holds {len(qualify.row_count_warnings(text))} row-count warnings"
                for name, text in (("session", session), ("program", program), ("HEX16", hex16))
                if qualify.row_count_warnings(text)
            ),
        )
    )
    cardinality = qualify.pinned_cardinality(RepoPaths.checkout())
    catalog = _catalog(capture.raw.get(_COLUMNS_CSV))
    row_problems: list[str] = []
    hex_problems: list[str] = []
    length_problems: list[str] = []
    for spec_role, table, stratum in _role_tables(role):
        expected = _spec(spec_role).expected_rows(cardinality, stratum or None)
        native = capture.native(table)
        hex_table, problems = capture.hex_table(spec_role, table)
        hex_problems.extend(f"{table}: {problem}" for problem in problems)
        if native is None:
            row_problems.append(f"{table}: the native file is missing or unreadable")
        elif len(native.frame) != expected:
            row_problems.append(
                f"{table}: the native file has {len(native.frame)} rows, not {expected}"
            )
        if hex_table is not None and hex_table.rows != expected:
            row_problems.append(
                f"{table}: the HEX16 file has {hex_table.rows} rows, not {expected}"
            )
        if native is not None and list(native.columns) != catalog.get(table.upper(), []):
            length_problems.append(
                f"{table}: the native names, types or storage widths differ from dictionary.columns"
            )
    conditions.append(_Condition("row counts", tuple(row_problems)))
    conditions.append(_Condition("HEX16 files", tuple(hex_problems)))
    conditions.append(_Condition("storage lengths", tuple(length_problems)))
    csv_problems: list[str] = []
    csv_tables = [*_LOADER_TABLES, *(_HEX16_JOB_CSV_TABLES if role == "final" else ())]
    for table in csv_tables:
        data = capture.raw.get(_csv_name(table))
        if data is None:
            csv_problems.append(f"{_csv_name(table)} is missing")
            continue
        try:
            header = qualify._parse_csv(data)[0]
        except ValueError as exc:
            csv_problems.append(f"{_csv_name(table)} {exc}")
            continue
        csv_problems.extend(
            f"{_csv_name(table)}: {problem}"
            for problem in qualify.check_csv_bytes(data, _numeric_columns(table, header))
        )
    conditions.append(_Condition("CSV digits and ASCII", tuple(csv_problems)))
    if role == "final":
        decoder_hex, _ = capture.hex_table("decoder_check", "decoder_check")
        rows = (
            {}
            if decoder_hex is None
            else dict(
                zip(
                    (key[0] for key in decoder_hex.keys),
                    decoder_hex.pattern_column("VALUE") or (),
                    strict=False,
                )
            )
        )
        _table, problems = qualify.build_decoder_table(rows, capture.native("decoder_check"))
        conditions.append(_Condition("decoder check", problems))
        conditions.append(
            _Condition(
                "staged copy only observes",
                qualify.check_staged_diff(texts[_STAGED_DIFF], "instrumented"),
            )
        )
    conditions.append(_Condition("settings copy", _settings_condition(capture)))
    agreement = list(
        qualify.control_agreement(
            program,
            control.text(_CONTROL_LOG) or "",
            capture_attempt=capture.attempt_id,
            control_attempt=control.attempt_id,
        )
    )
    agreement.extend(qualify.listing_agreement(listing, control.text(_CONTROL_LST) or ""))
    conditions.append(_Condition("control agreement", tuple(agreement)))
    warnings = _warnings(capture, control)
    conditions.append(
        _Condition(
            "no rejecting warnings",
            tuple(
                f"{len(warnings.rejecting)} warnings reject the capture"
                for _ in [0]
                if warnings.rejecting
            ),
        )
    )
    if role == "final":
        if baseline is None:
            conditions.append(_Condition("baseline agreement", ("no baseline is bound",)))
        else:
            mine = {name: capture.hex_table(name, name)[0] for name in _LOADER_TABLES}
            theirs = {name: baseline.hex_table(name, name)[0] for name in _LOADER_TABLES}
            conditions.append(
                _Condition("baseline agreement", qualify.baseline_agreement(mine, theirs))
            )
    environment = _environment(program)
    problems = list(_environment_problems(program))
    if environment["wpct_numfmt"] != _NUMFMT:
        problems.append(f"the launcher did not run with WPCT_NUMFMT={_NUMFMT}")
    if _hostname(hex16) is None:
        problems.append("the HEX16 log holds no SYSHOSTNAME record")
    conditions.append(_Condition("environment", tuple(problems)))
    return conditions


def _warnings(capture: _Attempt, control: _Attempt) -> qualify.WarningClasses:
    return qualify.classify_warnings(
        session_log=capture.text(_SESSION_LOG) or "",
        program_log=capture.text(_CAPTURE_LOG) or "",
        hex16_log=capture.text(_HEX16_LOG) or "",
        control_program_log=control.text(_CONTROL_LOG),
        capture_attempt=capture.attempt_id,
        control_attempt=control.attempt_id,
    )


def _settings_condition(capture: _Attempt) -> tuple[str, ...]:
    """The settings copy as uploaded against the committed launcher and the recorded raw diff."""
    uploaded = capture.upload(_SETTINGS_SAS)
    raw_diff = capture.raw.get(_SETTINGS_DIFF)
    if uploaded is None or raw_diff is None:
        return ("the settings copy or its diff is missing",)
    launcher = capture.source(_LAUNCHER)
    tested = str(capture.record.get("git_sha_tested", ""))
    if qualify.blob_sha256(tested, _LAUNCHER, RepoPaths.checkout().repo_root) != _sha256(launcher):
        return ("the launcher the attempt used is not the committed blob at its revision",)
    return tuple(qualify._settings_problems(launcher, uploaded, raw_diff, _NUMFMT))


def _probe_conditions(probe_log: str | None) -> list[_Condition]:
    if probe_log is None:
        return [_Condition("probe log", ("the probe job wrote no log",))]
    lines = qualify._text_lines(probe_log)
    records = [
        line for line in lines if line.startswith("NOTE: (WPCT ODA) Probe finished with SYSCC=")
    ]
    finished = (
        ()
        if records and records[-1].endswith("SYSCC=0")
        else ("the probe job did not finish with SYSCC=0",)
    )
    errors = qualify.error_lines(probe_log)
    read = _oda_value(probe_log, "Probe GLM Number of Observations Read")
    return [
        _Condition("probe completion", finished),
        _Condition("no ERROR lines", (f"{len(errors)} lines beginning ERROR",) if errors else ()),
        _Condition(
            "probe GLM", () if read == "2" else ("the GLM step did not read 2 observations",)
        ),
    ]


# --- Staging an accepted final capture: the golden folder and the external store ------------------

#: Each committed text role: its path in the golden folder and its file in the attempt's download/.
_GOLDEN_TEXT: Mapping[tuple[str, str], tuple[str, str]] = {
    ("final", "session_log"): (f"logs/{_SESSION_LOG}", _SESSION_LOG),
    ("final", "program_log"): (f"logs/{_CAPTURE_LOG}", _CAPTURE_LOG),
    ("final", "program_listing"): (f"logs/{_CAPTURE_LST}", _CAPTURE_LST),
    ("final", "hex16_log"): (f"logs/{_HEX16_LOG}", _HEX16_LOG),
    ("final", "staged_diff"): (f"logs/{_STAGED_DIFF}", _STAGED_DIFF),
    ("final", "launcher_settings_diff"): (f"logs/{_SETTINGS_DIFF}", _SETTINGS_DIFF),
    ("final", "launcher_instrumentation_diff"): (
        f"logs/{_INSTRUMENTATION_DIFF}",
        _INSTRUMENTATION_DIFF,
    ),
    ("control", "control_session_log"): (f"control/{_CONTROL_SESSION_LOG}", _CONTROL_SESSION_LOG),
    ("control", "control_program_log"): (f"control/{_CONTROL_LOG}", _CONTROL_LOG),
    ("control", "control_listing"): (f"control/{_CONTROL_LST}", _CONTROL_LST),
    ("control", "control_staged_diff"): (f"control/{_CONTROL_DIFF}", _CONTROL_DIFF),
    ("baseline", "baseline_session_log"): (
        f"baseline/{PROGRAM}_baseline_session.log",
        _SESSION_LOG,
    ),
    ("baseline", "baseline_program_log"): (f"baseline/{PROGRAM}_baseline.log", _CAPTURE_LOG),
    ("baseline", "baseline_listing"): (f"baseline/{PROGRAM}_baseline.lst", _CAPTURE_LST),
}
_EXTERNAL_COLUMNS = "external_columns.csv"
_EVIDENCE_INDEX = "evidence_index.csv"
_MANIFEST = "manifest.json"
_EVIDENCE_JSON = "recomputation_evidence.json"
_FINDINGS_CSV = "triage_findings.csv"
_TABLE_FORMATS = ("sas7bdat", "csv", "hex16")
_SUBJECT_COLUMNS = ("STUDYID", "USUBJID")
_CSV_KEYS = {
    "external_columns": ["role", "run", "table", "stratum", "column"],
    "triage_findings": ["quantity_id", "paramcd", "atptn", "stage", "outcome"],
}


@dataclass
class _Entry:
    """One evidence-index row of the stage, with the bytes it binds."""

    binding: qualify.EvidenceBinding
    attempt_id: str
    path: str
    data: bytes
    raw: bytes | None = None
    rows: int | None = None
    columns: list[dict[str, Any]] | None = None
    keys: list[str] | None = None

    def index_row(self) -> list[str]:
        values = {
            "role": self.binding.role,
            "run": self.binding.run,
            "attempt_id": self.attempt_id,
            "table": self.binding.table,
            "format": self.binding.format,
            "stratum": self.binding.stratum,
            "path": self.path,
            "bytes": str(len(self.data)),
            "sha256": _sha256(self.data),
            "raw_sha256": "" if self.raw is None else _sha256(self.raw),
            "rows": "" if self.rows is None else str(self.rows),
            "committed": "true" if self.binding.committed else "false",
            "subject_scan": "pass",
        }
        return [values[column] for column in qualify.EVIDENCE_INDEX_COLUMNS]

    def manifest_entry(self) -> dict[str, Any]:
        if not self.binding.committed:
            return {
                "committed": False,
                "bytes": len(self.data),
                "sha256": _sha256(self.data),
                "rows": self.rows,
            }
        return {
            "path": self.path,
            "bytes": len(self.data),
            "sha256": _sha256(self.data),
            "rows": self.rows,
            "format": self.binding.format,
            "keys": list(self.keys or []),
            "columns": list(self.columns or []),
            "committed": True,
        }


def _csv_bytes(header: Sequence[str], rows: Iterable[Sequence[str]]) -> bytes:
    """An ASCII CSV with one header row, comma separators and LF line ends."""
    buffer = io.StringIO()
    writer = csv.writer(buffer, lineterminator="\n")
    writer.writerow(header)
    writer.writerows(rows)
    return buffer.getvalue().encode("ascii")


def _text_columns(data: bytes) -> list[dict[str, Any]]:
    """Column metadata of a CSV that is no SAS table: character, as wide as its widest field."""
    header, records = qualify._parse_csv(data)
    return [
        {
            "name": name,
            "type": "char",
            "length": max([1, len(name), *(len(record[position]) for record in records)]),
        }
        for position, name in enumerate(header)
    ]


def _table_columns(
    fmt: str, data: bytes, native: qualify.NativeTable, key: Sequence[str]
) -> list[dict[str, Any]]:
    """Column metadata of one table file: the native names, SAS types and storage widths.

    A HEX16 file's pattern columns hold 16 hex digits, so they are character columns of 16.
    """
    native_columns = {column.name.upper(): column for column in native.columns}
    if fmt == "sas7bdat":
        return [{"name": c.name, "type": c.type, "length": c.length} for c in native.columns]
    keys = {name.upper() for name in key}
    columns = []
    for name in qualify._parse_csv(data)[0]:
        column = native_columns.get(name.upper())
        if fmt == "hex16" and name.upper() not in keys:
            columns.append({"name": name, "type": "char", "length": 16})
        elif column is not None:
            columns.append({"name": name, "type": column.type, "length": column.length})
        else:
            columns.append({"name": name, "type": "char", "length": max(1, len(name))})
    return columns


def _subject_values(final: _Attempt) -> frozenset[str]:
    native = final.native("css_anadata")
    if native is None:
        raise _refuse("the final css_anadata native file is unavailable for the subject scan")
    values: set[str] = set()
    for column in _SUBJECT_COLUMNS:
        name = next((c for c in native.frame.columns if str(c).upper() == column), None)
        if name is None:
            raise _refuse(f"the final css_anadata has no {column} column for the subject scan")
        values.update(str(value) for value in native.frame[name] if str(value).strip())
    return frozenset(values)


def _table_entry(binding: qualify.EvidenceBinding, attempt: _Attempt, final: _Attempt) -> _Entry:
    table = binding.table
    source = {"sas7bdat": _native_name, "csv": _csv_name, "hex16": _hex16_name}[binding.format](
        table
    )
    data = attempt.raw.get(source)
    if data is None:
        raise _refuse(f"the {binding.run} {table} {binding.format} file is missing")
    name = {"sas7bdat": f"{table}.sas7bdat", "csv": _csv_name(table), "hex16": _hex16_name(table)}[
        binding.format
    ]
    if binding.run == "baseline":
        name = f"baseline/{name}" if binding.committed else f"baseline_{name}"
    native = attempt.native(table) or final.native(table)
    if native is None:
        raise _refuse(f"the native {table} table is unavailable to describe its files")
    key = list(_spec("glm_input" if binding.role == "glm_input" else binding.role).key)
    rows = len(native.frame) if binding.format == "sas7bdat" else len(qualify._parse_csv(data)[1])
    columns = _table_columns(binding.format, data, native, key)
    return _Entry(binding, attempt.attempt_id, name, data, rows=rows, columns=columns, keys=key)


def _external_columns(final: _Attempt) -> bytes:
    rows = []
    for binding in _bindings("final", fmt="sas7bdat"):
        if binding.committed:
            continue
        native = final.native(binding.table)
        if native is None:
            raise _refuse(f"the native {binding.table} table is unavailable for the column catalog")
        for column in native.columns:
            rows.append(
                [
                    binding.role,
                    binding.run,
                    binding.table,
                    binding.stratum,
                    column.name,
                    column.type,
                    str(column.length),
                ]
            )
    return _csv_bytes(qualify.EXTERNAL_COLUMNS_COLUMNS, rows)


def _stage_entries(
    final: _Attempt,
    control: _Attempt,
    baseline: _Attempt,
    triage: Mapping[str, bytes] | None,
) -> list[_Entry]:
    attempts = {"final": final, "control": control, "baseline": baseline}
    entries: list[_Entry] = []
    for binding in qualify.REQUIRED_EVIDENCE:
        attempt = attempts[binding.run]
        if binding.condition == "evidence":
            if triage is None:
                continue
            name = _EVIDENCE_JSON if binding.role == "recomputation_evidence" else _FINDINGS_CSV
            data = triage[name]
            entry = _Entry(binding, final.attempt_id, name, data)
            if binding.format == "csv":
                entry.rows = len(qualify._parse_csv(data)[1])
                entry.columns = _text_columns(data)
                entry.keys = list(_CSV_KEYS[binding.role])
            entries.append(entry)
        elif binding.role == "external_columns":
            data = _external_columns(final)
            entries.append(
                _Entry(
                    binding,
                    final.attempt_id,
                    _EXTERNAL_COLUMNS,
                    data,
                    rows=len(qualify._parse_csv(data)[1]),
                    columns=_text_columns(data),
                    keys=list(_CSV_KEYS["external_columns"]),
                )
            )
        elif binding.role == "launcher_uploaded":
            uploaded = final.upload(_SETTINGS_SAS)
            if uploaded is None:
                raise _refuse("the uploaded settings copy of the final capture is missing")
            entries.append(_Entry(binding, final.attempt_id, _UPLOADED_LAUNCHER, uploaded))
        elif binding.format == "text":
            path, name = _GOLDEN_TEXT[(binding.run, binding.role)]
            raw = attempt.raw.get(name)
            if raw is None:
                raise _refuse(f"the {binding.run} {binding.role} file {name} is missing")
            entries.append(
                _Entry(binding, attempt.attempt_id, path, attempt.redactor.data(raw), raw)
            )
        else:
            entries.append(_table_entry(binding, attempt, final))
    return entries


def _scan_entries(entries: Sequence[_Entry], redactor: _Redactor) -> list[str]:
    """The secret and subject scan of every staged file; each problem withholds its file."""
    problems = []
    for entry in entries:
        shown = entry.path
        if redactor.password_hit(entry.data) or (
            entry.raw is not None and redactor.password_hit(entry.raw)
        ):
            problems.append(f"{shown} holds the SODA_PASSWORD value")
        if not entry.binding.committed:
            continue
        if entry.raw is not None and not qualify.consistent_substitution(
            entry.data.decode("latin-1"), entry.raw.decode("latin-1")
        ):
            problems.append(f"{shown} is no consistent substitution of its raw copy")
        hits = [hit for hit in redactor.identity_hits(entry.data) if hit != "SODA_PASSWORD"]
        if hits:
            problems.append(f"{shown} holds {', '.join(hits)}")
        subjects = redactor.subject_hits(entry.data)
        if subjects:
            problems.append(f"{shown} holds {subjects} subject values of css_anadata")
        names = [column["name"].upper() for column in entry.columns or []]
        if any(column in names for column in _SUBJECT_COLUMNS):
            problems.append(f"{shown} has a STUDYID or USUBJID column")
    return problems


def _manifest(
    final: _Attempt,
    control: _Attempt,
    baseline: _Attempt,
    entries: Sequence[_Entry],
    index: bytes,
    extra_commands: Sequence[str],
) -> dict[str, Any]:
    """``manifest.json`` (schema version 1), built from the staged bytes and the bound attempts."""
    program = final.text(_CAPTURE_LOG) or ""
    listing = final.text(_CAPTURE_LST) or ""
    session = final.text(_SESSION_LOG) or ""
    hex16 = final.text(_HEX16_LOG) or ""
    environment = _environment(program)
    record = final.record
    bridge, problems = qualify.compute_bridge(program, listing, paths=RepoPaths.checkout())
    if bridge is None:
        raise _refuse("the historical bridge cannot be computed: " + "; ".join(problems))
    warnings = _warnings(final, control)
    errors = sum(len(qualify.error_lines(text)) for text in (session, program, hex16))
    session_entry = next(
        e for e in entries if (e.binding.run, e.binding.role) == ("final", "session_log")
    )
    files = [entry.manifest_entry() for entry in entries if entry.binding.format in _TABLE_FORMATS]
    index_header_rows = len(qualify._parse_csv(index)[1])
    files.append(
        {
            "path": _EVIDENCE_INDEX,
            "bytes": len(index),
            "sha256": _sha256(index),
            "rows": index_header_rows,
            "format": "csv",
            "keys": list(qualify._INDEX_KEYS),
            "columns": _text_columns(index),
            "committed": True,
        }
    )
    stage = f"<WORK_ROOT>/{final.attempt_id}/{_STAGE}"
    commands = [
        str(attempt.record.get("command", ""))
        for attempt in (control, baseline, final)
        if attempt.record.get("command")
    ]
    commands.extend(extra_commands)
    commands += [
        (
            f"mkdir -p reference/sas_exports/golden && cp -R {stage}/golden "
            f"reference/sas_exports/golden/{PROGRAM}"
        ),
        f'mkdir -p "$WPCT_EXTERNAL_EVIDENCE" && cp -R {stage}/external/. "$WPCT_EXTERNAL_EVIDENCE"/',
        'chmod -R a-w "$WPCT_EXTERNAL_EVIDENCE"',
        (
            f"python -m wpct qualify --program {PROGRAM} --references "
            f'reference/sas_exports/golden/{PROGRAM} --external-evidence "$WPCT_EXTERNAL_EVIDENCE"'
        ),
    ]
    facts = record.get("environment", {})
    manifest: dict[str, Any] = {
        "schema_version": 1,
        "program": PROGRAM,
        "run": {
            "run_id": f"{PROGRAM}-{record['started_utc']}",
            "attempt": final.attempt_id,
            "started_utc": record["started_utc"],
            "finished_utc": record["finished_utc"],
            "git_sha_tested": record["git_sha_tested"],
        },
        "sas": {
            "sysvlong": environment["sysvlong"],
            "sas_stat_release": environment["sas_stat_release"],
            "encoding": environment["sysencoding"],
            "host": _hostname(hex16),
            "options": {
                "wpct_numfmt": environment["wpct_numfmt"],
                "wpct_encoding": environment["wpct_encoding"],
                "ENCODING": environment["encoding"],
                "LOCALE": environment["locale"],
                "java_version": facts.get("java_version"),
                "saspy_version": facts.get("saspy_version"),
                "iom_host_configured": facts.get("iom_host_configured"),
            },
        },
        "python": {
            "version": facts.get("python_version"),
            "dependencies": record.get("dependencies", {}),
        },
        "inputs": {
            **{key: value for key, value in record["inputs"].items() if key != "launcher_sha256"},
            "launcher_sha256": record["inputs"]["launcher_sha256"],
        },
        "commands": commands,
        "log": {
            "path": session_entry.path,
            "sha256": _sha256(session_entry.data),
            "syscc": _completion_syscc(session),
            "error_count": errors,
            "warnings": list(warnings.expected),
        },
        "files": files,
        "bridge": bridge.as_manifest(),
    }
    evidence = next((e for e in entries if e.binding.role == "recomputation_evidence"), None)
    if evidence is not None:
        manifest["evidence"] = {"path": evidence.path, "sha256": _sha256(evidence.data)}
    problems = [reason.text for reason in qualify.validate_manifest(manifest)]
    if problems:
        raise _refuse("the staged manifest is invalid: " + "; ".join(problems))
    return manifest


def _build_stage(
    attempt: _Dir,
    final: _Attempt,
    control: _Attempt,
    baseline: _Attempt,
    triage: Mapping[str, bytes] | None,
    extra_commands: Sequence[str] = (),
) -> tuple[str, list[qualify.Reason]]:
    """Write a candidate stage below the attempt, then admit it with qualify in full scope.

    Returns the candidate's name and the admission reasons; the candidate is promoted to
    ``stage/`` by the caller only when no reason of failure-table rows 1-5 stands.
    """
    redactor = final.redactor.with_subjects(_subject_values(final))
    entries = _stage_entries(final, control, baseline, triage)
    problems = _scan_entries(entries, redactor)
    if problems:
        raise _refuse("staging withheld files: " + "; ".join(problems))
    rows = [entry.index_row() for entry in entries]
    index = _csv_bytes(qualify.EVIDENCE_INDEX_COLUMNS, rows)
    manifest = _json_bytes(_manifest(final, control, baseline, entries, index, extra_commands))
    for data, shown in ((index, _EVIDENCE_INDEX), (manifest, _MANIFEST)):
        hits = redactor.identity_hits(data)
        if hits or redactor.subject_hits(data):
            raise _refuse(
                f"staging withheld {shown}: it would hold {', '.join(hits) or 'subject values'}"
            )
    name = f"{_STAGE}.candidate-{secrets.token_hex(6)}"
    with (
        attempt.mkdir(name) as candidate,
        candidate.mkdir("golden") as golden,
        candidate.mkdir("external") as external,
    ):
        for entry in entries:
            target = golden if entry.binding.committed else external
            _write_tree(target, entry.path, entry.data, _STAGE_MODE)
            if entry.raw is not None:
                _write_tree(external, f"raw/{Path(entry.path).name}", entry.raw, _STAGE_MODE)
        golden.create(_EVIDENCE_INDEX, index, _STAGE_MODE)
        golden.create(_MANIFEST, manifest, _STAGE_MODE)
        admission = qualify.admit_references(
            golden.path,
            external_evidence=external.path,
            scope="full",
            paths=RepoPaths.checkout(),
        )
    return name, list(admission.reasons)


def _external_bytes(stage: _Dir) -> dict[str, bytes]:
    with stage.child("external") as external:
        return {
            relative: qualify.read_contained(external.path, relative)
            for relative in qualify.list_contained(external.path)
        }


# --- Binding the control and the baseline to an instrumented run (K19) ----------------------------

_ENVIRONMENT_KEYS = ("sysvlong", "sysencoding", "encoding", "locale")


def _same_environment(a: str, b: str) -> bool:
    first, second = _environment(a), _environment(b)
    return all(first[key] is not None and first[key] == second[key] for key in _ENVIRONMENT_KEYS)


def _bind_control(root: _Dir, control_id: str, inputs: Mapping[str, Any]) -> _Attempt:
    """The control attempt, re-hashed, its acceptance recomputed and its inputs this run's."""
    control = _Attempt(root, control_id)
    try:
        if control.role != "control":
            raise _refuse(f"attempt {control_id} is not a control run")
        failed = [problem for c in _control_conditions(control) for problem in c.problems]
        if failed:
            raise _refuse(f"the bound control {control_id} is not accepted: {'; '.join(failed)}")
        if _comparable_inputs(control.record.get("inputs")) != _comparable_inputs(inputs):
            raise _refuse(f"the bound control {control_id} ran on other inputs")
    except BaseException:
        control.close()
        raise
    return control


def _comparable_inputs(inputs: object) -> dict[str, Any] | None:
    if not isinstance(inputs, dict):
        return None
    return {key: inputs.get(key) for key in ("advs_xpt_sha256", "program_sha256", "macros")}


def _launcher_diff(old: str, new: str, repo: RepoPaths) -> bytes:
    """``git diff -U0 <old> <new> -- <launcher>``, the launcher instrumentation diff."""
    git = shutil.which("git")
    if git is None or not all(
        re.fullmatch(r"[0-9a-f]{40}|[0-9a-f]{64}", rev) for rev in (old, new)
    ):
        raise _refuse("the launcher instrumentation diff cannot be computed")
    completed = subprocess.run(
        [
            git,
            "-C",
            str(repo.repo_root),
            "diff",
            "--no-color",
            "--no-ext-diff",
            "-U0",
            old,
            new,
            "--",
            _LAUNCHER,
        ],
        stdin=subprocess.DEVNULL,
        capture_output=True,
        timeout=60,
        check=False,
    )
    if completed.returncode != 0:
        raise _refuse("git cannot diff the launcher between the baseline and this revision")
    return completed.stdout


def _bind_baseline(
    root: _Dir,
    baseline_id: str,
    control: _Attempt,
    inputs: Mapping[str, Any],
    git_sha: str,
    repo: RepoPaths,
) -> tuple[_Attempt, bytes]:
    """The baseline attempt and the launcher diff from its revision to this one (RUNBOOK §11)."""
    baseline = _Attempt(root, baseline_id)
    try:
        if baseline.role != "baseline":
            raise _refuse(f"attempt {baseline_id} is not a baseline run")
        failed = [
            problem
            for c in _instrumented_conditions(baseline, control, None)
            for problem in c.problems
        ]
        if failed:
            raise _refuse(f"the bound baseline {baseline_id} is not accepted: {'; '.join(failed)}")
        if _comparable_inputs(baseline.record.get("inputs")) != _comparable_inputs(inputs):
            raise _refuse(f"the bound baseline {baseline_id} ran on other inputs")
        if not _same_environment(
            baseline.text(_CAPTURE_LOG) or "", control.text(_CONTROL_LOG) or ""
        ):
            raise _refuse(f"the bound baseline {baseline_id} ran on another release or encoding")
        tested = str(baseline.record.get("git_sha_tested", ""))
        if not qualify.is_ancestor(tested, git_sha, repo.repo_root):
            raise _refuse(
                f"the revision of the bound baseline {baseline_id} is not an ancestor of HEAD"
            )
        diff = _launcher_diff(tested, git_sha, repo)
        runbook = qualify.read_contained(repo.repo_root, _RUNBOOK).decode("latin-1")
        if qualify._hunk_text(diff.decode("latin-1")) != qualify._runbook_hunks(runbook):
            raise _refuse(
                "the launcher diff from the baseline revision differs from RUNBOOK section 11"
            )
    except BaseException:
        baseline.close()
        raise
    return baseline, diff


# --- One attempt, from its preconditions to its record ---------------------------------------------


@dataclass
class _Run:
    """The state of one attempt the parent is running."""

    args: argparse.Namespace
    repo: RepoPaths
    root: _Dir
    attempt: _Dir
    record: dict[str, Any]
    redactor: _Redactor
    control: _Attempt | None = None
    baseline: _Attempt | None = None

    def write(self) -> None:
        _write_record(self.attempt, _CAPTURE_RESULT, self.record, self.redactor)

    def computed(self, name: str, data: bytes) -> None:
        """Save a file the parent derives (a diff) into download/ and list it in the record."""
        if self.redactor.password_hit(data):
            raise _refuse(f"{name} holds the SODA_PASSWORD value and is withheld")
        with self.attempt.child(_DOWNLOAD) as download:
            download.create(name, data)
        self.record["files"][name] = {
            "sha256": _sha256(data),
            "bytes": len(data),
            "origin": "computed",
        }


def _role(args: argparse.Namespace) -> str:
    if args.mode != "instrumented":
        return args.mode
    return "final" if args.baseline_attempt_id else "baseline"


def _command(argv: Sequence[str]) -> list[str]:
    script = Path(__file__).resolve()
    try:
        shown = script.relative_to(_PROJECT_DIR).as_posix()
    except ValueError:
        shown = script.name
    return ["python", shown, *argv]


def _start(args: argparse.Namespace, argv: Sequence[str], repo: RepoPaths) -> _Run:
    """Every precondition that needs no attempt directory, then the root and the attempt."""
    _require_environment(_REQUIRED_ENV)
    _check_authinfo()
    dependencies = _check_pins(repo)
    git_sha = None
    if args.mode != "probe":
        git_sha = _bind_to_head(repo)
        _check_input(args.input, repo)
    work_dir = args.work_dir
    if work_dir is None:
        temporary = Path(tempfile.gettempdir()).resolve()
        if _inside(temporary, repo.repo_root.resolve()):
            raise _refuse("the default --work-dir would lie inside the checkout")
        work_dir = tempfile.mkdtemp()
    root = _prepare_root(work_dir, repo)
    redactor = _environment_redactor(root.path)
    attempt_id = args.attempt_id or _utc_attempt_id()
    _validate_id(attempt_id, "--attempt-id")
    try:
        attempt = _create_attempt(root, attempt_id)
    except BaseException:
        root.close()
        raise
    record: dict[str, Any] = {
        "schema_version": 1,
        "program": PROGRAM,
        "mode": args.mode,
        "role": _role(args),
        "attempt_id": attempt_id,
        "command": redactor.text(shlex.join(_command(argv))),
        "control_attempt_id": args.control_attempt_id,
        "baseline_attempt_id": args.baseline_attempt_id,
        "git_sha_tested": git_sha,
        "timeout_seconds": args.timeout_seconds,
        "started_utc": _utc_now(),
        "finished_utc": None,
        "status": "starting",
        "exit_code": None,
        "environment": {
            "python_version": _python_version(),
            "saspy_version": dependencies.get("saspy"),
            "iom_host_configured": os.environ.get("SODA_IOM_HOST"),
        },
        "dependencies": dependencies,
        "inputs": None,
        "uploads": [],
        "files": {},
        "jobs": {},
        "operations": [],
        "timed_out": None,
        "conditions": [],
        "reasons": [],
    }
    return _Run(args, repo, root, attempt, record, redactor)


def _prepare_inputs(run: _Run) -> None:
    """Copy the HEAD-verified repository bytes into source/ and record their digests."""
    files = _source_files(run.repo, launcher=run.args.mode == "instrumented")
    with run.attempt.child(_SOURCE) as source:
        for relative, data in files.items():
            _write_tree(source, relative, data, _RECORD_MODE)
    inputs = _input_digests(files, run.repo)
    if _LAUNCHER in files:
        inputs["launcher_sha256"] = _sha256(files[_LAUNCHER])
    run.record["inputs"] = inputs


def _bind(run: _Run) -> None:
    """Bind the control (and, for the final capture, the baseline) before any upload."""
    args = run.args
    if args.mode != "instrumented":
        return
    run.control = _bind_control(run.root, args.control_attempt_id, run.record["inputs"])
    if args.baseline_attempt_id:
        run.baseline, diff = _bind_baseline(
            run.root,
            args.baseline_attempt_id,
            run.control,
            run.record["inputs"],
            run.record["git_sha_tested"],
            run.repo,
        )
        run.computed(_INSTRUMENTATION_DIFF, diff)


def _expected_environment(run: _Run) -> dict[str, str | None] | None:
    if run.control is None:
        return None
    environment = _environment(run.control.text(_CONTROL_LOG) or "")
    return {key: environment[key] for key in _ENVIRONMENT_KEYS}


def _execute(run: _Run) -> int:
    """Run the worker under supervision, then decide the attempt from its verified files."""
    spec = {
        "mode": run.args.mode,
        "role": run.record["role"],
        "attempt_id": run.record["attempt_id"],
        "root": run.root.path,
        "attempt_dir": run.attempt.path,
        "basename": Path(run.root.path).name,
        "timeout_seconds": run.args.timeout_seconds,
        "expected_environment": _expected_environment(run),
        "record": run.record,
    }
    run.attempt.create(_JOB_SPEC, _json_bytes(spec), _RECORD_MODE)
    run.record["status"] = "running"
    run.write()
    seen = _supervise(run.attempt, run.args.timeout_seconds)
    run.record["finished_utc"] = _utc_now()
    run.record["operations"] = seen.operations
    run.record["timed_out"] = seen.timed_out
    if seen.info.get("java_version"):
        run.record["environment"]["java_version"] = seen.info["java_version"]
    worker = {}
    if run.attempt.exists(_WORKER_RESULT):
        worker = json.loads(run.attempt.read(_WORKER_RESULT))
        run.record["uploads"] = worker.get("uploads", [])
        run.record["files"].update(worker.get("files", {}))
        run.record["jobs"] = worker.get("jobs", {})
        facts = worker.get("facts", {})
        run.record["environment"].update(
            {key: value for key, value in facts.items() if key != "capabilities"}
        )
        run.record["capabilities"] = facts.get("capabilities")
    run.record["reasons"].extend(run.redactor.message(error) for error in seen.errors)
    if seen.timed_out is not None:
        run.record["status"] = "timed out"
        run.record["reasons"].append(f"the operation {seen.timed_out} exceeded its deadline")
        return EXIT_REFUSED
    if seen.exit_code != EXIT_OK or worker.get("status") != "completed":
        run.record["status"] = "failed"
        return EXIT_REFUSED
    return _decide(run)


def _decide(run: _Run) -> int:
    """Acceptance of a completed worker run, recomputed from the attempt's verified files."""
    role = run.record["role"]
    if role == "probe":
        probe = run.record["files"].get(_PROBE_LOG)
        with run.attempt.child(_DOWNLOAD) as download:
            text = download.read(_PROBE_LOG).decode("utf-8", "replace") if probe else None
        if text is not None:
            facts = _environment(text)
            run.record["environment"].update(
                sysvlong=facts["sysvlong"],
                sysencoding=facts["sysencoding"],
                sas_stat_release=facts["sas_stat_release"],
                syshostname=_hostname(text),
            )
        conditions = _probe_conditions(None if text is None else run.redactor.text(text))
    else:
        with run.attempt.child(_SOURCE) as source:
            program = _read_tree(source, _PROGRAM_SAS)
            launcher = _read_tree(source, _LAUNCHER) if role != "control" else b""
        with run.attempt.child(_UPLOAD) as upload, run.attempt.child(_DOWNLOAD) as download:
            if role == "control":
                run.computed(
                    _CONTROL_DIFF, _copy_diff(program, upload.read(_CONTROL_SAS), _CONTROL_SAS)
                )
            else:
                if download.exists(_STAGED_SAS):
                    run.computed(
                        _STAGED_DIFF, _copy_diff(program, download.read(_STAGED_SAS), _STAGED_SAS)
                    )
                run.computed(
                    _SETTINGS_DIFF,
                    qualify.launcher_settings_diff(launcher, upload.read(_SETTINGS_SAS)),
                )
        run.record["status"] = "verifying"
        run.write()
        attempt = _Attempt(run.root, run.record["attempt_id"])
        try:
            if role == "control":
                conditions = _control_conditions(attempt)
            else:
                assert run.control is not None
                conditions = _instrumented_conditions(attempt, run.control, run.baseline)
                same = _same_environment(
                    attempt.text(_CAPTURE_LOG) or "", run.control.text(_CONTROL_LOG) or ""
                )
                conditions.append(
                    _Condition(
                        "same release and encoding as the control",
                        () if same else ("the capture and the control ran on other releases",),
                    )
                )
                warnings = _warnings(attempt, run.control)
                run.record["warnings"] = {
                    "expected": list(warnings.expected),
                    "unexpected": list(warnings.unexpected),
                    "rejecting": list(warnings.rejecting),
                }
            run.record["syscc"] = (
                _completion_syscc(attempt.text(_CONTROL_SESSION_LOG) or "", _CONTROL_SYSCC)
                if role == "control"
                else _completion_syscc(attempt.text(_SESSION_LOG) or "")
            )
            run.record["error_count"] = sum(
                len(qualify.error_lines(attempt.text(name) or ""))
                for name in (
                    _SESSION_LOG,
                    _CAPTURE_LOG,
                    _HEX16_LOG,
                    _CONTROL_SESSION_LOG,
                    _CONTROL_LOG,
                )
            )
            run.record["environment"].update(
                {
                    key: value
                    for key, value in _environment(
                        attempt.text(_CAPTURE_LOG if role != "control" else _CONTROL_LOG) or ""
                    ).items()
                    if value is not None
                }
            )
            run.record["conditions"] = [condition.record() for condition in conditions]
            if not all(condition.ok for condition in conditions):
                run.record["status"] = "rejected"
                return EXIT_REJECTED
            if role == "final":
                return _stage_final(run, attempt)
        finally:
            attempt.close()
    run.record["conditions"] = [condition.record() for condition in conditions]
    if not all(condition.ok for condition in conditions):
        run.record["status"] = "rejected"
        return EXIT_REJECTED
    run.record["status"] = "accepted"
    return EXIT_OK


def _stage_final(run: _Run, final: _Attempt) -> int:
    """Stage an accepted final capture; the stage stands only when qualify admits it."""
    assert run.control is not None and run.baseline is not None
    run.record["status"] = "accepted"
    name, reasons = _build_stage(run.attempt, final, run.control, run.baseline, None)
    return _settle_stage(run, name, reasons, previous=None)


def _settle_stage(
    run: _Run, candidate: str, reasons: Sequence[qualify.Reason], previous: str | None
) -> int:
    blocking = [reason for reason in reasons if reason.row is not None]
    run.record["stage"] = {
        "admission": [
            f"row {reason.row}: {reason.text}" if reason.row else f"warning: {reason.text}"
            for reason in reasons
        ],
        "candidate": candidate,
    }
    if blocking:
        rejected = f"{_STAGE}.rejected-{_utc_attempt_id()}-{secrets.token_hex(3)}"
        run.attempt.rename(candidate, rejected)
        run.record["stage"]["kept_as"] = rejected
        run.record["status"] = "stage rejected"
        return EXIT_REJECTED
    if previous is not None:
        run.attempt.rename(_STAGE, previous)
    run.attempt.rename(candidate, _STAGE)
    run.record["stage"]["kept_as"] = _STAGE
    return EXIT_OK


def _run_attempt(args: argparse.Namespace, argv: Sequence[str], repo: RepoPaths) -> int:
    """One probe, control or instrumented attempt; its record is written whatever happens."""
    run = _start(args, argv, repo)
    code = EXIT_REFUSED
    try:
        if args.mode != "probe":
            _prepare_inputs(run)
            _bind(run)
        code = _execute(run)
    except Exception as exc:  # noqa: BLE001 - every failure of a started attempt is recorded
        run.record["status"] = "refused"
        run.record["reasons"].append(run.redactor.message(f"{type(exc).__name__}: {exc}"))
        code = EXIT_REFUSED
    finally:
        run.record["exit_code"] = code
        run.record["finished_utc"] = run.record["finished_utc"] or _utc_now()
        try:
            run.write()
        except Exception as exc:  # noqa: BLE001
            code = EXIT_REFUSED
            print(f"oda_driver: error: {run.redactor.message(exc)}", file=sys.stderr)
        for bound in (run.control, run.baseline):
            if bound is not None:
                bound.close()
        run.attempt.close()
        run.root.close()
    print(
        f"{PROGRAM} {run.record['role']} attempt {run.record['attempt_id']}: "
        f"{run.record['status']} (exit {code})"
    )
    for condition in run.record["conditions"]:
        for reason in condition["reasons"]:
            print(f"  {condition['name']}: {reason}")
    if code == EXIT_REFUSED and run.record["reasons"]:
        print(f"oda_driver: error: {run.record['reasons'][-1]}", file=sys.stderr)
    return code


def _stage_only(args: argparse.Namespace, argv: Sequence[str], repo: RepoPaths) -> int:
    """Rebuild the stage of an accepted final capture with its triage outputs; no session.

    The downloads are re-hashed, acceptance of the final capture and of its bound control and
    baseline is recomputed, and the candidate is admitted by qualify before it replaces the stage;
    the previous stage is kept under a new name and the external store must come out unchanged.
    """
    _require_environment(_SECRET_ENV)
    root = _prepare_root(args.work_dir, repo)
    final = control = baseline = None
    try:
        final = _Attempt(root, args.attempt_id)
        record = final.record
        if final.role != "final" or record.get("status") != "accepted":
            raise _refuse(f"attempt {args.attempt_id} is not an accepted final capture")
        if not final.directory.exists(_STAGE):
            raise _refuse(f"attempt {args.attempt_id} has no stage to rebuild")
        for option, key in (
            ("control_attempt_id", "control_attempt_id"),
            ("baseline_attempt_id", "baseline_attempt_id"),
        ):
            given = getattr(args, option)
            if given is not None and given != record.get(key):
                raise _refuse(
                    f"--{option.replace('_', '-')} is not the attempt the capture was bound to"
                )
        control = _bind_control(root, str(record.get("control_attempt_id")), record["inputs"])
        baseline, _ = _bind_baseline(
            root,
            str(record.get("baseline_attempt_id")),
            control,
            record["inputs"],
            str(record.get("git_sha_tested")),
            repo,
        )
        failed = [p for c in _instrumented_conditions(final, control, baseline) for p in c.problems]
        if failed:
            raise _refuse("the final capture is no longer accepted: " + "; ".join(failed))
        with final.directory.child(_TRIAGE) as triage_dir:
            triage = {name: triage_dir.read(name) for name in (_EVIDENCE_JSON, _FINDINGS_CSV)}
        with final.directory.child(_STAGE) as stage:
            previous_external = _external_bytes(stage)
        redactor = _environment_redactor(root.path)
        command = redactor.text(shlex.join(_command(argv)))
        candidate, reasons = _build_stage(
            final.directory, final, control, baseline, triage, extra_commands=[command]
        )
        blocking = [reason for reason in reasons if reason.row is not None]
        with final.directory.child(candidate) as built:
            changed = _external_bytes(built) != previous_external
        if blocking or changed:
            rejected = f"{_STAGE}.rejected-{_utc_attempt_id()}-{secrets.token_hex(3)}"
            final.directory.rename(candidate, rejected)
            for reason in blocking:
                print(f"  row {reason.row}: {reason.text}")
            raise _refuse(
                "the rebuilt stage was not admitted"
                if blocking
                else "the rebuilt stage's external store differs from the previous stage's"
            )
        previous = f"{_STAGE}.previous-{_utc_attempt_id()}-{secrets.token_hex(3)}"
        final.directory.rename(_STAGE, previous)
        final.directory.rename(candidate, _STAGE)
        print(
            f"{PROGRAM} final attempt {args.attempt_id}: stage rebuilt; previous stage kept as {previous}"
        )
        return EXIT_OK
    finally:
        for attempt in (final, control, baseline):
            if attempt is not None:
                attempt.close()
        root.close()


# --- Command line ---------------------------------------------------------------------------------


class _Parser(argparse.ArgumentParser):
    """Usage errors print one line on stderr and exit 2."""

    def error(self, message: str) -> None:  # type: ignore[override]
        sys.stderr.write(f"oda_driver: usage error: {message}\n")
        raise SystemExit(EXIT_REFUSED)


def _parser() -> _Parser:
    parser = _Parser(
        prog="oda_driver.py",
        description=(
            "Run the WPCT-F.07.02 SAS OnDemand probe, control or instrumented capture, or rebuild "
            "the stage of an accepted final capture. Run from python/wpct/."
        ),
    )
    parser.add_argument("--mode", required=True, choices=("probe", "control", "instrumented"))
    parser.add_argument(
        "--input", help="the ADVS transport file; must be data/adam/cdisc/advs.xpt at HEAD"
    )
    parser.add_argument("--work-dir", help="the local work root, outside the checkout")
    parser.add_argument("--attempt-id", help="a fresh attempt identifier (default: UTC time)")
    parser.add_argument(
        "--timeout-seconds",
        type=int,
        default=_DEFAULT_JOB_SECONDS,
        help=f"the deadline of each submitted job (default {_DEFAULT_JOB_SECONDS})",
    )
    parser.add_argument("--control-attempt-id", help="the accepted control run (instrumented)")
    parser.add_argument(
        "--baseline-attempt-id", help="the accepted baseline run; given only for the final capture"
    )
    parser.add_argument(
        "--stage-only",
        action="store_true",
        help="rebuild the stage of an accepted final capture with its triage outputs; no session",
    )
    return parser


def _usage_problem(args: argparse.Namespace) -> str | None:
    if args.timeout_seconds < 1:
        return "--timeout-seconds must be a positive number of seconds"
    for option in ("attempt_id", "control_attempt_id", "baseline_attempt_id"):
        value = getattr(args, option)
        if value is not None and not _ATTEMPT_ID.fullmatch(value):
            return f"--{option.replace('_', '-')} must match ^[A-Za-z0-9][A-Za-z0-9_-]{{0,63}}$"
    if args.stage_only:
        if args.mode != "instrumented":
            return "--stage-only is valid only with --mode instrumented"
        if not args.attempt_id or not args.work_dir:
            return "--stage-only needs the --attempt-id of an accepted final capture and its --work-dir"
        return None
    if args.mode == "probe":
        if args.input or args.control_attempt_id or args.baseline_attempt_id:
            return "--mode probe takes no --input, --control-attempt-id or --baseline-attempt-id"
        return None
    if not args.input:
        return f"--input is required for --mode {args.mode}"
    if args.mode == "control" and (args.control_attempt_id or args.baseline_attempt_id):
        return (
            "--control-attempt-id and --baseline-attempt-id are valid only with --mode instrumented"
        )
    if args.mode == "instrumented" and not args.control_attempt_id:
        return "--control-attempt-id is required for --mode instrumented"
    return None


def main(argv: Sequence[str] | None = None) -> int:
    arguments = list(sys.argv[1:] if argv is None else argv)
    if arguments[:1] == [_WORKER_FLAG]:
        if len(arguments) != 3 or not arguments[2].isdigit():
            return EXIT_REFUSED
        return _worker_main(arguments[1], int(arguments[2]))
    try:
        args = _parser().parse_args(arguments)
    except SystemExit as exc:
        return int(exc.code) if isinstance(exc.code, int) else EXIT_REFUSED
    problem = _usage_problem(args)
    if problem is not None:
        sys.stderr.write(f"oda_driver: usage error: {problem}\n")
        return EXIT_REFUSED
    redactor = _environment_redactor()
    try:
        if args.stage_only:
            return _stage_only(args, arguments, RepoPaths.checkout())
        return _run_attempt(args, arguments, RepoPaths.checkout())
    except Exception as exc:  # noqa: BLE001 - one redacted line, never a traceback
        sys.stderr.write(f"oda_driver: error: {type(exc).__name__}: {redactor.message(exc)}\n")
        return EXIT_REFUSED


if __name__ == "__main__":
    sys.exit(main())
