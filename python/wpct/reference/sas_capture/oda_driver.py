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
connection, authentication or transfer failure, a lost session, a timeout, an interruption (SIGINT,
SIGTERM or SIGHUP while the worker runs) or a process of the worker still left when its teardown
deadline passed.
``control``: 0 when the control run is accepted, 1 when SAS ran and it is not, 2 as for ``probe``.
``instrumented``: 0 only when every capture-acceptance condition holds (and, for the final capture,
the stage is admitted); 1 when SAS ran and the capture is rejected; 2 as for ``control`` and for an
unusable control or baseline binding. ``--stage-only``: 0 when the stage is rebuilt, 2 otherwise.

Every local write goes below ``--work-dir``, outside the checkout, through directory descriptors that
follow no link; files are created exclusively. Every text written is scanned for the
``SODA_PASSWORD`` value, and every redacted text and record for the ``SODA_USER`` value as well; a
hit withholds the file and exits 2. Messages are redacted before they reach stderr. POSIX only, and
the worker's supervision needs Linux (``/proc`` and a child subreaper).
"""

from __future__ import annotations

import argparse
import csv
import ctypes
import datetime as _datetime
import fcntl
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
from typing import TYPE_CHECKING, Any, NoReturn

if TYPE_CHECKING:
    from typing_extensions import Self

# Run as a script from python/wpct/: the package is importable once python/wpct leads sys.path.
_PROJECT_DIR = Path(__file__).resolve().parents[2]
if not sys.path or sys.path[0] != str(_PROJECT_DIR):
    sys.path.insert(0, str(_PROJECT_DIR))

from wpct import qualify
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
#: How often a stopping or exiting worker tree is looked at again.
_POLL_SECONDS = 0.2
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
#: The journal of a stage swap in progress: the candidate and the name the old stage moves to.
_STAGE_SWAP = "stage.swap.json"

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
#: The name of the settings copy's upload receipt in capture_result.json.
_SETTINGS_LABEL = "settings copy"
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
        return any(form in data for form in qualify.protected_value_forms(self.password))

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
            if value and any(form in data for form in qualify.protected_value_forms(value)):
                found.append(name)
        return found

    def subject_hits(self, data: bytes) -> int:
        """How many subject values ``data`` holds, each sought in every form a staged file can
        give it (:func:`wpct.qualify.protected_value_forms`); a value Latin-1 cannot represent is
        sought in its other forms."""
        return sum(
            1
            for value in self.subject_values
            if any(form in data for form in qualify.protected_value_forms(value))
        )

    def with_session(self, oda_home: str | None) -> _Redactor:
        return _Redactor(
            self.user, self.password, self.home, self.work_root, oda_home, self.subject_values
        )

    def with_subjects(self, values: Iterable[str]) -> _Redactor:
        kept = frozenset(value for value in values if value)
        return _Redactor(self.user, self.password, self.home, self.work_root, self.oda_home, kept)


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
        """The bytes of the file ``name``, through qualify's shared descriptor reader.

        The file is opened relative to this directory without following a link, and a link, a
        special file or a file with more than one hard link is refused (``InputDataError``).
        """
        _check_name(name)
        return qualify.read_contained_at(self.fd, name)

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
    """Resolve ``HEAD`` once and bind every file of :func:`_bound_paths` to that commit; return it.

    The commit becomes ``git_sha_tested``, and ``--input`` and the uploaded snapshots are checked
    against blobs at it, never at the symbolic ``HEAD``, so a capture's files all belong to the
    revision it records even if ``HEAD`` moves during the run (AAP 0.4.3).
    """
    head, problem = qualify.resolve_head(repo.repo_root)
    if head is None:
        raise _refuse(f"the HEAD commit is unavailable: {problem}")
    reasons = qualify.verify_tracked_at_head(_bound_paths(repo), repo.repo_root, head=head)
    if reasons:
        raise _refuse("git binding refused: " + "; ".join(reason.text for reason in reasons))
    return head


def _source_files(repo: RepoPaths, git_sha: str, *, launcher: bool) -> dict[str, bytes]:
    """The verified bytes a capture uploads (and the committed launcher), by repository path.

    Each file must equal its blob at ``git_sha``, the commit :func:`_bind_to_head` resolved.
    """
    wanted = [_PROGRAM_SAS, *_MACRO_SAS, _advs_relative(repo)]
    if launcher:
        wanted.append(_LAUNCHER)
    files = {}
    for relative in wanted:
        data = qualify.read_contained(repo.repo_root, relative)
        if _sha256(data) != qualify.blob_sha256(git_sha, relative, repo.repo_root):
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


def _check_input(path: str, repo: RepoPaths, git_sha: str) -> None:
    """``--input`` must hold exactly the bytes of ``data/adam/cdisc/advs.xpt`` at ``HEAD``, the
    commit ``git_sha`` that :func:`_bind_to_head` resolved."""
    absolute = Path(os.path.abspath(path))
    try:
        data = qualify.read_contained(absolute.parent, absolute.name)
    except (FileNotFoundError, InputDataError, OSError):
        raise _refuse("--input is not a readable regular file reached without links") from None
    expected = qualify.blob_sha256(git_sha, _advs_relative(repo), repo.repo_root)
    if expected is None or _sha256(data) != expected:
        raise _refuse(f"--input is not {_advs_relative(repo)} as committed at HEAD")


# --- The local work root and the attempt directory -------------------------------------------------


def _validate_id(value: str, what: str) -> str:
    if not isinstance(value, str) or not _ATTEMPT_ID.fullmatch(value):
        raise _refuse(f"{what} must match ^[A-Za-z0-9][A-Za-z0-9_-]{{0,63}}$")
    return value


def _inside(path: Path, root: Path) -> bool:
    return path == root or path.is_relative_to(root)


def _prepare_root(path: str, repo: RepoPaths, *, create: bool = True) -> _Dir:
    """Create (when absent) and verify the local work root; return it opened without links.

    The root must lie outside the checkout, and the checkout outside it; the current user must
    own it; it must have no group or other write bit; no component of its path may be a link.
    Every check that needs no new directory runs before anything is created: the checkout, the
    basename, each existing component (no link, a directory) and the file system's name and path
    length limits. A failed ``os.makedirs`` removes the levels it made, so a refused root leaves
    nothing behind, and every refusal names the problem but never the path or an OS message
    carrying it. With ``create`` false an absent root is refused instead of made.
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
    existing = Path("/")
    for part in absolute.parts[1:]:
        current = existing / part
        try:
            info = os.lstat(current)
        except FileNotFoundError:
            break
        except OSError as exc:
            raise _refuse(
                f"--work-dir cannot be examined ({exc.strerror or type(exc).__name__})"
            ) from None
        if stat.S_ISLNK(info.st_mode):
            raise _refuse("a component of --work-dir is a symbolic link")
        if not stat.S_ISDIR(info.st_mode):
            raise _refuse("a component of --work-dir is not a directory")
        existing = current
    if existing != absolute:
        if not create:
            raise _refuse("--work-dir does not exist")
        _check_path_limits(absolute, existing)
        try:
            os.makedirs(absolute, mode=_DIR_MODE)
        except FileExistsError:
            pass  # made since the walk by a concurrent run: verified below as an existing root
        except OSError as exc:
            _remove_new_levels(absolute, existing)
            raise _refuse(
                f"--work-dir cannot be created ({exc.strerror or type(exc).__name__})"
            ) from None
    current = Path("/")
    try:
        for part in absolute.parts[1:]:
            current = current / part
            if stat.S_ISLNK(os.lstat(current).st_mode):
                raise _refuse("a component of --work-dir is a symbolic link")
    except OSError as exc:
        raise _refuse(
            f"--work-dir cannot be examined ({exc.strerror or type(exc).__name__})"
        ) from None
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


def _check_path_limits(path: Path, existing: Path) -> None:
    """Refuse ``path`` when a component or the whole path exceeds the name or path length limit
    of the file system of ``existing``, its deepest existing directory, so ``os.makedirs`` never
    stops part-way on a name that is too long. A limit the system does not state is not checked.
    """
    limits = []
    for name in ("PC_NAME_MAX", "PC_PATH_MAX"):
        try:
            limits.append(os.pathconf(existing, name))
        except (OSError, ValueError):
            limits.append(-1)
    name_max, path_max = limits
    if name_max > 0 and any(len(os.fsencode(part)) > name_max for part in path.parts[1:]):
        raise _refuse(f"a component of --work-dir is longer than the limit of {name_max} bytes")
    # The path limit counts the terminating NUL byte.
    if path_max > 0 and len(os.fsencode(str(path))) >= path_max:
        raise _refuse(f"--work-dir is longer than the limit of {path_max - 1} bytes")


def _remove_new_levels(path: Path, existing: Path) -> None:
    """Remove, deepest first, the empty directories between ``existing`` (kept) and ``path`` that a
    failed ``os.makedirs`` of this run made. An absent level is skipped; one that cannot be removed
    (no longer empty, or made by another run meanwhile) ends the removal."""
    current = path
    while current != existing and current.is_relative_to(existing):
        try:
            os.rmdir(current)
        except FileNotFoundError:
            pass
        except OSError:
            return
        current = current.parent


def _default_work_dir(repo: RepoPaths) -> str:
    """A new ``tempfile.mkdtemp`` directory, the work root of a run given no ``--work-dir``.

    Its parent is the first existing candidate :mod:`tempfile` would choose (``$TMPDIR``,
    ``$TEMP``, ``$TMP``, ``/tmp``, ...; ``qualify._scratch_candidates``), found without tempfile's
    write probe. The candidate is resolved and refused when it lies inside the checkout before
    anything is written there, and ``mkdtemp`` is given the resolved parent, so the new root has
    no link component; a candidate that cannot hold it gives way to the next.
    """
    checkout = repo.repo_root.resolve()
    failure: OSError | None = None
    for candidate in qualify._scratch_candidates():
        if not os.path.isdir(candidate):
            continue
        parent = Path(os.path.realpath(candidate))
        if _inside(parent, checkout):
            raise _refuse("the default --work-dir would lie inside the checkout")
        try:
            return tempfile.mkdtemp(dir=parent)
        except OSError as exc:
            failure = exc
    raise _refuse(
        "no temporary directory can hold the default --work-dir"
        + ("" if failure is None else f" ({failure.strerror or type(failure).__name__})")
    )


def _open_attempt(root: _Dir, attempt_id: str) -> _Dir:
    """An existing attempt directory of ``root``, opened without following a link."""
    try:
        return root.child(_validate_id(attempt_id, "the attempt identifier"))
    except FileNotFoundError:
        raise _refuse(f"attempt {attempt_id} does not exist below --work-dir") from None
    except OSError:
        raise _refuse(f"attempt {attempt_id} is a link or not a directory") from None


def _create_attempt(root: _Dir, attempt_id: str) -> _Dir:
    """A fresh attempt directory; an existing one is never reused.

    Its subfolders are made by :func:`_create_layout` once the caller owns the attempt's record,
    so a failure there is recorded in the attempt's ``capture_result.json``.
    """
    try:
        return root.mkdir(attempt_id)
    except FileExistsError:
        raise _refuse(
            f"attempt {attempt_id} exists below --work-dir; an attempt is never reused"
        ) from None


def _create_layout(attempt: _Dir) -> None:
    """The subfolders of a fresh attempt directory (AAP 0.5.2), each made with mode 0700."""
    for name in (_SOURCE, _UPLOAD, _TRANSFER, _DOWNLOAD, _TRIAGE):
        attempt.mkdir(name).close()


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


def _token_digest(token: str) -> str | None:
    """The SHA-256 of a well-formed parent token, in upper-case hex as SAS HASHING writes it."""
    if not re.fullmatch(r"[0-9a-f]{32}", token):
        return None
    return hashlib.sha256(token.encode("ascii")).hexdigest().upper()


def _token_check_code(token_path: str, digest: str) -> list[str]:
    """Compare the SAS-side token file with ``digest`` inside SAS; only the outcome is printed.

    The token read is hashed and blanked in the same iteration, so neither the record nor a data
    step's variable dump can show it; ``TOKEN CHECK=`` is ``match``, ``mismatch`` or ``absent``.
    """
    return [
        "data _null_;",
        "  length _wpct_line _wpct_h $64;",
        f"  _wpct_rc = filename('_wpctpt', {_q(token_path)});",
        "  _wpct_fid = fopen('_wpctpt', 'I');",
        "  if _wpct_fid > 0 then do;",
        "    if fread(_wpct_fid) = 0 then _wpct_rc = fget(_wpct_fid, _wpct_line, 64);",
        "    _wpct_rc = fclose(_wpct_fid);",
        "    if _wpct_line ne ' ' then _wpct_h = upcase(hashing('SHA256', strip(_wpct_line)));",
        "    _wpct_line = ' ';",
        f"    if _wpct_h = '{digest}' then put 'NOTE: (WPCT ODA) TOKEN CHECK=match';",
        "    else put 'NOTE: (WPCT ODA) TOKEN CHECK=mismatch';",
        "  end;",
        "  else put 'NOTE: (WPCT ODA) TOKEN CHECK=absent';",
        "  _wpct_rc = filename('_wpctpt');",
        "run;",
    ]


def _parent_code(oda_home: str, base: str, digest: str | None) -> str:
    """Create the SAS-side parent when absent; when it exists, check its ``.wpct_parent`` token.

    ``PARENT=`` is ``exists``, ``created``, ``failed`` or ``elsewhere`` (DCREATE returned a path
    other than the parent's own, which lies below ODA_HOME). An existing parent's token file is
    compared with ``digest``, the SHA-256 of the local token, inside SAS, so no token reaches the
    log; without a local token there is nothing to compare and the parent stays unverified.
    """
    parent = _sas_path(f"{_sas_path(oda_home)}/{_validate_id(base, 'the work root basename')}")
    lines = [
        "data _null_;",
        "  length _wpct_made $1024;",
        f"  if fileexist({_q(parent)}) then put 'NOTE: (WPCT ODA) PARENT=exists';",
        "  else do;",
        f"    _wpct_made = dcreate('{base}', {_q(oda_home)});",
        "    if _wpct_made = ' ' then put 'NOTE: (WPCT ODA) PARENT=failed';",
        (
            f'    else if _wpct_made in ("{parent}", "{parent}/") then '
            "put 'NOTE: (WPCT ODA) PARENT=created';"
        ),
        "    else put 'NOTE: (WPCT ODA) PARENT=elsewhere';",
        "  end;",
        "run;",
    ]
    if digest is not None:
        lines += _token_check_code(f"{parent}/{_SAS_TOKEN_FILE}", digest)
    return "\n".join(lines) + "\n"


def _token_code(oda_home: str, base: str, token: str) -> str:
    """Write a new parent's ``.wpct_parent`` token through the session, then check it in SAS.

    The write step is submitted under NOSOURCE, so the log never echoes the token literal, and the
    SOURCE setting is restored after it. ``TOKEN WRITE=`` is ``written`` or ``unwritable``; the
    read-back compares digests only (:func:`_token_check_code`).
    """
    digest = _token_digest(token)
    if digest is None:
        raise _refuse("the SAS-side parent token is malformed")
    parent = f"{_sas_path(oda_home)}/{_validate_id(base, 'the work root basename')}"
    token_path = f"{parent}/{_SAS_TOKEN_FILE}"
    lines = [
        "%let wpct_oda_source = %sysfunc(getoption(source));",
        "options nosource;",
        "data _null_;",
        f"  _wpct_rc = filename('_wpctpt', {_q(token_path)});",
        "  _wpct_fid = fopen('_wpctpt', 'O');",
        "  if _wpct_fid > 0 then do;",
        f"    _wpct_rc = fput(_wpct_fid, '{token}');",
        "    _wpct_rc = fwrite(_wpct_fid);",
        "    _wpct_rc = fclose(_wpct_fid);",
        "    put 'NOTE: (WPCT ODA) TOKEN WRITE=written';",
        "  end;",
        "  else put 'NOTE: (WPCT ODA) TOKEN WRITE=unwritable';",
        "  _wpct_rc = filename('_wpctpt');",
        "run;",
        "options &wpct_oda_source;",
        *_token_check_code(token_path, digest),
    ]
    return "\n".join(lines) + "\n"


def _directories_code(base_path: str, relatives: Sequence[str]) -> str:
    """Create the fresh folder ``relatives[0]`` below ``base_path``, then the rest inside it.

    SAS tests the first folder before it creates anything: when it exists, the job creates nothing
    and reports ``LAYOUT=exists``. Otherwise DCREATE makes each folder in order, parents first. The
    path DCREATE returns must be the folder's own path below ``base_path`` (so below ODA_HOME), a
    later folder must not exist yet, and the first failure stops the job. The one record,
    ``LAYOUT=created <count>`` or ``LAYOUT=<failure> <index into relatives>``, holds no path, so it
    stays far below the log's line size and is never wrapped onto a second line.
    """
    first = relatives[0] if relatives else ""
    if not first or any(not relative.startswith(f"{first}/") for relative in relatives[1:]):
        raise _refuse("the SAS-side folders must all lie inside the first, fresh folder")
    lines = [
        "data _null_;",
        "  length _wpct_made $1024 _wpct_state $24;",
        f"  if fileexist({_q(f'{base_path}/{first}')}) then _wpct_state = 'exists';",
    ]
    for index, relative in enumerate(relatives):
        parent, _, name = f"{base_path}/{relative}".rpartition("/")
        _validate_id(name, "a SAS-side folder name")
        full = _sas_path(f"{parent}/{name}")
        create = [
            f"_wpct_made = dcreate('{name}', {_q(parent)});",
            f"if _wpct_made = ' ' then _wpct_state = 'failed {index}';",
            (
                f'else if _wpct_made not in ("{full}", "{full}/") then '
                f"_wpct_state = 'elsewhere {index}';"
            ),
        ]
        lines.append("  if _wpct_state = ' ' then do;")
        if index:
            lines += [
                f"    if fileexist({_q(full)}) then _wpct_state = 'present {index}';",
                "    else do;",
                *(f"      {statement}" for statement in create),
                "    end;",
            ]
        else:
            lines += [f"    {statement}" for statement in create]
        lines.append("  end;")
    lines += [
        f"  if _wpct_state = ' ' then _wpct_state = 'created {len(relatives)}';",
        "  put 'NOTE: (WPCT ODA) LAYOUT=' _wpct_state;",
        "run;",
    ]
    return "\n".join(lines) + "\n"


def _capability_code(sample_remote: str, *, peek: bool) -> str:
    """Probe both SAS-side SHA-256 methods on the uploaded sample (and PEEKCLONG/ADDRLONG) once;
    a lockdown block shows as ERROR here.

    The incremental method runs first, so a blocked HASHING_FILE cannot keep it from running. The
    probe runs in its own plumbing job, never in a log capture acceptance reads. SYSCC, OBS and
    REPLACE are restored afterwards, so a blocked function reaches neither the launcher's status
    record nor its syntax-check guard, should the session enter syntax-check mode.
    """
    lines = [
        (
            "%put NOTE: (WPCT ODA) Capability probe: an ERROR line below shows a function this "
            "session blocks. SYSCC, OBS and REPLACE are restored after the probe.;"
        ),
        "%let wpct_oda_cap_obs = %sysfunc(getoption(obs));",
        "%let wpct_oda_cap_replace = %sysfunc(getoption(replace));",
        _hash_code([sample_remote], _HASHING_PARTS, _HASHING_PARTS_RECORD).rstrip("\n"),
        _hash_code([sample_remote], _HASHING_FILE, _HASHING_FILE).rstrip("\n"),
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


#: The two SAS-side SHA-256 methods. HASHING_FILE is the documented file digest, but SAS OnDemand's
#: lockdown refuses it ("Argument 2 to function HASHING_FILE ... is invalid"), so the driver also
#: has HASHING_INIT, HASHING_PART and HASHING_TERM over the file's binary records: the same
#: SHA-256 of the same bytes, from functions the lockdown allows. The capability probe proves the
#: method on the first upload against its local digest before any other SAS-side digest is used.
_HASHING_FILE = "HASHING_FILE"
_HASHING_PARTS = "HASHING_INIT/PART/TERM"
_HASHING_PARTS_RECORD = "HASHING_PARTS"
_SHA256_RECORD = "SHA256"
#: The upload check when no SAS-side method works: each file downloaded back and hashed locally.
_DOWNLOADED_BACK = "downloaded back"
#: Every method an upload receipt may record for a verified upload (AAP 0.5.2).
_UPLOAD_METHODS = (_HASHING_FILE, _HASHING_PARTS, _DOWNLOADED_BACK)
#: HASHING_TERM on a handle no HASHING_PART fed ends the step with a segmentation violation, so
#: the incremental method states the digest of zero bytes itself when a file has no record.
_EMPTY_SHA256 = hashlib.sha256(b"").hexdigest()

#: The routine each method's step links to: it sets ``_wpct_h`` to the lowercase SHA-256 of the
#: file under fileref ``_wpcthf``, or to blank when the digest cannot be formed. ``_ERROR_`` is
#: reset and the record buffer blanked, so SAS never dumps file bytes into the log.
_HASH_ROUTINES: Mapping[str, tuple[str, ...]] = {
    _HASHING_FILE: (
        "  _wpct_h = lowcase(hashing_file('SHA256', '_wpcthf'));",
        "  _error_ = 0;",
    ),
    _HASHING_PARTS: (
        "  _wpct_h = ' ';",
        "  _wpct_hh = 0;",
        "  _wpct_parts = 0;",
        "  _wpct_bad = 0;",
        "  _wpct_rd = -1;",
        "  _wpct_fid = fopen('_wpcthf', 'I', 32767, 'B');",
        "  if _wpct_fid <= 0 then _wpct_bad = 1;",
        "  else do;",
        "    _wpct_rd = fread(_wpct_fid);",
        "    do while (_wpct_rd = 0 and _wpct_bad = 0);",
        "      _wpct_len = frlen(_wpct_fid);",
        "      _wpct_rc = fget(_wpct_fid, _wpct_buf, 32767);",
        "      if _wpct_rc ne 0 or _wpct_len < 1 then _wpct_bad = 1;",
        "      else do;",
        "        if _wpct_hh = 0 then _wpct_hh = hashing_init('SHA256');",
        "        if _wpct_hh <= 0 then _wpct_bad = 1;",
        "        else if hashing_part(_wpct_hh, substr(_wpct_buf, 1, _wpct_len)) ne 0 then",
        "          _wpct_bad = 1;",
        "        else do;",
        "          _wpct_parts = _wpct_parts + 1;",
        "          _wpct_rd = fread(_wpct_fid);",
        "        end;",
        "      end;",
        "    end;",
        "    if _wpct_rd ne -1 then _wpct_bad = 1;",
        "    _wpct_rc = fclose(_wpct_fid);",
        "  end;",
        "  if _wpct_parts > 0 then _wpct_h = lowcase(hashing_term(_wpct_hh));",
        f"  else if _wpct_bad = 0 then _wpct_h = '{_EMPTY_SHA256}';",
        "  if _wpct_bad = 1 then _wpct_h = ' ';",
        "  _wpct_buf = ' ';",
        "  _error_ = 0;",
    ),
}


def _hash_code(paths: Sequence[str], method: str, record: str = _SHA256_RECORD) -> str:
    """SAS-side SHA-256 of each file by ``method``, one ``<record> <n>=`` record each.

    A record is blank when the file is absent or its digest cannot be formed. Each record holds an
    index, never the path, so it stays within one log line of the session's LINESIZE.
    """
    buffer = " _wpct_buf $32767" if method == _HASHING_PARTS else ""
    lines = ["data _null_;", f"  length _wpct_h $64{buffer};"]
    for number, path in enumerate(paths, start=1):
        lines += [
            f"  _wpct_rc = filename('_wpcthf', {_q(path)});",
            "  link _wpct_sha;",
            f"  put 'NOTE: (WPCT ODA) {record} {number}=' _wpct_h;",
            "  _wpct_rc = filename('_wpcthf');",
        ]
    lines += ["  return;", "_wpct_sha:", *_HASH_ROUTINES[method], "  return;", "run;"]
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
#: The stored bytes of every cell are read with both ``put(x, RB8.)`` and
#: ``PEEKCLONG(ADDRLONG(x), 8)``, and a cell the two read differently is an ERROR record; there is
#: no RB8-only path. They are written most significant byte first, after the byte
#: order is established from the value 1. ``HEX16.`` is never used: it prints a marker, not the
#: bits, for a missing value. ``%wpct_oda_replica`` refits one stratum's PROC GLM on its saved input
#: with the recorded WHERE, CLASS and MODEL texts plus XPX and INVERSE. The texts are data, never
#: code: every ``glm_nobs`` row of the stratum must record the same texts, each matching the pinned
#: fit's pattern (``qualify._GLM_TEXT_PATTERNS``, by ``PRXMATCH``), or an ERROR record refuses the
#: fit. The fit then runs the pinned statements those texts equal (``qualify._GLM_STATEMENTS``),
#: which ``_pinned_replica`` writes into the macro. The session runs with
#: VALIDVARNAME=ANY, under which the XPX and InvXPX columns are named after the parameters
#: (``TRTPN 54``); the replica creates them under V7 (``TRTPN_54``), so every column has a name the
#: blank-separated column lists of ``%wpct_oda_hex16`` and ``%wpct_export_csv`` can hold. A column
#: name that is no V7 name still refuses its HEX16 file rather than splitting it.
_HEX16_MACROS = r"""options notes mprint;
%global wpct_oda_ok wpct_oda_le;
%let wpct_oda_ok = 1;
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
      if peekclong(addrlong(&name), 8) ne put(&name, rb8.) then do;
        putlog "ERROR: (WPCT ODA) Row " _n_ "of &data: PEEKCLONG and RB8. read other bytes of &name..";
        call symputx('wpct_oda_ok', '0', 'G');
      end;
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
  %local n bad split validvarname;
  %let n = 0;
  %let bad = 0;
  %let split = 0;
  data _null_;
    set wpctcap.glm_nobs (where=(PARAMCD = "&paramcd" and ATPTN = &atptn)) end=_wpct_last;
    length _wpct_w _wpct_c _wpct_m $32767;
    retain _wpct_w _wpct_c _wpct_m;
    if _n_ = 1 then do;
      _wpct_w = WPCT_WHERE;
      _wpct_c = WPCT_CLASS;
      _wpct_m = WPCT_MODEL;
    end;
    else if WPCT_WHERE ne _wpct_w or WPCT_CLASS ne _wpct_c or WPCT_MODEL ne _wpct_m then
      _wpct_split + 1;
    if not prxmatch('/@GLM_WHERE_RE@/i', WPCT_WHERE)
      or not prxmatch('/@GLM_CLASS_RE@/i', WPCT_CLASS)
      or not prxmatch('/@GLM_MODEL_RE@/i', WPCT_MODEL) then _wpct_bad + 1;
    if _wpct_last then do;
      call symputx('n', _n_, 'L');
      call symputx('bad', _wpct_bad, 'L');
      call symputx('split', _wpct_split, 'L');
    end;
  run;
  %if &n = 0 %then %do;
    %put ERROR: (WPCT ODA) glm_nobs records no WHERE, CLASS and MODEL texts for &paramcd/&atptn, so the replica fit does not run.;
    %let wpct_oda_ok = 0;
    %return;
  %end;
  %if &bad ne 0 %then %do;
    %put ERROR: (WPCT ODA) &bad of the &n glm_nobs rows of &paramcd/&atptn record a WHERE, CLASS or MODEL text other than those of the pinned fit, so the replica fit does not run.;
    %let wpct_oda_ok = 0;
    %return;
  %end;
  %if &split ne 0 %then %do;
    %put ERROR: (WPCT ODA) The &n glm_nobs rows of &paramcd/&atptn do not record the same WHERE, CLASS and MODEL texts, so the replica fit does not run.;
    %let wpct_oda_ok = 0;
    %return;
  %end;
  %let validvarname = %sysfunc(getoption(validvarname));
  options validvarname=v7;
  ods listing close;
  ods output parameterestimates=work._wpct_rpe xpx=work._wpct_rxpx invxpx=work._wpct_rinv;
  proc glm data=wpctcap.glm_input_&paramcd._&atptn plots=none;
    where @GLM_WHERE@;
    class @GLM_CLASS@;
    model @GLM_MODEL@ xpx inverse;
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


def _pinned_replica(macros: str) -> str:
    """``macros`` with the replica's placeholders filled from ``qualify``'s pinned fit: the pattern
    each recorded text must match (``@GLM_<TEXT>_RE@``, inside a single-quoted PRX literal) and the
    statement the fit runs (``@GLM_<TEXT>@``)."""
    for key in ("where", "class", "model"):
        macros = macros.replace(f"@GLM_{key.upper()}_RE@", qualify._GLM_TEXT_PATTERNS[key])
        macros = macros.replace(f"@GLM_{key.upper()}@", qualify._GLM_STATEMENTS[key])
    return macros


def _hex16_job_code(
    attempt_remote: str, role: str, *, cardinality: qualify.Cardinality, sha256: str | None
) -> str:
    """The HEX16 job of a baseline or final run, submitted after the launcher in its session.

    It runs only after the capability probe formed the two-reader agreement: every HEX16 cell is
    read with both PEEKCLONG(ADDRLONG(x), 8) and put(x, RB8.), never with RB8. alone. After the host
    record, it hashes every output of ``_hex16_job_outputs`` with the SAS-side SHA-256 method
    ``sha256`` the capability probe proved, one ``SHA256 <n>=`` record each (AAP 0.5.4); without
    a proven method no output can be verified, and the downloads are refused.
    """
    hexdir = f"{_sas_path(attempt_remote)}/hex16"
    final = role == "final"
    parts = [_pinned_replica(_HEX16_MACROS.replace("@PROGRAM@", PROGRAM))]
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
        # A baseline's HEX16 job writes only the HEX16 files of its three tables: the column
        # catalog, like the replica, the decoder check and the CSVs, belongs to the final job.
        parts.append(_CATALOG_STEP.replace("@HEXDIR@", hexdir).replace("@COLUMNS@", _COLUMNS_CSV))
    parts.append("%put NOTE: (WPCT ODA) SYSHOSTNAME=&syshostname;\n")
    if sha256 is not None:
        outputs = [f"{_sas_path(attempt_remote)}/{path}" for _, path in _hex16_job_outputs(role)]
        parts.append(_hash_code(outputs, sha256))
    parts.append("%wpct_oda_end\n")
    return "".join(parts)


# --- Reading the driver's and the launcher's records from SAS logs ---------------------------------

#: The environment records are parsed by qualify, so the manifest's ``sas`` block and its
#: corroboration on admission read the same records (AAP 0.8.4).
_ENV_RELEASE = qualify._ENV_RELEASE
_ENV_OPTIONS = qualify._ENV_OPTIONS


def _log_lines(text: str) -> list[str]:
    return qualify._text_lines(text)


def _oda_values(text: str, key: str) -> list[str]:
    """Every value of the driver's ``NOTE: (WPCT ODA) <key>=<value>`` records, in log order."""
    pattern = re.compile(rf"^NOTE: \(WPCT ODA\) {re.escape(key)}=(.*)$")
    return [match[1].strip() for line in _log_lines(text) if (match := pattern.match(line))]


def _oda_value(text: str, key: str) -> str | None:
    values = _oda_values(text, key)
    return values[-1] if values else None


def _digest_value(value: str | None) -> str | None:
    """A recorded SAS-side SHA-256 in lowercase, or None when the record is blank or malformed."""
    return value.lower() if re.fullmatch(r"[0-9A-Fa-f]{64}", value or "") else None


def _recorded_digests(text: str, count: int, record: str = _SHA256_RECORD) -> list[str | None]:
    """The ``<record> <n>=`` digests of ``_hash_code`` for files 1 to ``count``, in that order."""
    return [_digest_value(_oda_value(text, f"{record} {n}")) for n in range(1, count + 1)]


def _proven_sha256_method(digests: Mapping[str, str | None], expected: str) -> str | None:
    """The SAS-side SHA-256 method to rely on: HASHING_FILE, else the incremental method, the first
    whose digest of the uploaded sample equals its local digest; None when neither forms one.

    A method that forms a digest other than the local one is a verification failure, never an
    unavailable method, so it is refused.
    """
    methods = (_HASHING_FILE, _HASHING_PARTS)
    for method in methods:
        digest = digests.get(method)
        if digest is not None and digest != expected:
            raise _refuse(
                f"the SAS-side {method} SHA-256 of the first upload differs from its local digest"
            )
    return next((method for method in methods if digests.get(method) == expected), None)


def _environment(text: str) -> dict[str, str | None]:
    """The release, encodings, locale and settings a log's environment record states."""
    return qualify.sas_environment(text)


#: The acceptance condition of the HEX16 writer's two stored-byte readers.
_BYTE_READERS = "HEX16 byte readers"
_BYTE_READER_NAMES = ("PEEKCLONG", "ADDRLONG")
_RB8_HEX = re.compile(r"[0-9A-Fa-f]{16}")


def _byte_reader_problems(log: str | None) -> tuple[str, ...]:
    """Whether the capability probe in ``log`` formed the HEX16 writer's two-reader agreement.

    Every HEX16 cell is read twice, with ``PEEKCLONG(ADDRLONG(x), 8)`` and with ``put(x, RB8.)``,
    and the two must agree; there is no RB8-only substitute. The probe reads the value 1 both
    ways, and only its one record showing the same 16 hex digits from each reader establishes
    the agreement. Otherwise the stored bits cannot be established: no HEX16 evidence is
    generated, and an attempt whose probe failed is rejected.
    """
    text = log or ""
    records = _oda_values(text, "PEEKCLONG")
    peeked, separator, rb8 = (records[0] if len(records) == 1 else "").partition(" RB8=")
    peeked, rb8 = peeked.strip(), rb8.strip()
    if len(records) > 1:
        problem = f"the capability probe left {len(records)} byte-reader records, not one"
    elif not records and any(
        line.startswith("ERROR") and any(name in line.upper() for name in _BYTE_READER_NAMES)
        for line in _log_lines(text)
    ):
        problem = (
            "PEEKCLONG(ADDRLONG(x), 8) is blocked in this session: the capability probe's log "
            "holds ERROR lines naming PEEKCLONG or ADDRLONG"
        )
    elif not records:
        problem = (
            "PEEKCLONG(ADDRLONG(x), 8) is unavailable: the capability probe recorded no bytes "
            "read with it"
        )
    elif not separator or not _RB8_HEX.fullmatch(peeked) or not _RB8_HEX.fullmatch(rb8):
        problem = (
            "the capability probe's byte-reader record does not hold 16 hex digits from each "
            "reader"
        )
    elif peeked.lower() != rb8.lower():
        problem = (
            "PEEKCLONG(ADDRLONG(x), 8) and put(x, RB8.) read different bytes of the value 1 in "
            "the capability probe"
        )
    else:
        return ()
    unformed = "so the two-reader agreement with put(x, RB8.) that every HEX16 cell needs"
    return (f"{problem}, {unformed} cannot be formed",)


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


#: The most characters of a failed transfer's cause that its one-line diagnostic quotes; the
#: whole redacted LOG is kept below ``download/`` (:meth:`_Worker.transfer_failed`).
_TRANSFER_CAUSE_LIMIT = 300


@dataclass
class _Transfer:
    """One uploaded or downloaded file: its local digest and how the SAS side confirmed it.

    ``job_sha256`` is the digest the HEX16 job itself recorded for a file it wrote (AAP 0.5.4).
    ``downloaded_sha256`` is the local digest of an upload downloaded back, the check AAP 0.5.2
    requires whenever HASHING_FILE is not the SAS-side method.
    """

    name: str
    remote: str
    sha256: str
    bytes: int
    remote_sha256: str | None
    remote_bytes: int | None
    method: str
    job_sha256: str | None = None
    downloaded_sha256: str | None = None

    def record(self, redactor: _Redactor) -> dict[str, Any]:
        record: dict[str, Any] = {
            "name": self.name,
            "remote": redactor.text(self.remote),
            "sha256": self.sha256,
            "bytes": self.bytes,
            "remote_sha256": self.remote_sha256,
            "remote_bytes": self.remote_bytes,
            "method": self.method,
        }
        if self.job_sha256 is not None:
            record["job_sha256"] = self.job_sha256
        if self.downloaded_sha256 is not None:
            record["downloaded_sha256"] = self.downloaded_sha256
        return record


class _Worker:
    """Runs one attempt's SAS work and records it below the attempt directory.

    The parent supervises every operation through the event pipe; each operation is announced
    before it starts and confirmed when it ends, so the parent can bound it.
    """

    def __init__(self, spec: Mapping[str, Any], events: _Events, attempt: _Dir) -> None:
        self.spec = spec
        self.events = events
        self.role: str = spec["role"]
        self.redactor = _environment_redactor(spec["root"])
        #: The attempt directory the parent passed as a descriptor, verified by _worker_attempt.
        self.attempt = attempt
        self.download = self.attempt.child(_DOWNLOAD)
        self.transfer = self.attempt.child(_TRANSFER)
        self.upload_dir = self.attempt.child(_UPLOAD)
        self.source = self.attempt.child(_SOURCE)
        self.sas: Any = None
        self.setup_logs: list[str] = []
        self.counter = 0
        self.oda_home: str | None = None
        self.remote_attempt: str | None = None
        #: The SAS-side SHA-256 method the capability probe proved, or None when neither works.
        self.sas_sha256: str | None = None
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
        if name.endswith(_TABLE_SUFFIXES):
            # capture_result.json records each table's row count (AAP 0.5.5), from the very
            # bytes saved; None marks a table whose bytes do not parse.
            entry["rows"] = _table_rows(name, data)
        if transfer is not None:
            entry.update(transfer.record(self.redactor))
            entry.pop("name")
        self.files[name] = entry

    def transfer_failed(
        self, operation: str, result: object = None, error: Exception | None = None
    ) -> str:
        """Keep a failed transfer's saspy ``LOG``, redacted, in the attempt record; return the
        failure's diagnostic: its cause and where the log is kept.

        saspy returns a transfer's ``LOG`` beside ``Success``; an exception returns none, so its
        message stands in its place. The text is saved below ``download/`` and listed in
        capture_result.json. A log holding the password is replaced by a note that it is withheld,
        and a failure to keep the log is named instead, so the transfer's own failure still stands.
        """
        log = result.get("LOG") if isinstance(result, dict) else None
        if isinstance(log, str) and log.strip():
            body = self.redactor.text(log)
        elif error is not None:
            body = self.redactor.message(f"{type(error).__name__}: {error}")
        else:
            body = "saspy returned no LOG"
        lines = [line.strip() for line in body.splitlines() if line.strip()] or [body]
        cause = next((line for line in lines if line.startswith("ERROR")), lines[0])
        data = f"{operation} failed\n{body.rstrip()}\n".encode()
        kept = "saspy's LOG is kept, redacted,"
        if self.redactor.password_hit(data):
            cause = "its LOG held the SODA_PASSWORD value, so the LOG is withheld"
            data = f"{operation} failed\n{cause}\n".encode()
            kept = "a note of the withheld LOG is kept"
        shown = self.redactor.message(cause)[:_TRANSFER_CAUSE_LIMIT]
        name = self.scratch(f"{PROGRAM}_transfer_failure.log")
        try:
            self.save(name, data, origin="transfer failure")
        except Exception as exc:  # noqa: BLE001 - the transfer's failure is the one reported
            return f"{shown}; its LOG could not be kept ({self.redactor.message(exc)})"
        return f"{shown}; {kept} as {_DOWNLOAD}/{name}"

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
        # The parent redacts worker.log with the session home and its account too; it keeps the
        # value in memory only.
        self.events.emit(event="info", op="session", oda_home=self.oda_home)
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
        """Bind the SAS-side parent by its token, then create the fresh attempt folder tree.

        The token is compared inside SAS by its digest and written under NOSOURCE, so it stays
        only in ``.wpct_parent`` and the local ``.sas_parent_token``, never in a log.
        """
        assert self.oda_home is not None
        base = self.spec["basename"]
        parent = f"{self.oda_home}/{base}"
        root = _Dir.open(self.spec["root"])
        try:
            local_token = (
                root.read(_TOKEN_FILE).decode("ascii", "replace").strip()
                if root.exists(_TOKEN_FILE)
                else ""
            )
            digest = _token_digest(local_token)
            log = self.plumbing("parent", _parent_code(self.oda_home, base, digest))
            state = _oda_value(log, "PARENT") or ""
            if state == "created":
                token = secrets.token_hex(16)
                log = self.plumbing("parent token", _token_code(self.oda_home, base, token))
                if (_oda_value(log, "TOKEN WRITE"), _oda_value(log, "TOKEN CHECK")) != (
                    "written",
                    "match",
                ):
                    raise _refuse("the SAS-side parent token could not be written and read back")
                root.replace(_TOKEN_FILE, f"{token}\n".encode("ascii"))
            elif state == "exists":
                if digest is None or _oda_value(log, "TOKEN CHECK") != "match":
                    raise _refuse("SAS-side parent unverified")
            elif state == "elsewhere":
                raise _refuse("DCREATE created the SAS-side parent at another path")
            else:
                raise _refuse("the SAS-side parent folder cannot be created")
        finally:
            root.close()
        attempt_id = self.spec["attempt_id"]
        self.remote_attempt = f"{parent}/{attempt_id}"
        self.create_folders(
            "folders", parent, [attempt_id, *(f"{attempt_id}/{folder}" for folder in folders)]
        )

    def create_folders(self, job: str, base_path: str, relatives: Sequence[str]) -> None:
        """Create the fresh SAS-side folder ``relatives[0]`` and the folders inside it, in order.

        An existing first folder is refused with nothing created in it, so an attempt folder is
        never reused; otherwise the first folder that cannot be created is named.
        """
        log = self.plumbing(job, _directories_code(base_path, relatives))
        state = _oda_value(log, "LAYOUT") or ""
        if state == f"created {len(relatives)}":
            return
        if state == "exists":
            raise _refuse(
                f"the SAS-side folder {relatives[0]} already exists, and nothing was created in "
                "it; an attempt folder is never reused"
            )
        outcome, _, number = state.partition(" ")
        index = int(number) if number.isdigit() and int(number) < len(relatives) else None
        problems = {
            "failed": "could not be created",
            "elsewhere": "was created by DCREATE at a path other than its own",
            "present": "existed inside a folder this run had just created",
        }
        if index is None or outcome not in problems:
            raise _refuse(f"the SAS-side folder job for {relatives[0]} reported no outcome")
        raise _refuse(f"the SAS-side folder {relatives[index]} {problems[outcome]}")

    def remote(self, relative: str) -> str:
        assert self.remote_attempt is not None
        return f"{self.remote_attempt}/{relative}"

    # --- transfers --------------------------------------------------------------------------------

    def scratch(self, stem: str) -> str:
        self.counter += 1
        return f"{self.counter:03d}-{stem}"

    def fetch(self, remote: str, label: str) -> bytes:
        """Download one SAS-side file into an anonymous memory file; return its bytes.

        saspy writes a download to a path, so it is given the ``/proc/self/fd`` path of a
        ``memfd_create`` file: the unscreened bytes never stand in a named file, and only
        :meth:`save`, after its password scan, writes them below the attempt.
        """
        memfd_create = getattr(os, "memfd_create", None)
        if memfd_create is None:
            raise _refuse(
                "this platform has no memfd_create, so a download cannot be kept out of named files"
            )
        descriptor = memfd_create("wpct-download", os.MFD_CLOEXEC)
        try:
            try:
                result = self.op(
                    f"download:{label}", self.sas.download, f"/proc/self/fd/{descriptor}", remote
                )
            except Exception as exc:
                self.transfer_failed(f"download:{label}", error=exc)
                raise
            if not isinstance(result, dict) or not result.get("Success"):
                cause = self.transfer_failed(f"download:{label}", result)
                raise _refuse(f"the download of {label} failed: {cause}")
            os.lseek(descriptor, 0, os.SEEK_SET)
            chunks = []
            while chunk := os.read(descriptor, 1 << 20):
                chunks.append(chunk)
            return b"".join(chunks)
        finally:
            os.close(descriptor)

    def probe_capabilities(self, sample_remote: str, sample_sha256: str, *, peek: bool) -> None:
        log = self.plumbing("capabilities", _capability_code(sample_remote, peek=peek))
        if (_oda_value(log, "OBS") or "").split(" ")[0] in ("", "0"):
            raise _refuse("the capability probe left the session in syntax-check mode")
        self.sas_sha256 = _proven_sha256_method(
            {
                _HASHING_FILE: _digest_value(_oda_value(log, f"{_HASHING_FILE} 1")),
                _HASHING_PARTS: _digest_value(_oda_value(log, f"{_HASHING_PARTS_RECORD} 1")),
            },
            sample_sha256,
        )
        self.peek = peek and not _byte_reader_problems(log)
        self.facts["capabilities"] = {
            "hashing_file": self.sas_sha256 == _HASHING_FILE,
            "sas_sha256": self.sas_sha256,
            "peekclong": self.peek,
        }

    def remote_digests(self, remotes: Sequence[str]) -> list[str | None]:
        """The SAS-side SHA-256 of each file by the proven method; None where none was formed."""
        if self.sas_sha256 is None or not remotes:
            return [None] * len(remotes)
        log = self.plumbing("digests", _hash_code(remotes, self.sas_sha256))
        return _recorded_digests(log, len(remotes))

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

        Each file's local SHA-256 is taken from its bytes before saspy sees them, and the transfer
        file saspy sends must hold those bytes (AAP 0.8.2). After the uploads, the SAS-side SHA-256
        comes from the method the capability probe proved on the first upload. Whenever that method
        is not HASHING_FILE, each file is also downloaded back and hashed locally (AAP 0.5.2); when
        no SAS-side method works, that digest is the only check. A mismatch, or a file the proven
        method cannot hash, is refused.
        """
        for label, data, remote in files:
            transfer = _Transfer(label, remote, _sha256(data), len(data), None, None, "")
            name = self.scratch(Path(remote).name)
            self.transfer.create(name, data)
            try:
                if _sha256(self.transfer.read(name)) != transfer.sha256:
                    raise _refuse(f"the transfer file of {label} differs from the bytes hashed")
                try:
                    result = self.op(
                        f"upload:{label}", self.sas.upload, self.transfer.join(name), remote, False
                    )
                except Exception as exc:
                    self.transfer_failed(f"upload:{label}", error=exc)
                    raise
            finally:
                self.transfer.unlink(name)
            if not isinstance(result, dict) or not result.get("Success"):
                cause = self.transfer_failed(f"upload:{label}", result)
                raise _refuse(f"the upload of {label} failed: {cause}")
            first = not self.uploads and not self.facts.get("capabilities")
            self.uploads.append(transfer)
            if first:
                self.probe_capabilities(remote, transfer.sha256, peek=self.role != "control")
        remotes = [transfer.remote for transfer in self.uploads]
        digests = self.remote_digests(remotes)
        sizes = self.remote_sizes(remotes)
        for transfer, digest, size in zip(self.uploads, digests, sizes, strict=True):
            if self.sas_sha256 is not None and digest is None:
                raise _refuse(
                    f"{self.sas_sha256} formed no SAS-side SHA-256 of {transfer.name} after its "
                    "upload"
                )
            if self.sas_sha256 != _HASHING_FILE:
                transfer.downloaded_sha256 = _sha256(
                    self.fetch(transfer.remote, f"verify:{transfer.name}")
                )
            transfer.method = self.sas_sha256 or _DOWNLOADED_BACK
            transfer.remote_sha256 = transfer.downloaded_sha256 if digest is None else digest
            transfer.remote_bytes = size
            if (
                transfer.remote_sha256 != transfer.sha256
                or transfer.downloaded_sha256 not in (None, transfer.sha256)
                or size != transfer.bytes
            ):
                raise _refuse(
                    f"the SAS-side copy of {transfer.name} differs from the bytes uploaded"
                )

    def download_files(
        self,
        wanted: Sequence[tuple[str, str]],
        recorded: Mapping[str, str | None] | None = None,
    ) -> list[str]:
        """Download each present ``(local name, remote path)``; return the names found absent.

        Each file's SAS-side size and SHA-256 are read before any file is downloaded, by the method
        the capability probe proved (AAP 0.5.2). A file whose SAS-side digest cannot be formed is
        refused: a second download is not source-side integrity. ``recorded`` holds the digests
        the HEX16 job recorded for the files it wrote (AAP 0.5.4): each present file it names must
        carry one equal to its SAS-side digest, and a file absent at download must carry none. Any
        disagreement with the local bytes is refused.
        """
        sizes = self.remote_sizes([remote for _, remote in wanted])
        present = [
            (name, remote, size)
            for (name, remote), size in zip(wanted, sizes, strict=True)
            if size is not None
        ]
        if present and self.sas_sha256 is None:
            raise _refuse(
                "no SAS-side SHA-256 method works in this session (neither HASHING_FILE nor "
                f"{_HASHING_PARTS} gave the first upload its digest), so no output can be hashed "
                "in SAS before its download"
            )
        digests = self.remote_digests([remote for _, remote, _ in present])
        unhashed = [
            name for (name, _, _), digest in zip(present, digests, strict=True) if digest is None
        ]
        if unhashed:
            raise _refuse(
                f"no SAS-side SHA-256 of {', '.join(unhashed)} could be formed before its download"
            )
        recorded = recorded or {}
        problems = [
            f"the HEX16 job recorded no SHA-256 of {name}"
            if recorded[name] is None
            else f"the SHA-256 the HEX16 job recorded for {name} differs from its SAS-side digest"
            for (name, _, _), digest in zip(present, digests, strict=True)
            if name in recorded and recorded[name] != digest
        ]
        found = {name for name, _, _ in present}
        problems += [
            f"the HEX16 job recorded a SHA-256 of {name}, which is absent at download"
            for name, digest in recorded.items()
            if digest is not None and name not in found
        ]
        if problems:
            raise _refuse("; ".join(problems))
        for (name, remote, size), digest in zip(present, digests, strict=True):
            data = self.fetch(remote, name)
            transfer = _Transfer(
                name,
                remote,
                _sha256(data),
                len(data),
                digest,
                size,
                str(self.sas_sha256),
                recorded.get(name),
            )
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


def _hostname(text: str) -> str | None:
    """The last ``SYSHOSTNAME=`` the driver's records in ``text`` state."""
    hosts = qualify.host_records(text)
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


#: The native tables the HEX16 job itself writes into ``wpctcap``: the replica fit's three tables
#: (``%wpct_oda_replica``) and ``decoder_check`` (``_DECODER_STEP``).
_HEX16_JOB_NATIVES = ("glm_replica_estimates", "glm_xpx", "glm_invxpx", "decoder_check")


def _hex16_job_outputs(role: str) -> list[tuple[str, str]]:
    """``(local name, path below the attempt folder)`` of every kept file the HEX16 job of a run of
    ``role`` writes: everything below ``hex16/`` and, for a final run, its native tables."""
    natives = {_native_name(table) for table in _HEX16_JOB_NATIVES} if role == "final" else set()
    return [
        (name, path)
        for name, path in _instrumented_downloads(role)
        if path.startswith("hex16/") or name in natives
    ]


def _hex16_job_digests(log: str, role: str) -> dict[str, str | None]:
    """The SHA-256 the HEX16 job's log records for each of its outputs; None where it has none."""
    outputs = _hex16_job_outputs(role)
    digests = _recorded_digests(log, len(outputs))
    return {name: digest for (name, _), digest in zip(outputs, digests, strict=True)}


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
    # control/pdf is the outputs_folder of the control copy, as the launcher creates <work>/pdf.
    worker.layout([*_repo_folders(), "control", "control/pdf"])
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
        [*_repo_uploads(worker), (_SETTINGS_LABEL, settings, worker.remote(_SETTINGS_SAS))]
    )
    worker.checkpoint("uploaded")
    if not worker.peek:
        # The capability probe did not form the two-reader agreement, so no HEX16 evidence can
        # be generated: the launcher and HEX16 jobs are not run, and acceptance rejects the
        # attempt under the byte-reader condition the probe's setup log records.
        return
    result = worker.submit("launcher", _launcher_job_code(worker.remote_attempt))
    worker.save_text(_SESSION_LOG, result["LOG"])
    worker.create_folders("hex16 folder", worker.remote_attempt, ["hex16"])
    code = _hex16_job_code(
        worker.remote_attempt,
        worker.role,
        cardinality=qualify.pinned_cardinality(RepoPaths.checkout()),
        sha256=worker.sas_sha256,
    )
    hex16_log = worker.submit("hex16", code)["LOG"]
    worker.save_text(_HEX16_LOG, hex16_log)
    worker.download_files(
        [(name, worker.remote(relative)) for name, relative in _instrumented_downloads(worker.role)],
        recorded=_hex16_job_digests(hex16_log, worker.role),
    )
    worker.checkpoint("downloaded")


_WORKER_FLOWS: Mapping[str, Callable[[_Worker], None]] = {
    "probe": _worker_probe,
    "control": _worker_control,
    "instrumented": _worker_instrumented,
}


#: A descriptor number the supervising parent passes the worker, in decimal.
_DESCRIPTOR = re.compile(r"[1-9][0-9]{0,8}")
#: A full git commit name, SHA-1 or SHA-256.
_REVISION = re.compile(r"[0-9a-f]{40}|[0-9a-f]{64}")
#: The roles a job spec may give each mode, as :func:`_role` assigns them.
_MODE_ROLES = {"probe": ("probe",), "control": ("control",), "instrumented": ("baseline", "final")}


def _worker_descriptors(arguments: Sequence[str]) -> tuple[int, int]:
    """The attempt directory and event pipe descriptors the supervising parent passed.

    :func:`_supervise` starts the worker with exactly two inherited descriptors and no path: the
    attempt directory it opened through the no-link walk, private to the current user, and the
    write end of the event pipe. Any other argument list is refused.
    """
    entry = f"{_WORKER_FLAG} is started only by the driver's supervising parent"
    if len(arguments) != 2 or not all(_DESCRIPTOR.fullmatch(argument) for argument in arguments):
        raise _refuse(f"{entry}, with two inherited descriptor numbers")
    attempt_fd, events_fd = (int(argument) for argument in arguments)
    if attempt_fd == events_fd or min(attempt_fd, events_fd) < 3:
        raise _refuse(f"{entry}: its two descriptors must differ, and neither may be 0, 1 or 2")
    try:
        directory, events = os.fstat(attempt_fd), os.fstat(events_fd)
        access = fcntl.fcntl(events_fd, fcntl.F_GETFL) & os.O_ACCMODE
    except OSError:
        raise _refuse(f"{entry}: descriptor {attempt_fd} or {events_fd} is not open") from None
    if (
        not stat.S_ISDIR(directory.st_mode)
        or directory.st_uid != os.getuid()
        or stat.S_IMODE(directory.st_mode) & 0o077
    ):
        raise _refuse(f"{entry}: descriptor {attempt_fd} is not a private attempt directory")
    if not stat.S_ISFIFO(events.st_mode) or access == os.O_RDONLY:
        raise _refuse(f"{entry}: descriptor {events_fd} is not the write end of a pipe")
    for descriptor in (attempt_fd, events_fd):
        os.set_inheritable(descriptor, False)
    return attempt_fd, events_fd


def _worker_attempt(attempt_fd: int) -> tuple[dict[str, Any], _Dir]:
    """The job spec of the inherited attempt directory, and that directory bound to its path.

    The spec is not trusted: before any session is opened, it must name this very directory as
    ``<root>/<attempt_id>`` below a work root that :func:`_prepare_root` verifies; the attempt's
    capture_result.json must show the parent running this attempt, with no worker result yet; and
    every repository file the worker uploads must equal its blob at the bound revision (AAP 0.4.3).
    """
    attempt = _Dir(attempt_fd, "the inherited attempt directory")
    spec = json.loads(attempt.read(_JOB_SPEC))
    if not isinstance(spec, dict) or spec.get("mode") not in _WORKER_FLOWS:
        raise _refuse(f"{_JOB_SPEC} is not a job spec of the driver")
    mode, root, attempt_id = spec["mode"], spec.get("root"), spec.get("attempt_id")
    _validate_id(attempt_id, f"the attempt identifier of {_JOB_SPEC}")
    if (
        not isinstance(root, str)
        or not os.path.isabs(root)
        or os.path.normpath(root) != root
        or spec.get("attempt_dir") != f"{root}/{attempt_id}"
        or spec.get("basename") != Path(root).name
        or spec.get("role") not in _MODE_ROLES[mode]
    ):
        raise _refuse(f"{_JOB_SPEC} does not name its attempt below a work root")
    record = spec.get("record")
    running = json.loads(attempt.read(_CAPTURE_RESULT))
    expected = {"attempt_id": attempt_id, "mode": mode, "role": spec["role"]}
    if (
        not isinstance(record, dict)
        or not isinstance(running, dict)
        or running.get("status") != "running"
        or any(
            record.get(key) != value or running.get(key) != value
            for key, value in expected.items()
        )
        or attempt.exists(_WORKER_RESULT)
    ):
        raise _refuse(f"attempt {attempt_id} is not an attempt the parent is running")
    repo = RepoPaths.checkout()
    if not os.path.lexists(root):
        raise _refuse(f"the work root of {_JOB_SPEC} does not exist")
    with _prepare_root(root, repo) as verified:
        placed = os.stat(attempt_id, dir_fd=verified.fd, follow_symlinks=False)
    held = os.fstat(attempt_fd)
    if (placed.st_dev, placed.st_ino) != (held.st_dev, held.st_ino):
        raise _refuse(f"the inherited attempt directory is not {attempt_id} of its work root")
    if mode != "probe":
        revision = record.get("git_sha_tested")
        if not isinstance(revision, str) or not _REVISION.fullmatch(revision):
            raise _refuse(f"{_JOB_SPEC} names no bound revision of the capture code")
        wanted = [_PROGRAM_SAS, *_MACRO_SAS, _advs_relative(repo)]
        if mode == "instrumented":
            wanted.append(_LAUNCHER)
        with attempt.child(_SOURCE) as source:
            for relative in wanted:
                blob = qualify.blob_sha256(revision, relative, repo.repo_root)
                if blob is None or _sha256(_read_tree(source, relative)) != blob:
                    raise _refuse(f"{_SOURCE}/{relative} is not its blob at the bound revision")
    attempt.path = spec["attempt_dir"]
    return spec, attempt


def _worker_main(arguments: Sequence[str]) -> int:
    """The worker process: run the attempt's SAS work, always closing the session.

    It runs only on the descriptors :func:`_supervise` passes (:func:`_worker_descriptors`) and a
    job spec :func:`_worker_attempt` has verified. A refusal before the work starts is one
    redacted line on stderr with exit 2, and is reported on the event pipe once that is verified.
    """
    redactor = _environment_redactor()
    try:
        attempt_fd, events_fd = _worker_descriptors(arguments)
    except Exception as exc:  # noqa: BLE001 - one redacted line, never a traceback
        sys.stderr.write(f"oda_driver: error: {redactor.message(exc)}\n")
        return EXIT_REFUSED
    events = _Events(events_fd)
    try:
        spec, attempt = _worker_attempt(attempt_fd)
        worker = _Worker(spec, events, attempt)
    except BaseException as exc:  # noqa: BLE001 - every failure is reported on the pipe
        message = redactor.message(f"{type(exc).__name__}: {exc}")
        sys.stderr.write(f"oda_driver: error: {message}\n")
        try:
            events.emit(event="error", message=message)
        except OSError:
            pass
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
    #: The signal that interrupted the supervision (SIGINT, SIGTERM or SIGHUP); the worker tree
    #: was stopped.
    interrupted: str | None = None
    operations: list[dict[str, Any]] = field(default_factory=list)
    errors: list[str] = field(default_factory=list)
    info: dict[str, Any] = field(default_factory=dict)
    #: The session home the worker announced; it only redacts worker.log and is never recorded.
    oda_home: str | None = None
    #: worker.log would have held an identity or the password, so it was withheld (exit 2).
    log_withheld: bool = False
    #: A process of the worker's tree was still there when the teardown deadline passed (exit 2).
    survived: bool = False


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


_PR_SET_CHILD_SUBREAPER = 36
_PR_GET_CHILD_SUBREAPER = 37
#: The most worker stdout and stderr held in memory for worker.log, in bytes.
_WORKER_OUTPUT_LIMIT = 1 << 22


@dataclass(frozen=True)
class _Process:
    """One process as ``/proc/<pid>/stat`` shows it; ``start`` (clock ticks after boot) and the
    pid together name it, so a reused pid is never taken for it."""

    pid: int
    ppid: int
    pgrp: int
    start: int


def _process(pid: int) -> _Process | None:
    try:
        with open(f"/proc/{pid}/stat", "rb") as handle:
            data = handle.read()
    except OSError:
        return None
    # The command name (field 2) is parenthesised and may hold any byte; fields 3 on follow the
    # last ')': state, ppid, pgrp, ... and starttime as field 22.
    fields = data[data.rfind(b")") + 1 :].split()
    try:
        return _Process(pid, int(fields[1]), int(fields[2]), int(fields[19]))
    except (IndexError, ValueError):
        return None


def _processes() -> dict[int, _Process]:
    """Every process ``/proc`` lists now; one that ends while it is read is left out."""
    table = {}
    for name in os.listdir("/proc"):
        if name.isdigit() and (found := _process(int(name))) is not None:
            table[found.pid] = found
    return table


def _send(target: _Process, sig: int) -> None:
    """Send ``sig`` to ``target`` only while its pid still names it.

    A pidfd pins the process its pid names when it is opened, and an equal start time proves that
    process is ``target``; without pidfd support the start-time check alone binds the pid.
    """
    try:
        handle: int | None = os.pidfd_open(target.pid)
    except ProcessLookupError:
        return
    except (AttributeError, OSError):
        handle = None
    try:
        current = _process(target.pid)
        if current is None or current.start != target.start:
            return
        if handle is None:
            os.kill(target.pid, sig)
        else:
            signal.pidfd_send_signal(handle, sig)
    except (ProcessLookupError, PermissionError):
        pass
    finally:
        if handle is not None:
            os.close(handle)


class _WorkerTree:
    """The worker and every process descended from it, none of which may outlive the attempt.

    saspy starts its Java IOM client with ``os.forkpty()``, which gives the client a session and a
    process group of its own, so a signal to the worker's process group never reaches it. While a
    tree is open the driver is a child subreaper (Linux ``PR_SET_CHILD_SUBREAPER``): a descendant
    orphaned by the end of its parent is re-parented to the driver instead of init, so it stays
    reachable. The members are every child the driver gained after the tree opened (the worker
    and those orphans) and their descendants by the parent links of ``/proc``. Processes are named
    by pid and start time, never by name, and only members and their process groups are signalled.
    The driver is single-threaded, so no other code of it starts a child while a tree is open.
    """

    def __init__(self) -> None:
        self.owner = os.getpid()
        self.process: subprocess.Popen | None = None
        #: The one teardown of the tree, as monotonic times set when it starts: when SIGKILL is due
        #: and when reaping ends. A later stop, sweep or close keeps them, so the stop, the sweep
        #: and the close together never wait past that one deadline (AAP 0.5.5).
        self.teardown: tuple[float, float] | None = None
        try:
            self.libc = ctypes.CDLL(None, use_errno=True)
            previous = ctypes.c_int(0)
            enabled = (
                self.libc.prctl(_PR_GET_CHILD_SUBREAPER, ctypes.byref(previous), 0, 0, 0) == 0
                and self.libc.prctl(_PR_SET_CHILD_SUBREAPER, 1, 0, 0, 0) == 0
            )
        except (AttributeError, OSError):
            enabled = False
        if not enabled:
            raise _refuse(
                "the driver cannot become a child subreaper (Linux prctl PR_SET_CHILD_SUBREAPER), "
                "so no deadline could reach the SAS client saspy starts in a session of its own"
            )
        self.previous = previous.value
        try:
            self.foreign = {
                (child.pid, child.start)
                for child in _processes().values()
                if child.ppid == self.owner
            }
        except OSError as exc:
            self.close()
            raise _refuse(f"the process table /proc cannot be read: {exc}") from exc

    def spawn(self, argv: Sequence[str], **options: Any) -> subprocess.Popen:
        self.process = subprocess.Popen(argv, **options)
        return self.process

    def members(self) -> list[_Process]:
        """Every process of the tree now, the exited but unreaped included."""
        table = _processes()
        children: dict[int, list[int]] = {}
        for entry in table.values():
            children.setdefault(entry.ppid, []).append(entry.pid)
        pending = [
            pid
            for pid in children.get(self.owner, [])
            if (pid, table[pid].start) not in self.foreign
        ]
        found: dict[int, _Process] = {}
        while pending:
            pid = pending.pop()
            if pid not in found:
                found[pid] = table[pid]
                pending.extend(children.get(pid, []))
        return sorted(found.values(), key=lambda member: member.pid)

    def signal(self, sig: int) -> None:
        """Send ``sig`` to the process group of every member, then to every member."""
        members = self.members()
        own = os.getpgrp()
        for group in sorted({member.pgrp for member in members if member.pgrp > 1} - {own}):
            try:
                os.killpg(group, sig)
            except (ProcessLookupError, PermissionError):
                pass
        for member in members:
            _send(member, sig)

    def reap(self) -> None:
        """Reap every exited child of the driver in the tree: the worker through its Popen."""
        if self.process is not None:
            self.process.poll()
        worker = None if self.process is None else self.process.pid
        for member in self.members():
            if member.ppid == self.owner and member.pid != worker:
                try:
                    os.waitpid(member.pid, os.WNOHANG)
                except ChildProcessError:
                    pass

    def settle(self, deadline: float) -> bool:
        """Reap members as they end; True once none is left, False when the monotonic ``deadline``
        passes first (at once when it has passed already)."""
        while True:
            self.reap()
            if not self.members():
                return True
            remaining = deadline - time.monotonic()
            if remaining <= 0:
                return False
            time.sleep(min(remaining, _POLL_SECONDS))

    def _begin(self, kill_after: float, reap_until: float) -> tuple[float, float]:
        """Start the teardown, with SIGKILL due ``kill_after`` and reaping ending ``reap_until``
        seconds from now, unless it has started already; its (SIGKILL, end) times are returned."""
        if self.teardown is None:
            now = time.monotonic()
            self.teardown = (now + kill_after, now + reap_until)
        return self.teardown

    def stop(self) -> list[_Process]:
        """SIGTERM to every member and its group, SIGKILL 30 s later to what is left, then reaping
        until 60 s after the SIGTERM (AAP 0.5.5); the members still left are returned. A stop once
        the teardown has started (after a sweep, or a stop an exception cut short) sends no second
        SIGTERM and keeps that teardown's times."""
        resumed = self.teardown is not None
        kill_at, deadline = self._begin(_KILL_GRACE_SECONDS, _KILL_GRACE_SECONDS + _REAP_SECONDS)
        if not resumed:
            self.signal(signal.SIGTERM)
        if self.settle(kill_at):
            return []
        self.signal(signal.SIGKILL)
        self.settle(deadline)
        return self.members()

    def sweep(self) -> list[_Process]:
        """After the worker's own exit: SIGKILL whatever of the tree is left and reap it until the
        teardown ends, either 60 s after this sweep starts it (the teardown deadline of AAP 0.5.5)
        or at the end an earlier stop or sweep set; the members still left are returned."""
        _, deadline = self._begin(0, _TEARDOWN_SECONDS)
        self.reap()
        if self.members():
            self.signal(signal.SIGKILL)
            self.settle(deadline)
        return self.members()

    def close(self) -> None:
        """Last step on every path out of supervision: SIGKILL any member left and reap it until the
        teardown ends, so after a stop or sweep close waits only for what is left of that teardown
        (nothing once it has ended), and alone it reaps for at most 30 s; then give the driver its
        subreaper setting back."""
        try:
            if self.process is not None and self.members():
                _, deadline = self._begin(0, _REAP_SECONDS)
                self.signal(signal.SIGKILL)
                self.settle(deadline)
        finally:
            self.libc.prctl(_PR_SET_CHILD_SUBREAPER, self.previous, 0, 0, 0)


class _WorkerOutput:
    """The worker's stdout and stderr, held in memory as whole lines until they are redacted.

    At most ``_WORKER_OUTPUT_LIMIT`` bytes of whole lines are kept; a later line, or one longer
    than the limit, is counted and dropped whole, so no identity is cut into a piece the redaction
    could miss. Nothing of it reaches the disk before it is redacted.
    """

    def __init__(self, descriptor: int) -> None:
        self.fd = descriptor
        os.set_blocking(descriptor, False)
        self.open = True
        self.lines: list[bytes] = []
        self.size = 0
        self.partial = b""
        self.skipping = False
        self.dropped = 0

    def read(self) -> None:
        """Read what the pipe holds now; the end of the stream closes it."""
        while self.open:
            try:
                chunk = os.read(self.fd, 65536)
            except BlockingIOError:
                return
            if not chunk:
                self.open = False
                if self.partial:
                    self._keep(self.partial)
                    self.partial = b""
                return
            parts = (self.partial + chunk).split(b"\n")
            self.partial = parts.pop()
            for part in parts:
                self._keep(part + b"\n")
            if len(self.partial) > _WORKER_OUTPUT_LIMIT:
                self.dropped += len(self.partial)
                self.partial = b""
                self.skipping = True

    def _keep(self, line: bytes) -> None:
        if self.skipping:
            self.skipping = False
            self.dropped += len(line)
        elif self.size + len(line) > _WORKER_OUTPUT_LIMIT:
            self.dropped += len(line)
        else:
            self.lines.append(line)
            self.size += len(line)

    def data(self) -> bytes:
        kept = b"".join(self.lines)
        if self.dropped:
            dropped = qualify._count(
                self.dropped,
                "more byte of worker output was not kept",
                "more bytes of worker output were not kept",
            )
            kept += f"[{dropped}]\n".encode("ascii")
        return kept


def _write_worker_log(
    attempt: _Dir, output: _WorkerOutput, seen: _Supervision, redactor: _Redactor
) -> None:
    """Write worker.log redacted (AAP 0.5.8); one that would still hold an identity is withheld."""
    redactor = redactor.with_session(seen.oda_home)
    data = redactor.data(output.data())
    hits = redactor.identity_hits(data)
    if hits:
        seen.log_withheld = True
        seen.errors.append(f"{_WORKER_LOG} would hold {', '.join(hits)} and is withheld")
        return
    attempt.create(_WORKER_LOG, data, _RECORD_MODE)


class _Signalled(BaseException):
    """An interrupting signal reached the supervising parent (see :class:`_ParentSignals`)."""

    def __init__(self, name: str) -> None:
        super().__init__(name)
        self.name = name


class _ParentSignals:
    """The parent's SIGINT, SIGTERM and SIGHUP handlers while it supervises a worker.

    By default SIGTERM and SIGHUP end the driver at once, and SIGINT raises KeyboardInterrupt
    wherever the driver is, inside the spawn or the teardown too; either way the worker, saspy's
    IOM client and the SAS session could outlive the driver, beyond every deadline. While
    installed, the handlers note the first such signal; once armed it is raised as
    :class:`_Signalled`, which stops the tree like an expired deadline. It is raised once only: a
    later signal, or one that comes during the spawn or while the tree is being stopped, is noted
    and cannot cut either short. A signal the driver was started to ignore (``nohup``, a background
    job) stays ignored. The driver's previous handlers come back when supervision ends. The worker
    never inherits these handlers, because exec resets every caught signal to its default action.
    """

    SIGNALS = (signal.SIGINT, signal.SIGTERM, signal.SIGHUP)

    def __init__(self) -> None:
        self.received: str | None = None
        self.armed = False
        self.previous: dict[int, Any] = {}

    def install(self) -> None:
        for sig in self.SIGNALS:
            if signal.getsignal(sig) == signal.SIG_IGN:
                continue
            try:
                self.previous[sig] = signal.signal(sig, self._handle)
            except ValueError as exc:  # a handler can be set only in the main thread
                raise _refuse(
                    f"the driver cannot take {sig.name} while it supervises the worker: {exc}"
                ) from exc

    def _handle(self, signum: int, frame: object) -> None:
        if self.received is None:
            self.received = signal.Signals(signum).name
        if self.armed:
            self.armed = False
            raise _Signalled(self.received)

    def arm(self) -> None:
        """Raise the first signal from now on; one that came before is raised at once."""
        self.armed = True
        if self.received is not None:
            self.armed = False
            raise _Signalled(self.received)

    def disarm(self) -> None:
        self.armed = False

    def restore(self) -> None:
        """Give back the previous handlers; one not set from Python (None) becomes the default."""
        while self.previous:
            sig, handler = self.previous.popitem()
            signal.signal(sig, signal.SIG_DFL if handler is None else handler)


def _watch(
    seen: _Supervision,
    process: subprocess.Popen,
    events: int,
    output: _WorkerOutput,
    job_seconds: int,
) -> None:
    """Follow the worker's events until it exits (``exit_code``) or a deadline expires
    (``timed_out``), reading its output as it comes so the worker never blocks on a full pipe."""
    buffer = b""
    current: str | None = None
    last = "the start of the worker"
    deadline = time.monotonic() + _GAP_SECONDS
    while True:
        remaining = deadline - time.monotonic()
        if remaining <= 0:
            seen.timed_out = current or f"the gap after {last}"
            return
        watched = [events, output.fd] if output.open else [events]
        ready, _, _ = select.select(watched, [], [], min(remaining, 5.0))
        if output.fd in ready:
            output.read()
        if events not in ready:
            continue
        chunk = os.read(events, 65536)
        if not chunk:
            break
        buffer += chunk
        while b"\n" in buffer:
            line, buffer = buffer.split(b"\n", 1)
            try:
                event = json.loads(line.decode("utf-8"))
            except (UnicodeDecodeError, ValueError):
                event = None
            if not isinstance(event, dict):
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
                home = event.pop("oda_home", None)
                if isinstance(home, str) and home:
                    seen.oda_home = home
                seen.info.update({k: v for k, v in event.items() if k not in ("event", "op")})
    # The event pipe closed: the worker is ending, and gets one gap to exit.
    deadline = time.monotonic() + _GAP_SECONDS
    while (code := process.poll()) is None:
        remaining = deadline - time.monotonic()
        if remaining <= 0:
            seen.timed_out = f"the exit of the worker after {last}"
            return
        if output.open:
            ready, _, _ = select.select([output.fd], [], [], min(remaining, _POLL_SECONDS))
            if ready:
                output.read()
        else:
            time.sleep(min(remaining, _POLL_SECONDS))
    seen.exit_code = code


def _supervise(attempt: _Dir, job_seconds: int, redactor: _Redactor) -> _Supervision:
    """Run the worker on the attempt's job spec and enforce the deadline of every operation.

    The pipes, the worker and every process descended from it have this one owner. Whatever ends
    the supervision (a deadline, the worker's exit, an exception or an interruption), the whole
    tree is stopped and reaped before any descriptor closes; an interruption is recorded like a
    deadline (``interrupted``, exit 2) and any other exception is raised again once the tree is
    gone. An interruption is SIGINT, SIGTERM or SIGHUP, which the parent takes from before the
    spawn until the tree is closed (:class:`_ParentSignals`). The worker's stdout and stderr come
    back on a pipe and reach ``worker.log`` only redacted.
    """
    seen = _Supervision()
    tree = _WorkerTree()
    descriptors: list[int] = []
    signals = _ParentSignals()
    try:
        signals.install()
        events, events_end = os.pipe()
        descriptors += [events, events_end]
        stream, stream_end = os.pipe()
        descriptors += [stream, stream_end]
        try:
            process = tree.spawn(
                [
                    sys.executable,
                    str(Path(__file__).resolve()),
                    _WORKER_FLAG,
                    # Descriptors only, never a path: the worker reads its job spec through the
                    # attempt directory this run opened, and refuses any other start.
                    str(attempt.fd),
                    str(events_end),
                ],
                stdin=subprocess.DEVNULL,
                stdout=stream_end,
                stderr=stream_end,
                pass_fds=(attempt.fd, events_end),
                start_new_session=True,
                cwd=str(_PROJECT_DIR),
            )
        finally:
            # The parent keeps no write end, so each stream ends with the last member holding it.
            for descriptor in (events_end, stream_end):
                descriptors.remove(descriptor)
                os.close(descriptor)
        try:
            output = _WorkerOutput(stream)
            try:
                try:
                    signals.arm()
                    _watch(seen, process, events, output, job_seconds)
                finally:
                    signals.disarm()
            except _Signalled as exc:
                seen.interrupted = exc.name
            ending = seen.timed_out is not None or seen.interrupted is not None
            survivors = tree.stop() if ending else tree.sweep()
        except BaseException:
            tree.stop()
            raise
        if survivors:
            seen.survived = True
            seen.errors.append(
                qualify._count(len(survivors), "process of the worker", "processes of the worker")
                + " survived SIGKILL: pid "
                + ", ".join(str(member.pid) for member in survivors)
            )
        output.read()
        _write_worker_log(attempt, output, seen, redactor)
        # A signal noted once the watch had ended still ends the run, as interrupted.
        if seen.interrupted is None and signals.received is not None:
            seen.interrupted = signals.received
        return seen
    finally:
        try:
            tree.close()
        finally:
            try:
                for descriptor in descriptors:
                    os.close(descriptor)
            finally:
                signals.restore()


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


#: The most offending records quoted for one count, so a log with many ERROR lines still gives a
#: short diagnostic; the count reason before them always gives the total.
_SHOWN_RECORDS = 5


def _offending_records(
    log: str,
    text: str,
    numbers: Sequence[int],
    redactor: _Redactor,
    subjects: Iterable[str] = (),
) -> tuple[str, ...]:
    """The records behind a count: the first ``_SHOWN_RECORDS`` lines of ``text`` at the 1-based
    ``numbers``, each named by its log and line number, as one-line messages.

    ``text`` is the log as redacted for the record (``_Attempt.text``), the Latin-1 view of its
    bytes; each quoted line is also cleared of the password and of control characters. A line
    whose bytes hold the ``SODA_USER`` or ``SODA_PASSWORD`` value or a value of ``subjects`` or of
    the redactor's subject values (the STUDYID and USUBJID values of the captured
    ``css_anadata``), in any byte form qualify checks
    (:meth:`wpct.qualify.ProtectedValues.held_by`), is never quoted; it still counts and keeps its
    line number.
    """
    lines = qualify._text_lines(text)
    protected = qualify.ProtectedValues.of(
        (redactor.user, redactor.password), (*redactor.subject_values, *subjects)
    )
    shown = []
    for number in numbers[:_SHOWN_RECORDS]:
        line = lines[number - 1] if 0 < number <= len(lines) else ""
        quoted = (
            "(not quoted: it holds a secret or a subject value)"
            if protected.held_by(line)
            else redactor.message(line)
        )
        shown.append(f"the {log} log, line {number}: {quoted}")
    hidden = len(numbers) - _SHOWN_RECORDS
    if hidden > 0:
        such = qualify._count(hidden, "more such line is", "more such lines are")
        shown.append(f"the {log} log: {such} not quoted")
    return tuple(shown)


#: The capture_result.json fields a bound attempt is used through, each with the JSON types
#: :func:`_start` writes for it: ``None`` stands for a probe's inputs and revision, an identifier
#: that was not given and an attempt that has not finished.
_ATTEMPT_FIELDS: dict[str, tuple[type, ...]] = {
    "attempt_id": (str,),
    "role": (str,),
    "status": (str,),
    "command": (str,),
    "control_attempt_id": (str, type(None)),
    "baseline_attempt_id": (str, type(None)),
    "git_sha_tested": (str, type(None)),
    "started_utc": (str,),
    "finished_utc": (str, type(None)),
    "inputs": (dict, type(None)),
    "environment": (dict,),
    "dependencies": (dict,),
    "uploads": (list,),
    "files": (dict,),
}
_FILE_SHA256 = re.compile(r"[0-9a-f]{64}")


def _attempt_record_problem(record: object, attempt_id: str) -> str | None:
    """Why an attempt's capture_result.json cannot bind it, or ``None`` when its shape holds.

    The record must be a JSON object naming ``attempt_id``, with every field of
    ``_ATTEMPT_FIELDS`` in one of its types; a control, baseline or final run must also record its
    inputs and revision, and a baseline or final run its launcher digest. Each ``files`` entry must
    give its file's SHA-256 (64 lowercase hex digits) and byte count (an integer, never a
    boolean, of at least 0). The text names a field or a file, never a value.
    """
    if not isinstance(record, dict):
        return "is not a JSON object"
    for key, types in _ATTEMPT_FIELDS.items():
        if key not in record:
            return f"lacks {key}"
        if not isinstance(record[key], types):
            return f"records {key} with the wrong type"
    if record["attempt_id"] != attempt_id:
        return "names another attempt"
    if record["role"] != "probe" and (
        record["inputs"] is None or record["git_sha_tested"] is None
    ):
        return "lacks the inputs or the revision of its run"
    if record["role"] in ("baseline", "final") and not isinstance(
        record["inputs"].get("launcher_sha256"), str
    ):
        return "lacks the launcher digest of its inputs"
    for name, entry in record["files"].items():
        if not (
            isinstance(entry, dict)
            and isinstance(entry.get("sha256"), str)
            and _FILE_SHA256.fullmatch(entry["sha256"])
            and type(entry.get("bytes")) is int
            and entry["bytes"] >= 0
        ):
            return f"records no SHA-256 and byte count for {message_path(name)!r}"
    return None


def _parse_native(data: bytes) -> qualify.NativeTable | None:
    """Parse native bytes, exactly as they were hashed, through the seam ``qualify._read_native``.

    pyreadstat reads only by path, so the bytes go to an anonymous memory file (Linux
    ``memfd_create``), sealed against every write, resize and further seal, which the seam then
    reads through ``/proc/self/fd``: what is parsed is exactly what was hashed, no file is opened
    again by name, and nothing is written to disk. ``None`` when the bytes do not parse.

    Raises:
        OSError: The memory file cannot be made, filled or sealed; the driver's own failure,
            never a fault of the file.
    """
    seals = fcntl.F_SEAL_SEAL | fcntl.F_SEAL_SHRINK | fcntl.F_SEAL_GROW | fcntl.F_SEAL_WRITE
    descriptor = os.memfd_create("wpct-native", os.MFD_CLOEXEC | os.MFD_ALLOW_SEALING)
    try:
        view = memoryview(data)
        while view:
            written = os.write(descriptor, view)
            view = view[written:]
        fcntl.fcntl(descriptor, fcntl.F_ADD_SEALS, seals)
        try:
            return qualify._read_native(f"/proc/self/fd/{descriptor}")
        except Exception:  # noqa: BLE001 - unparseable native bytes are a reported condition
            return None
    finally:
        os.close(descriptor)


#: The downloaded files that are tables: native files, and the CSV exports, HEX16 files and
#: column catalog, which are all CSVs.
_TABLE_SUFFIXES = (".sas7bdat", ".csv")


def _table_rows(name: str, data: bytes) -> int | None:
    """The data rows of a downloaded table file, counted as staging counts them: a native file's
    observations, a CSV's records below its header; ``None`` when the bytes do not parse."""
    if name.endswith(".sas7bdat"):
        native = _parse_native(data)
        return None if native is None else len(native.frame)
    try:
        return len(qualify._parse_csv(data)[1])
    except ValueError:
        return None


class _Attempt:
    """An attempt's capture_result.json and download/ files, each re-hashed on reading.

    The session home is read back from the attempt's own raw setup log, so a later run can redact
    the attempt's texts without a session.
    """

    def __init__(self, root: _Dir, attempt_id: str) -> None:
        self.attempt_id = _validate_id(attempt_id, "a bound attempt identifier")
        self.directory = _open_attempt(root, attempt_id)
        try:
            record = json.loads(self.directory.read(_CAPTURE_RESULT))
            problem = _attempt_record_problem(record, attempt_id)
            if problem is not None:
                raise _refuse(f"the {_CAPTURE_RESULT} of attempt {attempt_id} {problem}")
            self.record: dict[str, Any] = record
            self.raw: dict[str, bytes] = {}
            self.natives: dict[str, qualify.NativeTable | None] = {}
            with self.directory.child(_DOWNLOAD) as download:
                for name, entry in record["files"].items():
                    data = download.read(name)
                    if _sha256(data) != entry["sha256"] or len(data) != entry["bytes"]:
                        raise _refuse(
                            f"{message_path(name)} of attempt {attempt_id} differs from its record"
                        )
                    self.raw[name] = data
            setup = self.raw.get(_SETUP_LOG, b"").decode("latin-1")
            home = _oda_value(setup, "HOME")
            self.redactor = _environment_redactor(root.path).with_session(
                home.rstrip("/") if home else None
            )
        except BaseException as exc:
            # The directory is closed on every failed binding, whatever the failure.
            self.directory.close()
            if isinstance(exc, (OSError, ValueError, RecursionError)):
                reason = f"attempt {attempt_id} cannot be read: {type(exc).__name__}"
                raise _refuse(reason) from None
            raise

    @property
    def role(self) -> str:
        return str(self.record.get("role", ""))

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
        """The native file of ``table``, parsed once from the bytes hashed on reading.

        ``None`` when the attempt holds no such file or its bytes do not parse; the download is
        never opened again, so every check of the attempt sees the snapshot that was verified.
        """
        name = _native_name(table)
        data = self.raw.get(name)
        if data is None:
            return None
        if name not in self.natives:
            self.natives[name] = _parse_native(data)
        return self.natives[name]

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
            (
                *qualify.control_accepted(
                    texts[_CONTROL_SESSION_LOG],
                    texts[_CONTROL_LOG],
                    texts[_CONTROL_LST],
                    paths=RepoPaths.checkout(),
                ),
                # The ERROR lines qualify counts, quoted: they reject the control already.
                *(
                    record
                    for name, text in (
                        ("control session", texts[_CONTROL_SESSION_LOG]),
                        ("control program", texts[_CONTROL_LOG]),
                    )
                    for record in _offending_records(
                        name, text, qualify.error_lines(text), control.redactor
                    )
                ),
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


def _role_tables(role: str) -> tuple[tuple[str, str, str], ...]:
    return _FINAL_TABLES if role == "final" else _BASELINE_TABLES


def _byte_reader_condition(attempt: _Attempt) -> _Condition:
    """The two-reader rule of a baseline or final run, from its own capability probe record."""
    return _Condition(_BYTE_READERS, _byte_reader_problems(attempt.text(_SETUP_LOG)))


#: The header ``_CATALOG_STEP`` writes, and the only library it exports.
_CATALOG_COLUMNS = ("libname", "memname", "name", "type", "length")
_CATALOG_LIBRARY = "WPCTCAP"


def _catalog(
    data: bytes | None,
) -> tuple[dict[str, list[qualify.NativeColumn]] | None, tuple[str, ...]]:
    """The HEX16 job's ``dictionary.columns`` export, by upper-cased member name, and its problems.

    The catalog is SAS output, so its defects are acceptance problems, never errors: a missing or
    unparseable file, or one without ``_CATALOG_STEP``'s header, gives no catalog (``None``); a row
    outside ``WPCTCAP``, or one naming no SAS member, column name, type or storage width SAS stores
    (``qualify._catalog_column``), is left out and counted. Messages give row numbers, never values.
    """
    if data is None:
        return None, (f"{_COLUMNS_CSV} is missing",)
    try:
        header, records = qualify._parse_csv(data)
    except ValueError as exc:
        return None, (f"{_COLUMNS_CSV} {exc}",)
    if tuple(header) != _CATALOG_COLUMNS:
        return None, (f"{_COLUMNS_CSV} does not have the columns {', '.join(_CATALOG_COLUMNS)}",)
    columns: dict[str, list[qualify.NativeColumn]] = {}
    malformed: list[int] = []
    for number, record in enumerate(records, start=1):
        value = dict(zip(header, record, strict=True))
        column = qualify._catalog_column(
            {"column": value["name"], "type": value["type"], "length": value["length"]}
        )
        if (
            column is None
            or value["libname"] != _CATALOG_LIBRARY
            or not qualify._SAS_NAME.fullmatch(value["memname"])
        ):
            malformed.append(number)
            continue
        columns.setdefault(value["memname"].upper(), []).append(column)
    if not malformed:
        return columns, ()
    rows = (
        f"1 malformed data row (row {malformed[0]})"
        if len(malformed) == 1
        else f"{len(malformed)} malformed data rows (the first is row {malformed[0]})"
    )
    return columns, (f"{_COLUMNS_CSV} has {rows}",)


def _instrumented_conditions(
    capture: _Attempt, control: _Attempt, baseline: _Attempt | None
) -> list[_Condition]:
    """Every capture-acceptance condition of a baseline or final run (AAP 0.5.6), via qualify."""
    role = capture.role
    readers = _byte_reader_condition(capture)
    if not readers.ok:
        # Without both stored-byte readers no HEX16 cell has established bits, and the worker
        # stopped before the launcher job, so no other condition has evidence to judge.
        return [readers]
    conditions: list[_Condition] = [readers]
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
    # Each count is followed by the records it counts, so a rejection names its offending lines.
    try:
        subjects = _subject_values(capture)
    except InputDataError:
        subjects = frozenset()
    error_problems: list[str] = []
    warning_problems: list[str] = []
    for name, text in (("session", session), ("program", program), ("HEX16", hex16)):
        numbers = qualify.error_lines(text)
        if numbers:
            lines = qualify._count(
                len(numbers), "line beginning ERROR stands", "lines beginning ERROR stand"
            )
            error_problems.append(f"{lines} in the {name} log")
            error_problems.extend(
                _offending_records(name, text, numbers, capture.redactor, subjects)
            )
        numbers = qualify.row_count_warnings(text)
        if numbers:
            warning_problems.append(
                f"the {name} log holds {qualify._count(len(numbers), 'row-count warning')}"
            )
            warning_problems.extend(
                _offending_records(name, text, numbers, capture.redactor, subjects)
            )
    conditions.append(_Condition("no ERROR lines", tuple(error_problems)))
    conditions.append(_Condition("no row-count warnings", tuple(warning_problems)))
    cardinality = qualify.pinned_cardinality(RepoPaths.checkout())
    # Only a final run's HEX16 job writes the column catalog (a baseline's writes its three HEX16
    # files alone), so storage lengths are a final-run condition.
    catalog, catalog_problems = (
        _catalog(capture.raw.get(_COLUMNS_CSV)) if role == "final" else (None, ())
    )
    row_problems: list[str] = []
    hex_problems: list[str] = []
    length_problems: list[str] = list(catalog_problems)
    for spec_role, table, stratum in _role_tables(role):
        expected = _spec(spec_role).expected_rows(cardinality, stratum or None)
        native = capture.native(table)
        hex_table, problems = capture.hex_table(spec_role, table)
        hex_problems.extend(f"{table}: {problem}" for problem in problems)
        if native is None:
            row_problems.append(f"{table}: the native file is missing or unreadable")
        elif len(native.frame) != expected:
            row_problems.append(
                f"{table}: the native file has {qualify._count(len(native.frame), 'row')}, "
                f"not {expected}"
            )
        if hex_table is not None and hex_table.rows != expected:
            row_problems.append(
                f"{table}: the HEX16 file has {qualify._count(hex_table.rows, 'row')}, "
                f"not {expected}"
            )
        if (
            native is not None
            and catalog is not None
            and list(native.columns) != catalog.get(table.upper(), [])
        ):
            length_problems.append(
                f"{table}: the native names, types or storage widths differ from dictionary.columns"
            )
    conditions.append(_Condition("row counts", tuple(row_problems)))
    conditions.append(_Condition("HEX16 files", tuple(hex_problems)))
    if role == "final":
        conditions.append(_Condition("storage lengths", tuple(length_problems)))
    csv_problems: list[str] = []
    csv_tables = [*_LOADER_TABLES, *(_HEX16_JOB_CSV_TABLES if role == "final" else ())]
    for table in csv_tables:
        data = capture.raw.get(_csv_name(table))
        if data is None:
            csv_problems.append(f"{_csv_name(table)} is missing")
            continue
        native = capture.native(table)
        csv_problems.extend(
            f"{_csv_name(table)}: {problem}"
            for problem in qualify.check_table_csv(
                data,
                table,
                rows=_spec(table).expected_rows(cardinality),
                native_columns=None if native is None else [c.name for c in native.columns],
            )
        )
    conditions.append(_Condition("CSV files", tuple(csv_problems)))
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
        decoder, problems = qualify.build_decoder_table(rows, capture.native("decoder_check"))
        conditions.append(_Condition("decoder check", problems))
    else:
        # A baseline's HEX16 job builds no decoder_check (AAP 0.5.4): its pairs are checked
        # through a table of their own here, and through the final's verified table before the
        # final's baseline agreement relies on them.
        decoder = None
    conditions.append(
        _Condition(
            "staged copy only observes",
            qualify.check_staged_diff(
                texts[_STAGED_DIFF], "instrumented" if role == "final" else "baseline"
            ),
        )
    )
    conditions.append(
        _Condition(
            "native cross-check",
            # A final run's pairs are decoded through its verified decoder table alone (AAP 0.5.7).
            # Without it no HEX16 bit is established, so one reason stands for every pair and no
            # cell is counted as a disagreement, as in qualify's admission.
            (
                (
                    "the attempt's native and HEX16 pairs cannot be cross-checked: the decoder "
                    "check did not pass, so the decoder is unverified"
                ),
            )
            if role == "final" and decoder is None
            else _pair_problems(capture, decoder),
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
                # The rejecting class is the row-count warnings, so its records are those quoted
                # under that condition.
                f"{qualify._count(len(warnings.rejecting), 'warning rejects', 'warnings reject')} "
                "the capture: the row-count warnings quoted under 'no row-count warnings'"
                for _ in [0]
                if warnings.rejecting
            ),
        )
    )
    if role == "final":
        if baseline is None:
            conditions.append(_Condition("baseline agreement", ("no baseline is bound",)))
        else:
            conditions.append(
                _Condition(
                    "baseline native cross-check",
                    _pair_problems(baseline, decoder)
                    if decoder is not None
                    else ("the bound baseline's pairs cannot be cross-checked without a decoder",),
                )
            )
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
    return tuple(
        qualify._settings_problems(
            launcher, uploaded, raw_diff, _NUMFMT, attempt=capture.attempt_id
        )
    )


def _pair_problems(
    attempt: _Attempt, decoder: qualify.DecoderTable | None
) -> tuple[str, ...]:
    """The native cross-check (AAP 0.6.3) of every native and HEX16 pair the attempt's role
    retains, through ``decoder`` or, when it is ``None``, a table each pair gives itself."""
    problems: list[str] = []
    for spec_role, table, stratum in _role_tables(attempt.role):
        hex_table, _ = attempt.hex_table(spec_role, table)
        problems.extend(
            qualify._native_cross_check(
                table, _spec(spec_role), stratum, hex_table, attempt.native(table), decoder
            )
        )
    return tuple(problems)


_PROBE_FINISHED = re.compile(r"^NOTE: \(WPCT ODA\) Probe finished with SYSCC=(.*)$")


def _probe_syscc(probe_log: str) -> int | None:
    """The SYSCC of the probe job's final ``Probe finished with SYSCC=`` record (AAP 0.5.1), the
    one its completion condition reads; ``None`` when there is no record or it prints no integer."""
    values = [m[1] for line in qualify._text_lines(probe_log) if (m := _PROBE_FINISHED.match(line))]
    return qualify._syscc_value(values[-1]) if values else None


def _warning_inventory(logs: Iterable[tuple[str, str | None]]) -> dict[str, list[str] | None]:
    """The WARNING lines of each named log, in log order, from its redacted text (AAP 0.5.5);
    ``None`` for a log the attempt did not produce.

    The warning classes of AAP 0.5.6 sort a capture's warnings against its control, so a probe or
    a control, which has none to sort against, records its warnings by log.
    """
    return {
        name: None
        if text is None
        else [line for line in qualify._text_lines(text) if line.startswith("WARNING")]
        for name, text in logs
    }


def _probe_conditions(probe_log: str | None, redactor: _Redactor) -> list[_Condition]:
    """The probe's conditions (AAP 0.5.1) from its redacted log; each failed one quotes the records
    it read: the final completion record, the ERROR lines or the GLM's observation count."""
    if probe_log is None:
        return [_Condition("probe log", ("the probe job wrote no log",))]
    lines = qualify._text_lines(probe_log)

    def last(prefix: str) -> list[int]:
        return [n for n, line in enumerate(lines, 1) if line.startswith(prefix)][-1:]

    finished = (
        ()
        if _probe_syscc(probe_log) == 0
        else (
            "the probe job did not finish with SYSCC=0",
            *_offending_records(
                "probe", probe_log, last("NOTE: (WPCT ODA) Probe finished with SYSCC="), redactor
            ),
        )
    )
    errors = qualify.error_lines(probe_log)
    read = _oda_value(probe_log, "Probe GLM Number of Observations Read")
    glm = (
        ()
        if read == "2"
        else (
            "the GLM step did not read 2 observations",
            *_offending_records(
                "probe",
                probe_log,
                last("NOTE: (WPCT ODA) Probe GLM Number of Observations Read="),
                redactor,
            ),
        )
    )
    return [
        _Condition("probe completion", finished),
        _Condition(
            "no ERROR lines",
            (
                qualify._count(len(errors), "line beginning ERROR", "lines beginning ERROR"),
                *_offending_records("probe", probe_log, errors, redactor),
            )
            if errors
            else (),
        ),
        _Condition("probe GLM", glm),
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
#: The manifest keys of the two committed CSVs that are no SAS table, as admission checks them.
_CSV_KEYS = qualify._CSV_FILE_KEYS


@dataclass
class _Entry:
    """One evidence-index row of the stage, with the bytes it binds.

    ``staged`` and ``raw_staged`` are the ``(bytes, sha256)`` of the staged file and of its raw
    copy, taken from each closed file as read back through the stage's descriptors (AAP 0.8.2);
    the index row and the manifest entry describe those files, never the bytes in memory.
    """

    binding: qualify.EvidenceBinding
    attempt_id: str
    path: str
    data: bytes
    raw: bytes | None = None
    rows: int | None = None
    columns: list[dict[str, Any]] | None = None
    keys: list[str] | None = None
    staged: tuple[int, str] | None = None
    raw_staged: tuple[int, str] | None = None

    def sealed(self) -> tuple[int, str]:
        """The staged file's ``(bytes, sha256)``; an entry not yet staged is refused."""
        if self.staged is None:
            raise _refuse(f"{self.path} is described before it was staged")
        return self.staged

    def raw_digest(self) -> str:
        """The SHA-256 of the staged raw copy, or empty for a file that has none."""
        if self.raw is None:
            return ""
        if self.raw_staged is None:
            raise _refuse(f"the raw copy of {self.path} is described before it was staged")
        return self.raw_staged[1]

    def index_row(self) -> list[str]:
        size, digest = self.sealed()
        values = {
            "role": self.binding.role,
            "run": self.binding.run,
            "attempt_id": self.attempt_id,
            "table": self.binding.table,
            "format": self.binding.format,
            "stratum": self.binding.stratum,
            "path": self.path,
            "bytes": str(size),
            "sha256": digest,
            "raw_sha256": self.raw_digest(),
            "rows": "" if self.rows is None else str(self.rows),
            "committed": "true" if self.binding.committed else "false",
            "subject_scan": "pass",
        }
        return [values[column] for column in qualify.EVIDENCE_INDEX_COLUMNS]

    def manifest_entry(self) -> dict[str, Any]:
        size, digest = self.sealed()
        if not self.binding.committed:
            return {
                "committed": False,
                "bytes": size,
                "sha256": digest,
                "rows": self.rows,
            }
        return {
            "path": self.path,
            "bytes": size,
            "sha256": digest,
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


def _verified_settings_copy(final: _Attempt) -> bytes:
    """The final capture's settings copy as uploaded, bound only when its bytes equal both digests
    of the attempt's one verified upload receipt for it: the local SHA-256 taken before the upload
    and the SAS-side one taken after it (AAP 0.5.8), and, unless HASHING_FILE confirmed it, the
    digest of its download back (AAP 0.5.2)."""
    uploaded = final.upload(_SETTINGS_SAS)
    if uploaded is None:
        raise _refuse("the uploaded settings copy of the final capture is missing")
    uploads = final.record.get("uploads")
    receipts = [
        receipt
        for receipt in (uploads if isinstance(uploads, list) else [])
        if isinstance(receipt, dict) and receipt.get("name") == _SETTINGS_LABEL
    ]
    if len(receipts) != 1:
        raise _refuse(
            f"the final capture records {len(receipts)} upload receipts of its settings copy, "
            "not exactly one"
        )
    receipt, digest = receipts[0], _sha256(uploaded)
    downloaded = None if receipt.get("method") == _HASHING_FILE else digest
    if (
        receipt.get("method") not in _UPLOAD_METHODS
        or receipt.get("sha256") != digest
        or receipt.get("remote_sha256") != digest
        or receipt.get("downloaded_sha256") != downloaded
        or receipt.get("bytes") != len(uploaded)
        or receipt.get("remote_bytes") != len(uploaded)
    ):
        raise _refuse(
            "the final capture's settings copy differs from the local or SAS-side SHA-256 of its "
            "verified upload receipt"
        )
    return uploaded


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
            uploaded = _verified_settings_copy(final)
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


def _scan_entries(entries: Sequence[_Entry], redactor: _Redactor) -> tuple[list[str], list[str]]:
    """The secret and subject scan of every staged file; each problem withholds its file.

    Returns the secret problems, a ``SODA_PASSWORD`` or ``SODA_USER`` value or the session's
    identity, which refuse the staging (exit 2), and the evidence problems, subject values, a
    subject column or a redaction that is no consistent substitution of its raw copy, which reject
    it under the required-file rule (exit 1).
    """
    secrets_found: list[str] = []
    problems: list[str] = []
    for entry in entries:
        shown = entry.path
        if redactor.password_hit(entry.data) or (
            entry.raw is not None and redactor.password_hit(entry.raw)
        ):
            secrets_found.append(f"{shown} holds the SODA_PASSWORD value")
        if not entry.binding.committed:
            continue
        if entry.raw is not None and not qualify.consistent_substitution(
            entry.data.decode("latin-1"), entry.raw.decode("latin-1")
        ):
            problems.append(f"{shown} is no consistent substitution of its raw copy")
        hits = [hit for hit in redactor.identity_hits(entry.data) if hit != "SODA_PASSWORD"]
        if hits:
            secrets_found.append(f"{shown} holds {', '.join(hits)}")
        subjects = redactor.subject_hits(entry.data)
        if subjects:
            problems.append(
                f"{shown} holds {qualify._count(subjects, 'subject value')} of css_anadata"
            )
        names = [column["name"].upper() for column in entry.columns or []]
        if any(column in names for column in _SUBJECT_COLUMNS):
            problems.append(f"{shown} has a STUDYID or USUBJID column")
    return secrets_found, problems


#: The trailing shell comments by which the manifest's ``commands`` tell the driver invocations that
#: ran from the promotion commands the operator runs after staging; each entry stays runnable.
_PERFORMED = "  # performed by the driver"
_TO_RUN = "  # promotion step for the operator after staging, not run by the driver"


def _performed_commands(final: _Attempt, current: Sequence[str]) -> list[str]:
    """Every driver invocation of the capture, oldest first, each marked as performed.

    They are the recorded commands of every attempt of the work root that started no later than
    the final capture, whatever its outcome (the probe, each control and baseline run, earlier
    captures and the final capture itself), then the capture's recorded ``--stage-only`` runs,
    then ``current``, the invocation now staging. An attempt whose record gives no command is
    named instead. Each recorded command passes the redaction again.
    """
    try:
        root = _Dir.open(os.path.dirname(final.directory.path))
    except OSError:
        raise _refuse("the attempts of --work-dir cannot be listed") from None
    started = str(final.record.get("started_utc", ""))
    dated: list[tuple[str, str, str]] = []
    unknown: list[str] = []
    with root:
        try:
            names = sorted(os.listdir(root.fd))
        except OSError:
            raise _refuse("the attempts of --work-dir cannot be listed") from None
        for name in names:
            if not _ATTEMPT_ID.fullmatch(name):
                continue
            try:
                attempt = root.child(name)
            except OSError:
                continue  # a link or a file: no attempt directory of the driver
            with attempt:
                try:
                    record = json.loads(attempt.read(_CAPTURE_RESULT))
                except (OSError, ValueError, InputDataError):
                    record = None
            command = record.get("command") if isinstance(record, dict) else None
            when = record.get("started_utc") if isinstance(record, dict) else None
            if not isinstance(command, str) or not command or not isinstance(when, str):
                unknown.append(f"# attempt {name}: its {_CAPTURE_RESULT} records no command")
            elif when <= started:
                dated.append((when, name, command))
    restages = final.record.get("restages")
    rebuilt = [
        restage["command"]
        for restage in (restages if isinstance(restages, list) else [])
        if isinstance(restage, dict) and isinstance(restage.get("command"), str)
    ]
    performed = [command for _when, _name, command in sorted(dated)] + rebuilt + list(current)
    return [f"{final.redactor.text(command)}{_PERFORMED}" for command in performed] + unknown


def _manifest(
    final: _Attempt,
    control: _Attempt,
    entries: Sequence[_Entry],
    index: bytes,
    extra_commands: Sequence[str],
) -> tuple[dict[str, Any] | None, list[qualify.Reason]]:
    """``manifest.json`` (schema version 1), built from the staged bytes and the bound attempts.

    Every digest it holds is of a closed stage file: each entry's staged file and ``index``, the
    evidence index as read back after it was written (AAP 0.8.2). ``commands`` lists every driver
    invocation of the capture (:func:`_performed_commands`, with ``extra_commands``, the one now
    staging), then the promotion commands, each marked by its trailing comment.

    Returns the manifest, or ``None`` with the reasons that reject the staging: a historical
    bridge the capture's log and listing cannot give (row 5) or a manifest that fails its schema
    (row 2), as admission would find them.
    """
    program = final.text(_CAPTURE_LOG) or ""
    listing = final.text(_CAPTURE_LST) or ""
    session = final.text(_SESSION_LOG) or ""
    hex16 = final.text(_HEX16_LOG) or ""
    environment = _environment(program)
    record = final.record
    bridge, problems = qualify.compute_bridge(program, listing, paths=RepoPaths.checkout())
    if bridge is None:
        return None, [
            qualify._reason("5", f"historical bridge: {problem}")
            for problem in problems or ("the bridge cannot be computed",)
        ]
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
    commands = _performed_commands(final, extra_commands)
    commands += [
        f"{command}{_TO_RUN}"
        for command in (
            (
                f"mkdir -p reference/sas_exports/golden && cp -R {stage}/golden "
                f"reference/sas_exports/golden/{PROGRAM}"
            ),
            (
                f'mkdir -p "$WPCT_EXTERNAL_EVIDENCE" && cp -R {stage}/external/. '
                '"$WPCT_EXTERNAL_EVIDENCE"/'
            ),
            'chmod -R a-w "$WPCT_EXTERNAL_EVIDENCE"',
            (
                f"python -m wpct qualify --program {PROGRAM} --references "
                f"reference/sas_exports/golden/{PROGRAM} "
                '--external-evidence "$WPCT_EXTERNAL_EVIDENCE"'
            ),
        )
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
            "sha256": session_entry.sealed()[1],
            "syscc": qualify.completion_record(session).syscc,
            "error_count": errors,
            "warnings": list(warnings.expected),
        },
        "files": files,
        "bridge": bridge.as_manifest(),
    }
    evidence = next((e for e in entries if e.binding.role == "recomputation_evidence"), None)
    if evidence is not None:
        manifest["evidence"] = {"path": evidence.path, "sha256": evidence.sealed()[1]}
    invalid = [
        qualify._reason("2", f"the staged manifest is invalid: {reason.text}")
        for reason in qualify.validate_manifest(manifest)
    ]
    if invalid:
        return None, invalid
    return manifest, []


def _stage_file(top: _Dir, relative: str, data: bytes) -> bytes:
    """Create the stage file ``relative`` below ``top`` and return it as read back once closed.

    The bytes come from the closed file through the stage's descriptors, so every digest of the
    stage is of a file as written; a file that does not read back as written is refused.
    """
    _write_tree(top, relative, data, _STAGE_MODE)
    written = _read_tree(top, relative)
    if written != data:
        raise _refuse(f"the staged file {relative} does not read back as written")
    return written


def _seal(written: bytes) -> tuple[int, str]:
    """The ``(bytes, sha256)`` of a staged file as read back."""
    return len(written), _sha256(written)


def _withheld_metadata(redactor: _Redactor, data: bytes, shown: str) -> list[qualify.Reason]:
    """The scan of the index or the manifest before it is written; a hit withholds it.

    A secret value or the session's identity is refused (exit 2); subject values reject the
    staging under the required-file rule (row 5), as for every other staged file.
    """
    hits = redactor.identity_hits(data)
    if hits:
        raise _refuse(f"staging withheld {shown}: it would hold {', '.join(hits)}")
    if redactor.subject_hits(data):
        return [
            qualify._reason(
                "5", f"staging withheld {shown}: it would hold subject values of css_anadata"
            )
        ]
    return []


def _build_stage(
    attempt: _Dir,
    final: _Attempt,
    control: _Attempt,
    baseline: _Attempt,
    triage: Mapping[str, bytes] | None,
    extra_commands: Sequence[str] = (),
) -> tuple[str | None, list[qualify.Reason]]:
    """Write a candidate stage below the attempt, then admit it with qualify in full scope.

    Every file is written and closed, then read back through the stage's descriptors, and is
    described by the digest of those bytes; the index is written next and the manifest last, from
    the index as read back (AAP 0.5.8, 0.8.2).

    Returns the candidate's name and the reasons; the candidate is promoted to ``stage/`` by the
    caller only when no reason of failure-table rows 1-5 stands. A staging that withholds a file
    for its subject values or redaction, or whose bridge or manifest cannot be built, is rejected
    rather than refused (AAP 0.5.8): the name is ``None`` when no file was written yet.

    Raises:
        InputDataError: A file to be staged holds a secret value or the session's identity
            (AAP 0.5.5: the file is withheld and the run exits 2), a staged file does not read
            back as written, or the attempt's files cannot be read.
    """
    redactor = final.redactor.with_subjects(_subject_values(final))
    entries = _stage_entries(final, control, baseline, triage)
    secrets_found, problems = _scan_entries(entries, redactor)
    if secrets_found:
        raise _refuse("staging withheld files: " + "; ".join(secrets_found))
    if problems:
        return None, [
            qualify._reason("5", f"staging withheld a file: {problem}") for problem in problems
        ]
    name = f"{_STAGE}.candidate-{secrets.token_hex(6)}"
    with (
        attempt.mkdir(name) as candidate,
        candidate.mkdir("golden") as golden,
        candidate.mkdir("external") as external,
    ):
        for entry in entries:
            target = golden if entry.binding.committed else external
            entry.staged = _seal(_stage_file(target, entry.path, entry.data))
            if entry.raw is not None:
                entry.raw_staged = _seal(
                    _stage_file(external, qualify.raw_copy_path(entry.path), entry.raw)
                )
        index = _csv_bytes(qualify.EVIDENCE_INDEX_COLUMNS, [entry.index_row() for entry in entries])
        withheld = _withheld_metadata(redactor, index, _EVIDENCE_INDEX)
        if withheld:
            return name, withheld
        index = _stage_file(golden, _EVIDENCE_INDEX, index)
        value, reasons = _manifest(final, control, entries, index, extra_commands)
        if value is None:
            return name, reasons
        manifest = _json_bytes(value)
        withheld = _withheld_metadata(redactor, manifest, _MANIFEST)
        if withheld:
            return name, withheld
        _stage_file(golden, _MANIFEST, manifest)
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

#: The fields the live session must share with the bound control before any upload; after the run
#: and at binding, :func:`wpct.qualify.environment_agreement` compares the program logs themselves.
_ENVIRONMENT_KEYS = tuple(key for key, _record in qualify._BOUND_ENVIRONMENT["control"])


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
    """``git diff -U0 <old> <new> -- <launcher>``, the launcher instrumentation diff.

    Git runs through :func:`wpct.qualify.revision_diff`, the shared git interface: it requires
    full object ids, turns colour and external diff drivers off, applies the shared timeout and
    says why git failed, which the refusal names.
    """
    diff = qualify.revision_diff(old, new, _LAUNCHER, repo.repo_root)
    if diff is None:
        raise _refuse(
            "the launcher instrumentation diff cannot be computed: the baseline revision or this "
            "one is not a full object id"
        )
    if not diff.ok:
        raise _refuse(
            f"git cannot diff the launcher between the baseline and this revision: {diff.cause}"
        )
    return diff.stdout


def _blob_at(revision: str, relative: str, repo: RepoPaths) -> bytes:
    """``git cat-file blob <revision>:<relative>`` through the shared git interface; a refusal
    that says why when git cannot show it."""
    shown = qualify._blob_run(revision, relative, repo.repo_root)
    if shown is None:
        raise _refuse(f"{relative} cannot be read at the capture revision: no revision name")
    if not shown.ok:
        raise _refuse(f"git cannot show {relative} at the capture revision: {shown.cause}")
    return shown.stdout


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
        # The baseline is bound to the control the final run is bound to, so both share one
        # environment; the final run is compared with each after it ran (_decide).
        differing = qualify.environment_agreement(
            baseline.text(_CAPTURE_LOG) or "",
            control.text(_CONTROL_LOG) or "",
            run="baseline",
            bound="control",
        )
        if differing:
            raise _refuse(
                f"the bound baseline {baseline_id} ran in another environment than the bound "
                f"control: {'; '.join(differing)}"
            )
        tested = str(baseline.record.get("git_sha_tested", ""))
        ancestry = qualify._ancestry_run(tested, git_sha, repo.repo_root)
        if ancestry is None or ancestry.exit_status == 1:
            raise _refuse(
                f"the revision of the bound baseline {baseline_id} is not an ancestor of this "
                "capture's revision"
            )
        if not ancestry.ok:
            raise _refuse(
                f"git cannot tell whether the revision of the bound baseline {baseline_id} is an "
                f"ancestor of this capture's revision: {ancestry.cause}"
            )
        diff = _launcher_diff(tested, git_sha, repo)
        # The rule admission applies (AAP 0.5.8): the hunks run to the capture revision's launcher
        # and equal RUNBOOK section 11 as committed at that revision, and the launcher they start
        # from is bound to a revision the capture descends from, whose diff git recomputes.
        _found, problems = qualify.bind_instrumentation_diff(
            git_sha,
            _blob_at(git_sha, _LAUNCHER, repo),
            diff,
            _blob_at(git_sha, _RUNBOOK, repo),
            repo.repo_root,
        )
        if problems:
            raise _refuse(
                f"the launcher diff from the revision of the bound baseline {baseline_id} is not "
                f"admissible: {'; '.join(problems)}"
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


#: The options whose value is a local path.
_PATH_OPTIONS = ("--input", "--work-dir")


def _command(argv: Sequence[str], root: str) -> list[str]:
    """The driver command as it is recorded: ``python <script> <argv>``.

    The value of each path option (``--input``, ``--work-dir``; also as ``--option=value`` or an
    abbreviation argparse accepts) that names the work root ``root`` or a path below it, however
    it is spelled (``./``, ``//``, ``..``, a trailing ``/``, relative), is replaced by its
    normalised absolute form, which the redaction rule turns into ``<WORK_ROOT>`` (AAP 0.5.8).
    Every other element is kept as given.
    """
    script = Path(__file__).resolve()
    try:
        shown = script.relative_to(_PROJECT_DIR).as_posix()
    except ValueError:
        shown = script.name
    options = [
        option
        for action in _parser()._actions
        for option in action.option_strings
        if option.startswith("--")
    ]
    elements: list[str] = []
    expects_path = False
    for element in argv:
        if expects_path:
            elements.append(_rooted(element, root))
            expects_path = False
            continue
        name, equals, value = element.partition("=")
        option = _long_option(name, options)
        if option in _PATH_OPTIONS and equals:
            elements.append(f"{name}={_rooted(value, root)}")
        else:
            elements.append(element)
            expects_path = option in _PATH_OPTIONS
    return ["python", shown, *elements]


def _long_option(name: str, options: Sequence[str]) -> str | None:
    """The long option ``name`` stands for as argparse resolves it: the option itself, or the one
    option it is a prefix of; None for anything else."""
    if not name.startswith("--") or name == "--":
        return None
    if name in options:
        return name
    matches = [option for option in options if option.startswith(name)]
    return matches[0] if len(matches) == 1 else None


def _rooted(value: str, root: str) -> str:
    """``value`` as its normalised absolute path when that is ``root`` or lies below it."""
    absolute = os.path.abspath(value)
    return absolute if _inside(Path(absolute), Path(root)) else value


def _start(args: argparse.Namespace, argv: Sequence[str], repo: RepoPaths) -> _Run:
    """Every precondition that needs no attempt directory, then the root and the attempt."""
    _require_environment(_REQUIRED_ENV)
    _check_authinfo()
    dependencies = _check_pins(repo)
    git_sha = None
    if args.mode != "probe":
        git_sha = _bind_to_head(repo)
        _check_input(args.input, repo, git_sha)
    work_dir = args.work_dir
    if work_dir is None:
        work_dir = _default_work_dir(repo)
    root = _prepare_root(work_dir, repo)
    redactor = _environment_redactor(root.path)
    attempt_id = args.attempt_id or _utc_attempt_id()
    _validate_id(attempt_id, "--attempt-id")
    # The record is built before the attempt exists, so nothing can fail between the exclusive
    # creation and the hand-over to _run_attempt, which writes the record whatever happens.
    record: dict[str, Any] = {
        "schema_version": 1,
        "program": PROGRAM,
        "mode": args.mode,
        "role": _role(args),
        "attempt_id": attempt_id,
        "command": redactor.text(shlex.join(_command(argv, root.path))),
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
        # The log observations of AAP 0.5.5: None until the attempt's own logs establish them, so
        # an attempt that produced no log records them explicitly as unavailable.
        "syscc": None,
        "error_count": None,
        "warnings": None,
        "conditions": [],
        "reasons": [],
    }
    try:
        attempt = _create_attempt(root, attempt_id)
    except BaseException:
        root.close()
        raise
    return _Run(args, repo, root, attempt, record, redactor)


def _prepare_inputs(run: _Run) -> None:
    """Copy the HEAD-verified repository bytes into source/ and record their digests."""
    files = _source_files(
        run.repo, run.record["git_sha_tested"], launcher=run.args.mode == "instrumented"
    )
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


#: The states in which the worker checkpoints capture_result.json before its result handoff.
_WORKER_CHECKPOINTS = ("uploaded", "downloaded")


def _worker_fields(record: object) -> bool:
    """Whether ``record`` has the shape of :meth:`_Worker.record`'s transfer fields."""
    if not isinstance(record, dict):
        return False
    uploads, files = record.get("uploads"), record.get("files")
    return (
        isinstance(record.get("status"), str)
        and isinstance(uploads, list)
        and all(isinstance(item, dict) for item in uploads)
        and isinstance(files, dict)
        and all(isinstance(name, str) and isinstance(item, dict) for name, item in files.items())
        and isinstance(record.get("jobs"), dict)
        and isinstance(record.get("facts"), dict)
    )


def _worker_record(run: _Run) -> dict[str, Any]:
    """The worker's own record of the attempt: its result, or else its last durable checkpoint.

    The worker hands its record over in worker_result.json as it ends. A worker stopped before
    then (a deadline, an interruption, a crash) leaves only the capture_result.json it last
    checkpointed, after its verified uploads and after its closed downloads (AAP 0.8.2). That is
    recorded transfer evidence, so it is recovered rather than overwritten by the terminal record.
    A record of another attempt, or of another shape, is not used, and the reason says so.
    """
    candidates = [(_WORKER_RESULT, None), (_CAPTURE_RESULT, _WORKER_CHECKPOINTS)]
    for name, states in candidates:
        if not run.attempt.exists(name):
            continue
        try:
            record = json.loads(run.attempt.read(name))
        except ValueError:
            record = None
        if states is not None and isinstance(record, dict):
            if record.get("status") not in states:
                # The parent's own record: the worker never checkpointed this attempt.
                continue
            if record.get("attempt_id") != run.record["attempt_id"]:
                record = None
        if _worker_fields(record):
            return record
        run.record["reasons"].append(
            f"the worker's {name} does not hold its record of this attempt and is not used"
        )
    return {}


def _merge_worker(run: _Run, worker: Mapping[str, Any]) -> None:
    """Merge the worker's record; a field it leaves empty never empties one already recorded."""
    if worker.get("uploads"):
        run.record["uploads"] = worker["uploads"]
    run.record["files"].update(worker.get("files", {}))
    run.record["jobs"].update(worker.get("jobs", {}))
    facts = worker.get("facts", {})
    run.record["environment"].update(
        {key: value for key, value in facts.items() if key != "capabilities"}
    )
    if facts.get("capabilities") is not None or "capabilities" not in run.record:
        run.record["capabilities"] = facts.get("capabilities")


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
    try:
        seen = _supervise(run.attempt, run.args.timeout_seconds, run.redactor)
    except BaseException:
        # The terminal record written for this failure must keep what the worker had recorded.
        try:
            _merge_worker(run, _worker_record(run))
        except Exception as exc:  # noqa: BLE001 - the supervision's own failure is the one raised
            run.record["reasons"].append(
                run.redactor.message(f"the worker's record could not be recovered: {exc}")
            )
        raise
    run.record["finished_utc"] = _utc_now()
    run.record["operations"] = seen.operations
    run.record["timed_out"] = seen.timed_out
    if seen.info.get("java_version"):
        run.record["environment"]["java_version"] = seen.info["java_version"]
    worker = _worker_record(run)
    _merge_worker(run, worker)
    run.record["reasons"].extend(run.redactor.message(error) for error in seen.errors)
    if seen.timed_out is not None:
        run.record["status"] = "timed out"
        run.record["reasons"].append(f"the operation {seen.timed_out} exceeded its deadline")
        return EXIT_REFUSED
    if seen.interrupted is not None:
        run.record["status"] = "interrupted"
        run.record["reasons"].append(
            f"the run was interrupted by {seen.interrupted}; the worker and every process it "
            "started were stopped"
        )
        return EXIT_REFUSED
    if (
        seen.exit_code != EXIT_OK
        or worker.get("status") != "completed"
        or seen.log_withheld
        or seen.survived
    ):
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
        shown = None if text is None else run.redactor.text(text)
        conditions = _probe_conditions(shown, run.redactor)
        if shown is not None:
            run.record["syscc"] = _probe_syscc(shown)
            run.record["error_count"] = len(qualify.error_lines(shown))
        run.record["warnings"] = _warning_inventory((("probe", shown),))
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
                run.record["warnings"] = _warning_inventory(
                    (
                        ("control session", attempt.text(_CONTROL_SESSION_LOG)),
                        ("control program", attempt.text(_CONTROL_LOG)),
                    )
                )
            elif not (readers := _byte_reader_condition(attempt)).ok:
                # The worker stopped before the launcher job: this is the one condition judged.
                conditions = [readers]
            else:
                assert run.control is not None
                conditions = _instrumented_conditions(attempt, run.control, run.baseline)
                capture_log = attempt.text(_CAPTURE_LOG) or ""
                bound_logs = [("control", run.control.text(_CONTROL_LOG))]
                if run.baseline is not None:
                    bound_logs.append(("baseline", run.baseline.text(_CAPTURE_LOG)))
                for bound, bound_log in bound_logs:
                    conditions.append(
                        _Condition(
                            f"same environment as the {bound}",
                            qualify.environment_agreement(
                                capture_log, bound_log or "", run=role, bound=bound
                            ),
                        )
                    )
                warnings = _warnings(attempt, run.control)
                run.record["warnings"] = {
                    "expected": list(warnings.expected),
                    "unexpected": list(warnings.unexpected),
                    "rejecting": list(warnings.rejecting),
                }
            # The SYSCC comes from qualify's completion parser, which the completion conditions
            # also read, so a log holding a failure record never records the success's SYSCC=0.
            run.record["syscc"] = (
                qualify.control_completion(attempt.text(_CONTROL_SESSION_LOG) or "")
                if role == "control"
                else qualify.completion_record(attempt.text(_SESSION_LOG) or "")
            ).syscc
            # The ERROR lines of the role's own logs; None when the attempt produced none of them.
            logs = [
                text
                for name in (
                    (_CONTROL_SESSION_LOG, _CONTROL_LOG)
                    if role == "control"
                    else (_SESSION_LOG, _CAPTURE_LOG, _HEX16_LOG)
                )
                if (text := attempt.text(name)) is not None
            ]
            run.record["error_count"] = (
                sum(len(qualify.error_lines(text)) for text in logs) if logs else None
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
    run: _Run, candidate: str | None, reasons: Sequence[qualify.Reason], previous: str | None
) -> int:
    """Promote an admitted candidate to ``stage/``, or record the rejected staging (exit 1).

    A ``None`` candidate is a staging that withheld its files before writing any (AAP 0.5.8).
    """
    blocking = [reason for reason in reasons if reason.row is not None]
    run.record["stage"] = {
        "admission": [
            f"row {reason.row}: {reason.text}" if reason.row else f"warning: {reason.text}"
            for reason in reasons
        ],
        "candidate": candidate,
    }
    if blocking or candidate is None:
        rejected = None
        if candidate is not None:
            rejected = f"{_STAGE}.rejected-{_utc_attempt_id()}-{secrets.token_hex(3)}"
            run.attempt.rename(candidate, rejected)
        run.record["stage"]["kept_as"] = rejected
        run.record["status"] = "stage rejected"
        return EXIT_REJECTED
    if previous is not None:
        _swap_stage(run.attempt, candidate, previous)
    else:
        run.attempt.rename(candidate, _STAGE)
    run.record["stage"]["kept_as"] = _STAGE
    return EXIT_OK


_CANDIDATE_NAME = re.compile(rf"{_STAGE}\.candidate-[0-9a-f]{{12}}")
_PREVIOUS_NAME = re.compile(rf"{_STAGE}\.previous-[0-9]{{8}}T[0-9]{{6}}Z-[0-9a-f]{{6}}")


def _lock_stage(directory: _Dir) -> None:
    """Take the attempt's stage lock, held until ``directory`` is closed: one rebuild at a time."""
    try:
        fcntl.flock(directory.fd, fcntl.LOCK_EX | fcntl.LOCK_NB)
    except BlockingIOError:
        raise _refuse("another --stage-only run is rebuilding this attempt's stage") from None


def _swap_stage(directory: _Dir, candidate: str, previous: str) -> None:
    """Make ``candidate`` the attempt's ``stage/`` and keep the stage it replaces as ``previous``.

    A directory is not swapped by one rename, so both renames are journaled first in
    :data:`_STAGE_SWAP`. When they do not both complete, the stage is put back at once, or, if
    that fails too, by :func:`_recover_stage` at the start of the next run, so a retry always
    finds one canonical ``stage/``. The caller holds the stage lock (:func:`_lock_stage`).
    """
    directory.replace(_STAGE_SWAP, _json_bytes({"candidate": candidate, "previous": previous}))
    os.fsync(directory.fd)
    try:
        directory.rename(_STAGE, previous)
        directory.rename(candidate, _STAGE)
        os.fsync(directory.fd)
    except BaseException as exc:
        try:
            _recover_stage(directory)
        except Exception as undo:  # noqa: BLE001 - the journal stays for the next run's recovery
            raise _refuse(
                f"the stage swap stopped ({type(exc).__name__}) and could not be undone "
                f"({type(undo).__name__}); the next --stage-only run restores the stage from "
                f"{_STAGE_SWAP}"
            ) from exc
        raise
    directory.unlink(_STAGE_SWAP)
    os.fsync(directory.fd)


def _recover_stage(directory: _Dir) -> None:
    """Undo a stage swap that did not complete (:func:`_swap_stage`), so ``stage/`` is canonical.

    Without a journal there is nothing to undo. Otherwise the stage that was moved aside is put
    back when ``stage/`` is missing, a candidate that never became the stage is kept as
    ``stage.interrupted-<UTC>-<hex>``, and the journal is removed. A swap that completed leaves
    its new stage and the previous one as they are.
    """
    if not directory.exists(_STAGE_SWAP):
        return
    try:
        journal = json.loads(directory.read(_STAGE_SWAP))
    except (OSError, ValueError) as exc:
        raise _refuse(f"the stage swap journal cannot be read: {type(exc).__name__}") from None
    names = journal if isinstance(journal, dict) else {}
    candidate, previous = names.get("candidate"), names.get("previous")
    if not (
        isinstance(candidate, str)
        and _CANDIDATE_NAME.fullmatch(candidate)
        and isinstance(previous, str)
        and _PREVIOUS_NAME.fullmatch(previous)
    ):
        raise _refuse(f"the stage swap journal {_STAGE_SWAP} is malformed")
    if not directory.exists(_STAGE):
        if not directory.exists(previous):
            raise _refuse(
                f"{_STAGE}/ is missing and the stage swap journal names no previous stage to "
                "restore"
            )
        directory.rename(previous, _STAGE)
    if directory.exists(candidate):
        directory.rename(
            candidate, f"{_STAGE}.interrupted-{_utc_attempt_id()}-{secrets.token_hex(3)}"
        )
    os.fsync(directory.fd)
    directory.unlink(_STAGE_SWAP)
    os.fsync(directory.fd)


def _run_attempt(args: argparse.Namespace, argv: Sequence[str], repo: RepoPaths) -> int:
    """One probe, control or instrumented attempt; its record is written whatever happens."""
    run = _start(args, argv, repo)
    code = EXIT_REFUSED
    try:
        _create_layout(run.attempt)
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
    # Reasons quote the attempt's own artefacts: each is printed as one redacted line.
    for condition in run.record["conditions"]:
        for reason in condition["reasons"]:
            print(f"  {condition['name']}: {run.redactor.message(reason)}")
    # qualify's admission of the staged candidate, the reasons a staging was rejected for.
    stage = run.record.get("stage")
    for reason in stage.get("admission", []) if isinstance(stage, dict) else []:
        print(f"  staging: {run.redactor.message(reason)}")
    if code == EXIT_REFUSED and run.record["reasons"]:
        last = run.redactor.message(run.record["reasons"][-1])
        print(f"oda_driver: error: {last}", file=sys.stderr)
    return code


def _stage_only(args: argparse.Namespace, argv: Sequence[str], repo: RepoPaths) -> int:
    """Rebuild the stage of an accepted final capture with its triage outputs; no session.

    The downloads are re-hashed, acceptance of the final capture and of its bound control and
    baseline is recomputed, and the candidate is admitted by qualify before it replaces the stage;
    the previous stage is kept under a new name and the external store must come out unchanged.
    One rebuild runs at a time, and a stage swap an earlier run left incomplete is undone first.
    Once the run holds the stage lock, its outcome, rebuilt or refused, is recorded under
    ``restages`` in the capture's ``capture_result.json`` (:func:`_record_restage`).
    """
    _require_environment(_SECRET_ENV)
    # The root of an accepted capture exists; an absent one is refused, never made.
    root = _prepare_root(args.work_dir, repo, create=False)
    final = control = baseline = None
    outcome: dict[str, Any] | None = None
    try:
        final = _Attempt(root, args.attempt_id)
        record = final.record
        if final.role != "final" or record.get("status") != "accepted":
            raise _refuse(f"attempt {args.attempt_id} is not an accepted final capture")
        _lock_stage(final.directory)
        # From here this run holds the stage lock, and its outcome is recorded in the capture's
        # capture_result.json (_record_restage), apart from the capture's own outcome.
        directory = final.directory
        redactor = _environment_redactor(root.path)
        command = redactor.text(shlex.join(_command(argv, root.path)))
        outcome = {
            "command": command,
            "started_utc": _utc_now(),
            "status": "running",
            "exit_code": None,
            "reasons": [],
        }
        _recover_stage(final.directory)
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
        candidate, reasons = _build_stage(
            final.directory, final, control, baseline, triage, extra_commands=[command]
        )
        blocking = [reason for reason in reasons if reason.row is not None]
        changed = False
        if candidate is not None:
            with final.directory.child(candidate) as built:
                changed = _external_bytes(built) != previous_external
        # A staging that withheld its files wrote no candidate; --stage-only refuses it (exit 2).
        if blocking or changed or candidate is None:
            if candidate is not None:
                rejected = f"{_STAGE}.rejected-{_utc_attempt_id()}-{secrets.token_hex(3)}"
                final.directory.rename(candidate, rejected)
            for reason in blocking:
                # Admission reasons quote the staged artefacts: one redacted line each.
                print(f"  row {reason.row}: {final.redactor.message(reason.text)}")
            raise _refuse(
                "the rebuilt stage was not admitted"
                if blocking
                else "the rebuilt stage's external store differs from the previous stage's"
            )
        previous = f"{_STAGE}.previous-{_utc_attempt_id()}-{secrets.token_hex(3)}"
        _swap_stage(final.directory, candidate, previous)
        outcome.update(status="stage rebuilt", exit_code=EXIT_OK, previous_stage=previous)
        _record_restage(directory, outcome, redactor)
        outcome = None
        print(
            f"{PROGRAM} final attempt {args.attempt_id}: stage rebuilt; previous stage kept as {previous}"
        )
        return EXIT_OK
    except BaseException as exc:
        if outcome is not None:
            outcome.update(
                status="refused" if isinstance(exc, Exception) else "interrupted",
                exit_code=EXIT_REFUSED,
            )
            outcome["reasons"].append(redactor.message(f"{type(exc).__name__}: {exc}"))
            try:
                _record_restage(directory, outcome, redactor)
            except Exception as failure:  # noqa: BLE001 - main reports the refusal itself
                print(
                    "oda_driver: error: the --stage-only outcome is not recorded: "
                    f"{redactor.message(failure)}",
                    file=sys.stderr,
                )
        raise
    finally:
        for attempt in (final, control, baseline):
            if attempt is not None:
                attempt.close()
        root.close()


def _record_restage(directory: _Dir, outcome: Mapping[str, Any], redactor: _Redactor) -> None:
    """Append one ``--stage-only`` outcome to the final capture's ``capture_result.json``.

    The outcome goes under ``restages``, apart from the capture's own outcome, which it never
    changes. The record is read again under the stage lock (:func:`_lock_stage`), so the entry
    of an earlier rebuild is kept.
    """
    record = json.loads(directory.read(_CAPTURE_RESULT))
    if not isinstance(record, dict):
        raise _refuse(f"{_CAPTURE_RESULT} is not a JSON object")
    restages = record.get("restages", [])
    if not isinstance(restages, list):
        raise _refuse(f"{_CAPTURE_RESULT} records restages that are not a list")
    record["restages"] = [*restages, {**outcome, "finished_utc": _utc_now()}]
    _write_record(directory, _CAPTURE_RESULT, record, redactor)


# --- Command line ---------------------------------------------------------------------------------


class _Parser(qualify.UsageParser):
    """Usage errors print one redacted line on stderr and exit 2.

    The line never shows a value given on the command line (:class:`wpct.qualify.UsageParser`):
    it names the option and the kind of error, and unrecognized arguments are only counted. It
    still passes :meth:`_Redactor.message`, as every line the driver prints does.
    """

    #: The work root a ``--work-dir`` argument names (:func:`_named_work_root`), set before parsing.
    work_root: str | None = None

    def usage_error(self, problem: str) -> NoReturn:
        shown = _environment_redactor(self.work_root).message(problem)
        sys.stderr.write(f"oda_driver: usage error: {shown}\n")
        raise SystemExit(EXIT_REFUSED)


def _named_work_root(arguments: Sequence[str]) -> str | None:
    """The absolute work root a ``--work-dir`` argument, or an abbreviation argparse accepts,
    names; None when no argument names one."""
    for index, argument in enumerate(arguments):
        option, equals, value = argument.partition("=")
        if len(option) < len("--w") or not "--work-dir".startswith(option):
            continue
        if not equals:
            value = arguments[index + 1] if index + 1 < len(arguments) else ""
        if value:
            try:
                return os.path.abspath(value)
            except OSError:
                return None
    return None


_PROG = "python reference/sas_capture/oda_driver.py"
_DESCRIPTION = f"""\
Run the {PROGRAM} SAS OnDemand probe, control run or instrumented capture
(baseline or final), or rebuild the stage of an accepted final capture
(--stage-only). Run it from python/wpct/; relative --input and --work-dir
paths resolve against the current directory."""
_EPILOG = f"""\
modes:
  probe         a probe job; takes no --input, --control-attempt-id or
                --baseline-attempt-id
  control       the control copy of the original program; needs --input and
                takes no --control-attempt-id or --baseline-attempt-id
  instrumented  the capture launcher's settings copy; needs --input and
                --control-attempt-id. Without --baseline-attempt-id the run is
                the baseline capture; with it, the final capture, staged in
                <attempt>/stage/ when every capture condition holds
  instrumented --stage-only
                opens no SAS session. Needs the --work-dir and --attempt-id of
                an accepted final capture that has a stage, and its
                triage/{_EVIDENCE_JSON} and
                triage/{_FINDINGS_CSV}. It re-verifies the capture and its
                bound control and baseline, rebuilds the stage with the triage
                outputs and keeps the previous stage under a new name. --input
                is not used; a --control-attempt-id or --baseline-attempt-id
                that is given must name the attempt the capture was bound to.

work root and attempt identifiers:
  --work-dir must lie outside the checkout, and the checkout outside it. It is
  created with mode 700 when absent; it must be owned by the current user and
  have no group or other write bit, and no component of its path may be a
  symbolic link. Its basename names the SAS-side folder <SAS home>/<basename>,
  so it must match the identifier pattern; an existing SAS-side folder is
  reused only when its token matches <work-dir>/{_TOKEN_FILE}.
  Without --work-dir each attempt gets a new temporary directory
  (tempfile.mkdtemp), refused when it would lie inside the checkout, so no
  later attempt can bind to it: give the control, baseline, final and
  --stage-only runs the same --work-dir.
  Every identifier must match ^{_ATTEMPT_ID.pattern}$. The default
  --attempt-id is the UTC time as YYYYMMDDTHHMMSSZ. <work-dir>/<attempt-id>/
  and its SAS-side folder must not exist: no attempt is reused, a failed or
  timed-out one included, so a retry takes a new identifier (control-02).
  --control-attempt-id and --baseline-attempt-id name attempts below the same
  --work-dir.

input:
  --input must name a regular file with one hard link, reached through no
  symbolic link, whose SHA-256 equals that of data/adam/cdisc/advs.xpt as
  committed at HEAD; from python/wpct/ that file is
  ../../data/adam/cdisc/advs.xpt. Control and instrumented runs also need the
  program, its macros, the input, the launcher, this driver, the requirement
  files, RUNBOOK.md and the loaded wpct modules tracked by git and equal to
  their HEAD blobs.

environment:
  SODA_USER, SODA_PASSWORD
                required by probe, control and instrumented runs and by
                --stage-only. The driver uses them only to redact what it
                prints and writes and to scan it: every file it writes is
                scanned for the SODA_PASSWORD value, every redacted text and
                record for the SODA_USER value too, and a hit withholds the
                file (exit 2). Neither value is ever printed or written.
  SODA_IOM_HOST required by probe, control and instrumented runs, not by
                --stage-only. It must equal one of the iomhost entries of the
                saspy configuration {_CONFIG_NAME}: saspy ignores a host override while
                its configuration is locked down, so the driver checks
                membership before connecting and passes no override. Its value
                is recorded in {_CAPTURE_RESULT} as iom_host_configured.
  An unset or empty variable is refused before anything is created, with exit
  2 and a stderr line that names the variable and never shows a value.

setup, checked before a probe, control or instrumented run opens its session:
  ~/.authinfo   a regular file of mode 600. It holds the {_CONFIG_NAME} login line that
                saspy reads; the driver checks only its type and mode.
  packages      installed versions matching the pins of requirements.txt and
                reference/sas_capture/requirements-sas.txt (from python/wpct/:
                pip install -r reference/sas_capture/requirements-sas.txt).
  saspy         the configuration {_CONFIG_NAME} (saspy's sascfg_personal.py) with iomport
                {_IOM_PORT}, encoding {_SESSION_ENCODING}, authkey {_AUTHKEY}, iomhost entries that include
                SODA_IOM_HOST, and a java key naming an executable Java runtime
                1.8.0_{_MIN_JAVA_UPDATE} or later.
  Any of them failing is a refused precondition (exit 2).

exit status:
  {EXIT_OK}  success: the probe job finished with SYSCC=0, has no ERROR line and
     its GLM step read 2 observations; the control was accepted; every capture
     condition of an instrumented run held, and a final capture's stage was
     admitted; or --stage-only rebuilt the stage.
  {EXIT_REJECTED}  SAS ran but the attempt was rejected (its attempt directory and record
     are kept), or a final capture's stage was not admitted.
  {EXIT_REFUSED}  a usage error; an unset variable or another refused precondition
     (setup, pins, work root, attempt identifier or directory, input, git
     binding, control or baseline binding); a connection, authentication or
     transfer failure; a lost session; a timeout; an interruption (SIGINT,
     SIGTERM or SIGHUP while the worker runs, which stops it and everything it
     started); a process of the worker still left when its teardown deadline
     passed; a failed verification; or a --stage-only run that did not rebuild
     the stage.

commands, from python/wpct/:
  export WPCT_ODA_WORK="$HOME/wpct-oda"
  {_PROG} --mode probe \\
      --work-dir "$WPCT_ODA_WORK" --attempt-id probe-01
  {_PROG} --mode control \\
      --input ../../data/adam/cdisc/advs.xpt --work-dir "$WPCT_ODA_WORK" \\
      --attempt-id control-01
  {_PROG} --mode instrumented \\
      --input ../../data/adam/cdisc/advs.xpt --work-dir "$WPCT_ODA_WORK" \\
      --attempt-id baseline-01 --control-attempt-id control-01
  {_PROG} --mode instrumented \\
      --input ../../data/adam/cdisc/advs.xpt --work-dir "$WPCT_ODA_WORK" \\
      --attempt-id capture-01 --control-attempt-id control-01 \\
      --baseline-attempt-id baseline-01
  {_PROG} --mode instrumented --stage-only \\
      --work-dir "$WPCT_ODA_WORK" --attempt-id capture-01"""


def _parser() -> _Parser:
    parser = _Parser(
        prog=_PROG,
        description=_DESCRIPTION,
        epilog=_EPILOG,
        formatter_class=argparse.RawDescriptionHelpFormatter,
    )
    parser.add_argument(
        "--mode",
        required=True,
        choices=("probe", "control", "instrumented"),
        help="the run to make (see modes below)",
    )
    parser.add_argument(
        "--input",
        metavar="PATH",
        help=(
            "the ADVS transport file, required for control and instrumented; its SHA-256 must "
            "equal that of data/adam/cdisc/advs.xpt at HEAD (from python/wpct/: "
            "../../data/adam/cdisc/advs.xpt)"
        ),
    )
    parser.add_argument(
        "--work-dir",
        metavar="PATH",
        help=(
            "the local work root, outside the checkout; give every run that binds another the "
            "same one (default: a new temporary directory per attempt, which no later attempt "
            "can bind to)"
        ),
    )
    parser.add_argument(
        "--attempt-id",
        metavar="STR",
        help=(
            f"a fresh identifier matching ^{_ATTEMPT_ID.pattern}$ (default: the UTC time as "
            "YYYYMMDDTHHMMSSZ)"
        ),
    )
    parser.add_argument(
        "--timeout-seconds",
        type=int,
        default=_DEFAULT_JOB_SECONDS,
        metavar="INT",
        help=f"the deadline of each submitted job, in seconds (default {_DEFAULT_JOB_SECONDS})",
    )
    parser.add_argument(
        "--control-attempt-id",
        metavar="ID",
        help="the accepted control attempt below --work-dir; required for instrumented",
    )
    parser.add_argument(
        "--baseline-attempt-id",
        metavar="ID",
        help=(
            "the accepted baseline attempt below --work-dir; given only for the final capture "
            "(without it an instrumented run is the baseline)"
        ),
    )
    parser.add_argument(
        "--stage-only",
        action="store_true",
        help=(
            "with --mode instrumented, --work-dir and the --attempt-id of an accepted final "
            "capture: rebuild its stage with its triage outputs, opening no session"
        ),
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
        return _worker_main(arguments[1:])
    parser = _parser()
    parser.work_root = _named_work_root(arguments)
    try:
        args = parser.parse_args(arguments)
    except SystemExit as exc:
        return int(exc.code) if isinstance(exc.code, int) else EXIT_REFUSED
    problem = _usage_problem(args)
    if problem is not None:
        sys.stderr.write(f"oda_driver: usage error: {problem}\n")
        return EXIT_REFUSED
    # The work root as _prepare_root plans it, so a message that names it shows <WORK_ROOT>.
    try:
        planned_root = os.path.abspath(args.work_dir) if args.work_dir else None
    except OSError:
        planned_root = None
    redactor = _environment_redactor(planned_root)
    try:
        if args.stage_only:
            return _stage_only(args, arguments, RepoPaths.checkout())
        return _run_attempt(args, arguments, RepoPaths.checkout())
    except Exception as exc:  # noqa: BLE001 - one redacted line, never a traceback
        sys.stderr.write(f"oda_driver: error: {type(exc).__name__}: {redactor.message(exc)}\n")
        return EXIT_REFUSED


if __name__ == "__main__":
    sys.exit(main())
