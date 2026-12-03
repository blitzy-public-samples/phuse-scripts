# 1. Executive Summary

## 1.1 Project Overview

This project qualifies the Python port of the PHUSE WPCT-F.07.02 SAS program (`python/wpct`) against SAS at full 8-byte precision on the pinned ADVS input. It serves validation leads and statistical programmers who need bit-level evidence.

It delivers a strict checker (`python -m wpct qualify`), a SAS OnDemand capture driver with launcher instrumentation, RUNBOOK §10 and §11, a 1,385-test module and a regenerated equivalence report.

The run ended on the plan's "BLOCKED after capture work" branch. The tooling is delivered and verified, but none of the 14 NOT COMPARED quantities is yet closed with SAS values.

## 1.2 Completion Status

```mermaid
%%{init: {'theme': 'base', 'themeVariables': {'pie1': '#5B39F3', 'pie2': '#FFFFFF', 'pieStrokeColor': '#B23AF2', 'pieOuterStrokeColor': '#B23AF2'}}}%%
pie title Project Completion — 82.1% Complete
    "Completed Work (614h)" : 614
    "Remaining Work (134h)" : 134
```

| Metric | Value |
|---|---|
| Total Hours | 748 |
| Completed Hours (Baseline: Human with agentic-assist) | 614 |
| Remaining Hours | 134 |
| Percent Complete | 82.1% |

614 hours completed out of 748 total hours = 82.1% complete.

## 1.3 Key Accomplishments

- ✅ `python -m wpct qualify` implements the plan's output contract, failure table and exit codes (BLOCKED gives exit 2).
- ✅ Admission, the bit-level comparator, triage 6a/6b and the bridge are in `wpct/qualify.py` (16,791 lines).
- ✅ Live SAS OnDemand: probe accepted, control run with 18/18 verified uploads, baseline refused at its binding.
- ✅ Launcher instrumentation and two SAS 9.4M9 log-driven fixes are documented in RUNBOOK §10 and §11.
- ✅ The equivalence report was regenerated at `dc0b498` and replays byte for byte.
- ✅ The existing port is unchanged: `reproduce` gives 61/0/14 and 175/0/17, and 36/36 source-integrity checks pass.
- ✅ No credential or subject value reaches any output, git child process or the HEAD tree.
- ✅ Full suite: 2,180 passed, 0 failed, 8 expected skips.

## 1.4 Critical Unresolved Issues

Five of the request's nine requirements (R3, R4, R5, R7, R8) are still open in outcome, all from one chain of causes. On top of these, 1 privacy item is unresolved and 9 low-severity residuals are accepted.

| Issue | Impact | Owner | ETA |
|---|---|---|---|
| No SAS capture can be accepted: original program lines 76 and 82 raise 5 ERROR lines on SAS 9.4M9, and no legacy exception is authorized (R3, R4) | Verdict BLOCKED; 0 of 14 quantities closed | Project owner (decision) | 2–3 weeks after the decision |
| The SAS OnDemand lockdown blocks `PEEKCLONG`/`ADDRLONG`, so the two-reader HEX16 check can never pass there (R3) | The driver refuses every baseline and final capture on SAS OnDemand | Project owner / SAS administrator | Depends on licence procurement |
| The comparator, triage and bridge have never run on SAS values (R5, R7, R8) | Verified on synthetic data only | Engineering | After an accepted capture |
| A pinned ADVS `USUBJID` literal is still reachable in branch history (3 historical blobs of `tests/test_qualify.py`) | Breaks the subject-value rule in history; the HEAD tree is clean | Repository maintainer | Before merge |
| 9 low-severity residuals are accepted (D12–D20 in Section 5.2) | Hardening gaps; no known live path reaches them | Engineering | After merge |

## 1.5 Access Issues

| System/Resource | Type of Access | Issue Description | Resolution Status | Owner |
|---|---|---|---|---|
| SAS OnDemand session (`odaws01/02-usw2-2.oda.sas.com:8591`) | saspy IOM login | The login works, but the session runs locked down: `PEEKCLONG`/`ADDRLONG` are blocked and `HASHING_FILE` is unusable. The Academics licence excludes commercial use. | Open: needs a licensed SAS 9.4 session without lockdown | Project owner |
| Close-out run record | File kept outside the repository by design | The report replay needs it, and it exists only on the host where the close-out ran | Open: needs archiving | Repository maintainer |
| Published branch history | Force-push rights | Removing the historical `USUBJID` literal means rewriting the pushed branch | Pending maintainer approval | Repository maintainer |

## 1.6 Recommended Next Steps

1. [High] Decide how original program lines 76 and 82 are treated, and record the decision as a plan amendment.
2. [High] Provision a licensed SAS 9.4 session without lockdown. Then run control, baseline and final capture in RUNBOOK §10.1 order.
3. [High] Rewrite the branch history to remove the `USUBJID` literal, and re-run the close-out before merge.
4. [Medium] Archive the close-out run record so the report replay stays verifiable.
5. [Medium] Add CI for compile, ruff and the 24-minute offline suite.

# 2. Project Hours Breakdown

## 2.1 Completed Work Detail

| Component | Hours | Description |
|---|---|---|
| Step 0: probe, gate, drift check, run record (R1) | 24 | Build-base check, drift reproduction in an external worktree, one SAS OnDemand probe job, the capture gate, and a redacted run-record schema and writer |
| Coverage inventory (R2) | 14 | 14-entry `COVERAGE_MAP`, 15 pinned log counts and 46 listing cells, rendered into the report |
| Capture launcher instrumentation (R3) | 36 | Anchored inserts, intermediate native/CSV/HEX16 exports, and two log-driven SAS 9.4M9 fixes in `WPCT-F.07.02_capture.sas` (+102/−5) |
| SAS OnDemand driver (R3) | 116 | `oda_driver.py` (7,991 lines): probe, control and instrumented modes; supervised worker with deadlines; verified uploads and downloads; staging; promotion commands |
| Reference admission and acceptance checks (R4/R5) | 80 | Manifest, evidence index, hashes, native and HEX16 tables, column catalog, decoder table and capture acceptance, reported as failure rows 0–5 |
| Bit-level comparator (R5) | 30 | Keyed bidirectional comparison of decoded HEX16 values, ULP distance and missingness, with native cross-check |
| `qualify` CLI and failure table (R6) | 30 | Output contract, failure rows 0–13, exit codes 0/1/2, `--json`, value-free usage errors |
| Triage 6a/6b (R7) | 30 | `recompute_6a`, `walk_6b` and an exclusive triage writer naming the first divergence stage |
| Historical bridge (R8) | 12 | Exact status match against the 2016 log counts and listing cells |
| Qualification report section (R9) | 30 | Deterministic report writer whose output replays byte for byte; BLOCKED form with unmet criteria |
| Privacy and redaction hardening | 40 | Credential and subject-value screening, login-identity redaction, git child isolation, bounded reads |
| CLI dispatch and SAS requirements (R6, R3) | 2 | `qualify` guard in `wpct/__main__.py`; `requirements-sas.txt` pinned to `saspy==5.110.0` |
| RUNBOOK §10 and §11 (R3) | 14 | Fix log, run-order statement and instrumentation-exception block, appended only (+223 lines) |
| Synthetic test suite (R6) | 118 | `tests/test_qualify.py`: 1,385 test nodes across checker, driver, report and triage |
| Live SAS OnDemand validation (R1, R3) | 22 | Probe, control and baseline-binding runs on SAS 9.04.01M9P060525 at the tested revision |
| Close-out (R9) | 16 | Tested revision `dc0b498`, report-only commit `7db3d2c`, byte-identical replay |
| **Total** | **614** | |

## 2.2 Remaining Work Detail

| Category | Hours | Priority |
|---|---|---|
| Decide and implement the treatment of original program lines 76/82 (K2) | 12 | High |
| Provision a licensed SAS 9.4 session without lockdown and configure saspy | 8 | High |
| Run control, baseline, instrumentation commit and final capture through the fix loop | 40 | High |
| Promote and commit golden references; edit README lines 64/81; add the `.gitignore` rule; set up the external store | 8 | High |
| Run the real qualification; triage each differing quantity in step 6; apply conditional fixes | 32 | High |
| Final close-out at the new tested revision with byte replay | 6 | High |
| Rewrite branch history to remove the `USUBJID` literal and rebind its citations | 6 | High |
| Archive the close-out run record | 2 | Medium |
| Close the 9 accepted low-severity residuals | 12 | Medium |
| CI pipeline for compile, ruff and the offline suite | 6 | Medium |
| Review and sign off design divergences D1–D7 | 2 | Low |
| **Total** | **134** | |

## 2.3 Hours Calculation

- Completed: the 16 components above total **614 h**.
- Remaining: the 11 categories above total **134 h**. High-priority work is 112 h, Medium 20 h and Low 2 h.
- Total: 614 + 134 = **748 h**.
- Completion: 614 / 748 × 100 = **82.1%**.
- Confidence:
  - Completed hours carry high confidence.
  - The capture (40 h) and triage (32 h) estimates carry low confidence. They depend on how many log-driven fixes the first live HEX16 job and staging need, and on how many quantities differ.

# 3. Test Results

The full gate ran from `python/wpct/` at HEAD `7db3d2c`, whose code tree equals the tested revision `dc0b498`:

`pytest -p no:cacheprovider tests reference/sas_capture/test_sas_capture_contract.py`

It exited 0: **2,180 passed, 0 failed, 8 skipped** of 2,188 collected, in 1,435.50 s. Compile (`-W error -m compileall`) and `ruff check --no-fix` are both clean.

| Area / Category | Framework | Tests | Passed | Failed | Coverage | What This Proves |
|---|---|---|---|---|---|---|
| Qualify checker: admission, failure table, verdict and exit rules, output privacy (`tests/test_qualify.py`) | pytest 9.2.0 | 886 | 885 | 0 | Not measured | Every failure row and exit code fires on its synthetic trigger, and no output carries a credential or subject value |
| ODA driver, offline harness (`tests/test_qualify.py`, driver tests) | pytest 9.2.0 | 273 | 273 | 0 | Not measured | Supervision, deadlines, bounded transfers, redaction, repository binding and staging logic hold without a live session |
| Qualification report and replay (`tests/test_qualify.py`, report tests) | pytest 9.2.0 | 143 | 143 | 0 | Not measured | The report renders deterministically and refuses invalid run records |
| Triage 6a/6b (`tests/test_qualify.py`, triage tests) | pytest 9.2.0 | 83 | 83 | 0 | Not measured | A seeded difference is traced to the stage it reaches |
| Existing port regression (12 existing test modules) | pytest 9.2.0 | 802 | 795 | 0 | Not measured | Default `reproduce`, the existing report sections and all 36 source-integrity checks are unchanged |
| Launcher contract (`reference/sas_capture/test_sas_capture_contract.py`) | pytest 9.2.0 | 1 | 1 | 0 | Not measured | The instrumented launcher still meets its contract |

The 8 skips are all expected while no SAS references are committed:
- 7 SAS export cases at `tests/test_sas_exports.py:377`;
- `test_committed_reference_manifest_matches` at `tests/test_qualify.py:28525`, which skips with "accepted-capture criterion not met: no committed references".

No coverage tooling is configured in the project.

**Not Covered**

Each of the following needs testing against a licensed SAS session before release:
- The HEX16 job end to end on SAS: in-job digests, the two-reader stored-byte check, and the 33-value decoder check on real output.
- Building the stage of an accepted final capture, `--stage-only`, and promotion into `golden/` and the external evidence store.
- The `WPCT_TRUSTED_MANIFEST_SHA256` digest print after a real capture.
- Live instrumented uploads in a session.
- The baseline refusal through `environment_agreement`.
- The exception path of the driver's `_execute`. Its job-duration helper has unit tests, but the path itself has never run.
- Comparator, triage and bridge on SAS values, together with the committed-reference test and the three WPCT-F.07.02 export cases, which skip today.

# 4. Runtime Validation & UI Verification

The project is a command-line tool. It has no UI and binds no ports.

- ✅ **`python -m wpct reproduce`** (offline, in an external worktree): exit 0.
  - WPCT-F.07.02 PASS 61 / FAIL 0 / NOT COMPARED 14.
  - WPCT-F.07.07 175 / 0 / 17; overall 236 / 0 / 31.
  - The 10 expected derivation warnings go to stderr.
- ✅ **`python -m wpct qualify` verdict-only replay**:
  - prints `verdict: BLOCKED` and exits 2, with an empty stderr;
  - `--json` writes the same verdict to a new file;
  - `--program WPCT-F.07.07` prints one stderr line and exits 2.
- ✅ **Report replay** at `dc0b498`: rerunning `qualify --report` with the close-out run record rewrites `python/wpct/reports/equivalence_report.md` byte-identical to commit `7db3d2c`.
- ✅ **SAS OnDemand probe** (live, at `dc0b498`): exit 0, SAS 9.04.01M9P060525, SAS/STAT 15.4, SYSCC 0.
- ⚠ **Control run** (live):
  - the job executed, with 18 of 18 uploads verified on both sides;
  - it was rejected with exit 1 (SYSCC=3000), on 5 ERROR lines from original program lines 76 and 82.
- ⚠ **Baseline capture** (live): refused at the control binding with exit 2, before any upload.
- ✅ **Credential isolation**: an audited report run started 77 git child processes, and none of them received the SAS credentials. Attempt files and driver output hold no credential value.
- ✅ **Session teardown**: no Java process remained after any live run.
- ❌ **Final capture, HEX16 job, staging and promotion**: never exercised at runtime.
- ❌ **Qualification against SAS references**: never exercised. No references are admitted, so no quantity has been compared.

# 5. Compliance & Quality Review

## 5.1 Compliance Matrix

| Deliverable | Benchmark | Status | Progress | Evidence |
|---|---|---|---|---|
| R1 Step 0, gate and run record | Observed, redacted, replayable | ✅ PASS | 100% | Report section "Branch and step 0"; live probe exit 0 |
| R2 Coverage inventory | 14 entries, 15 log counts, 46 listing cells | ✅ PASS | 100% | Report "Coverage map" rows 1–14 |
| R3 Control and instrumented capture | Accepted capture with decoder check | ⚠ PARTIAL | 75% | Tooling delivered; control rejected by K2 |
| R4 Committed references and manifest | Golden folder promoted from an accepted stage | ❌ NOT DELIVERED | 0% | `reference/sas_exports/` holds only `README.md` |
| R5 Bit-level comparison | Keyed, bidirectional, HEX16-decoded | ⚠ PARTIAL | Code 100%, SAS run 0% | Checker tests pass; 0 of 50,432 cells compared |
| R6 `qualify` CLI and synthetic tests | Output contract, failure table, exit codes | ✅ PASS | 100% | 1,384 of 1,385 nodes pass (1 expected skip); verdict replay exits 2 |
| R7 Triage 6a/6b | Located cause or documented gap | ⚠ PARTIAL | Code 100%, SAS run 0% | 83 triage tests pass; "No triage finding is admitted" |
| R8 Historical bridge | Exact 15/15 and 46/46 match | ⚠ PARTIAL | Code 100%, SAS run 0% | `bridge: unavailable` |
| R9 Close-out | Tested revision, report-only commit, byte replay | ✅ PASS | 100% for this branch | `dc0b498` → `7db3d2c`; replay identical |
| Minimal change and protected inputs | `whitepapers/`, `data/`, protected modules and step-6 modules unchanged | ✅ PASS | 100% | 8 files changed against `c7762ba`; 36/36 integrity checks |
| Privacy of delivered artefacts | No credential or subject value committed | ⚠ PARTIAL | HEAD clean, history not | Secret scan clean at HEAD; `USUBJID` literal in 3 historical blobs |
| Code quality gates | Compile, lint, no placeholders | ✅ PASS | 100% | `compileall -W error` and `ruff` clean; no TODO/FIXME markers |

## 5.2 AAP & Rule Divergences and Gaps

The project has no user-specified rules, so every row is measured against the AAP.

| What the AAP/Rule Required | What Was Delivered Instead | Why It Diverged | Impact | Remediation |
|---|---|---|---|---|
| G1 · R3/R4, 0.5.6: an accepted control with "No ERROR lines" before any baseline or final capture | Control rejected (exit 1, SYSCC=3000); no capture accepted (Findings section of `python/wpct/reports/equivalence_report.md`) | Original program lines 76 and 82 raise 5 ERROR lines on SAS 9.4M9 Linux. Editing the program is forbidden and K2 authorizes no legacy exception. | Verdict BLOCKED; 0 of 14 quantities closed | Owner decision, then capture (2.2: K2 row and capture row) |
| G2 · R3, 0.5.7: every HEX16 cell read by both `PEEKCLONG(ADDRLONG(x),8)` and `put(x,RB8.)`, and the two must agree | The driver refuses every baseline and final capture before launch (`oda_driver.py:2442`, `_byte_reader_problems`) | The SAS OnDemand lockdown blocks `PEEKCLONG`/`ADDRLONG`. The plan forbids substituting a single reader. | No HEX16 capture is possible on SAS OnDemand | Use a SAS session without lockdown, or amend the plan (2.2: SAS session row) |
| G3 · R4/R9, 0.5.8 and 0.4.6–0.4.7: golden folder, `manifest.json`, README lines 64/81, `.gitignore` rule | None delivered; README and `.gitignore` byte-identical to `c7762ba` | **Sanctioned** by AAP 0.6.7: on "BLOCKED after capture work" nothing is promoted | Committed-reference test and 3 export cases skip | Deliver after an accepted capture (2.2: promotion row) |
| G4 · R5/R7/R8: comparison, triage and bridge on SAS values | Implemented and synthetically tested; never run on SAS values | Follows from G1 and G2 | Equivalence to SAS is unproven | Real qualification run (2.2: qualification row) |
| D1 · 0.5.1/0.6.4: the user delivers the trusted `manifest.json` SHA-256; fixed CLI options | Digest read from `WPCT_TRUSTED_MANIFEST_SHA256` or the `trusted_manifest_sha256` keyword (`wpct/qualify.py:6495`) | The fixed CLI contract has no option for it | None functionally; operators must export the variable | Sign off (2.2: Low row) |
| D2 · 0.6.3/0.7.2: `_read_native` is the only seam tests replace | Tests also replace the output writer and `_git_environment` (`wpct/qualify.py:2940`) | Needed to test output refusal and git isolation without real side effects | Slightly wider test seams | Sign off |
| D3 · 0.5.2: work root made with `os.makedirs(root, mode=0o700)` | Per-level `os.mkdir(..., dir_fd=...)` with the same modes (`oda_driver.py:1038`) | Removes a time-of-check/time-of-use race on path components | Safer; same result | Sign off |
| D4 · 0.5.8: promotion `mkdir -p … && cp -R …; chmod -R a-w` | Printed `umask 077` subshell with destination checks and `chmod -R a-w,go-rwx` (`oda_driver.py:6161`) | Keeps the external store private to the operator | Stricter permissions | Sign off |
| D5 · 0.4.3: report written through `paths.open_fixed_destination` | Private `_open_report` (`wpct/qualify.py:2433`) | The shared opener truncates before the destination is bound | Same guard; no truncation window | Sign off |
| D6 · 0.4.5: report sections equal default `reproduce` output | Subject-level default exports are never loaded in qualification, and a default export holding a protected value carries the committed sections | Privacy: subject-level data never enters the checker | Sections can differ only in that edge case | Sign off |
| D7 · 0.5.6: "the two attempt folders are masked with one token" | Each run's folder is masked with its own attempt token | Keeps attempts distinguishable in logs | None on acceptance | Sign off |
| D8 · 0.5.3–0.5.6: accepted control, then accepted baseline, then the instrumentation commit, then the final capture | Diagnostic runs preceded the driver; fixes and instrumentation landed together in `5144686`; fixes-only launcher `aee357f` added afterwards | Both launcher fixes were found by diagnostic scratch runs made before `oda_driver.py` existed, and were committed in the same commit as the instrumentation | The §11 block is unbound; RUNBOOK §10.1 states the order cannot be established; a future baseline must run at `aee357f` | Follow §10.1 order (2.2: capture row) |
| D9 · 0.5.3: launcher changes only by anchored inserts and log-driven fixes | Launcher header comments left stale (four-anchor wording) | **Sanctioned** by AAP K8 / 0.8.5 | Cosmetic | None |
| D10 · 0.7.3: one tested commit T and one report commit R | 7 T/R pairs plus `aee357f` in 26 commits | Each close-out at a new revision needs its own T and R | Noisy history | Optionally squash superseded pairs during the history rewrite |
| D11 · 0.5.8/0.10.2: no subject identifier in delivered artefacts | Pinned ADVS `USUBJID` reachable in `tests/test_qualify.py` blobs at `59ec173`, `376e94b` and `8f5df95`; HEAD clean | Not implemented in this run: removal needs a rewrite of published history | Subject value present in pushed history | History rewrite (2.2: history row) |
| D12 · 0.5.8 secret scans | Numeric spellings of a secret (e.g. `1.2345678E7`) are not scanned | Accepted as low severity | Unlikely leak path | Residuals (2.2) |
| D13 · 0.8.2 contained writes | Same-user unlink window in `_remove_created` (`wpct/qualify.py:2301`) | Accepted; needs a same-user attacker | Low | Residuals (2.2) |
| D14 · 0.5.8 credential handling | Reentrant `_ENVIRON_LOCK` (`wpct/qualify.py:2933`) lets a redacting signal handler see a stripped environment | Accepted; no handler redacts | No live path | Residuals (2.2) |
| D15 · 0.5.5 durable job record | `_keep_completed_jobs` (`oda_driver.py:6974`) runs outside the recovery `try` in `_execute` | Accepted; no raising input found | Low | Residuals (2.2) |
| D16 · 0.5.3 staged diff "holds exactly the anchored edits" | `check_staged_diff` (`wpct/qualify.py:4829`) checks structure; exact edits are bound only through §11 when a baseline is bound | Accepted as low severity | A supplied folder without a baseline is checked less strictly | Residuals (2.2) |
| D17 · public API completeness | `SubjectEvidence` and `environment_records` are public but not in `__all__` (`wpct/qualify.py:94`) | Accepted | Cosmetic | Residuals (2.2) |
| D18 · 0.6.4 reason wording | The #14 ALIASED reason says "1 cell" while `differing_cells` stays 0 | Existing design accepted | Confusing wording | Residuals (2.2) |
| D19 · 0.5.5 signal handling | SIGINT in the first ~50 ms gives a traceback (exit 130), and may leave a `.tmp` file or an empty attempt directory | Accepted as start-up residue | Cosmetic leftovers | Residuals (2.2) |
| D20 · 0.8.2 bounded reads | Trusted repository inputs (`_source_files`, `_check_input`, `oda_driver.py:917`) have no size budget | Accepted; untrusted SAS and attempt data are bounded | Low | Residuals (2.2) |

**G1 — Original program lines 76 and 82.**
- Every control run on SAS 9.4M9 Linux ends with SYSCC=3000 and five ERROR lines: ERROR 180-322 from line 76, and the LIBNAME/ADVS errors from the commented-out `%util_access_test_data` call on line 82.
- The plan forbids editing `whitepapers/WPCT/WPCT-F.07.02.sas` and authorizes no legacy exception, so no capture can be accepted.
- Evidence: the Findings section of `python/wpct/reports/equivalence_report.md`, which lists attempts `closeout-control-01` to `-05`.
- **Decision:** the owner must either authorize a narrowly scoped exception for those exact lines in `qualify.error_lines` (`wpct/qualify.py:8923`) through a plan amendment, or choose another route.

**G2 — Stored-byte readers.**
- The plan requires two independent readers to agree on every HEX16 cell. SAS OnDemand's lockdown refuses `PEEKCLONG` and `ADDRLONG`, so only `RB8.` works there.
- The driver correctly refuses rather than substitute (`oda_driver.py:2442`). Even with G1 settled, SAS OnDemand cannot produce acceptable evidence.
- **Decision:** the owner must provide a licensed SAS session without lockdown, or amend 0.5.7 to accept `RB8.` alone. Amending would weaken the evidence standard.

**D8 — Capture order.**
- Both launcher fixes came from diagnostic scratch runs before `oda_driver.py` existed. They landed together with the instrumentation in `5144686`.
- `aee357f` later gave the branch a reachable fixes-only launcher (blob `11c51ef`), and RUNBOOK §10.1 records what cannot be established.
- **Action:** run the next baseline at `aee357f`'s launcher, commit the instrumentation only after that baseline is accepted, and regenerate §11 from it.

**D11 — Subject identifier in history.**
- At HEAD the redaction test uses `SYNTHETIC-SUBJECT-0002`. Three earlier blobs of `tests/test_qualify.py` hold a pinned ADVS `USUBJID`.
- The ADVS data is public CDISC pilot data, but the plan's privacy rule still applies.
- **Action:** rewrite `c7762ba..HEAD` and rebind RUNBOOK lines 598–601 (`aee357f`), the report's tested revision and the run record. Then run a new close-out with a separate T′ and R′, because a plain squash would break AAP 0.7.3.

# 6. Risk Assessment

| Risk | Category | Severity | Probability | Mitigation | Status |
|---|---|---|---|---|---|
| Original program lines 76 and 82 make every control run fail on SAS 9.4M9, so no capture can be accepted | Technical | Critical | Certain | Owner decision on a scoped legacy exception, recorded as a plan amendment | Open |
| SAS OnDemand lockdown blocks `PEEKCLONG`/`ADDRLONG`, so the two-reader HEX16 rule cannot pass there | Integration | High | Certain on SAS OnDemand | Licensed SAS 9.4 session without lockdown | Open |
| Never-run live paths (HEX16 job, staging, promotion, `--stage-only`, the exception path of `_execute`) may need log-driven fixes on the first real capture | Technical | High | Likely | Budget the fix loop (up to 5 attempts per run kind); rerun the contract check after each fix | Open |
| Pinned ADVS `USUBJID` reachable in branch history | Security | High | Certain until rewritten | Rewrite history before merge; rescan patches for subject values | Open |
| Report replay depends on a run record kept outside the repository | Operational | Medium | Medium | Archive the record (mode 600) in controlled storage and reference its digest | Open |
| SAS OnDemand for Academics excludes commercial use, and repeated failed logins lock the shared profile | Operational | Medium | Medium | Move capture to a licensed session; never retry a login in a loop | Open |
| Accepted residuals in redaction and cleanup (numeric secret spellings, unlink window, unbounded trusted reads) | Security | Low | Low | Close the residual set listed in Section 5.2 | Accepted |
| No CI. The suite takes about 24 minutes, and `qualify.py` (16,791 lines) and `oda_driver.py` (7,991 lines) are costly to review | Operational | Medium | Medium | Add a CI workflow; assign module owners | Open |

# 7. Visual Project Status

```mermaid
%%{init: {'theme': 'base', 'themeVariables': {'pie1': '#5B39F3', 'pie2': '#FFFFFF', 'pieStrokeColor': '#B23AF2', 'pieOuterStrokeColor': '#B23AF2'}}}%%
pie title Project Hours Breakdown
    "Completed Work (614h)" : 614
    "Remaining Work (134h)" : 134
```

Remaining hours by priority: High 112 h, Medium 20 h, Low 2 h, for 134 h in total.

```mermaid
%%{init: {'theme': 'base', 'themeVariables': {'xyChart': {'plotColorPalette': '#5B39F3'}}}}%%
xychart-beta
    title "Remaining Hours by Category"
    x-axis ["K2 decision", "SAS session", "Capture", "Promotion", "Qualification", "Close-out", "History", "Run record", "Residuals", "CI", "Sign-off"]
    y-axis "Hours" 0 --> 45
    bar [12, 8, 40, 8, 32, 6, 6, 2, 12, 6, 2]
```

# 8. Summary & Recommendations

The project is **82.1% complete** (614 of 748 hours). It delivers the whole qualification apparatus the plan calls for:
- a strict checker, `python -m wpct qualify`, with its failure table, output contract and exit codes;
- reference admission, a bit-level comparator, triage and a historical bridge;
- a supervised SAS OnDemand capture driver, plus the capture launcher's instrumentation and two log-driven SAS 9.4M9 fixes;
- the RUNBOOK fix log and instrumentation exception;
- a regenerated equivalence report.

All of it is verified offline: 2,180 tests pass, 0 fail, and the 8 skips are expected because no references are committed. Compile and lint are clean, and the existing port's behaviour is unchanged (61/0/14, 175/0/17, 36 of 36 source-integrity checks). On live SAS OnDemand, the probe, a control run and a baseline-binding refusal ran at the tested revision. The report replays byte for byte.

The core objective is still open: closing the 14 WPCT-F.07.02 NOT COMPARED quantities with real SAS values. The verdict is **BLOCKED**, for two independent reasons:
- the original program's own lines 76 and 82 raise ERROR lines that the plan treats as uncorrectable;
- SAS OnDemand's lockdown makes the required two-reader stored-byte check impossible.

Both need an owner decision, not more engineering. As a result, the comparator, triage and bridge have been proven only on synthetic data. The HEX16 job, staging and promotion have never run live.

The critical path to production is:
1. Decide the treatment of lines 76 and 82.
2. Obtain a licensed SAS 9.4 session without lockdown.
3. Run control, baseline and final capture in the RUNBOOK §10.1 order.
4. Promote and commit the golden references, together with the README and `.gitignore` edits.
5. Run the real qualification and step-6 triage.
6. Close out again at the new tested revision.

Separately, rewrite the branch history to remove the historical `USUBJID` literal before merge, and archive the close-out run record.

Success is measured by:
- a verdict of EXACT PASS or RESIDUE PASS on admitted references;
- 14 of 14 coverage entries evaluated, with all 50,432 expected cells compared;
- a 15/15 and 46/46 bridge match;
- the committed-reference test and the three WPCT-F.07.02 export cases passing.

Production readiness: the tooling is ready for a controlled capture run. The qualification itself is not ready for release, and the branch should not merge before the history rewrite.

| Metric | Current | Target |
|---|---|---|
| Quantities closed with SAS values | 0 of 14 | 14 of 14 |
| Cells compared | 0 of 50,432 | 50,432 of 50,432 |
| Suite | 2,180 passed, 0 failed, 8 skipped | 0 failed; the 3 WPCT-F.07.02 export cases and the committed-reference test pass; the 4 WPCT-F.07.07 export cases stay skipped |
| Verdict | BLOCKED | EXACT PASS or RESIDUE PASS |

# 9. Development Guide

## 9.1 System Prerequisites

- Linux (Ubuntu).
- CPython **3.10**. The pins in `python/wpct/requirements.txt` are built for 3.10 only.
- OpenJDK **17** headless. saspy needs Java 1.8.0_162 or later.
- git with git-lfs. The repository's hooks are git-lfs hooks.
- About 1.2 GB of disk for the checkout.
- Only for live SAS work: a SAS account reachable on TCP port 8591. For a capture that can be accepted, the session must allow `PEEKCLONG`/`ADDRLONG` (see Section 5.2, G2).

## 9.2 Environment Setup

Keep the virtual environment outside the checkout, because the repository's `.gitignore` does not ignore one.

```bash
sudo apt-get update
sudo DEBIAN_FRONTEND=noninteractive apt-get install -y --no-install-recommends openjdk-17-jre-headless python3.10 python3.10-venv
java -version
export WPCT_VENV="$HOME/.venvs/wpct"
python3.10 -m venv "$WPCT_VENV"
```

## 9.3 Dependency Installation

Run these from `python/wpct/`. `--only-binary` stops pip from building pyreadstat from source.

```bash
cd python/wpct
"$WPCT_VENV/bin/pip" install --only-binary :all: -r requirements.txt
"$WPCT_VENV/bin/pip" install -r reference/sas_capture/requirements-sas.txt   # saspy==5.110.0, needed only for oda_driver.py
"$WPCT_VENV/bin/pip" check                                                   # expected: No broken requirements found.
```

Verified versions: Python 3.10.22, numpy 2.2.6, pandas 2.3.3, scipy 1.15.3, statsmodels 0.15.0, pyreadstat 1.3.6, pytest 9.2.0, saspy 5.110.0, OpenJDK 17.0.21.1. Lint uses ruff 0.17.6, installed in a separate tools environment.

## 9.4 Build and Verification

All commands run from `python/wpct/`. The package runs without installation.

```bash
# Compile everything; expected: exit 0, no output
"$WPCT_VENV/bin/python" -W error -m compileall -q -f wpct tests reference/sas_capture

# Full gate, about 24 min; expected: 2180 passed, 8 skipped
"$WPCT_VENV/bin/python" -m pytest -p no:cacheprovider tests reference/sas_capture/test_sas_capture_contract.py

# Quick subsets
"$WPCT_VENV/bin/python" -m pytest -p no:cacheprovider tests/test_qualify.py -k failure_table      # 126 passed, about 3 min
"$WPCT_VENV/bin/python" -m pytest -p no:cacheprovider reference/sas_capture/test_sas_capture_contract.py   # 1 passed
"$WPCT_VENV/bin/python" -m pytest -p no:cacheprovider tests/test_sources_unchanged.py -k test_s02_trn_01_read_only_input_unchanged   # 36 passed

# Lint changed files (run from python/wpct/, not the repo root)
ruff check --no-fix --no-cache --target-version py310 wpct tests reference/sas_capture
```

A plain `python -m pytest` does not collect the launcher contract test, so always name it explicitly.

## 9.5 Running the Application

**Reproduce the port.** It runs offline, in about 2 s. `reproduce` rewrites the tracked `reports/equivalence_report.md`, so run it in a throwaway worktree:

```bash
WT="$(mktemp -d)/repro"
git worktree add --detach "$WT" HEAD
(cd "$WT/python/wpct" && "$WPCT_VENV/bin/python" -m wpct reproduce)
git worktree remove --force "$WT"
```

Expected output:
```text
WPCT-F.07.02: PASS 61, FAIL 0, NOT COMPARED 14; outputs in python/wpct/outputs/WPCT-F.07.02
WPCT-F.07.07: PASS 175, FAIL 0, NOT COMPARED 17; outputs in python/wpct/outputs/WPCT-F.07.07
Overall: PASS 236, FAIL 0, NOT COMPARED 31
```

**Verdict-only qualification.** It runs offline, with no SAS and no run record:

```bash
export WPCT_EMPTY_REFERENCES="$(mktemp -d)"
"$WPCT_VENV/bin/python" -m wpct qualify --program WPCT-F.07.02 --references "$WPCT_EMPTY_REFERENCES"
echo "exit=$?"    # expected: verdict: BLOCKED, exit=2
"$WPCT_VENV/bin/python" -m wpct qualify --program WPCT-F.07.02 --references "$WPCT_EMPTY_REFERENCES" --json "$(mktemp -u).json"
"$WPCT_VENV/bin/python" -m wpct qualify --help
```

**Report replay.** This needs the archived close-out run record:

```bash
WT="$(mktemp -d)/replay"
git worktree add --detach "$WT" dc0b4988a7f2b8fa2b6740926f1304e40ae06926
(cd "$WT/python/wpct" && "$WPCT_VENV/bin/python" -m wpct qualify --program WPCT-F.07.02 \
   --references "$WPCT_EMPTY_REFERENCES" --run-record "$WPCT_RUN_RECORD" --report)
git show 7db3d2c:python/wpct/reports/equivalence_report.md | cmp - "$WT/python/wpct/reports/equivalence_report.md" && echo BYTE-IDENTICAL
git worktree remove --force "$WT"
```

**SAS capture driver.** This is a live run on a shared SAS account.
- Credentials go in `~/.authinfo` (mode 600) as the line `oda user <SODA_USER> password <SODA_PASSWORD>`, never inside the repository.
- saspy's `sascfg_personal.py` names config `oda` with the region's `iomhost` pair, port 8591 and `authkey: 'oda'`.
- `--work-dir` must lie outside the checkout.

```bash
"$WPCT_VENV/bin/python" reference/sas_capture/oda_driver.py --help
SODA_IOM_HOST=odaws01-usw2-2.oda.sas.com "$WPCT_VENV/bin/python" reference/sas_capture/oda_driver.py \
  --mode probe --work-dir "$HOME/wpct-oda" --attempt-id probe-01                       # expected exit 0
SODA_IOM_HOST=odaws01-usw2-2.oda.sas.com "$WPCT_VENV/bin/python" reference/sas_capture/oda_driver.py \
  --mode control --input ../../data/adam/cdisc/advs.xpt --work-dir "$HOME/wpct-oda" --attempt-id control-01
SODA_IOM_HOST=odaws01-usw2-2.oda.sas.com "$WPCT_VENV/bin/python" reference/sas_capture/oda_driver.py \
  --mode instrumented --input ../../data/adam/cdisc/advs.xpt --work-dir "$HOME/wpct-oda" \
  --control-attempt-id control-01 --attempt-id baseline-01
```

Driver exit codes:

| Exit | Meaning |
|---|---|
| 0 | accepted |
| 1 | rejected, for example control ERROR lines |
| 2 | refused or usage error, for example an unaccepted bound control |

Follow RUNBOOK §10.1 for the full order: control, then baseline, then the instrumentation commit, then the final capture with `--baseline-attempt-id`.

## 9.6 Troubleshooting

| Symptom | Resolution |
|---|---|
| `error: externally-managed-environment` | Install into the virtual environment, not the system Python |
| pyreadstat fails to build | Reinstall with `--only-binary :all:` |
| `invalid choice: 'qualify'` | Run from `python/wpct/` on a checkout at or after `e64e8a6` |
| `reports/equivalence_report.md` shows as modified | `reproduce` ran in the checkout. Restore it with `git checkout -- python/wpct/reports/equivalence_report.md` |
| `python -m wpct qualify: error: --program accepts only WPCT-F.07.02` | Expected for any other program, exit 2 |
| SAS login: timeout or connection refused in every region | Outbound TCP 8591 is blocked |
| SAS login: authentication error | Wrong credentials. Do not retry in a loop, because repeated failures lock the shared profile |
| SAS login: `TripleDES` error | Java is too old; install OpenJDK 17 |
| `The load balancing object spawner timed out` | Wrong region; try the next one (usw2-2 worked) |
| No NOTE lines in a SAS log | The session starts with NONOTES. Submit `options notes;` first |
| Control rejected, 5 ERROR lines from program lines 76/82 | Expected on SAS 9.4M9 until the K2 decision (Section 5.2, G1) |

# 10. Appendices

## A. Command Reference

All commands run from `python/wpct/`.

| Purpose | Command | Expected |
|---|---|---|
| Compile | `"$WPCT_VENV/bin/python" -W error -m compileall -q -f wpct tests reference/sas_capture` | exit 0, no output |
| Full gate | `"$WPCT_VENV/bin/python" -m pytest -p no:cacheprovider tests reference/sas_capture/test_sas_capture_contract.py` | 2180 passed, 8 skipped |
| Source integrity | `… -m pytest -p no:cacheprovider tests/test_sources_unchanged.py -k test_s02_trn_01_read_only_input_unchanged` | 36 passed |
| Lint | `ruff check --no-fix --no-cache --target-version py310 wpct tests reference/sas_capture` | All checks passed |
| Reproduce (worktree) | `python -m wpct reproduce` | 61/0/14, 175/0/17, 236/0/31 |
| Verdict-only replay | `python -m wpct qualify --program WPCT-F.07.02 --references "$WPCT_EMPTY_REFERENCES"` | `verdict: BLOCKED`, exit 2 |
| Report regeneration | `python -m wpct qualify --program WPCT-F.07.02 --references "$WPCT_EMPTY_REFERENCES" --run-record "$WPCT_RUN_RECORD" --report` | exit 2; report rewritten |
| Driver help | `python reference/sas_capture/oda_driver.py --help` | exit 0 |
| Driver probe | `python reference/sas_capture/oda_driver.py --mode probe --work-dir <dir outside checkout>` | exit 0 |

## B. Port Reference

| Port | Direction | Use |
|---|---|---|
| None bound locally | — | The project is a command-line tool; saspy's Java bridge uses ephemeral localhost sockets |
| 8591/TCP | Outbound | SAS IOM connection to `odaws01/02-<region>.oda.sas.com` (driver only) |

## C. Key File Locations

| Path | Role |
|---|---|
| `python/wpct/wpct/qualify.py` | Checker: admission, comparator, triage, bridge, report writer, CLI |
| `python/wpct/wpct/__main__.py` | Dispatches `qualify` before the `reproduce` parser |
| `python/wpct/reference/sas_capture/oda_driver.py` | SAS OnDemand probe, control and instrumented capture driver |
| `python/wpct/reference/sas_capture/WPCT-F.07.02_capture.sas` | Instrumented capture launcher |
| `python/wpct/reference/sas_capture/RUNBOOK.md` | Run procedure; §10 fix log; §11 instrumentation exception |
| `python/wpct/reference/sas_capture/requirements-sas.txt` | `saspy==5.110.0` |
| `python/wpct/tests/test_qualify.py` | 1,385 test nodes for the checker, driver, report and triage |
| `python/wpct/reports/equivalence_report.md` | Regenerated report, including the WPCT-F.07.02 qualification section |
| `python/wpct/reference/sas_exports/` | Future home of `golden/WPCT-F.07.02/`; holds only `README.md` today |
| `whitepapers/WPCT/WPCT-F.07.02.sas` | Protected original SAS program (lines 76 and 82: Section 5.2, G1) |

## D. Technology Versions

| Component | Version |
|---|---|
| CPython | 3.10.22 |
| numpy / pandas / scipy | 2.2.6 / 2.3.3 / 1.15.3 |
| statsmodels / pyreadstat | 0.15.0 / 1.3.6 |
| pytest | 9.2.0 |
| saspy | 5.110.0 |
| OpenJDK | 17.0.21.1 |
| ruff | 0.17.6 |
| SAS (observed) | 9.04.01M9P060525, SAS/STAT 15.4, encoding utf-8 |
| git / git-lfs | 2.56.1 / 3.7.1 |

## E. Environment Variable Reference

| Variable | Read by | Purpose |
|---|---|---|
| `SODA_IOM_HOST` | driver | Must name one of the configured saspy `iomhost` entries |
| `SODA_USER`, `SODA_PASSWORD` | driver, `qualify` | Values are redacted as `<SODA_USER>` and never passed to git child processes; the login itself comes from `~/.authinfo` |
| `WPCT_ODA_WORK` | `qualify` | Local work root, masked as `<WORK_ROOT>` in output |
| `WPCT_EXTERNAL_EVIDENCE` | `qualify` | Default external evidence store for subject-level files |
| `WPCT_TRUSTED_MANIFEST_SHA256` | `qualify` | Trusted digest of the golden `manifest.json`; without it the references are not admitted |
| `WPCT_EMPTY_REFERENCES` | operator shell | A new, empty directory used for the BLOCKED-form replay commands |
| `WPCT_RUN_RECORD` | operator shell | Close-out run record (mode 600, kept outside the checkout) |

## F. Developer Tools Guide

- **Per-change check:** compile, then `pytest tests/<touched module>.py`, then ruff on the changed files.
- **Merge gate:** the full suite plus the contract test, and `reproduce` in an external worktree showing 61/0/14.
- **Launcher edits:** any change to `WPCT-F.07.02_capture.sas` is a repository change. Commit it, rerun the contract check, and record it in RUNBOOK §10 or §11.
- **Report:** never hand-edit `equivalence_report.md`. Regenerate it with `qualify --report` at the tested revision, and commit it alone.
- **SAS sessions:** hold at most one at a time and always close it with `endsas()`. Never print or commit `~/.authinfo` or the saspy configuration.

## G. Glossary

| Term | Meaning |
|---|---|
| HEX16 | The 16 lowercase hex digits of a value's 8 stored bytes, most significant byte first |
| ULP | Unit in the last place; the 4-ULP residue bound is fixed and reported beside the verdict |
| K2 | The plan's ruling that ERROR lines from the original program's lines 76 and 82 get no legacy exception |
| Golden folder | `reference/sas_exports/golden/WPCT-F.07.02/`, the committed aggregate SAS references |
| Tested revision (T) / report commit (R) | The code commit the close-out ran at, and the following commit that holds only the regenerated report |
| BLOCKED after capture work | Verdict branch: the probe passed, but no final capture was accepted |
| Bridge | Exact match of the capture against the 2016 SAS log counts and listing cells |
