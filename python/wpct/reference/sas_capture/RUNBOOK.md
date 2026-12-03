## WPCT-F.07.02 SAS capture runbook

**UNVERIFIED IN SAS until run in a licensed session.**

* The launcher [`WPCT-F.07.02_capture.sas`](WPCT-F.07.02_capture.sas) was written without a SAS engine. Nobody has run it, and it is not claimed to work. Expect a debug round in the first licensed session: [Likely failure points](#9-likely-failure-points) says where to look.
* Nothing in this folder claims SAS equivalence. The launcher only captures the full-precision SAS reference exports that the Python port compares against. Only that comparison, run after the capture, shows whether the port agrees with SAS.
* Scope: WPCT-F.07.02 only. There is no WPCT-F.07.07 capture, and nothing here starts SAS automatically: a person runs the launcher once in a licensed SAS session.
* This folder holds three files: the launcher, this runbook and [`test_sas_capture_contract.py`](test_sas_capture_contract.py), a contract check that needs no SAS ([section 6.1](#61-contract-check-of-the-launcher)).

Line numbers without a file name refer to [`whitepapers/WPCT/WPCT-F.07.02.sas`](../../../../whitepapers/WPCT/WPCT-F.07.02.sas). `<repo>`, `<work>` and `<csv>` stand for the launcher settings `wpct_repo`, `wpct_workdir` and `wpct_csvdir`.

### 1. Capture design

#### 1.1 The WPCT-F.07.02 export files

The export README ([`../sas_exports/README.md`](../sas_exports/README.md), Expected files) assigns three files to WPCT-F.07.02. They are the WPCT-F.07.02 entries of `schemas.SAS_EXPORT_FILES` in [`wpct/schemas.py`](../../wpct/schemas.py), which is binding:

| File | Captured from | Columns the launcher writes | Rows |
|---|---|---|---|
| `WPCT-F.07.02_css_anadata.csv` | `WORK.CSS_ANADATA`, after the program returns | `STUDYID USUBJID SAFFL TRTPN PARAMCD PARAM ATPTN ATPT AVISIT AVISITN BASE CHG ANL01FL trtp_short` | 3548 |
| `WPCT-F.07.02_css_stats.csv` | `css_stats` after the merge at lines 302-305, once per stratum | `PARAMCD ATPTN AVISITN TRTPN AVISIT trtp_short n mean std median datamin datamax q1 q3 pval` | 60 (30 per stratum) |
| `WPCT-F.07.02_parameter_estimates.csv` | The ODS ParameterEstimates table `&css_pval_ds` after line 280, once per stratum | `PARAMCD ATPTN Parameter Estimate StdErr tValue Probt` | 10 (5 per stratum) |

* The row counts are those of the shipped SAS log (export README, Row counts reported by the shipped SAS logs). The launcher checks each file against them.
* The strata are DIABP/815 and SYSBP/816, told apart by `PARAMCD` and `ATPTN`. Treatment is carried by `TRTPN` and `trtp_short`, and in the estimates by the `Parameter` label (`TRTPN     54`, for example). The study is carried by `STUDYID` in `css_anadata`; WPCT-F.07.02 reads one study, `CDISCPILOT01`.
* The `.sas7bdat` copies keep every variable, including the ODS columns `Dependent` and `Biased`. The CSV leaves those two out, because no comparison reads them (export README, Notes on the table).

#### 1.2 Approach: a staged working copy, generated at run time

The ParameterEstimates table and `css_stats` exist only inside the parameter and timepoint loops of the program, and the unmodified program offers no way to capture them from outside ([section 1.3](#13-exports-the-unmodified-program-makes-impossible-to-capture)). The launcher therefore takes these steps:

1. It reads `whitepapers/WPCT/WPCT-F.07.02.sas` read-only and removes the trailing CR of each line, since the file has CRLF line endings.
2. It writes `<work>/WPCT-F.07.02_staged.sas` in the capture work directory, outside the repository. The staged copy is the original line for line except for four anchored edits:
   * (a) Line 85 becomes `%util_access_test_data(advs, local=<repo>/data/adam/cdisc/) ;`, so ADVS is read from the repository file without a network connection.
   * (b) Line 126 becomes `%let outputs_folder = <work>/pdf;`, so no PDF lands in the repository.
   * (c) After line 280 (`run; quit;` of PROC GLM), the full ODS ParameterEstimates table `&css_pval_ds` is appended to the capture library, before line 289 overwrites it. `PARAMCD` comes from `&&paramcd_val&pdx` and `ATPTN` from `&&atptn_val&tdx`.
   * (d) After line 308 (the `%end;` that closes the GLM block, after the merge at lines 302-305), the merged `css_stats` is appended to the capture library, with the same `PARAMCD` and `ATPTN`.
3. It checks each anchor by line number and expected text. On any mismatch it stops before anything runs.
4. It runs the staged copy. The repository macros run unmodified from `whitepapers/utilities` through SASAUTOS.
5. After the staged copy returns, it copies `WORK.CSS_ANADATA`, which nothing later changes or deletes, to the capture library.
6. It writes the three CSVs from the capture library.

The repository originals are only read, never written. The comments after the statements on lines 85 and 126 are not kept in the staged copy; the launcher header gives the reason.

#### 1.3 Exports the unmodified program makes impossible to capture

* **`WPCT-F.07.02_parameter_estimates.csv`.** The `ods output` at line 274 creates the full table `css_pvalues` (`&css_pval_ds`). Line 289 overwrites it under the same name, keeping only the `TRTPN` rows, with `Probt` renamed to `pval`. No macro call falls between lines 280 and 289, so nothing can hook in there. A persistent ODS OUTPUT request made before the program starts is modified by the program's own ODS OUTPUT statement at line 274.
* **`WPCT-F.07.02_css_stats.csv`.** `css_stats` is overwritten on every parameter and timepoint iteration and deleted at cleanup (line 396). The only hook is the repository macro `util_delete_dsets` at line 307, and replacing that macro would mean the repository macros no longer run unmodified.
* **`WPCT-F.07.02_css_anadata.csv`.** `WORK.CSS_ANADATA` survives an unmodified run and can be captured afterwards. An unmodified run, however, reads the GitHub URL through the blank `local=` at line 85 (ENV-02 in [`sas_specification.md`](../../docs/sas_specification.md)) instead of the like-for-like `data/adam/cdisc/advs.xpt`.

With the staged copy, no WPCT-F.07.02 export is impossible to capture.

#### 1.4 CSV format, and how it relates to the export README

The export README predates this launcher. Line 64 of the README asks for `BEST32.`. Line 81 says "No SAS helper program is provided, and none should be committed", but this folder now provides one.

* **Numbers.** The launcher removes every display format and writes each CSV numeric with the `PUTN` function and the explicit format `E32.17` (setting `wpct_numfmt`), without leading blanks; the pre-flight check tests the format with the same function. Estimates are therefore not rounded, and small p-values are not written as text such as `<.0001`.
* **Why the loader accepts it.** `sas_reference._SAS_NUMBER` in [`wpct/sas_reference.py`](../../wpct/sas_reference.py) accepts a signed mantissa with an optional `E` exponent, and README line 69 says that blanks around a number are ignored.
* **Precision.** SAS documents formatted output beyond about 15 significant digits as possibly inaccurate. An exact CSV round trip is therefore unverified until the first licensed run, and the launcher reports it column by column ([failure point 4](#9-likely-failure-points)). The `.sas7bdat` copies are the exact, authoritative capture, and `BEST32.` is the documented fallback.
* **Other values.**
  * Missing numerics are written as `.`, and missing character values as an empty field.
  * Character values are written as stored, without trailing blanks; leading and interior blanks are kept. A value that holds a comma, a double quote or a line break is enclosed in double quotes, with each double quote in it doubled (README line 63). Each record is written whole by one formatted `PUT`, so no DSD rule changes a value.
  * The encoding is Latin-1 (setting `wpct_encoding`).
  * No WPCT-F.07.02 export column is a date, so no date text is written.

### 2. Prerequisites

* **SAS.** A licensed SAS 9.4 session with Base SAS and SAS/STAT, operated by a person.
  * Match the historical references where possible: SAS 9.4 TS1M2 with SAS/STAT 13.2. That is the release in the header of [`whitepapers/WPCT/outputs_sas/WPCT-F.07.02.log`](../../../../whitepapers/WPCT/outputs_sas/WPCT-F.07.02.log), which was produced on Windows (`X64_7PRO`).
  * A newer release yields results for that release, not for SAS 9.4 TS1M2. Record which release ran ([section 3](#3-values-to-record)).
  * The program halts on a SAS release older than 9.4M2 (`SASV=9.4M2` at line 148). On an OS other than AIX, Windows or HP IPF it writes a WARNING and carries on (line 147).
  * The session's WORK library must lie outside the checkout, and the session must have no USER library (no `LIBNAME USER` statement and no `USER=` system option), so that one-level dataset names go to WORK. The launcher refuses any other session before it writes any file, dataset or template of its own. A WORK location inside any checkout of this repository (a directory holding `whitepapers/WPCT/WPCT-F.07.02.sas` and `data/adam/cdisc/advs.xpt`) is refused, even when it is reached through a symbolic link: the launcher looks for both files in each of the 64 directory levels above WORK, reached with `..` as the operating system resolves it. In batch, `-work <dir>` sets the WORK location.
* **Repository.** A git checkout of this repository at a recorded commit, readable by the SAS session, with `whitepapers/`, `data/` and `python/` in place. SAS reads the program, the macros and `data/adam/cdisc/advs.xpt` from it. When SAS runs on a server, as SAS Studio and SAS Enterprise Guide commonly do, the checkout and every path must be on that server.
* **Work directory.** A writable capture work directory outside the checkout and not a parent of it, whose parent exists. The launcher creates only one directory level.
* **Nothing else on the SAS side.** No network connection and no credentials are needed.
* **Python side.** For the comparison, the Python 3.10 environment of [`python/wpct/README.md`](../../README.md) (Reproduce, steps 1 and 2). It needs no SAS.

### 3. Values to record

Record these values with the exports. No manifest or hashing script is provided: run the commands by hand. The shell commands are for a POSIX shell such as `sh` or `bash`; on Windows, run them in Git Bash. Besides `git`, `python` and `sas`, they use standard utilities and `sha256sum`, which comes from GNU coreutils and is not a POSIX utility. Where `sha256sum` is missing, `shasum -a 256` with the same arguments prints the same lines; macOS includes `shasum`.

First set the three directories in the shell. Every later shell command in this runbook uses them, with the same absolute paths as the launcher settings:

```sh
WPCT_REPO=/absolute/path/to/phuse-scripts
WPCT_WORKDIR=/absolute/path/to/wpct-capture
WPCT_CSVDIR="$WPCT_WORKDIR/csv"
```

**The commit and the input hashes**, at the repository root:

```sh
cd "$WPCT_REPO"
git rev-parse HEAD
git status --porcelain
set -- data/adam/cdisc/advs.xpt \
  whitepapers/WPCT/WPCT-F.07.02.sas \
  python/wpct/reference/sas_capture/WPCT-F.07.02_capture.sas \
  whitepapers/utilities/util_access_test_data.sas \
  whitepapers/utilities/util_delete_dsets.sas \
  whitepapers/utilities/assert_depend.sas \
  whitepapers/utilities/assert_continue.sas \
  whitepapers/utilities/assert_dset_exist.sas \
  whitepapers/utilities/assert_var_exist.sas \
  whitepapers/utilities/assert_macro_exist.sas \
  whitepapers/utilities/util_resolve_sasautos.sas \
  whitepapers/utilities/util_labels_from_var.sas \
  whitepapers/utilities/util_count_unique_values.sas \
  whitepapers/utilities/util_get_var_min_max.sas \
  whitepapers/utilities/util_value_format.sas \
  whitepapers/utilities/util_boxplot_block_ranges.sas \
  whitepapers/utilities/util_proc_template.sas \
  whitepapers/utilities/util_axis_order.sas
git hash-object --no-filters -- "$@"
sha256sum "$@"
```

* `git rev-parse HEAD` prints the full commit. `git status --porcelain` must print nothing, but it does not show line-ending conversion. With `core.autocrlf=true`, the Git for Windows default, git writes the LF files, such as the macros and the launcher, with CRLF line endings on checkout, and `git status --porcelain` still prints nothing. The files on disk are the bytes of that commit only in a checkout made with `core.autocrlf=false`, for example `git clone -c core.autocrlf=false <url>`. The `--no-filters` hashes below confirm it: each must equal `git rev-parse HEAD:<path>`.
* The 15 macro files are the repository macros WPCT-F.07.02 calls, directly or through another macro. Before anything runs, the launcher checks that each of them can be read under `<repo>/whitepapers/utilities`; for each one it cannot read, it writes `Not found or not readable: <path>`, and the program does not run.
* `git hash-object --no-filters` prints the git blob of each file's unchanged bytes on disk, one line per file in the order given. `--no-filters` stops `core.autocrlf`, which Git for Windows turns on by default, or another clean filter from converting the bytes before hashing; `wpct/provenance.py` hashes the same way. For the repository inputs, these are the working-tree blobs that `tests/test_sources_unchanged.py` compares with the upstream commit. `sha256sum` prints the SHA-256 of the bytes on disk.

**The SAS session**, submitted in the SAS session that runs the launcher, before or after it. The launcher writes the same values to its capture log ([section 4](#4-run-steps), step 5), so in a batch run that log is the record.

```sas
%put SYSVLONG=&sysvlong SYSSCP=&sysscp SYSSCPL=&sysscpl SYSENCODING=&sysencoding;
proc product_status;
run;
proc options;
run;
```

* `SYSVLONG` gives the SAS release, and PROC PRODUCT_STATUS gives the SAS/STAT release.
* `SYSSCP` and `SYSSCPL` give the OS.
* `SYSENCODING` gives the session encoding.
* PROC OPTIONS lists every option in effect.

**The run itself:**

* the five settings of the edited launcher copy. The capture log carries them as `NOTE: (WPCT CAPTURE) WPCT_REPO=...` and so on, and `WPCT_ENCODING` is the CSV encoding;
* the SHA-256 of the edited launcher copy and of the staged copy, after the run:

  ```sh
  sha256sum "$WPCT_WORKDIR/WPCT-F.07.02_capture.sas" "$WPCT_WORKDIR/WPCT-F.07.02_staged.sas"
  ```

* the session log and `<work>/WPCT-F.07.02_capture.log`, kept with the exports (export README line 82). Together they record the SAS and SAS/STAT releases, the options and every check of the run.

### 4. Run steps

1. **Record the git values** of [section 3](#3-values-to-record).
2. **Create the work directory and copy the launcher into it.** The checkout stays unmodified:

   ```sh
   mkdir -p "$WPCT_WORKDIR"
   cp "$WPCT_REPO/python/wpct/reference/sas_capture/WPCT-F.07.02_capture.sas" "$WPCT_WORKDIR/"
   ```

3. **Edit the USER SETTINGS block** at the top of the copy, `$WPCT_WORKDIR/WPCT-F.07.02_capture.sas`, and nothing else:

   ```sas
   %let wpct_repo     = /absolute/path/to/phuse-scripts;
   %let wpct_workdir  = /absolute/path/to/wpct-capture;
   %let wpct_csvdir   = &wpct_workdir/csv;
   %let wpct_encoding = latin1;
   %let wpct_numfmt   = E32.17;
   ```

   * Use the same absolute paths as in the shell. The settings take `/` or `\` as the separator. On UNIX a path starts with `/`. On Windows it starts with a drive letter, as in `C:/work/phuse-scripts`, or is a UNC path `//server/share/...`; a path that starts with `/` or `\` without a drive is refused.
   * A path must not contain `& % ; , " ' ( ) |`, or a `.` or `..` segment. On Windows it must also not hold a `:` after the drive, or a folder name that ends in `.` or a blank.
   * `wpct_workdir` and `wpct_csvdir` must lie outside the checkout and must not be a parent directory of it, whether by their spelling or through a symbolic link, a junction or a mount ([failure point 17](#9-likely-failure-points)). Keep the default `wpct_csvdir`, inside the work directory.
   * On Windows, set `wpct_encoding` to `wlatin1` if the session refuses `latin1` ([failure point 10](#9-likely-failure-points)).

   Then confirm that only the settings lines differ:

   ```sh
   diff "$WPCT_REPO/python/wpct/reference/sas_capture/WPCT-F.07.02_capture.sas" "$WPCT_WORKDIR/WPCT-F.07.02_capture.sas"
   ```

4. **Run the copy once, in a fresh licensed SAS 9.4 session.** A session already in syntax-check mode is refused.
   * **Batch.** Run from the work directory, so no log lands in the checkout. `sas` is the SAS command of the installation. On Windows it is `sas.exe` under `<SASHome>\SASFoundation\9.4`, where `<SASHome>` is the SAS installation folder, by default `C:\Program Files\SASHome`. In Git Bash ([section 3](#3-values-to-record)), replace `sas` with the quoted path, such as `"/c/Program Files/SASHome/SASFoundation/9.4/sas.exe"`. Bash waits for SAS to end, so `echo $?` prints the exit status of the run.

     ```sh
     cd "$WPCT_WORKDIR"
     sas -sysin WPCT-F.07.02_capture.sas -log WPCT-F.07.02_session.log -print WPCT-F.07.02_session.lst
     echo $?
     ```

     At a Windows command prompt instead, the shell variables of [section 3](#3-values-to-record) do not exist. Change to the work directory of `wpct_workdir` and start SAS with `start /wait`:

     ```bat
     cd /d "C:\absolute\path\to\wpct-capture"
     start /wait "" "<SASHome>\SASFoundation\9.4\sas.exe" -sysin WPCT-F.07.02_capture.sas -log WPCT-F.07.02_session.log -print WPCT-F.07.02_session.lst
     echo %ERRORLEVEL%
     ```

     Without `start /wait`, the command prompt returns before the SAS job ends, so `%ERRORLEVEL%` does not reflect the run and the logs may still be being written (SAS 9.4 Companion for Windows, "Return Codes and Completion Status"). The `""` is the window title, which `start` takes before a quoted program path.

     `echo $?` and `echo %ERRORLEVEL%` print the same exit status. A complete capture sets SYSCC back to its value before the staged program ran (`0` in a fresh session without SAS warnings), so it ends with `0`, or `1` when a SAS step of the launcher itself, before or after the staged program, issued a WARNING. The expected ERROR lines from lines 76 and 82 do not count against it. Any refused or failed run ends with SYSCC 8 or more, so the exit status is `2`. A SAS ERROR in a step of the launcher itself, before or after the staged program, also makes the run a failed one (SYSCC 8 or more, exit status `2`).
   * **Interactive** (SAS windowing environment, SAS Enterprise Guide or SAS Studio). Open the copy in a new session and submit the whole program once. The launcher does not end the session. Submit `%put &syscc;` afterwards: a complete capture prints `0` in a fresh session without SAS warnings, or `4` when a SAS step of the launcher itself, before or after the staged program, issued a WARNING, and a refused or failed run prints `8` or more. Then save the Log window as `WPCT-F.07.02_session.log` in the work directory.
5. **Check the logs:**

   ```sh
   grep -n '(WPCT CAPTURE)' "$WPCT_WORKDIR/WPCT-F.07.02_session.log" "$WPCT_WORKDIR/WPCT-F.07.02_capture.log"
   grep -n -E '^(ERROR|WARNING)' "$WPCT_WORKDIR/WPCT-F.07.02_capture.log"
   ```

   A complete capture shows the following lines, in this order.
   * **Session log, before the redirect:**
     * no `ERROR: (WPCT CAPTURE)` line from the settings and guard checks;
     * the `WPCT_NUMFMT pre-flight` lines;
     * on a rerun, a `Removed the empty directory <dir>, left by an earlier run. It is created again.` line for each empty `capture`, `pdf` or default `csv` folder an earlier run left;
     * `Physical containment: none of the <n> destination directories has the listing of any of the <m> directories searched below <repo>.` ([failure point 17](#9-likely-failure-points)), and on a rerun a `Removed <path>, left at an output name by an earlier run.` line for each earlier staged copy, capture log, listing and box plot;
     * `From here on the log goes to <work>/WPCT-F.07.02_capture.log.`
   * **Capture log:**
     * one `ODS destination <name> with style <style> was open. The launcher closes it for the run.` line for each ODS destination the session had open, then `Every ODS destination listed above is closed and stays closed after the run. Only LISTING is open, ...` ([failure point 15](#9-likely-failure-points));
     * `UNVERIFIED IN SAS until run in a licensed session.`;
     * the settings and the `SYSVLONG=... SYSSCP=... SYSSCPL=... SYSENCODING=...` line, then the PROC PRODUCT_STATUS and PROC OPTIONS output;
     * `SASAUTOS=... with WPCTAUTO=...`;
     * `Wrote the staged copy from <n> lines of WPCT-F.07.02.sas, with 4 anchors matched.` The original has 402 lines.
   * **The staged program's own log:**
     * the expected ERROR lines from lines 76 and 82 of the original ([failure point 8](#9-likely-failure-points));
     * for each stratum, the `MPRINT(BOXPLOT_EACH_PARAM_TP)` echo of `DATA WORK._WPCT_PE` and `DATA WORK._WPCT_STATS`;
     * no `ERROR: (WPCT CAPTURE)` line from `WPCT_APPEND`, which appends each stratum to the capture library ([failure point 16](#9-likely-failure-points));
     * no `The program halted`, `syntax-check mode` or `No CSV is written` line ([failure point 11](#9-likely-failure-points));
     * after the program, `The capture checks passed. The staged program ended with SYSCC=<n>, ... SYSCC is set back to <n>, its value before the program ran.`
   * **The exports, for each file:**
     * `<data> has <n> rows, the count the shipped SAS log reports for <file>.`, with 3548, 60 and 10;
     * `Wrote <csv>/<file> from <data>.`;
     * for each column, `every CSV value reads back as the native value.`, or a WARNING ([failure point 4](#9-likely-failure-points) for a numeric column, [failure point 3](#9-likely-failure-points) for a character one).
   * **Capture log, after the exports:** no `A SAS step of the launcher itself ended with an ERROR` line.
   * **The session log's last line**, after the redirect ends: `Capture finished with SYSCC=<n>: native copies in ..., CSVs in ..., log in .... Review every WARNING there.` A failed run ends with `Capture failed with SYSCC=<n>. See the ERROR lines in ...` (or `... See the ERROR lines above.` when it stopped before the redirect) instead.

   To compare the program's own record counts with the shipped SAS log, list the `CSS_` dataset notes of both logs:

   ```sh
   grep -n 'NOTE: The data set WORK.CSS_' "$WPCT_WORKDIR/WPCT-F.07.02_capture.log"
   grep -n 'NOTE: The data set WORK.CSS_' "$WPCT_REPO/whitepapers/WPCT/outputs_sas/WPCT-F.07.02.log"
   ```

6. **Locate the outputs** ([section 5](#5-files-produced)). Check the CSV line counts, which are the header plus one line per row:

   ```sh
   wc -l "$WPCT_CSVDIR"/WPCT-F.07.02_*.csv
   ```

7. **Compare** ([section 6](#6-compare-commands)).

A rerun with the same settings first removes the staged copy, the capture log and listing, the box plots, the captures and the CSVs of the earlier run. When it cannot remove them, it stops before the program runs.

### 5. Files produced

Every file lands below the settings-block directories. The launcher refuses settings that would place any of them in the checkout ([failure point 17](#9-likely-failure-points)).

| Path | Content |
|---|---|
| `<work>/WPCT-F.07.02_staged.sas` | The staged working copy ([section 1.2](#12-approach-a-staged-working-copy-generated-at-run-time)). |
| `<work>/WPCT-F.07.02_session.log`, `<work>/WPCT-F.07.02_session.lst` | The session log and listing of a batch run (step 4). In an interactive run, the saved Log window. |
| `<work>/WPCT-F.07.02_capture.log`, `<work>/WPCT-F.07.02_capture.lst` | The log and listing from the redirect on: the environment record, the staged program and every self-check. |
| `<work>/capture/css_anadata.sas7bdat` | The native copy of `WORK.CSS_ANADATA`. Authoritative. |
| `<work>/capture/css_stats.sas7bdat` | The native merged `css_stats` of both strata, with `PARAMCD ATPTN`. Authoritative. |
| `<work>/capture/parameter_estimates.sas7bdat` | The native ParameterEstimates of both strata, with `PARAMCD ATPTN` and every ODS column. Authoritative. |
| `<work>/pdf/WPCT-F.07.02_Box_plot_<PARAMCD>_Change_by_visit_for_timepoint_<ATPTN>.pdf` | The box plots the program itself draws, one per stratum, on Windows. On UNIX they are files named `pdf\WPCT-F.07.02_Box_plot_...pdf` in `<work>` ([failure point 12](#9-likely-failure-points)). No comparison uses them. |
| `<csv>/WPCT-F.07.02_css_anadata.csv` | The contract CSV: 3548 rows. |
| `<csv>/WPCT-F.07.02_css_stats.csv` | The contract CSV: 60 rows. |
| `<csv>/WPCT-F.07.02_parameter_estimates.csv` | The contract CSV: 10 rows. |

**Commit none of these files.**
* `css_anadata` is subject-level: one record per `USUBJID`, `PARAMCD`, `ATPTN` and `AVISITN`.
* The exports derive from the CDISC-pilot-derived ADVS data, so the terms in [`data/adam/README.md`](../../../../data/adam/README.md), [`data/adam/cdisc/README.md`](../../../../data/adam/cdisc/README.md) and [`data/adam/cdisc-split/README.md`](../../../../data/adam/cdisc-split/README.md) govern them (export README, Data terms).

Keep the whole capture set together, outside the repository: the recorded values, both logs, the staged copy, the `.sas7bdat` files and the CSVs.

### 6. Compare commands

Run every command in this section from `python/wpct/`, in the activated Python 3.10 environment of [`python/wpct/README.md`](../../README.md), with the shell variables of [section 3](#3-values-to-record):

```sh
cd "$WPCT_REPO/python/wpct"
```

#### 6.1 Contract check of the launcher

This check needs no SAS and no exports:

```sh
python -m pytest reference/sas_capture/test_sas_capture_contract.py
```

* It reports `1 passed`.
* It checks that every WPCT-F.07.02 export name and column in `wpct/schemas.py` appears in the launcher's export statements, and that the launcher exports no other file.
* It shows nothing about how the launcher behaves in SAS.
* The default `python -m pytest` does not collect it, because `pyproject.toml` sets `testpaths = ["tests"]`.

#### 6.2 The equivalence report

```sh
python -m wpct reproduce --sas-exports "$WPCT_CSVDIR"
```

* **Output and exit code.** It prints PASS, FAIL and NOT COMPARED counts per program and overall. It exits with:
  * `0` when no comparison failed and no program halted;
  * `1` when a comparison failed or a program halted;
  * `2` on an input error or a rejected destination. An export that does not load is an input error (export README, Load errors), and then nothing is written.
* **What it writes.** It rewrites `outputs/` and regenerates the committed `reports/equivalence_report.md`. In the report, read:
  * the Summary;
  * the three `Export WPCT-F.07.02_...` groups of the WPCT-F.07.02 section;
  * the Not compared section ([section 8](#8-the-14-not-compared-quantities-of-wpct-f0702)).
* **Afterwards.** The regenerated report names the keys of mismatched records, and those keys include `USUBJID`. Whether to commit a report regenerated from SAS exports is a separate decision. Until it is made, restore the committed copy:

  ```sh
  git checkout -- reports/equivalence_report.md
  ```

#### 6.3 The export test cases

```sh
cp "$WPCT_CSVDIR"/WPCT-F.07.02_*.csv reference/sas_exports/
python -m pytest tests/test_sas_exports.py
python -m pytest
rm reference/sas_exports/WPCT-F.07.02_*.csv
git status --porcelain
```

* **Why the copy.** `tests/test_sas_exports.py` reads exports only from `reference/sas_exports/` ([section 7](#7-how-teststest_sas_exportspy-finds-the-exports)). The three CSVs are copied there for the run and removed afterwards. This copy is a separate manual step for pytest: the launcher itself refuses a `wpct_csvdir` in the checkout ([failure point 17](#9-likely-failure-points)).
* **Commit none of them.** `.gitignore` does not ignore CSV files in that folder, and `css_anadata` is subject-level.
* **What runs.** `test_d01_02_05_to_09_sas_export_equivalence` has seven cases.
  * The three WPCT-F.07.02 cases run. Each passes only when every comparison of its file is PASS.
  * The four WPCT-F.07.07 cases skip with `SAS reference export <file> not found in <dir>; see python/wpct/reference/sas_exports/README.md`.
* **The full suite.** `python -m pytest` then runs the same three cases among all the others. Besides them, one case has an outcome that depends on the export comparisons: `tests/test_report.py::test_env03_reproduce_under_write_root[default]`.
  * It runs `reproduce` without `--sas-exports`, under a temporary write root, and requires exit code `0`.
  * Any export comparison that is FAIL makes `reproduce` exit `1`, so this case fails too. One disagreeing file therefore shows as two failures: its own export case and this one.
  * More cases load the copied CSVs. The session fixture `sas_exports` of [`tests/conftest.py`](../../tests/conftest.py) loads `reference/sas_exports/` once per session, and the fixture `comparisons` takes it. Besides the export cases, these cases take one of the two, directly or through another fixture: `test_s02_trn_03_export_parameter_list_matches_schemas` in `tests/test_sas_exports.py`, both cases of `test_env03_reproduce_under_write_root`, and cases of `tests/test_wpct_f_07_02.py` and `tests/test_wpct_f_07_07.py`. Of these, only `[default]` has an outcome that depends on the export comparisons.
  * A copied file that does not load is an input error, as it is for `reproduce` in [section 6.2](#62-the-equivalence-report). The fixture raises it, so every case that takes `sas_exports` or `comparisons` errors at setup, the export cases included, instead of two failing.
* **Cleanup.** `git status --porcelain` prints nothing once the CSVs are removed and the report is restored ([section 6.2](#62-the-equivalence-report)).

#### 6.4 The clean-checkout baseline

With the CSVs removed:

```sh
python -m pytest
```

At the commit that added this runbook, it reports `795 passed, 7 skipped`. The seven skips are the export cases.

### 7. How tests/test_sas_exports.py finds the exports

The lookup follows the export README, How the exports are used:

* `test_d01_02_05_to_09_sas_export_equivalence` takes the fixtures `sas_exports_dir` and `sas_exports` from [`tests/conftest.py`](../../tests/conftest.py).
* `sas_exports_dir` returns `repo_paths.sas_exports_dir`, and `repo_paths` is `RepoPaths.checkout()` from [`wpct/paths.py`](../../wpct/paths.py).
* `RepoPaths.sas_exports_dir` is `repo_root / "python/wpct/reference/sas_exports"`. `repo_root` is `Path(__file__).resolve().parents[3]` of `paths.py`: the checkout that holds the imported `wpct` package.
  * Run from `python/wpct/`, pytest imports that package through `pythonpath = ["."]` in `pyproject.toml`.
  * The directory is therefore `python/wpct/reference/sas_exports/` of the same checkout.
* `sas_exports` loads that directory once per session with `sas_reference.load_sas_exports`. That function opens `<dir>/<file>` for each name of `schemas.SAS_EXPORT_FILES`, exactly as named, and searches no other folder or subfolder.
  * An absent file loads as `None`, and its case skips with the message of [section 6.3](#63-the-export-test-cases).
  * A present file that does not load is an error.
* `tests/test_report.py::test_env03_reproduce_under_write_root[default]` reads the same directory ([section 6.3](#63-the-export-test-cases)).
  * It calls `reproduce` of [`wpct/__main__.py`](../../wpct/__main__.py) with no export directory, so `reproduce` reads `RepoPaths.sas_exports_dir`, the default of `python -m wpct reproduce`.
  * Its `RepoPaths` comes from `RepoPaths.with_write_root`, which moves only the write root under pytest's `tmp_path` and keeps `repo_root`. The case asserts that this directory equals the `sas_exports_dir` fixture.
* Nothing points the tests at another directory: no pytest option, environment variable or setting. `--sas-exports DIR` belongs to `python -m wpct reproduce` alone, as its only option.

### 8. The 14 NOT COMPARED quantities of WPCT-F.07.02

The committed [equivalence report](../../reports/equivalence_report.md) lists 14 WPCT-F.07.02 quantities as NOT COMPARED. Each one is resolved by one capture file:

| # | Quantity, as the report's Not compared section names it | Resolved by | Report group once the file is present and loads |
|---|---|---|---|
| 1 | css_anadata: record-level set and categorical fields (STUDYID USUBJID SAFFL ANL01FL trtp_short TRTPN PARAM PARAMCD AVISIT AVISITN ATPT ATPTN) | `WPCT-F.07.02_css_anadata.csv` | `Export WPCT-F.07.02_css_anadata.csv` |
| 2 | css_anadata: record-level numeric values (BASE CHG) | `WPCT-F.07.02_css_anadata.csv` | `Export WPCT-F.07.02_css_anadata.csv` |
| 3 | css_anadata: per-stratum record counts (PARAMCD × ATPTN × AVISITN × TRTPN) | `WPCT-F.07.02_css_anadata.csv` | `Export WPCT-F.07.02_css_anadata.csv` |
| 4 | css_stats: PROC SUMMARY statistic n | `WPCT-F.07.02_css_stats.csv` | `Export WPCT-F.07.02_css_stats.csv` |
| 5 | css_stats: PROC SUMMARY statistic mean | `WPCT-F.07.02_css_stats.csv` | `Export WPCT-F.07.02_css_stats.csv` |
| 6 | css_stats: PROC SUMMARY statistic std | `WPCT-F.07.02_css_stats.csv` | `Export WPCT-F.07.02_css_stats.csv` |
| 7 | css_stats: PROC SUMMARY statistic median | `WPCT-F.07.02_css_stats.csv` | `Export WPCT-F.07.02_css_stats.csv` |
| 8 | css_stats: PROC SUMMARY statistic datamin | `WPCT-F.07.02_css_stats.csv` | `Export WPCT-F.07.02_css_stats.csv` |
| 9 | css_stats: PROC SUMMARY statistic datamax | `WPCT-F.07.02_css_stats.csv` | `Export WPCT-F.07.02_css_stats.csv` |
| 10 | css_stats: PROC SUMMARY statistic q1 | `WPCT-F.07.02_css_stats.csv` | `Export WPCT-F.07.02_css_stats.csv` |
| 11 | css_stats: PROC SUMMARY statistic q3 | `WPCT-F.07.02_css_stats.csv` | `Export WPCT-F.07.02_css_stats.csv` |
| 12 | css_stats: merged pval at full precision | `WPCT-F.07.02_css_stats.csv` | `Export WPCT-F.07.02_css_stats.csv` |
| 13 | css_stats: statistics rows and categorical fields (AVISIT trtp_short) | `WPCT-F.07.02_css_stats.csv` | `Export WPCT-F.07.02_css_stats.csv` |
| 14 | parameter_estimates: full-precision GLM values (ESTIMATE STDERR TVALUE PROBT) | `WPCT-F.07.02_parameter_estimates.csv` | `Export WPCT-F.07.02_parameter_estimates.csv` |

* **When a file is present and loads.** `python -m wpct reproduce` removes the file's rows from Not compared. It compares their quantities in the report group `Export <file>`, where every row is PASS or FAIL. One exception: when no record key of `WPCT-F.07.02_css_anadata.csv` matches a Python record, every field its group compares is NOT COMPARED, with the reason `no matched records`, and its test case then fails.
* **When all three files are supplied and load:**
  * the 14 missing-export rows of the table above leave the Not compared section;
  * the WPCT-F.07.02 NOT COMPARED count reaches 0 only when every quantity can be compared. The `no matched records` rows of that exception remain NOT COMPARED, and the Not compared section lists them under their `Export` group;
  * the 17 NOT COMPARED rows of WPCT-F.07.07 remain, because no WPCT-F.07.07 file is captured;
  * the WPCT-F.07.02 log-checkpoint and listing groups stay as they are.
* **Outcome.** This runbook predicts no outcome. Which rows become PASS and which become FAIL is for the comparison to show.

### 9. Likely failure points

The numbers match the launcher header, and the launcher cites them in its comments and log messages. For each point, the entry gives the symptom, then the debug action. SAS statements are submitted in the same session after the run. Shell commands run at the repository root, unless they use `$WPCT_WORKDIR` or `$WPCT_CSVDIR`.

1. **ODS table name and columns.** The capture reads the PROC GLM ODS table `ParameterEstimates`. The CSV requires its variables `Parameter Estimate StdErr tValue Probt`. If this SAS/STAT release names one of them differently, the `parameter_estimates` export stops with an ERROR naming the missing variable. `Dependent` and `Biased` are kept in the native copy as ODS extras, left out of the CSV and not checked.
   * *Symptom:* `No ParameterEstimates table was captured.`, or `wpctcap.parameter_estimates has no variable <var>, which WPCT-F.07.02_parameter_estimates.csv requires.`, or an ODS WARNING that the output was not created.
   * *Debug:* `proc contents data=wpctcap.parameter_estimates; run;` lists what was captured. In an interactive session, submit `ods trace on;` before the launcher, and the log then names every table PROC GLM creates.
2. **Macro variable scoping.** The inserted DATA steps run inside `%boxplot_each_param_tp`. They resolve its local `pdx`, `tdx` and `css_pval_ds`, and the global `paramcd_val<n>` and `atptn_val<n>` that `util_labels_from_var` creates.
   * *Symptom:* `Apparent symbolic reference ... not resolved` next to `DATA WORK._WPCT_PE` or `DATA WORK._WPCT_STATS`, or a blank `PARAMCD` or missing `ATPTN` in the captures.
   * *Debug:* in the MPRINT lines of those two steps, `PARAMCD` must read DIABP or SYSBP, and `ATPTN` 815 or 816. Then list the strata, which should show 30 `css_stats` rows and 5 estimate rows for each of DIABP/815 and SYSBP/816:

     ```sas
     proc freq data=wpctcap.css_stats;
       tables PARAMCD*ATPTN / list;
     run;
     proc freq data=wpctcap.parameter_estimates;
       tables PARAMCD*ATPTN / list;
     run;
     ```

3. **Format stripping.** The CSV step removes every format (`FORMAT _ALL_`) and writes each numeric with `PUTN` and `WPCT_NUMFMT`. Character values are written as stored, without trailing blanks, and are enclosed in double quotes, with each double quote in them doubled, when they hold a comma, a double quote or a line break. The read-back check reads the CSV with SAS list input, which removes leading blanks and enclosing quotes, so a character value with leading blanks, a quoted value or one with a line break can draw the WARNING `... CSV values read back as other text than the native value.`, or a row-count WARNING, although the CSV holds it as stored.
   * *Symptom:* rounded values, `<.0001`, or other text in a numeric CSV column. `python -m wpct reproduce` reports such text as an input error (exit code 2), naming the file, column and row.
   * *Debug:* run `head -3 "$WPCT_CSVDIR/WPCT-F.07.02_parameter_estimates.csv"`. With the default `E32.17`, every numeric field is a number in scientific notation or `.`; with `BEST32.` (point 4), ordinary decimal and integer tokens are valid too. Text such as `<.0001` is never valid, and neither is a value rounded against the native one. Compare with the native values:

     ```sas
     proc print data=wpctcap.parameter_estimates;
       format _numeric_ best32.;
     run;
     ```

4. **E32.17.** The SAS 9.4 documentation lists the E format as `Ew.` only, so whether `E32.17` is accepted is unverified. SAS also documents formatted values beyond about 15 significant digits as possibly inaccurate.
   * *Symptom:* the pre-flight `WPCT_NUMFMT E32.17 did not write a number that SAS reads back`. Alternatively, a read-back WARNING `... CSV values read back as another number than the native value, largest absolute difference ...`.
   * *Debug:* after the pre-flight ERROR, set `%let wpct_numfmt = BEST32.;` in the copy and run again. Record any read-back WARNING, with its largest difference, alongside the exports. The comparison limits are in [`tolerances.json`](../../tolerances.json), and the `.sas7bdat` copies stay exact either way.
5. **CRLF line endings.** `WPCT-F.07.02.sas` has CRLF line endings, so on UNIX each record ends with a CR, which the staged-copy step removes.
   * *Symptom:* anchor mismatches on an unchanged file, or CR characters left in the staged copy.
   * *Debug:* `file whitepapers/WPCT/WPCT-F.07.02.sas` reports `with CRLF line terminators`. The next command must print `0`:

     ```sh
     grep -c "$(printf '\r')" "$WPCT_WORKDIR/WPCT-F.07.02_staged.sas"
     ```

6. **Anchor mismatch.** Lines 85, 126, 280 and 308 are checked.
   * *Symptom:* `Line <n> of WPCT-F.07.02.sas does not hold the expected anchor text. It reads: ...`, then `Staged copy rejected`. Both messages appear in the capture log. Nothing runs.
   * *Debug:* `git status --porcelain whitepapers/WPCT/WPCT-F.07.02.sas` must print nothing. The two hashes below, of the unchanged bytes on disk and of the upstream file, must be equal, and the last command shows the four anchor lines. A different revision of the program needs a change to the launcher.

     ```sh
     git hash-object --no-filters -- whitepapers/WPCT/WPCT-F.07.02.sas
     git rev-parse 398a6d33ced9359ffb58c46650a6d488811176b1:whitepapers/WPCT/WPCT-F.07.02.sas
     sed -n '85p;126p;280p;308p' whitepapers/WPCT/WPCT-F.07.02.sas
     ```

7. **SASAUTOS.** `util_resolve_sasautos`, which `assert_macro_exist` uses, parses one flat list of filerefs and double-quoted paths. Line 76 wraps the current SASAUTOS value in another pair of parentheses, with an empty `""` entry. The launcher therefore sets SASAUTOS to the single fileref `WPCTAUTO`. It concatenates the double-quoted `"<repo>/whitepapers/utilities"` first, then every entry of the SASAUTOS option the session started with, in order. A quoted path is carried as given. A fileref is expanded to its directories from `SASHELP.VEXTFL`, or through `PATHNAME` when the view has no row for it. An empty `""` entry is skipped with a NOTE.
   * *Symptom:* `ERROR: (ASSERT_DEPEND) Macro <NAME> is required but not in the AUTOCALL path(s).`, or `Apparent invocation of macro ... not resolved`. A `WARNING: (WPCT CAPTURE) SASAUTOS entry <n> ... is not carried into WPCTAUTO` names an entry that gave no directory.
   * *Debug:* read the log line `SASAUTOS before the launcher: ...`, the `SASAUTOS entry <n> ...` NOTE or WARNING of each entry, and the line `SASAUTOS=... with WPCTAUTO=...`. Then list the fileref, whose first directory must be `<repo>/whitepapers/utilities`:

     ```sas
     proc print data=sashelp.vextfl;
       where fileref = 'WPCTAUTO';
     run;
     ```

8. **Lines 76 and 82 of the original.** Line 76 continues after its asterisk comment with text that SAS reads as an invalid statement. The asterisk comment on line 82 does not stop its macro call from running. The invalid statement absorbs that call's URL FILENAME statement, so no network connection is made, but the call's DATA step fails. The launcher sets NOSYNTAXCHECK for the run and tests the program's halting symbol CONTINUE instead.
   * *Symptom:* ERROR lines at the start of the staged program's log.
   * *Debug:* the ERROR lines from these two lines are expected. Any other ERROR is not, so check the halt messages of point 11.
9. **MISSING= option.** Line 324 sets `options missing=' '` for the rest of the session, and the launcher sets `missing='.'` again before writing the CSVs.
   * *Symptom:* blank numeric fields where `.` was expected.
   * *Debug:* both load as missing (export README, Format), so act only if other text appears. `proc options option=missing; run;` shows the value in effect.
10. **FILE ENCODING=.** `WPCT_ENCODING` is `latin1`, the UNIX name.
    * *Symptom:* an ERROR on the FILE statement that names the encoding.
    * *Debug:* on Windows, set `%let wpct_encoding = wlatin1;` in the copy and run again. `wlatin1` and `latin1` differ only in the bytes 80 to 9F hexadecimal. Record which encoding ran.
11. **Halts through assert_continue.** When the program's dependency checks fail, it sets `CONTINUE=0` and forces syntax-check mode (`OBS=0`). NOSYNTAXCHECK keeps that mode from taking effect in batch. The launcher detects `OBS=0`, or a `CONTINUE` other than 1, and writes no CSV.
    * *Symptom:* `The program halted: CONTINUE=0.` or `The program left SAS in syntax-check mode (OBS=0).`, then `No CSV is written.`
    * *Debug:* the `(ASSERT_DEPEND)` lines before these messages name the cause. It is a SAS release older than 9.4M2 (an ERROR), a missing variable, or a missing macro (point 7). An OS outside AIX, WIN and HP IPF gives only a WARNING. Start a new session before the next run.
12. **Backslash in the PDF path.** Line 339 writes `"&outputs_folder\WPCT-F.07.02_Box_plot_..."`.
    * *Symptom:* on UNIX the PDFs are files named `pdf\WPCT-F.07.02_Box_plot_...pdf` inside `<work>`, not in `<work>/pdf`.
    * *Debug:* nothing to fix, since no comparison uses the PDFs. `ls "$WPCT_WORKDIR"` lists them.
13. **SASUSER template store.** `util_proc_template` compiles the `PhUSEboxplot` template. The launcher puts `WORK.TEMPLAT(UPDATE)` first on the ODS path, so a read-only SASUSER store does not matter and nothing is written to it.
    * *Symptom:* a PROC TEMPLATE ERROR about a template store that cannot be updated.
    * *Debug:* the ODS PATH statement that puts `work.templat(update)` first must appear in the capture log before the staged program runs:

      ```sh
      grep -n -i 'work.templat' "$WPCT_WORKDIR/WPCT-F.07.02_capture.log"
      ```
14. **Directory creation.** DCREATE creates one level only, so the parents of `wpct_workdir` and `wpct_csvdir` must exist.
    * *Symptom:* `Cannot create the directory <dir>. Its parent must exist and be writable.`
    * *Debug:* create the missing parent directory and run again. Step 2 creates the work directory itself with `mkdir -p "$WPCT_WORKDIR"`.
15. **Log location.** Settings and guard messages go to the session log. From the redirect on, the log goes to `<work>/WPCT-F.07.02_capture.log`, and the final status line goes back to the session log. PROC PRINTTO does not move ODS output, so right after the redirect the launcher lists every open ODS destination in the capture log, clears every earlier ODS OUTPUT request, persistent ones included, with `ods output clear`, closes every destination with `ods _all_ close`, and opens only LISTING, whose print file is `<work>/WPCT-F.07.02_capture.lst` and whose graphics path is `<work>`. The program's own `ods listing;` at line 388 reopens LISTING without GPATH=, but no graph goes to LISTING: PROC GLM shows only ParameterEstimates (line 273), and PROC SGRENDER runs while LISTING is closed (line 338). The closed destinations stay closed after the run. In an interactive session the Results window therefore stays empty: read the capture log and listing instead.
    * *Symptom:* a SAS log or listing, or HTML, RTF or image files, in the checkout. `git status --porcelain` lists them.
    * *Debug:* move a log or listing into the work directory, and in batch start SAS there, as in step 4. For any other file, the command below must show one `ODS destination ... was open` line for each destination the session had open, then `Every ODS destination listed above is closed`, before the staged program runs. Without those lines the launcher stopped before the redirect and the program did not run, so the files come from the session. With them, a file the run still writes into the checkout means the launcher needs a change: record the file name and the log lines around its creation.

      ```sh
      grep -n '^NOTE: (WPCT CAPTURE).*ODS destination' "$WPCT_WORKDIR/WPCT-F.07.02_capture.log"
      ```
16. **PROC APPEND runs without FORCE.** If the second stratum has a variable of another length, the append stops with an ERROR instead of truncating values. `WPCT_APPEND` compares the row counts around each append, so a rejected or partial append fails the capture.
    * *Symptom:* a PROC APPEND ERROR for `wpctcap.parameter_estimates` or `wpctcap.css_stats`, then `Appending work._wpct_pe to wpctcap.parameter_estimates failed: SYSERR=<rc>, <n> rows to add, <n> rows before the append and <n> after it.` (or the same for `work._wpct_stats` and `wpctcap.css_stats`). A capture DATA step that fails gives `Building work._wpct_pe for wpctcap.parameter_estimates failed (SYSERR=<rc>), so this stratum is not captured.` instead. Either way the run ends with `A capture step of the staged copy failed.` and `No CSV is written.`
    * *Debug:* `proc contents data=wpctcap.css_stats; run;` shows the attributes the first stratum set. The fix is a change to the launcher.
17. **Destination guard.** The settings are compared in one canonical text per OS: `\` becomes `/`, and every run of separators one `/`, except the leading pair of a Windows UNC path. On Windows the comparison ignores case. `wpct_workdir` and `wpct_csvdir` must be neither the checkout, nor inside it, nor a parent of it, so no path below them is in the checkout. A physical check then compares directory listings. It only reads, so nothing is written, in the destinations or in the checkout, before its verdict. One physical directory has one set of member names at a given moment, whatever path lists it. The check lists each destination directory, or the nearest existing directory above it, then every directory reachable from the checkout root. A checkout directory with the same member names may be that destination, reached through a symbolic link, a junction, a mount or another spelling, so the destination is refused; a destination that only happens to hold the member names of a checkout directory is refused as well. A checkout entry that can be neither listed as a directory nor opened as a file, such as a directory the session may enter but not list, stops the run, because a destination could lie unseen below it. An empty destination has the listing of every empty checkout directory, and a checkout usually has some, such as `.git/refs/tags`, so it cannot be told apart from them and is refused. The exception is an empty `capture`, `pdf` or default `csv` folder that an earlier run left in the work directory: the launcher creates those folders itself, so such a folder is checked as one still to be created in the work directory, removed once the check has passed, and created again. The work directory holds the launcher copy ([run step 2](#4-run-steps)), so it is not empty. Every entry at an output name in `<work>` and `<work>/pdf` is removed before the log redirect, and every entry at a contract CSV name in `<csv>` before the program runs, so no write goes through a link left there. Limits: a link created while the launcher runs is not seen, nor a destination whose members change during the check. An entry that a checkout listing names but the session cannot reach, a link to nothing or a member of a directory the session can list but not enter, is skipped, since no path through the checkout leads into it.
    * *Symptom:* one of these ERROR lines, and the launcher stops before the staged program runs. The settings, physical-check and output-name lines are in the session log, before the log redirect; the CSV lines are in the capture log:
      * `Setting <name> is blank.`;
      * `Setting <name> holds a quotation mark or one of & % ; , ( ) |, which the macro calls of the program cannot carry: ...`;
      * `Setting <name> is not an absolute path. On UNIX a path starts with /: ...`, or `... On Windows a path starts with a drive letter, as in C:/work, or is a UNC path //server/share: ...`;
      * `Setting <name> holds a . or .. segment: ...`;
      * `Setting <name> holds a colon after the drive, or a folder name that ends in a dot or a blank, which Windows reads as another path: ...`;
      * `Setting WPCT_ENCODING is not an encoding name: ...` or `Setting WPCT_NUMFMT is not a numeric format such as E32.17 or BEST32.: ...`;
      * `WPCT_WORKDIR must lie outside the repository <repo>`, or `WPCT_WORKDIR must not be a parent directory of the repository <repo>`, and the same for `WPCT_CSVDIR`;
      * `Not found: <repo>/whitepapers/WPCT/WPCT-F.07.02.sas`, `Not found: <repo>/data/adam/cdisc/advs.xpt` or `Not found: <repo>/whitepapers/utilities`, which the launcher checks only when no `Setting` line above appears, and, when `<repo>/whitepapers/utilities` exists, `Not found or not readable: <path>` for each of the 15 macro files it cannot read ([section 3](#3-values-to-record));
      * `<setting> <dir> is the same physical directory as <dir> in the repository, through a link or another spelling.`, or `<setting> <dir> would be created in <dir>, which is the same physical directory as <dir> in the repository, ...`;
      * `<setting> <dir> is an empty directory, as is <dir> in the repository, so the launcher cannot tell them apart. Put a file into <dir>, or choose another directory, and run again.`;
      * `<setting> <dir> cannot be placed: neither it nor any directory above it exists.` or `Cannot list <dir> to establish its physical location.`;
      * `Cannot list the repository directory <dir>, so the launcher cannot establish that no destination lies in it.`, `Cannot search the repository entry <path>: it can be neither listed as a directory nor opened as a file, so the launcher cannot establish that no destination lies below it.`, `The repository holds more than 100000 directories, more than the search covers.`, `A repository path is too long for the search: <path>` or `The search cannot queue the repository directory <path>`;
      * `Cannot remove the empty directory <dir>. Remove it by hand.`, `Cannot open the directory <dir> to remove the outputs of an earlier run.`, `Cannot list <path> for removal.` or `Cannot remove <path>, which stands at an output name. Remove it by hand.`;
      * in `<work>/WPCT-F.07.02_capture.log`: `Cannot remove <csv>/<file>, left by an earlier run.`, `Cannot remove <csv>/<file>, which stands at the name of a contract CSV. Remove it by hand.`, `Cannot open <csv> to check for an earlier <file>.` or `Cannot assign a fileref to <csv>/<file> to check for an earlier <file>.`
    * *Debug:* for a `Setting <name> is blank.` line, fill in the setting in the USER SETTINGS block of the copy ([run step 3](#4-run-steps)). Where a `Setting` line refuses a path, write it as an absolute path without the characters, `.` or `..` segments and Windows forms that step 3 excludes. For a `Setting WPCT_ENCODING` line, set `wpct_encoding` to an encoding name such as `latin1` or `wlatin1` (point 10), and for a `Setting WPCT_NUMFMT` line, set `wpct_numfmt` to a numeric format such as `E32.17` or `BEST32.` (point 4). For a `Not found` or `Not found or not readable` line, correct `wpct_repo` so it names the checkout root, the folder that holds `whitepapers/`, `data/` and `python/`, or restore the missing file or folder in the checkout (`git status --porcelain` lists each deleted file), or give the session read access to the macro file it cannot read, and run again. For the other lines, choose directories outside the checkout, and spell `wpct_repo` as the checkout is spelled. To find the link on a path, run `ls -ld` on each directory of the path on UNIX, which shows a link as `name -> target`, or `dir /AL` in each parent directory on Windows, which lists links and junctions. Remove the link, or choose another directory. For an empty destination, put a file into it, or choose another directory. For a checkout entry the launcher cannot list or open, `ls -ld` on it shows its type and permissions: give the session read access to it and run again. If it is a readable ordinary file or directory, the launcher needs a change: record the entry and the log lines around the ERROR. Remove by hand any file or empty directory the launcher names as one it cannot remove.

Any change to the launcher is a repository change. Commit it, run the contract check of [section 6.1](#61-contract-check-of-the-launcher), and record the new commit.

### 10. Fix log

This section lists every log-driven fix to the launcher or to `oda_driver.py`. In the prescribed fix loop of the capture runs (control, baseline and final), after a failed attempt its logs are read, the smallest fix is committed, the contract check of [section 6.1](#61-contract-check-of-the-launcher) is run, and the next attempt runs under a new attempt identifier. The two fixes below did not come from that loop: diagnostic runs found them.

The attempts `adhoc-base-01`, `adhoc-base-02`, `adhoc-base-03` and `adhoc-capture-01` are diagnostic scratch runs, not attempts of the prescribed capture sequence. They ran on SAS OnDemand (SAS 9.4M9 for Linux, `SYSVLONG=9.04.01M9P060525`) through a scratch saspy runner, before `oda_driver.py` existed and before any control had run or been accepted: the first three ran baseline-style launchers, and `adhoc-capture-01` ran the instrumented launcher. They therefore do not follow the prescribed order of an accepted control, then an accepted baseline, then the instrumentation commit with section 11 and a passing contract check, then the final capture. No driver bound them, none of them is an accepted control, baseline or capture, and they have no `capture_result.json`. Their redacted downloads are kept under `<WORK_ROOT>/<attempt>/download/`, and each log line is quoted from the `WPCT-F.07.02_capture.log` there.

| Attempt | Log line | Cause | Edit | Commit |
|---|---|---|---|---|
| `adhoc-base-01` | `WARNING: No logical assign for filename ".`, then `WARNING: Source level autocall is not found or cannot be opened. Autocall has been suspended and OPTION NOMAUTOSOURCE has been set.` | Line 76 sets `SASAUTOS=(WPCTAUTO "")`, and on SAS 9.4M9 for Linux the empty `""` entry suspends autocall at the next lookup, so no repository macro resolved and the program halted. | `WPCT-F.07.02_capture.sas`: 26 lines after line 1483 compile the 15 pre-flighted macros, unmodified, from `<repo>/whitepapers/utilities` right before the staged copy runs, so the program never needs autocall. Hunk `adhoc-base-01` below. | Tested fix `4a910d37122748029ab753cf15dd6382f5437374` (historical, not in this branch's history; launcher blob `31833fc29a7b00464ebf6c095d2c249cdc680587`), tested by the rerun `adhoc-base-02`; landed in `5144686dbdad75db673b068985ef7a3bd6a5b470`. |
| `adhoc-base-02` | `4184      +/*** Access PhUSE CS test data, XPT containers` | The macro compile of the `adhoc-base-01` fix inherited SOURCE2 from the enclosing `%include`, so the capture log echoed the 15 macro sources ahead of the staged copy, and the program region, which starts at the first echoed included line, held none of the program's records. | `WPCT-F.07.02_capture.sas`: each macro `%include` takes `/ nosource2`, and the comment above it says why. Hunks `adhoc-base-02` below. | Tested fix `aea1b9a9b3eecc6718c963a3b6a33ff68bce59c5` (historical, not in this branch's history; launcher blob `11c51ef39897c139fcfbafb96b47b58b3711f005`), tested by the rerun `adhoc-base-03`; landed in `5144686dbdad75db673b068985ef7a3bd6a5b470`. |

Both tested fix commits are historical: `git merge-base --is-ancestor <commit> HEAD` exits 1 for each, and a clone without their objects cannot show them. Both fixes reached this branch in the one landing commit `5144686dbdad75db673b068985ef7a3bd6a5b470`, together with the instrumentation of [section 11](#11-instrumentation-exception-step-2), so no revision in this branch's history carried a launcher with only the fixes, blob `11c51ef39897c139fcfbafb96b47b58b3711f005`, until `aee357f5b0a90dd6e266b7a975a4b15499baa263` set it after the runs ([section 10.1](#101-order-of-the-runs-and-what-it-establishes)). The hunks below need neither historical commit: applied in order with `git apply --unidiff-zero` to the build-base launcher, blob `3dbaa19ccdcbf5280c4dc49e17e67ea3695f490a`, they give files whose `git hash-object --no-filters` prints `31833fc29a7b00464ebf6c095d2c249cdc680587`, then `11c51ef39897c139fcfbafb96b47b58b3711f005`.

`adhoc-base-01`, against the build-base launcher of commit `c7762ba06ff0f70c84510ad8b17854f3151b3af9`:

```diff
@@ -1483,0 +1484,26 @@ options mprint;
+    /* Line 76 of the original sets SASAUTOS=(WPCTAUTO ""). On SAS OnDemand (SAS 9.4M9 for Linux)
+       the next autocall lookup after it logs "No logical assign for filename" for the empty ""
+       entry and suspends autocall (NOMAUTOSOURCE), so no repository macro resolves and the
+       program halts. The 15 repository macros the pre-flight checked are therefore compiled
+       now, unmodified, from whitepapers/utilities, as autocall would compile them at their first
+       call, and the program never needs autocall. WPCTAUTO stays the SASAUTOS path that
+       assert_macro_exist searches (failure point 7). */
+    %if &wpct_staged = 1 %then %do;
+      %local wpct_i wpct_mac;
+      %let wpct_t = util_access_test_data util_delete_dsets assert_depend assert_continue
+                    assert_dset_exist assert_var_exist assert_macro_exist util_resolve_sasautos
+                    util_labels_from_var util_count_unique_values util_get_var_min_max
+                    util_value_format util_boxplot_block_ranges util_proc_template util_axis_order;
+      %do wpct_i = 1 %to %sysfunc(countw(&wpct_t, %str( )));
+        %let wpct_mac = %scan(&wpct_t, &wpct_i, %str( ));
+        %include "&wpct_repo/whitepapers/utilities/&wpct_mac..sas";
+        %if not %sysmacexist(&wpct_mac) %then %do;
+          %put ERROR: (WPCT CAPTURE) Compiling the repository macro &wpct_mac from &wpct_repo/whitepapers/utilities failed, so the staged copy does not run.;
+          %let wpct_staged = 0;
+        %end;
+      %end;
+      %if &wpct_staged = 1 %then
+        %put NOTE: (WPCT CAPTURE) Compiled the 15 repository macros from &wpct_repo/whitepapers/utilities before the staged copy runs (failure point 7).;
+    %end;
+
+
```

`adhoc-base-02`, against the launcher with the `adhoc-base-01` fix:

```diff
@@ -1490 +1490,2 @@ options mprint;
-       assert_macro_exist searches (failure point 7). */
+       assert_macro_exist searches (failure point 7). NOSOURCE2 keeps their source out of the
+       capture log, whose program region starts at the first echoed included line. */
@@ -1499 +1500 @@ options mprint;
-        %include "&wpct_repo/whitepapers/utilities/&wpct_mac..sas";
+        %include "&wpct_repo/whitepapers/utilities/&wpct_mac..sas" / nosource2;
```

#### 10.1 Order of the runs and what it establishes

The runs, in the order they ran:

1. `adhoc-base-01` ran the build-base launcher of `c7762ba06ff0f70c84510ad8b17854f3151b3af9` and logged the autocall suspension of the first row; its capture log holds 27 ERROR lines.
2. `adhoc-base-02` ran the launcher of `4a910d37122748029ab753cf15dd6382f5437374` and logged the macro source echo of the second row; 5 ERROR lines.
3. `adhoc-base-03` ran the launcher of `aea1b9a9b3eecc6718c963a3b6a33ff68bce59c5`; 5 ERROR lines.
4. `adhoc-capture-01` ran the launcher of `ca546affde468d51350c97d8650d07e334f151b4`, which adds the instrumentation of [section 11](#11-instrumentation-exception-step-2); 5 ERROR lines.
5. The formal attempts through `oda_driver.py`, below.

In runs 2 to 4, the 5 ERROR lines come from lines 76 and 82 of the original program.

What these runs establish:

* Which launcher each run ran: its uploaded settings copy, `<WORK_ROOT>/<attempt>/download/launcher_uploaded.redacted.sas`, differs from the launcher blob of the revision named above only in the `wpct_repo`, `wpct_workdir` and `wpct_numfmt` setting lines.
* Each rerun ran under a new attempt identifier.
* The hunks of each fix and of the instrumentation: the two blocks above and the block of section 11 equal the launcher diffs between the revisions these runs ran.
* The contract check, retrospectively only: `python -m pytest reference/sas_capture/test_sas_capture_contract.py` passes at `4a910d37122748029ab753cf15dd6382f5437374`, `aea1b9a9b3eecc6718c963a3b6a33ff68bce59c5`, `ca546affde468d51350c97d8650d07e334f151b4` and `5144686dbdad75db673b068985ef7a3bd6a5b470`. It was run after the fact, so it does not show that the check ran before the reruns.

What they cannot establish:

* That each fix was committed, and the contract check of [section 6.1](#61-contract-check-of-the-launcher) passed, before the rerun that tested it. The scratch runner recorded neither the revision it ran nor a contract-check result, and the listing page headers carry only the session start, to the minute and with no time zone.
* Any accepted control or baseline. No control had run when these runs ran, and no driver checked or bound any of them.
* That the instrumentation commit followed an accepted baseline. The landing commit `5144686dbdad75db673b068985ef7a3bd6a5b470` brought the instrumentation to this branch before any baseline was accepted, and none has been accepted since.

The formal attempts through `oda_driver.py`, as `python/wpct/reports/equivalence_report.md` records them from the run record:

* `probe-01` succeeded.
* `control-01` was rejected (exit 1, `SYSCC=3000`, 5 ERROR lines). The ERROR lines come from lines 76 and 82 of the original program, which cannot be removed without editing the protected original, so the failure is uncorrectable.
* `baseline-01` was refused at its control binding (exit 2), because `control-01` is not accepted.
* No final capture ran, and nothing was promoted. The qualification is BLOCKED after capture work.

After these attempts, and with no SAS run, two commits gave this branch the fixes-only launcher that the block of [section 11](#11-instrumentation-exception-step-2) starts from:

* `aee357f5b0a90dd6e266b7a975a4b15499baa263` sets the launcher to blob `11c51ef39897c139fcfbafb96b47b58b3711f005`, the build-base launcher with the fixes of [section 10](#10-fix-log) and without the instrumentation; its launcher diff from `c7762ba06ff0f70c84510ad8b17854f3151b3af9` holds only those fixes. It is the reachable fixes-only revision of this branch: the revision whose launcher a future baseline attempt runs, once a control is accepted.
* The commit after it restores the instrumented launcher, blob `1ebfe676403d4322bf62abef5f446c9cbd448806`, and adds this list. Its launcher diff from `aee357f5b0a90dd6e266b7a975a4b15499baa263` is the block of section 11, hunk for hunk and byte for byte. So for a capture at that commit, or at a later one with the same launcher, the baseline binding finds `aee357f5b0a90dd6e266b7a975a4b15499baa263` as the baseline revision, and it binds the capture only to a baseline attempt that ran there and was accepted.
* The contract check of [section 6.1](#61-contract-check-of-the-launcher), `python -m pytest reference/sas_capture/test_sas_capture_contract.py` from `python/wpct/`, ran on the tree of each of the two commits before it was committed, and passed both times (1 passed at `aee357f5b0a90dd6e266b7a975a4b15499baa263`, 1 passed at the commit after it).
* Neither commit is a run, and neither changes what the runs above establish: no attempt has run the launcher of `aee357f5b0a90dd6e266b7a975a4b15499baa263`, no control is accepted, the block of section 11 stays unbound, and the qualification stays BLOCKED after capture work.

Any future permitted capture must follow the prescribed order through `oda_driver.py`. Of that order, the driver checks only the bindings, as automatic gates before any upload:

* an instrumented run whose `--control-attempt-id` names no accepted control exits 2;
* a final capture exits 2 unless `--baseline-attempt-id` names an accepted baseline attempt: role `baseline`, its acceptance re-verified from its `capture_result.json` and logs, its recorded `git_sha_tested` an ancestor of `HEAD`, and its launcher diff to `HEAD` equal to the block of [section 11](#11-instrumentation-exception-step-2);
* an attempt without `capture_result.json`, such as the diagnostic runs above, cannot be bound at all.

The rest of the order is the operator's, and the driver does not verify it: commit the instrumentation, with section 11 regenerated, only after a baseline is accepted, and pass the contract check of [section 6.1](#61-contract-check-of-the-launcher) before the final capture; after each failed attempt, commit the fix and pass the contract check before the rerun under a new attempt identifier. The driver refuses a reused attempt identifier. Before its first upload it also refuses a run when a file it binds is untracked or differs from its `HEAD` blob: the original program, its 15 macros, `advs.xpt`, the shipped 2016 log and listing (`whitepapers/WPCT/outputs_sas/WPCT-F.07.02.log` and `.lst`), the launcher, `oda_driver.py`, `requirements-sas.txt`, this RUNBOOK, `requirements.txt` and the `wpct` modules it loaded. Of these it copies into the attempt's `source/` folder only the program, its 15 macros, `advs.xpt` and the shipped log and listing, with the launcher for an instrumented run; `oda_driver.py`, `requirements-sas.txt`, this RUNBOOK, `requirements.txt` and the `wpct` modules are bound to `HEAD` but not copied. Before its session opens, the worker reads each copy it uploads or copies once, with an instrumented run's shipped log and listing, and holds it to its blob at the attempt's `git_sha_tested`; the 17 repository uploads and the transfer files saspy sends, the control or settings copy and an instrumented run's pinned row counts are made from exactly those bytes, never from `source/` read again. The parent's checks use the bytes they verified as well: its diffs start from the bytes it copied, and the pinned row counts, the control's acceptance and the bridge parse the attempt's copies of the shipped log and listing as read once for that check and re-verified against their blobs, never the checkout's log or listing or a copy read again. Staging reads the checkout's log and listing once, refuses unless both equal their blobs at the final capture's `git_sha_tested` before the stage is built, and gives admission exactly those bytes to parse; the operator's `python -m wpct qualify` after promotion reads the checkout's log and listing, as `wpct/qualify.py` always does. The driver records no contract-check result and cannot tell whether a commit came before or after a baseline's acceptance.

### 11. Instrumentation exception (step 2)

No SAS log required the launcher edits below: step 2 of the WPCT-F.07.02 qualification mandates same-run intermediate captures, and only the staged copy can make them. Every inserted statement only observes, writing only `work._wpct_*` or `wpctcap.*` names, which the original program never uses. Three separate checks in [`wpct/qualify.py`](../../wpct/qualify.py) hold a capture to that at acceptance. Control agreement compares the capture's filtered program-log records (`control_agreement`) and its listing with page headers removed (`listing_agreement`) with the accepted control's. Baseline agreement (`baseline_agreement`) compares the capture's `css_stats`, `parameter_estimates` and `css_anadata` HEX16 files with the bound baseline's: equal key sets in both directions, then every cell's bits; it compares no log or listing. The staged-diff check (`check_staged_diff`), the third observation-only check, compares the staged copy's diff from the original program, trailing carriage returns removed, with an exact allowlist of lines, then checks each inserted statement. Lines 85 and 126 must each be replaced by one line in the form the launcher writes, both naming one attempt folder. Every insertion must follow an anchor the copy's kind permits and hold exactly the lines `_PERMITTED_INSERTS` in `wpct/qualify.py` fixes for that anchor, in order and compared without leading and trailing blanks: a control copy inserts nothing; a baseline copy inserts the ParameterEstimates append (c) after line 280 and the `css_stats` append (d) after line 308; an instrumented copy inserts (e) after line 262, (f) after line 274, and (c) and (d) with the extensions listed below after lines 280 and 308. A missing insertion, any other hunk, and any omitted, changed or additional line is a problem. Every inserted statement must also be one of the statements that only observe (`_statement_problems`): a `DATA` statement, the `OUTPUT OUT=` of PROC SUMMARY, an `ODS OUTPUT` statement or a `%wpct_append(base=, data=, rc=&syserr)` call, each naming only `work._wpct_*` and `wpctcap.*` data sets, or a `LENGTH`, `SET` or `RUN` statement or an assignment of a stratum or `WPCT` column from a quoted literal, a macro reference or `_N_`; any other statement, including a step, a setting, another macro call or a function call, is refused. This check holds the staged copy to the original program, not the launcher to a revision. A separate revision-diff binding binds the launcher: its instrumentation diff from the baseline revision must equal the block below hunk for hunk and, byte for byte, the diff git computes from that revision, an ancestor of the capture revision, to the capture revision. The baseline binding of `oda_driver.py` applies it before the first upload and, whenever a baseline is bound, the admission of `wpct/qualify.py` applies it again. None of these checks has run on an accepted capture in this branch.

The header comment of `WPCT-F.07.02_capture.sas` and its list of likely failure points are not edited, because every launcher hunk from `c7762ba06ff0f70c84510ad8b17854f3151b3af9` must be a fix of [section 10](#10-fix-log), carrying its log line, or an edit of this section, and a comment edit is neither. Where that comment differs from the launcher, this RUNBOOK holds:

* The launcher has run. Its header says nobody has run it, but the diagnostic runs `adhoc-base-01` to `adhoc-capture-01` of [section 10.1](#101-order-of-the-runs-and-what-it-establishes) ran it in licensed SAS OnDemand sessions. Running it is not acceptance: a run is capture evidence only when `wpct/qualify.py` accepts its capture, and no run of this branch is accepted.
* The staged-copy writer checks six anchors, lines 85, 126, 262, 274, 280 and 308, each by line number and text, and a mismatch rejects the staged copy. The header's list of four anchored edits and its failure point 6, which names lines 85, 126, 280 and 308, predate the anchors of lines 262 and 274. Edits (a) and (b) are as the header describes them; (c) and (d) are extended, and (e) and (f) added, as the table below records.
* The 15 repository macros are compiled before the staged copy runs, each by an `%include` of its file in `whitepapers/utilities` with `NOSOURCE2`, as the comment above that loop in the launcher says; the header's sentence that they run from `whitepapers/utilities` through `SASAUTOS` predates that loop. `SASAUTOS`, set to the fileref `WPCTAUTO`, stays the path that `assert_macro_exist` searches (failure point 7); the program does not need autocall to load the macros.

| Attempt | Log line | Cause | Edit | Commit |
|---|---|---|---|---|
| — | `step 2 requirement` | Inserts (e) and (f) need anchors at lines 262 and 274, checked by line number and text like the other four. The anchor check covers only the six lines 85, 126, 262, 274, 280 and 308 and their texts: a missing or mismatched anchor logs an ERROR and rejects the staged copy, which is deleted and never included, so the program does not run. A change elsewhere in the program passes the anchor check; binding the whole program is not its job, and `oda_driver.py` refuses to upload a program whose bytes differ from its `HEAD` blob. | `WPCT-F.07.02_capture.sas`, staged-copy writer: `if _n_ in (85, 126, 262, 274, 280, 308)`, the expected texts of lines 262 and 274, `_wpct_found = 6`, the NOTE `with 6 anchors matched.` and the ERROR `of 6 anchors read`. Writes nothing; it guards every insert below. Hunks `@@ -1414 +1414 @@`, `@@ -1417,0 +1418,2 @@`, `@@ -1459 +1529 @@`, `@@ -1461 +1531 @@` and `@@ -1463 +1533 @@`. | Tested instrumentation `ca546affde468d51350c97d8650d07e334f151b4` (historical, not in this branch's history; its launcher blob `1ebfe676403d4322bf62abef5f446c9cbd448806` is the landing commit's), run by `adhoc-capture-01`; landed in `5144686dbdad75db673b068985ef7a3bd6a5b470`. |
| — | `step 2 requirement` | The `summary_sums` reference table needs SUM, CSS, USS and `_FREQ_` for each BY group, which `css_stats` does not hold. | Insert (e) after line 262 (`n=n mean=mean std=std median=median min=datamin max=datamax q1=q1 q3=q3;`): `output out=work._wpct_sums sum=sum css=css uss=uss;`, a second OUTPUT statement of the same PROC SUMMARY step. Writes `work._wpct_sums`, which keeps `_TYPE_` and `_FREQ_`. Hunk `@@ -1436 +1438,12 @@`. | Tested instrumentation `ca546affde468d51350c97d8650d07e334f151b4` (historical, not in this branch's history; its launcher blob `1ebfe676403d4322bf62abef5f446c9cbd448806` is the landing commit's), run by `adhoc-capture-01`; landed in `5144686dbdad75db673b068985ef7a3bd6a5b470`. |
| — | `step 2 requirement` | The `glm_overallanova`, `glm_fitstatistics`, `glm_modelanova`, `glm_classlevels` and `glm_nobs` reference tables need PROC GLM tables that line 273 keeps out of the listing. | Insert (f) after line 274 (`ods output parameterestimates = &css_pval_ds;`): `ods output overallanova=work._wpct_oa fitstatistics=work._wpct_fs modelanova=work._wpct_ma classlevels=work._wpct_cl nobs=work._wpct_nobs;`. Writes `work._wpct_oa`, `work._wpct_fs`, `work._wpct_ma`, `work._wpct_cl` and `work._wpct_nobs`. Hunk `@@ -1436 +1438,12 @@`. | Tested instrumentation `ca546affde468d51350c97d8650d07e334f151b4` (historical, not in this branch's history; its launcher blob `1ebfe676403d4322bf62abef5f446c9cbd448806` is the landing commit's), run by `adhoc-capture-01`; landed in `5144686dbdad75db673b068985ef7a3bd6a5b470`. |
| — | `step 2 requirement` | The five GLM tables of insert (f) and the per-stratum GLM input, the `glm_input_<PARAMCD>_<ATPTN>` reference table kept outside the checkout, must reach the capture library before the next stratum overwrites them. | Extension of (c) after line 280: each of the five tables gains `PARAMCD` and `ATPTN` and is appended with `%wpct_append` to `wpctcap.glm_overallanova`, `wpctcap.glm_fitstatistics`, `wpctcap.glm_modelanova`, `wpctcap.glm_classlevels` and `wpctcap.glm_nobs`; `glm_nobs` also gains the resolved WHERE, CLASS and MODEL texts as `WPCT_WHERE`, `WPCT_CLASS` and `WPCT_MODEL` (`$200`). Then `css_nexttimept` is saved as `wpctcap.glm_input_<PARAMCD>_<ATPTN>` with `_WPCT_SEQ = _n_`. Hunk `@@ -1444,0 +1458,49 @@`. | Tested instrumentation `ca546affde468d51350c97d8650d07e334f151b4` (historical, not in this branch's history; its launcher blob `1ebfe676403d4322bf62abef5f446c9cbd448806` is the landing commit's), run by `adhoc-capture-01`; landed in `5144686dbdad75db673b068985ef7a3bd6a5b470`. |
| — | `step 2 requirement` | The `summary_sums` reference table must hold both strata, so `work._wpct_sums` must reach the capture library before the next stratum overwrites it. | Extension of (d) after line 308: `work._wpct_sums` gains `PARAMCD` and `ATPTN` and is appended with `%wpct_append` to `wpctcap.summary_sums`. Hunk `@@ -1454,0 +1517,8 @@`. | Tested instrumentation `ca546affde468d51350c97d8650d07e334f151b4` (historical, not in this branch's history; its launcher blob `1ebfe676403d4322bf62abef5f446c9cbd448806` is the landing commit's), run by `adhoc-capture-01`; landed in `5144686dbdad75db673b068985ef7a3bd6a5b470`. |

The reference tables are those of `REFERENCE_TABLES` in [`wpct/qualify.py`](../../wpct/qualify.py). `oda_driver.py` and `wpct/qualify.py` compare a launcher instrumentation diff with the block below, so it stays the only `diff` block in this section and is never reflowed.

**The block below is unbound.** A bound block equals the launcher diff from the accepted baseline revision to the capture revision. No baseline attempt was accepted ([section 10.1](#101-order-of-the-runs-and-what-it-establishes)), so the block is bound to none: it is a historical comparison that no run can bind, recorded on a qualification that is BLOCKED after capture work.

`aea1b9a9b3eecc6718c963a3b6a33ff68bce59c5` is not a baseline revision. It is the historical revision whose launcher the diagnostic run `adhoc-base-03` ran: blob `11c51ef39897c139fcfbafb96b47b58b3711f005`, the build-base launcher with the fixes of section 10. It was never accepted as a baseline, and it is not an ancestor of this branch, so the baseline binding of `oda_driver.py` refuses it before comparing any hunk. Nor does the landing commit `5144686dbdad75db673b068985ef7a3bd6a5b470` hold this section, which a later commit added, so the admission check of `wpct/qualify.py`, which reads section 11 from the RUNBOOK at the capture revision, could not find the block there either. `5144686dbdad75db673b068985ef7a3bd6a5b470` landed the fixes and the instrumentation together, so no revision of this branch carried the fixes-only launcher, blob `11c51ef39897c139fcfbafb96b47b58b3711f005`, until `aee357f5b0a90dd6e266b7a975a4b15499baa263` set it after the runs ([section 10.1](#101-order-of-the-runs-and-what-it-establishes)). Applying the section 10 hunks in order to the launcher of `c7762ba06ff0f70c84510ad8b17854f3151b3af9` gives a file whose `git hash-object --no-filters` prints `11c51ef39897c139fcfbafb96b47b58b3711f005`, and applying the block below to that file gives blob `1ebfe676403d4322bf62abef5f446c9cbd448806`, the launcher of `5144686dbdad75db673b068985ef7a3bd6a5b470`, which `adhoc-capture-01` ran as revision `ca546affde468d51350c97d8650d07e334f151b4`.

For any future permitted capture, the block must be regenerated as the launcher diff from the accepted baseline attempt's `git_sha_tested`, an ancestor of the capture revision, to the capture revision, and committed so that the capture revision's RUNBOOK holds it. When a fix outside the inserts forces a new baseline, the block is regenerated from the new baseline revision, and the fix is added to [section 10](#10-fix-log). Ancestry is never waived, and the runs recorded here are not rewritten as accepted.

The block is the output of `git diff --no-color --no-ext-diff -U0 aea1b9a9b3eecc6718c963a3b6a33ff68bce59c5 5144686dbdad75db673b068985ef7a3bd6a5b470 -- python/wpct/reference/sas_capture/WPCT-F.07.02_capture.sas`, which equals the diff from `aea1b9a9b3eecc6718c963a3b6a33ff68bce59c5` to `ca546affde468d51350c97d8650d07e334f151b4` and the diff from `aee357f5b0a90dd6e266b7a975a4b15499baa263` to the commit after it, from its first `@@` line to the end:

```diff
@@ -1414 +1414 @@ options mprint;
-      if _n_ in (85, 126, 280, 308) then do;
+      if _n_ in (85, 126, 262, 274, 280, 308) then do;
@@ -1417,0 +1418,2 @@ options mprint;
+        else if _n_ = 262 then _wpct_hit = (_wpct_text = 'n=n mean=mean std=std median=median min=datamin max=datamax q1=q1 q3=q3;');
+        else if _n_ = 274 then _wpct_hit = (_wpct_text = 'ods output parameterestimates = &css_pval_ds;');
@@ -1436 +1438,12 @@ options mprint;
-        if _n_ = 280 and _wpct_hit then do;
+        /* Inserts (e) and (f) and the extensions of (c) and (d) after the ParameterEstimates and
+           css_stats appends are the step 2 instrumentation exception (RUNBOOK section 11): they
+           only write work._wpct_* and wpctcap.* names, which the original never uses. */
+        if _n_ = 262 and _wpct_hit then do;
+          _wpct_new = 'output out=work._wpct_sums sum=sum css=css uss=uss;';
+          link _wpct_put_new;
+        end;
+        else if _n_ = 274 and _wpct_hit then do;
+          _wpct_new = 'ods output overallanova=work._wpct_oa fitstatistics=work._wpct_fs modelanova=work._wpct_ma classlevels=work._wpct_cl nobs=work._wpct_nobs;';
+          link _wpct_put_new;
+        end;
+        else if _n_ = 280 and _wpct_hit then do;
@@ -1444,0 +1458,49 @@ options mprint;
+          put '              data work._wpct_oa;';
+          put '                length PARAMCD $8 ATPTN 8;';
+          put '                PARAMCD = "&&paramcd_val&pdx";';
+          put '                ATPTN = &&atptn_val&tdx;';
+          put '                set work._wpct_oa;';
+          put '              run;';
+          _wpct_new = byte(37) || 'wpct_append(base=wpctcap.glm_overallanova, data=work._wpct_oa, rc=&syserr)';
+          link _wpct_put_new;
+          put '              data work._wpct_fs;';
+          put '                length PARAMCD $8 ATPTN 8;';
+          put '                PARAMCD = "&&paramcd_val&pdx";';
+          put '                ATPTN = &&atptn_val&tdx;';
+          put '                set work._wpct_fs;';
+          put '              run;';
+          _wpct_new = byte(37) || 'wpct_append(base=wpctcap.glm_fitstatistics, data=work._wpct_fs, rc=&syserr)';
+          link _wpct_put_new;
+          put '              data work._wpct_ma;';
+          put '                length PARAMCD $8 ATPTN 8;';
+          put '                PARAMCD = "&&paramcd_val&pdx";';
+          put '                ATPTN = &&atptn_val&tdx;';
+          put '                set work._wpct_ma;';
+          put '              run;';
+          _wpct_new = byte(37) || 'wpct_append(base=wpctcap.glm_modelanova, data=work._wpct_ma, rc=&syserr)';
+          link _wpct_put_new;
+          put '              data work._wpct_cl;';
+          put '                length PARAMCD $8 ATPTN 8;';
+          put '                PARAMCD = "&&paramcd_val&pdx";';
+          put '                ATPTN = &&atptn_val&tdx;';
+          put '                set work._wpct_cl;';
+          put '              run;';
+          _wpct_new = byte(37) || 'wpct_append(base=wpctcap.glm_classlevels, data=work._wpct_cl, rc=&syserr)';
+          link _wpct_put_new;
+          /* The resolved WHERE, CLASS and MODEL texts of the PROC GLM above, for the replica fit.
+             One fixed length for every stratum, so PROC APPEND without FORCE accepts both. */
+          put '              data work._wpct_nobs;';
+          put '                length PARAMCD $8 ATPTN 8 WPCT_WHERE WPCT_CLASS WPCT_MODEL $200;';
+          put '                PARAMCD = "&&paramcd_val&pdx";';
+          put '                ATPTN = &&atptn_val&tdx;';
+          put '                WPCT_WHERE = "&endpoint_definition";';
+          put '                WPCT_CLASS = "&tn_var (ref=""&ref_trtn"")";';
+          put '                WPCT_MODEL = "&c_var = &b_var &tn_var / solution";';
+          put '                set work._wpct_nobs;';
+          put '              run;';
+          _wpct_new = byte(37) || 'wpct_append(base=wpctcap.glm_nobs, data=work._wpct_nobs, rc=&syserr)';
+          link _wpct_put_new;
+          put '              data wpctcap.glm_input_&&paramcd_val&pdx.._&&atptn_val&tdx;';
+          put '                set css_nexttimept;';
+          put '                _WPCT_SEQ = _n_;';
+          put '              run;';
@@ -1454,0 +1517,8 @@ options mprint;
+          put '            data work._wpct_sums;';
+          put '              length PARAMCD $8 ATPTN 8;';
+          put '              PARAMCD = "&&paramcd_val&pdx";';
+          put '              ATPTN = &&atptn_val&tdx;';
+          put '              set work._wpct_sums;';
+          put '            run;';
+          _wpct_new = byte(37) || 'wpct_append(base=wpctcap.summary_sums, data=work._wpct_sums, rc=&syserr)';
+          link _wpct_put_new;
@@ -1459 +1529 @@ options mprint;
-        if _wpct_found = 4 and _wpct_bad = 0 then do;
+        if _wpct_found = 6 and _wpct_bad = 0 then do;
@@ -1461 +1531 @@ options mprint;
-          putlog 'NOTE: (WPCT CAPTURE) Wrote the staged copy from ' _n_ 'lines of WPCT-F.07.02.sas, with 4 anchors matched.';
+          putlog 'NOTE: (WPCT CAPTURE) Wrote the staged copy from ' _n_ 'lines of WPCT-F.07.02.sas, with 6 anchors matched.';
@@ -1463 +1533 @@ options mprint;
-        else putlog 'ERROR: (WPCT CAPTURE) Staged copy rejected: ' _wpct_found 'of 4 anchors read, ' _wpct_bad 'mismatched.';
+        else putlog 'ERROR: (WPCT CAPTURE) Staged copy rejected: ' _wpct_found 'of 6 anchors read, ' _wpct_bad 'mismatched.';
```
