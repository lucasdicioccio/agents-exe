# Files toolbox one-shot sweep

A small harness that checks how well a ~25B-class local model edits files with
the DeveloperToolbox file capabilities (`read-file-range`, `write-file-range`,
`patch-file`). Each task runs in a fresh `agents-exe run` session against a
copy of a 3057-line Haskell file, and the resulting file is graded against the
expected edit.

## Running it

```sh
cabal build exe:agents-exe
export AGENTS_EXE=$(cabal list-bin exe:agents-exe)
export SWEEP_OUT=/some/scratch/dir      # runs, logs and sessions land here
export BOXNAME=fs                       # toolbox Name (see finding 1)
export SEARCH=1                         # 0: leave out search-files (builds before it, or to compare)
# model, defaults shown; API_KEY_ID is an id in the agents-exe secret-keys file
export MODEL_URL=http://mac.home:8000/v1 MODEL_NAME=Qwen/Qwen3.6-35B-A3B API_KEY_ID=workbench-key
repro-tools/files-toolbox-sweep/sweep.sh main-fs 1 2 3   # label, then reps
python3 repro-tools/files-toolbox-sweep/summary.py "$SWEEP_OUT"
python3 repro-tools/files-toolbox-sweep/tokens.py "$SWEEP_OUT"
```

`sweep.sh` writes the fixture (`src/System/Agents/ToolRegistration.hs` at
`FIXTURE_REV`, default `4471a94`) to `$SWEEP_OUT/fixture.hs` once, then runs
tasks 1 to 5 for each rep. Runs are sequential: `run1.sh` moves the newest
saved session out of `~/.config/agents-exe/sessions` into the run directory.
To compare two builds, run the sweep once per binary with a different label.

## Tasks

1. Rename the local `hasCapability` in `buildDeveloperToolParams` to `hasCap`
   and update its uses (read a range, multi-line edit).
2. Add an import of `Data.Maybe (fromMaybe)` after the last import (`N+`).
3. Delete the function `devCapabilityToText` and its type signature.
4. Change the default of `recursive` in list-directory's description to say
   'default: true', with `patch-file`.
5. Create `notes/TODO.md` with three bullet points (`head`).

The prompt gives the file's absolute path. Grading ignores blank lines. Task 3
also accepts deleting the function's own `--` comment. Task 4 accepts flipping
either of the two `recursive` params, or the help text as well. **One-shot**
means a correct file and no tool call that returned an error. The bar is 4/5
tasks one-shot per rep.

## Results of sweep #1 (Qwen/Qwen3.6-35B-A3B, 5 tasks x 3 reps)

Builds:
- **before**: `48fde0c`, main just before #638 (schema and help fixes).
- **after**: `4471a94`, with #638 and #640, without #642.
- **main**: `7f62372`, with #642 (`read-file-range` caps a whole-file read at
  400 lines / 32 KB and says how to page).

| build | toolbox `Name` | one-shot | per rep | prompt tokens/run (median) | largest prompt (median) |
|---|---|---|---|---|---|
| before | `developer` | 9/15 | 4, 3, 2 | 96k | 48k |
| after | `developer` | 5/15 | 3, 0, 2 | 69k | 7k |
| before | `fs` | 11/15 | 4, 4, 3 | 96k | 48k |
| after | `fs` | 12/15 | 5, 3, 4 | 98k | 48k |
| main | `fs` | 9/15 | 3, 2, 4 | **38k** | **15k** |

(The `after`/`developer` token numbers are low because many runs gave up
early on a wrong tool name.)

**main, Name `fs`**

| task | correct | one-shot | calls per run | errors |
|---|---|---|---|---|
| 1 rename | 2/3 | 0/3 | 12, 21, 20 | missing contentBlocks x3, block/range count x2, missing path, patch context, missing capability |
| 2 import | 2/3 | 2/3 | 3, 5, 3 | - (one run inserted one line too late) |
| 3 delete | 3/3 | 1/3 | 6, 7, 15 | missing contentBlocks x2 |
| 4 patch | 3/3 | 3/3 | 5, 3, 4 | - |
| 5 create | 3/3 | 3/3 | 1, 1, 1 | - |

**before, Name `fs`**

| task | correct | one-shot | calls per run | errors |
|---|---|---|---|---|
| 1 rename | 2/3 | 1/3 | 11, 13, 2 | patch context x3, block/range count x2, missing patch |
| 2 import | 3/3 | 2/3 | 2, 2, 3 | patch context |
| 3 delete | 3/3 | 2/3 | 2, 2, 4 | patch context x2 |
| 4 patch | 3/3 | 3/3 | 2, 2, 2 | - |
| 5 create | 3/3 | 3/3 | 1, 1, 1 | - |

### Findings

1. **The tool name stutters and the model mistypes it.** The tool is
   `developer_<Name>_developer_tools`, so the documented `Name: "developer"`
   gives `developer_developer_developer_tools`. Qwen often calls
   `developer_developer_tools` instead. With Name `developer` this broke 7/15
   runs on **after** and 4/15 on **before**; with `fs`, 0/30.
2. **"Tool not found" gives no way back.** The error is
   `{"error": "Tool not found"}` with nothing else; models retried the same
   wrong name up to 20 times.
3. **#638 has no measurable effect on one-shot rate** with the name problem out
   of the way: 11/15 before, 12/15 after. At 15 runs a difference of one or two
   is noise.
4. **#642 cuts tokens by about 2.5x, and costs calls.** Whole-file reads used
   to send the full 163 KB file (about 48k prompt tokens) in nearly
   every run of tasks 1 to 4. On
   main no read result is over 24 KB, median prompt tokens per run drop from
   96k to 38k, and the largest single prompt from 48k to 15k. But the model has
   no way to find a symbol, so on tasks 1 and 3 it pages through the file blind
   (up to 14 reads in one run), and more calls means more chances for a malformed one.
   One-shot went from 11-12/15 to 9/15, within noise but in the wrong
   direction.
5. **`write-file-range` without `contentBlocks` is the main error on main**
   (5 calls in 15 runs, vs 2 on after and 0 on before). The model sends `ranges` alone, meaning
   "replace this line" or "delete these lines". The error message gets a
   correct retry every time, but it costs a call and the one-shot.

No build reaches the 4/5 bar in every rep.

## Results of sweep #2 (Qwen/Qwen3.6-35B-A3B, 5 tasks x 3 reps)

Build: **main** at `f9e258f`, with the four sweep #1 follow-ups: #650 (the
tool is `developer_{Name}`), #651 ("Tool not found" names the registered
tools), #652 (clearer missing-`contentBlocks` error) and #655 (opt-in
`search-files`). Same fixture (`4471a94`), prompts and grading as sweep #1.
`summary.py` now prints the one-shot count per rep and names the new error
kinds.

The LAN model server stopped answering chat completions with more than a
few hundred tokens of prompt partway through the `SEARCH=0` reps (an HTTP
`ResponseTimeout` after 10 minutes, then probes failing for over an hour).
So `main-fs-nosearch` has 12 runs, not 15: tasks 3 to 5 of rep 3 hit the timeout and
are left out. The `developer` Name run did not happen.

| build | toolbox `Name` | search-files | runs | one-shot | per rep | prompt tokens/run (median) | largest prompt (median) |
|---|---|---|---|---|---|---|---|
| sweep #1 main (`7f62372`) | `fs` | - | 15 | 9/15 | 3, 2, 4 | 38k | 15k |
| main (`f9e258f`) | `fs` | on | 15 | **11/15** | 3, 4, 4 | **21k** | **6k** |
| main (`f9e258f`) | `fs` | off (`SEARCH=0`) | 12 | 4/12 | 1, 2, 1 (rep 3: 2 runs) | 63k | 14k |
| main (`f9e258f`) | `developer` | on | not run (model server down) | | | | |

**main, Name `fs`, search on**

| task | correct | one-shot | calls per run | errors |
|---|---|---|---|---|
| 1 rename | 2/3 | 2/3 | 6, 6, 13 | patch context (the failed run) |
| 2 import | 3/3 | 3/3 | 3, 3, 3 | - |
| 3 delete | 3/3 | 3/3 | 4, 2, 3 | - |
| 4 patch | 3/3 | 0/3 | 7, 7, 8 | patch context x4, hunk overlap, block/range count, tool not found |
| 5 create | 3/3 | 3/3 | 1, 1, 1 | - |

**main, Name `fs`, `SEARCH=0`**

| task | correct | one-shot | calls per run | errors |
|---|---|---|---|---|
| 1 rename | 3/3 | 0/3 | 14, 7, 9 | search-files without `pattern` x3, then not enabled x3; block/range count |
| 2 import | 3/3 | 2/3 | 7, 4, 2 | search-files without `pattern` |
| 3 delete | 2/2 | 0/2 | 10, 11 | search-files x4 (as above), missing contentBlocks x2 |
| 4 patch | 2/2 | 0/2 | 10, 5 | search-files x4 (as above), patch context |
| 5 create | 2/2 | 2/2 | 1, 1 | - |

### Findings

1. **search-files helps.** With it, one-shot goes from 9/15 to 11/15, the
   median prompt cost per run halves (38k to 21k tokens) and the
   largest prompt drops from 15k to 6k. The rename task takes 6, 6 and 13 calls,
   down from 12, 21 and 20, and delete is 3/3 one-shot (1/3 before). Every run starts
   with a search and then reads a narrow window. No run sent `write-file-range`
   without `contentBlocks`. Still short of the bar: rep 1 is 3/5.
2. **Task 4 (patch) regressed, 3/3 to 0/3 one-shot: patch context the model
   never read.** The search gives the exact line (1332), the model reads
   1330-1340, then writes a hunk `@@ -1329,7` whose first context line
   (`ParamProperty`, really `, ParamProperty`) is from line 1329, outside what it
   read. It guesses that line and gets it wrong. The mismatch error shows the
   actual lines and the model recovers every time (all 3 correct), at 2 to 4
   extra calls. In sweep #1, with no search, the model read wider windows
   and task 4 was 3/3 one-shot.
3. **`SEARCH=0` is not a clean baseline: the schema still advertises
   `search-files`.** The `path` parameter's description is a fixed string,
   "For read-file-range, write-file-range, patch-file, restore-file,
   list-directory, traverse-directory, search-files: ...", whatever
   capabilities are enabled. In 8 of the 12 runs the model calls `search-files`, gets
   "Missing 'pattern' ... e.g. pattern='hasCapability'" (arguments are
   checked before the capability), adds a pattern and only then gets
   `CapabilityNotEnabledError`. That's two wasted calls and a lost one-shot. Counting
   those errors out, `SEARCH=0` would be 8/12 one-shot, in line with sweep #1's
   main (9/15), at 63k prompt tokens per run.
4. **#651 works.** The one "Tool not found" (the model called `search-files`
   as a tool name) answered `Registered tools: developer_fs.` and the next call
   was right. #650 was not exercised with Name `developer` (see above).
5. **#652 works.** Both missing-`contentBlocks` errors (`SEARCH=0`, task 3)
   got a correct retry on the next call.
6. **A rename can stop early.** In the failed task 1 run, the model searched for
   `buildDeveloperToolParams`, read lines 1536-1600, renamed the uses there and
   stopped. It never searched for `hasCapability`, so it missed the two uses
   at 1661 and 1667.

No configuration reaches the 4/5 bar in every rep (main/fs: 3, 4, 4).

### Suggested follow-ups

- Build the `path` (and other shared) parameter descriptions from the enabled
  capabilities, so a disabled capability is never advertised. Check the
  capability before validating its arguments.
- patch-file: say in the description that every context line must come from a
  read, or accept a hunk whose context matches a few lines off. Alternatively,
  search-files could return a couple of context lines per match (`-C 2`), so
  the window the model reads covers the hunk.
- Rerun the `developer` Name variant and rep 3 of `SEARCH=0` once the model
  server is healthy. With the schema fix in, rerun `SEARCH=0` as a clean baseline.
