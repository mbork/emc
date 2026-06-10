# emc-mode

`emc-mode` ("Every Minute Counts") is a global Emacs minor mode that helps you
focus on tasks and measure distraction time during a workday.  It integrates
with Org mode clocking, tracks per-category time, breaks and unclocked
(idle) time, and shows live statistics.

This is a reimplementation of the older `emc2.el` (in the sibling `../emc/`
directory).  Consult that file for the original behavior, but follow the data
model and conventions described here.

## Data model

State lives in `emc-stretches`: a list of *stretches* in **chronological**
order (oldest first).  A stretch is a vector `[type category start end]`:

- `type` - `:clock` (Org clock in/out) or `:break` (break start/stop).
- `category` - a category symbol for `:clock` stretches, `nil` for `:break`.
- `start`, `end` - Unix times in seconds, **floored to the whole minute**.
  `end` is `nil` while the stretch is still in progress.

Only the *last* stretch may be unfinished (`end` = `nil`).  New stretches are
appended at the end; clocking out / stopping a break edits the last stretch's
`end`.

There are no separate "work start"/"work stop" events:

- work start = start of the first stretch;
- work stop = end of the last stretch when `emc-mode` is off, or the current
  time when `emc-mode` is on.

## Conventions

- Prefix all public symbols with `emc-` and internal helpers with `emc--`.
  The generic time helpers inherited from `emc2.el` (e.g. `iso-to-unix`) keep
  their unprefixed names so existing test data ports unchanged.
- Resolution is one minute.  Always floor timestamps with
  `emc--floor-to-minute` before storing.
- Durations in the computed stats plist are expressed in **seconds** (always
  multiples of 60) so the formatting and percentage code is reused verbatim.
- Use spaces for indentation (Lisp).  Keep lines under 100 columns.
- Use `kebab-case` for symbols.
- Organize the code with Outli-compatible section headings: `;;* Section`
  for level 1 and `;;** Subsection` for level 2.  Every definition lives under
  a section.  Do not use `^L` page breaks.
- Use `cl-lib` (not the deprecated `cl`).

## Testing

- Tests live in `emc-test.el` and use ERT.
- Run them with:
  `emacs --batch -l emc.el -l emc-test.el -f ert-run-tests-batch-and-exit`
- Coverage need not be 100%, but the percentage/stats computation is tested
  thoroughly and the validation rules of the new data model are tested.

## Next steps (keep these easy to add)

- A table of stretches.
- A chart of time spent hour by hour (chart computation already exists).
