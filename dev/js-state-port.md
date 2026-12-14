# Porting blockr.dm to js-state blockr

Branch `js-state-poc`: the example, select, pull, flatten, value filter,
drill filter and crossfilter blocks as block classes, with main's
constructor and argument names, and a `dm_output` family that draws a dm.
Not ported: dm_block (variadic), add_keys, dm_filter.

## How the filters are ported

- Value and drill filter: main's widget, `inst/js/value-filter-widget.js`,
  is main's FilterBlock with its edges changed; `value-filter-mount.js` ties
  it to the host. An entry carries the column's `type`, written by the
  widget, by which R casts values, since `expr` never sees the data. A dm is
  recognised by entries that name a table. A drill claim without a table is
  resolved as the block runs, by `drill_filter()`, and the widget shows it
  at its table through the request `resolved`.
- Single select: an empty single entry no longer gets its first value from
  R. The widget fills it when the user adds the column, so an entry added in
  code with no values filters nothing.
- Crossfilter: main's widget, `inst/js/crossfilter-widget.js`, unchanged but
  for its edges. Its data comes from the request `payload`
  (`crossfilter_payload()`, exported for pharma's population filter, which
  passes its `subject_unit`). Ranges are compared as numbers, which is right
  for numbers and Dates and wrong for POSIXct. Run with
`_worktrees/js-state-run/run.sh dev/js-state-demo.R` (port 4317).

## What the spike does

- `dm_example_block`, `dm_select_block`, `dm_pull_block` are block classes.
  Their UI is main's `Blockr.Select` (copied as `inst/js/legacy-ui.js`, as in
  the blockr.dplyr spike), tied to the state arg with core's `bind()`. The
  table list comes from a request `tables` in place of the `dm-table-picker`
  custom message. One shared module, `inst/js/dm-table-picker.js`.
- `dm_output` is an output family with its own renderer. R builds main's
  Key-lines schematic as HTML (`dm_keylines_html()`, now on htmltools tags),
  the renderer inserts it and wires main's hover and click code. A click sets
  the parameter `table`, and R sends the output again with a page of that
  table. Paging works the same way (`page`). Non-dm results fall back to
  `text_output`.
- Checked in the browser: pickers fill from the requests, a pick submits,
  undo redraws the picker, the schematic draws, clicking a table shows a
  page of it, paging works, pull shows core's table.

## Behaviour changes

- Pull starts invalid ("Choose the table to pull.") instead of picking the
  first table. Select with no tables keeps all tables and shows an empty
  picker instead of filling in every table. Both follow core's rule that a
  module never submits on its own.

## Blockers and open questions

1. Filter trail: out of scope for the port, to be redone later. The ported
   filters write no trail. (On main the clause is keyed by the block's
   namespace, which a block class does not know.)
2. Crossfilter keeps sending its lookup tables to the browser, as one large
   request answer. Decided: that is the point of the block, and the lookups
   are bounded by the columns in use. Not a blocker.
3. Subclassing. blockr.pharma's population filter passes its own `class`
   through `...` of `new_crossfilter_block()`. With classes, pharma builds a
   class from `crossfilter_block`'s properties instead, which works, but its
   R code that reads crossfilter state moves into its own `expr`.
4. Drill filter: receives claims through blockr.viz's ctrl channel. On
   js-state the bridge can submit into the block's state, so this depends on
   how the viz port does the channel.
5. A table output nested inside another output is written as R's default
   JSON (rows as objects), not as core writes a table output. The renderer
   works around it. Better: core exports its table serialiser, or a renderer
   can mount another family's renderer.
6. Dark mode: the schematic's CSS has fixed light colours, so table names
   vanish on a dark board. Needs the `--bk-` tokens.
7. `legacy-ui.js` is now copied into two packages. One copy in a shared place
   (blockr.ui js-state, or a small legacy package) would be better before
   more packages take it.

## Remaining blocks, rough effort

| Block | Main size | Notes | Effort |
|---|---|---|---|
| example, select, pull | | done in the spike | |
| dm output polish | | dark mode, lazy tables, preview styling | 0.5 d |
| dm_block (variadic, infer keys) | 650 R | variadic inputs, a checkbox | 0.5 d |
| add_keys | 280 R | selects | 0.5 d |
| flatten | 270 R | two table pickers, dependent options | 0.5 d |
| dm_filter | 230 R | reuses blockr.dplyr's filter UI, so it waits for the dplyr port | 0.5 d after dplyr |
| value_filter + drill_filter | 1300 R, 720 JS | lazy per-column values map well to requests; no trail, ctrl channel (4) | 2-3 d |
| crossfilter | 1800 R, 3300 JS | 12 Shiny inputs and 3 messages to map to state and requests; pharma subclass (3) | 3-5 d |
| tests | | R tests of expr and requests, module tests | 1-2 d |

About 9-13 days for the package, most of it in crossfilter and the value
filter.
