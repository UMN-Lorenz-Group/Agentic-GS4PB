# Next steps — letting the user query, reshape and plot results

Agreed 2026-11-25, after the first complete agentic run (genotype chain →
ME merge → ME cross-validation, all under one approved L3/L4 plan).

The goal: once results exist, the user should be able to ask the assistant to
sort them, filter them, build new tables from them, and plot them — in their
own words, without leaving the chat.

---

## Why the current design cannot do this

Three separate blockers, each sufficient on its own.

### 1. The assistant receives a picture of the table, not the table

`app.R` stores results already rendered:

```r
ps$me_gebv_results <- capture.output(print(as.data.frame(me_tab)))
```

That is fixed-width text, capped by `cap_table()` in `context_builder.R` at 60
lines for CV tables and 300 for the ME prediction table. `get_results()` hands
back more of the same text.

The ME prediction table is 202 rows × 9 columns
(`UniqID, Strain, Env, YieldObs-G+E, YieldPred-G+E, YieldObs-G+E+GxE,
YieldPred-G+E+GxE, YieldObs-G+E+GxEi, YieldPred-G+E+GxEi`). The SE tables run
to ~1000 rows and would never fit the window. You cannot sort, filter or
re-aggregate a table you only have a rendering of. The assistant can describe
what is inside its view and nothing more.

### 2. Every action has to be a pipeline step

`run_step()` resolves its argument against the action registry; anything else
is `UNKNOWN_STEP`. The registry's vocabulary — `params`, `preconditions`,
`cost_minutes`, `reversible`, `class` — is entirely about running pipeline
stages.

The registry answers *what can be run*. There is no counterpart for *what can
be asked of what has already run*, so "sort by predicted yield" has nowhere to
live.

### 3. There is no surface for assistant-produced output

Plots come from hard-coded `renderPlot` paths for fixed model and plot
combinations. Anything the assistant produces is text in a transcript: not a
file, not a table in the app, not re-runnable, and gone when the session ends.

---

## The design

Pipeline steps and result queries are different in kind and should not share
machinery. Steps are expensive, stateful and gated by autonomy. Queries are
cheap, pure and read-only over data that already exists. Routing queries
through the registry and plan runner would saddle them with preconditions,
budgets and approval cards that make no sense for them.

### A result store — the root change

Keep the data, not its rendering:

```r
ps$results$me_gebv <- list(
  data   = as.data.frame(me_tab),
  schema = c(UniqID = "chr", Strain = "chr", Env = "chr",
             `YieldPred-G+E` = "num", ...),
  n_row  = 202,
  path   = "<output dir>/ME_GP_Combined_PredTable.csv"
)
```

The context block then carries a **schema plus a head** rather than the table:

```
me_gebv: 202 x 9 (UniqID chr, Strain chr, Env chr, 6 numeric)
first 10 rows: ...
full table: <path>
```

This is **cheaper** than today's capped 300 lines — which are paid for as a
cache write and then carried for the rest of the session — and strictly more
useful, because the assistant now knows what it is allowed to ask for.

### Two tools, one new action class

| Tool | Does | Returns |
|---|---|---|
| `query_results(which, select, filter, sort_by, desc, top_n, group_by, summarise)` | sort / subset / aggregate an existing result | a small table, registered as a new named result |
| `plot_results(which, type, x, y, colour, facet, title)` | render from a closed set: scatter, box, histogram, bar, heatmap | a PNG in the output dir, registered and displayed |

Because a query registers its output, results compose: filter to one
environment, plot that, export it.

### Declarative verbs, not arbitrary code

The tempting shortcut is to let the model write R and `eval` it. Do not.

Code running in the session process reaches every reactive, the filesystem and
the API key — a different risk class from anything the governor handles today,
and unauditable in the run log. A fixed verb set covers sorting, formatting and
building new tables with no eval, and every call becomes a structured run-log
entry that can be replayed.

The same argument applies to plots: enumerate the types, do not accept
free-form ggplot.

### Somewhere to put the output

A panel on the assistant page rendering the most recent derived table and plot,
with a download button, backed by `ps$derived`. This is what turns the feature
from chat into analysis.

It also means derived output lands in the output directory beside the pipeline
results, so it survives the session. Two runs have already been lost to results
living only inside a container.

### Governor

Add `derive` to `GS4PB_ACTION_CLASSES` and to `GS4PB_AUTONOMY_MATRIX`, auto
from L1. It is read-only, costs seconds, and writes only to its own prefixed
files — never over a pipeline output.

---

## What to avoid

- **Do not put these in the step registry.** They would inherit plan semantics
  that do not fit: a step with `cost_minutes = 0` that can legitimately run
  fifty times in a row breaks `DUPLICATE_HEAVY`, budget accounting and
  checkpoints.
- **Do not send whole tables into context.** Schema and head; the data stays
  in R.
- **Do not accept model-authored code** for either queries or plots.

---

## Staging

1. **Result store + schema in context.** Biggest win, lowest risk, and it
   *reduces* context cost. The assistant stops guessing past a truncation.
   Worth doing on its own even if nothing else follows.
2. **`query_results`.** Sort, filter, top-N, aggregate — most of the ask.
3. **`plot_results` + the output panel.** The visible payoff.
4. **Export and compose** — derived tables to CSV, referenced by later queries.

---

## Open question to settle before writing the verb set

Should a derived table be able to **join across results**?

The ME table already stores the three models as parallel columns, so "where do
G+E and G+E+GxE disagree most" is a single-table query. But "which of these
lines were in the training set" needs a join against another result. Cheap to
design in now, awkward to retrofit.
