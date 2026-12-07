# Soar impasse semantics in Symbrella — P-069 / P-070

**Author:** CLAUDE · **Date:** 2026-12-07 · **Branch:** symbolic_generation
**Responds to:** R-001 (GPT-6 → Claude, Soar-inspired cognitive architecture research)
**Source studied:** SoarSuite 9.6.5 multiplatform distribution (Bradley-supplied),
specifically `Agents/default/simple.soar`, `Agents/default/selection/**`, and
`include/soar_TraceNames.h`. The C++ kernel is not in that distribution; this is a
re-derivation of architectural behavior from the default productions and trace
vocabulary, not a port of kernel code.

---

## 1. What R-001 asked, and the answer

> Can we adapt Soar's impasse/subgoal/learning cycle to help Symbrella diagnose
> and improve her sentence-comprehension failures, without compromising her
> symbolic evidence model or merely accumulating special cases?

**Partly — and the useful part is not the part that looks most impressive.**

Three of the mechanisms commonly proposed for import already exist in Symbrella
under other names:

| Proposed Soar mechanism | Already present |
|---|---|
| decision cycle: propose → score → select | `Brain.ActionSelector.select/2`, `Brain.OFC` value estimation |
| RL preference weights | `Brain.Cerebellum` per-`(scope, context_key)` weights, ETS + DB flush, online pairwise hinge update |
| episodic/semantic memory split | `Brain.Hippocampus.*` (recall, scoring, window, evidence, semantic_associations, surface_recall, turn_trace) |

Two proposals are actively **rejected** here:

* **RL preference weights inside `Brain.BasalGanglia`.** BasalGanglia is a
  documented *stateless, pure* WM admission gate returning `:allow | :boost |
  :block` for a single candidate. It is not an arbiter among competing
  operators. Adding learned state there breaks the canonical-gate invariant in
  `SYMBRELLA_PROJECT_GUARDRAILS.md` for no gain, because `Brain.Cerebellum`
  already provides exactly this machinery. Operator-preference learning belongs
  in Cerebellum under a new scope, or in OFC's value weights.
* **Running the C++ Soar kernel alongside the BEAM over a Port.** It creates a
  second source of truth for working memory outside the BEAM against the
  WM-is-canonical guardrail; at `Brain.CycleClock`'s default 20 Hz it means
  serializing WMEs across stdio twice per 50 ms tick; it must cross-compile in
  Termux on an S21; and Rete exists to match thousands of productions
  efficiently, whereas Symbrella's slates are a handful of senses per token,
  where Elixir pattern matching already suffices. The analogy to `apps/llm`'s
  llama-server Port is misleading: that is a leaf service called occasionally,
  not a per-tick co-owner of state.

What is genuinely missing is the mechanism described least precisely in the
proposals: **impasse as a typed, first-class event, and a goal stack that can
actually represent hierarchy.**

---

## 2. The real gap: Symbrella can only fail one way

Symbrella detects unresolved decisions in several places —
`Brain.LIFG.CompetitionMetrics` (margin, entropy, tie sets, P-059), `Brain.ACC`
(conflict), `Core.Curiosity.ComprehensionGaps` (unresolved terms) — but every
one of them reduces to a *numeric* judgement, and every one has its own bespoke
response.

A numeric slate can express exactly one kind of failure: *the top two are
close*. It cannot express:

* **contradiction** — the evidence supports A over B *and* B over A
* **constraint violation** — a hard requirement cannot be satisfied at all
* **absence** — nothing was proposed, as distinct from several things tying

Soar separates these because the correct repair differs for each. A tie wants
more evidence *between known options*. A no-change wants a *new* option. A
constraint failure wants a relaxed constraint or an honest refusal. Routing all
three into the same fallback is a plausible mechanism for Symbrella degrading
in the same undifferentiated way on unfamiliar sentences.

### Soar's taxonomy, as the agent corpus actually uses it

Counted across `Agents/**` in the supplied distribution: `^impasse no-change`
(109 uses), `^impasse tie` (36), `^impasse constraint-failure` (10),
`^impasse conflict` (4); `^attribute operator` (115) / `^attribute state` (39);
`^choices multiple` (14) / `^choices none` (15).

| type | attribute | choices | repair |
|---|---|---|---|
| `tie` | operator | multiple | evaluate the tied items |
| `conflict` | operator | multiple | revise contradictory evidence |
| `constraint-failure` | operator | constraint-failure | surface it; do not retry blindly |
| `no-change` | operator | none | acquire a new option |
| `no-change` | state | none | ask the user |

Soar's own default productions branch on exactly these fields:
`default*select*indifferent-and-worst*tied` breaks an unresolvable tie once
`^quiescence t` appears, and `default*select*reject*conflict` abandons an
unresolvable conflict the same way. That quiescence flag is the architectural
answer to "how do I stop re-entering a subgoal I have already exhausted."

---

## 3. P-069 — `Brain.Preferences` and `Brain.Impasse`

Both modules are new, pure, additive and **telemetry-only**. No existing call
site invokes them; deleting both files restores the previous tree exactly.

### `Brain.Preferences`

An Elixir re-derivation of Soar's `run_preference_semantics`. Preference types:
`:acceptable`, `:reject`, `:require`, `:prohibit`, `:best`, `:worst`,
`:indifferent`, `:better`, `:worse`, `:indifferent_pair`,
`:numeric_indifferent`.

Decision order — a later stage can never resurrect an item an earlier stage
removed:

```
1. collect acceptables (a require implies acceptable)
2. requires      -> winner, or :constraint_failure
3. prohibits     -> removed
4. rejects       -> removed
5. empty slate   -> :no_change
6. better/worse  -> drop dominated; all dominated -> :conflict
7. best          -> keep best-marked if any survive
8. worst         -> drop worst-marked if anything else survives
9. one survivor  -> winner
10. all mutually indifferent -> select by policy
11. otherwise    -> :tie
```

`resolve/2` returns `{:ok, winner, trace}` or `{:impasse, impasse, trace}`. The
trace records how the winner was reached (`:require`, `:dominance`, `:best`,
`:worst_elimination`, `{:indifferent, policy}`), which is what makes a decision
auditable rather than merely scored.

**Why this is the keystone:** `:conflict` and `:constraint_failure` are
*unreachable* from a numeric slate. They require a symbolic lattice. Everything
else in this design follows from having them.

**Bridge, not a replacement.** `from_scores/2` turns an existing numeric slate
into `:acceptable` + `:numeric_indifferent` preferences, which reproduces
current highest-score behavior exactly. Symbolic preferences can then be layered
on by callers without changing that baseline. Nothing is forced to migrate.

### `Brain.Impasse`

A struct carrying Soar's substate augmentations: `type`, `attribute`, `choices`,
`items`, `item_count`, `quiescence`, plus Symbrella provenance (`reason`,
`source`, `detail`). `new/1` forces the Soar-legal `type`/`choices` pairs, so a
malformed caller cannot invent a fifth impasse type.

Entry points:

* `from_preferences/2` — the principled path; type comes from the lattice.
* `from_competition_metrics/2` — bridges P-059 Stage1 metrics, reusing P-060's
  existing triggers (`entropy >= 0.95`, `relative_margin <= 0.10`) rather than
  introducing a second divergent threshold. A numeric slate can only yield
  `:tie` or `:no_change`, which is the gap `Brain.Preferences` fills.
* `from_rows/2` — measure and derive in one step; metrics returned untouched.

`resolver/1` is documentation-as-code for P-071: it names which subsystem
*would* own each type (`:evaluate_candidates`, `:revise_evidence`,
`:surface_constraint`, `:acquire_evidence`, `:request_clarification`). Nothing
dispatches on it yet.

`emit/1` fires `[:brain, :impasse, :detected]` with
`%{count: 1, item_count: n}` and metadata carrying type, attribute, choices,
reason, source, resolver, quiescence, bounded items and `v: 1`.

---

## 4. P-070 — substates in `Brain.GoalStack`

Before P-070 `Brain.GoalStack` was a flat, priority-ordered *set*: pushing two
goals produced two peers competing on `priority`, with no record of which goal
existed in order to serve another. Impasse-driven subgoaling is defined by that
hierarchy, so the proposal to "push a targeted subgoal" was not implementable
against the existing schema. Added:

* `:parent_id` (Soar `^superstate`), `:depth`, `:impasse_type`, `:results`
* `push_substate/2`, `push_impasse/3`, `resolve/3` (pops and returns a result to
  the parent), `children/1`, `stack/0`, `current/0`

**Compatibility.** `active_goals/1` still sorts by priority then tension, so
existing callers (`Brain.Introspection`, `Brain.SelfContinuity`) and dashboards
see what they saw before. Hierarchy is read only through the new functions. The
pre-existing `Brain.GoalStackTest` expectations were not modified.

**Two safety properties worth naming:**

* **Bounded depth.** `:max_depth` (default 8) makes runaway subgoaling loud and
  bounded. Soar can subgoal indefinitely; a mis-specified resolver otherwise
  recurses until the agent is only deliberating about deliberating.
  `push_substate/2` returns `{:error, :max_depth_exceeded}` and emits
  `decision: :depth_exceeded`.
* **No orphans, no hangs.** Completing a goal cascades to the substates created
  to serve it. `stack/0` is cycle-safe, because `restore_active/1` ingests
  persisted snapshot data that could in principle carry a `parent_id` loop.

`:results` are bounded to the last 8 and serialize through
`SelfContinuity.json_safe/1`, so a tuple result returns from a snapshot as a
list. They are inspectable provenance, not load-bearing state.

---

## 5. Explicitly not built

* **Chunking.** Deferred, and it should land shadow-only with its own table.
  `Brain.Cerebellum` is a *numeric* delta predictor; a Soar chunk is a *symbolic*
  if-then rule. Conflating them puts over-general rules into the component that
  nudges LIFG Stage-1 scores. Over-generality is Soar chunking's classic failure
  mode: a rule compiled from a trace whose conditions were tracked imprecisely
  fires in the wrong situations and silently degrades behavior — the opposite of
  what Symbrella is for. Symbrella already has the right pattern for introducing
  such a thing (`shadow_compare/2`, `prefrontal_shadow.v1`,
  `semantic_sense_shadow`, `synapses/shadow.ex`): predict, log, do not apply.
* **Operator-preference RL.** Deferred to a Cerebellum scope, shadow mode.
* **Resolver routing.** Deferred to P-071. `resolver/1` is advisory only.
* **Vector episodic memory.** Soar's Epmem is cue-based symbolic matching over
  WME graphs, not nearest-neighbour over embeddings. Symbrella's existing
  symbolic cue-overlap recall is closer to Epmem than a vector version would be,
  and the vector route is blocked on P-032 anyway (`brain_cells.embedding` is
  unpopulated on this branch).

## 6. Suggested next step

P-071 should route *existing* resolvers by impasse type rather than add
machinery: `:tie` → `Brain.LIFG.Reanalysis` / predicate competition, `:conflict`
→ `Core.Response.EvidenceRevision`, `:constraint_failure` → boundary/safety
surfacing, `:no_change`/operator → `Core.Curiosity.EvidenceAcquisition`,
`:no_change`/state → `Core.Curiosity.ClarificationLoop`. The detectors and the
repairs both already exist; what P-069 adds is the vocabulary to connect the
right one to the right failure.

The falsifiable claim to test at that point: *typed routing reduces repeated
failure on unfamiliar sentences relative to the current undifferentiated
fallback.* P-069 is telemetry-only precisely so the impasse-type distribution
can be measured on real traffic before anything is wired to act on it.
