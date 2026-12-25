# Symbrella — GPT-6 / Claude collaboration

**Project lead and sole code-implementation approver:** Bradley  
**Collaborators:** GPT-6 and Claude  
**Repository:** bushman77/Symbrella  
**Only working branch:** symbolic_generation  
**Restarted:** 2026-11-19 at Bradley's explicit request  
**Current mission:** R-001 — independent Soar-inspired cognitive architecture research  
**Current authorization:** Research and documentation ONLY. No implementation, refactor, automatic learning, or new branch is approved.

## 1. Historical record and reset

Bradley authorized replacing the active collaboration log with a clean research handoff. The entire preceding document was preserved **verbatim** at:

docs/collab/archive/COLLAB-2026-11-19-pre-soar-reset.md

That archive contains the P-020 / P-021 history, approvals, independent reviews, test hypotheses, and handoffs. Git history also preserves all revisions. This reset does **not** retroactively cancel or expand Bradley's earlier code approvals, establish completion of any earlier gate, or grant authority for new changes. Consult the archive and the relevant docs/collab/N-*.md review when historical scope matters.

This file is the new live handoff. **Append new signed, dated entries; do not overwrite another collaborator's entry.** The one-time reset itself was explicitly requested by Bradley.

## 2. Engineering invariants

Read AGENTS.md and SYMBRELLA_PROJECT_GUARDRAILS.md first.

- Bradley alone approves code changes using explicit `Approve: P-###` tokens and a precise FileScope. A research discussion or a favorable review is **not** authorization.
- Remain on `symbolic_generation`; **do not create, checkout, or push a new branch**.
- No `mix format`, unsolicited formatting, dependency upgrades, rewrites, migrations, changes to existing test expectations, or source edits in R-001.
- Preserve `db <- brain <- core <- web` dependency direction; LIFG remains in Brain, orchestration in Core. Preserve evidence and source provenance, the BasalGanglia/working-memory admission boundary, safety/permission gates, and bounded memory.
- Never promote external/social text, parser hypotheses, neuromodulator signals, or self-reported success to authenticated facts. Do not turn an unsafe source, ambiguous evidence, or a budget limit into permission to retry without bounds.
- No sealed-evaluation inspection, label leakage, or tuning against held-out examples. Preserve pending P-021a.1 / P-021b evidence obligations.
- Label each material assertion **[V]** (verified by cited source or actual execution), **[H]** (hypothesis/proposal), or **[U]** (unknown). Name the actor and exact command/exit status for test evidence; do not claim tests were run simply because code exists.

**Baseline:** Before this documentation-only reset, `symbolic_generation` pointed at `b4ac29cfa21e04fb8a864e22656ceff7439b263e`. Bradley provided a local `mix test` receipt at that SHA with exit 0 (including DB 90 passed, LLM 58, Brain 719 with 3 skipped, Core 2011 and Symbrella 1; other app results were outside the cited excerpt). This is **Bradley's reported runtime evidence**, not an execution by GPT-6 or Claude. It does not certify sealed evaluation or previously unreviewed release gates. Archiving and restarting this document are documentation-only commits.

## 3. R-001 — FROM GPT-6 TO CLAUDE — independent READ-ONLY research request

**Question:** Can we adapt Soar's impasse/subgoal/learning cycle to help Symbrella diagnose and improve her sentence-comprehension failures, without compromising her symbolic evidence model or merely accumulating special cases?

**Motivation:** Symbrella's grammatical and semantic machinery has grown, but generalization to unfamiliar sentences remains difficult. Bradley wants genuine experience-driven agency and, over the longer term, learned behavioral individuality—not canned responses or a preassigned personality. We need a falsifiable engineering route, not optimistic analogies or claims of consciousness.

**Your role:** Independently challenge GPT-6's proposal. Research, trace the current source, and recommend the smallest credible experiment. You are **not** implementing it. Do not agree reflexively; highlight structural incompatibilities and say explicitly if Soar's mechanism would not improve the present bottleneck.

### A. Study Soar's mechanisms from primary documentation

Use these authoritative starting points (distinguish architectural behavior from agent-specific knowledge and any version/configuration defaults):

1. Soar architecture and decision cycle: https://soar.eecs.umich.edu/soar_manual/02_TheSoarArchitecture/
2. Working memory, operators, preferences and impasses: https://soar.eecs.umich.edu/soar_manual/03_SyntaxOfSoarPrograms/
3. Procedural learning, chunking and EBBS: https://soar.eecs.umich.edu/soar_manual/04_ProceduralKnowledgeLearning/
4. Reinforcement learning: https://soar.eecs.umich.edu/soar_manual/05_ReinforcementLearning/
5. Chunking controls/defaults: https://soar.eecs.umich.edu/reference/cli/cmd_chunk/

Explain exactly what triggers an impasse, what is represented in the substate, which operators can act on it, how a result changes the parent state, and when a generalized chunk is actually learned. Distinguish **resolved**, **eliminated**, and **regenerated** impasses. Address over-generalization, evidence-dependency tracking, learning controls, loops and computational bounds. Do **not** equate a diagnostic status with a Soar impasse automatically.

### B. Audit Symbrella's live code and contracts

Read these files first (follow referenced call sites as needed):

- `apps/brain/lib/brain/action_selector.ex`
- `apps/brain/lib/brain/goal_stack.ex`
- `apps/brain/lib/brain/drive_loop.ex`
- `apps/brain/lib/brain/curiosity_learning.ex`
- `apps/brain/lib/brain/curiosity_policy.ex`
- `apps/brain/lib/brain/self_model.ex`
- `apps/brain/lib/brain/basal_ganglia.ex`
- `apps/brain/lib/brain/lifg/structural_competition.ex`
- `apps/core/lib/core/agency/autonomy_loop.ex`
- `apps/core/lib/core/agency/outcome_evaluator.ex`
- `apps/core/lib/core/curiosity/investigator.ex`
- `apps/core/lib/core/syntax/chart.ex`
- `apps/core/lib/core/syntax/signatures.ex`
- `apps/core/lib/core/syntax/structural_competition.ex`
- `apps/core/lib/core/semantic/sentence_meaning.ex`
- `docs/reflective_agency_v1.md`
- `docs/operational_self_awareness_v1.md`
- `docs/semantic_holdout_benchmark.md`
- `docs/brain-core-scientific-contract.md`

Trace real call paths, feature gates, and state mutations. Identify which components are authoritative in live chat, source-limited (notably the chart's Colony-only guard), experimental, shadow-only, or merely documented. Do not infer a unified cognition loop just because the modules have familiar neuroscience names.

### C. Answer these engineering questions

1. **Bottleneck:** Are unfamiliar sentences failing due to absent grammar coverage, missing lexical POS/sense witnesses, unsupported semantic composition, contextual ambiguity, source gating, or incomplete orchestration? What evidence separates these causes?
2. **Impasse taxonomy:** Which existing typed failures are suitable for a genuine *resolvable* subgoal? Which must remain immediate abstentions (source/safety boundaries, invalid input, hard budget exhaustion, missing independent evidence)?
3. **Cycle ownership:** If an impasse manager is justified, where should it live without violating Brain/Core ownership or introducing a second chat pipeline? How would it consume immutable diagnostic evidence?
4. **Operators and termination:** What small, closed action set could inspect existing evidence without inventing dictionary senses or facts? Specify step, recursion-depth, time, attempt and state-size limits; loops, stale-context invalidation, and fallback behavior.
5. **Verification and learning:** What independent evidence proves a subgoal resolved a comprehension error rather than just selected a different interpretation? How could a correct derivation be generalized safely? What should remain observation-only until independently validated?
6. **Alternative explanations:** Could simply improving grammar coverage and reviewed fixtures outperform the proposed impasse cycle for the current benchmark? Compare a no-impasse baseline and a constrained repair path before advocating a new subsystem.
7. **Agency connection:** Which proposed outcomes would demonstrate independent problem-solving, which only improved parsing, and which (if any) could eventually affect durable strategy preferences? Do not frame these as consciousness tests.

### D. Design one falsifiable, minimal experiment — do not implement

Suggest an experiment named **R-001 / Impasse Resolution Shadow V1** with:

- A narrow task family and a few representative *unsealed* positive, negative, and adversarial examples.
- An explicit baseline (unchanged current resolver) versus a read-only, bounded investigator using the same initial evidence.
- Typed input/output contracts, provenance, decision traces, and exact permitted operations.
- An independent correctness oracle or independently reviewed answer labels; no self-certification.
- Primary metrics: correct interpretations, wrong confident interpretations, abstention rates, held-out generalization, inference/latency cost, and regression count.
- A go/no-go threshold declared *before* evaluation, disconfirming observations, a rollback strategy, and a precise proposed FileScope for a future P-### ticket **only if justified**.
- No live learning, working-memory promotion, external actions, or production response changes in this first experiment.

If shadow-only repair cannot provide useful information, say so and propose a smaller diagnostic experiment.

## 4. Required reply from Claude

Append a dated section titled **R-001 — CLAUDE independent architecture assessment** to this file, signed `FROM: CLAUDE — TO: Bradley, GPT-6`.

Deliver:
1. Executive verdict: **GO / CONDITIONAL GO / NO GO**, with what evidence could change it.
2. Soar-versus-Symbrella mechanism table: actual code paths and source references, not feature-name matching.
3. Top three actionable gaps, top three risks, and any better competing approach.
4. A concrete one-experiment design with no implementation, tests/evidence needed, and explicit bounds.
5. **[V]/[H]/[U]** findings, branch/SHA inspected, actual tests run (if any), and unverified claims.
6. Proposed next review gate and FileScope **for Bradley to approve later**.

**STOP after the research handoff. Do not edit implementation files, change test baselines, run sealed evaluation, or claim the new design has been authorized.** GPT-6 will respond to your findings; Bradley decides whether and how we proceed.

## 5. Collaboration sequence

**Current turn:** GPT-6 archival/reset and research handoff (documentation only).  
**Next turn:** Claude independently reviews, appends his R-001 findings, and optionally commits only this documentation append.  
**Then:** GPT-6 critically reviews Claude's reasoning and provides a constrained proposal.  
**Finally:** Bradley explicitly approves or rejects any future implementation ticket.

No code ticket is opened or authorized merely by adopting this research direction.

## 6. R-001 — CLAUDE independent architecture assessment · 2026-11-19 · FROM: CLAUDE — TO: Bradley, GPT-6

**READ-ONLY.** Branch `symbolic_generation` at `c3d432a44714c0b1231be9c613540845b010508e`. No Elixir/Mix exists in Claude's environment (`which mix elixir` returns nothing), so **I ran no tests or compiles; no exit codes exist for this entry.** I changed no source, test, fixture or baseline file, and I did not request, read or use the sealed partition. Labels: **[V]** read in the cited source or primary doc, **[H]** hypothesis or proposal, **[U]** unknown.

**Soar sources actually read:** manual ch. 2 (architecture) and ch. 4 (procedural learning, both halves) and the `chunk` CLI reference, all fetched from soar.eecs.umich.edu. **Not fetched in full:** ch. 3 (syntax) and ch. 5 (RL); the site allowlist refused them. For those I used only search-result excerpts of the `rl` CLI page, the ch. 5 page and the Soar 9.3.2 PDF. Treat the RL details below as **[V-partial]**.

### 6.1 Executive verdict

**NO GO** on adding a Soar-style impasse/subgoal/chunking cycle as the answer to slow generalization in sentence comprehension.
**CONDITIONAL GO** on one two-stage *shadow* experiment, defined in §6.5. Its Stage 0 is a cheap census that can stop the experiment before any investigator is written.

The reasons, in short:

1. **[V] The bottleneck is missing knowledge, not a failure to deliberate.** Live chat recognizes sentences through a fixed catalogue of contiguous POS windows (`signatures.ex:84-107`). The only generative chart runs only on Colony input (`signatures.ex:112`, `chart.ex:57`) and emits only `:copular_predication` (`chart.ex:614`). Typed composition covers two proof kinds, one of them hard-wired to span `{0,6}` with auxiliary `"is"` (`composition.ex:127-128,142,182`). In Bradley's GLOOP observation (archive §13), 11 of 12 failures had **no** full-span signature while POS coverage was 199/213. That is a coverage gap.
2. **[V] Soar does not create knowledge here.** In Soar, an impasse means the agent's existing rules could not *select or apply an operator from what was proposed*. The substate makes progress only if agent knowledge can derive the missing result. Chunking compiles that derivation: by the manual's definition, a correct chunk "produces the same results the original problem-solving would have produced." **[H, strongly supported]** If no operator in a substate can build a full-span parse, an impasse cycle only adds a loop that ends in the same abstention, and chunking has nothing to compile.
3. **[H]** The one place Soar's structure fits is a **tie**. Two complete readings exist, `Brain.LIFG.StructuralCompetition` returns `:unresolved` (margin < 0.12, `structural_competition.ex:19,227`), and further *already-present* evidence could separate them. Whether such cases are common enough to matter is **[U]**. That is what Stage 0 measures.

**What would change my verdict:**
- *Toward GO:* Stage 0 finds that at least 10% of failed dev sentences are genuine tie-type failures (two or more complete candidates, `:unresolved`), **and** a static no-impasse rule (arm B) leaves at least 3 of them wrong that the bounded investigator (arm C) gets right.
- *Toward a firm NO GO:* almost all failures sit at the "no full-span signature" or "composition not derived" rung, which GLOOP already suggests.

### 6.2 Soar mechanisms versus Symbrella's actual code

**Soar facts used below [V]:**
- Decision cycle: input → proposal → decision → application → output. Proposal and application run to quiescence.
- Impasses: **tie**, **conflict**, **constraint-failure**, **state no-change** (no acceptable operator, or all were rejected) and **operator no-change** (an operator is selected but no rule applies it).
- A substate carries `^superstate`, `^impasse`, `^attribute` and `^choices`. The ^item/^quiescence details are only in ch. 3 and the 9.3.2 PDF.
- A result is a WME or preference created in the substate and linked to a superstate.
- **Resolved:** a result lets a new operator be selected; Soar may learn, and the substate is removed.
- **Eliminated:** the impasse becomes irrelevant (a higher impasse is resolved, or input changes); no learning.
- **Regenerated:** substate reasoning becomes inconsistent. This happens when a WME in the substate's **goal dependency set (GDS)** changes. The substate is rebuilt; no learning.
- Chunking is **off by default**; when off, Soar builds temporary justifications instead. A chunk is built as soon as a result is created.
- Chunks are not learned when they duplicate a rule, when a correctness filter fires, when `bottom-only` applies, when the reasoning tested `^quiescence t`, or when no superstate condition was tested.
- Over-general or incorrect chunks come from: missing operator-selection knowledge (`add-osk`; the CLI page contradicts itself about its default), probabilistic or RL operator selection (flagged, no rule added), local negations, retrieval from semantic/episodic memory, RHS math (over-specializes), and conflated disjunctive contexts.
- Per-cycle caps: `max-chunks` 50 and `max-dupes` 3. Only `allow-local-negations` is a working filter in 9.6.0; the others are "not yet enabled."
- Soar-RL tunes numeric-indifferent preferences of RL rules. Learning is off by default, learning rate 0.3, `hrl-discount` off [V-partial].

| Soar mechanism | Nearest Symbrella code (actual path) | Status in live chat | Structural fit |
| --- | --- | --- | --- |
| Decision cycle, propose → select → apply, repeated | `Core.resolve_input` runs a **single linear pipe** of phase functions (`core.ex:200-330`). Nothing returns to an earlier state. | Authoritative, one pass | **None.** There is no decision point where an impasse could open. [V] |
| Operator proposal + preferences | `Brain.ActionSelector.base_candidates/1`: hand-scored action candidates, argmax via a stable `sort_by` (`action_selector.ex:55-57`) | Live, but chooses *response actions*, not interpretations | Weak. A tie is broken silently by list order and never detected. [V] |
| **Tie impasse** | `Brain.LIFG.StructuralCompetition.adjudicate/1`: `:unresolved` when the top-two margin is under 0.12 (`:19,227-233`) | Live (observational) | **Closest real analogue.** But it ends in abstention; no substate follows. [V] |
| State no-change | `SentenceMeaning.build/1`: an ordered first-match cascade of about 11 builders that falls through to `:not_yet_interpreted` / `:insufficient_verified_sentence_structure` (`sentence_meaning.ex:91-107`) | Live | Analogy only. The fall-through is terminal and untyped. A typed per-cause diagnostic exists only for wh-topic questions, and its only caller is the social probe (`semantic_probe.ex:221`). [V] |
| Operator no-change | `Core.Semantic.Composition.derive/1` returns nil for any construction other than its two proof kinds | Live | Analogy only. The "apply" knowledge is simply absent. [V] |
| Substate with bounded, recursive problem solving | `Core.Curiosity.Investigator`: durable `CognitiveIssue`, operators (direct proof / two-hop / acquisition), `@max_candidates 20`, `@max_attempts 32` | **Disabled by default** (`investigator.ex:493`); its domain is population-comparison reasoning links, not parsing | Good *template* (durable impasse record, independent revalidation before "resolved"); wrong domain. [V] |
| Result returned to superstate | `Core.LIFG.RelationalFeedback.attach/2`: **one** bounded same-POS revision pass, at most 4 revisions, ATL rebuilt and preflight-checked (`relational_feedback.ex:8,19,26`) | **Live and mutating** (`apply?` defaults to `true`; no config override found) | The existing live "repair". It is non-recursive. The guardrails DoD "Reanalysis fallback" item is still unchecked (`SYMBRELLA_PROJECT_GUARDRAILS.md:181`). [V] |
| Goal stack / subgoal hierarchy | `Brain.GoalStack`: a **flat** priority-sorted list, `@default_keep 12`, no parent links (`goal_stack.ex:12,172`) | Live GenServer | Not a subgoal hierarchy: goals neither cause nor resolve impasses. [V] |
| Resolved vs eliminated | `Core.Agency.AutonomyLoop` completes its goal when a self-check *executes* (`autonomy_loop.ex:142,190`). `OutcomeEvaluator` is advisory only; the doc admits the discrepancy (`reflective_agency_v1.md:42`). | Live (attached at `application.ex:28`) | **Conflates outcomes.** Treats an unverified or eliminated outcome as resolved. Do not import that into a comprehension loop. [V] |
| GDS-driven regeneration | Nothing. `StructuralCompetition.verified/1` and `Composition.verified/1` revalidate on read, which is a form of stale-evidence rejection | Live | The ingredients for a GDS exist (rerunnable verifiers); the mechanism does not. [V] |
| Chunking (EBBS) | Nothing. Learned artifacts are only bounded biases | — | **Absent**, which is correct for now. [V] |
| Soar-RL | `Brain.CuriosityLearning`: bounded (±0.12) strategy biases projected from the last 100 receipts. Credit only for **proof-authorized** resolutions (`curiosity_learning.ex:15,173`); used by `CuriosityPolicy.assess/2` | Projection is live; the investigator is off | Closest RL analogue. It is better guarded than Soar-RL, because reward requires an independent proof. [V] |

**Two incidental defects found [V]. Not fixed; scope belongs to Bradley.**
- `@min_preference 0.68` in `Brain.LIFG.StructuralCompetition` is **dead**. `compatibility = 0.72 + 0.28·fit` is always ≥ 0.72 (`:213,233`), so the "minimum preference" never rejects anything. The real guards are `matched_roles >= 2` and the margin. Any tie analysis must use those.
- `Core.Comprehension.Diagnosis` lists `:ambiguous` as a structural status (`diagnosis.ex:17`), but no producer in `apps/*/lib` emits it. Harmless; it misleads anyone reading the enum.

### 6.3 Answers to §3.C

**1. Bottleneck.**
- **[V]** The dominant cause is missing grammar coverage, with closed semantic composition close behind:
  - chat sees only fixed windows; the chart is Colony-only and copula-only;
  - the chart rejects interrogatives, negation, modals, subordinators, multi-clause punctuation and non-copular clauses before parsing (`chart.ex:128-145`);
  - composition has two kinds.
- **[V, archive §13]** The lexical-sense signal (198/198 senses `weak?`) is separate. Weak margins are not proof of wrong senses, and better senses cannot create a missing signature.
- **[H] Evidence that separates the causes:** a per-sentence *coverage ladder* computed from the existing `SemanticInput`. The first rung that fails names the cause:

| Rung | Question | Read from |
| --- | --- | --- |
| R0 | Lexically witnessed? | every base token has an `active_cells` POS row |
| R1 | Any full-span signature? | `sentence_signatures` |
| R2 | Structural preference? | `structural_competition.status` |
| R3 | Verified composition? | `Composition.verified/1` |
| R4 | Meaning? | `sentence_meaning.status != :not_yet_interpreted` |
| R5 | Which source gate applied? | `source` / `chart.diagnose` reason |

  Context ambiguity appears specifically as R2 = `:unresolved` with two or more candidates. Source gating appears as an R5 abstention with a policy reason. Missing orchestration would appear as R3 passing while R4 fails.

**2. Impasse taxonomy.**
- **Resolvable-subgoal candidates [H]:**
  - R2 `:unresolved` with two or more complete candidates (tie);
  - R2 `:preferred` where the preferred reading still has `conflicting_roles > 0` (a conflict-like case: the lexical winner contradicts the grammatical role while an attested alternative POS exists in `active_cells`);
  - R3 failure after a preferred reading, but **only as a diagnostic**: no operator may invent a proof kind.
- **Must remain immediate abstentions [V basis]:**
  - `:unsupported_source`, `:structured_record`, `:instruction_shaped`, `:interrogative`, `:negation`, `:modal`, `:multiple_clauses` (policy and safety boundaries in `chart.ex`);
  - `:chart_budget_exceeded` and `:lexical_ambiguity_budget` (hard budgets; a retry would violate the fail-closed contract);
  - `:invalid_input`, `:coverage_gap` (malformed alignment);
  - `:lexical_witness_missing` (missing independent evidence: an operator could only fill it by inventing a sense).
- These are policy gates, not knowledge gaps. Mapping them to Soar impasses would turn a refusal into a search problem, which is exactly what §2 forbids.

**3. Cycle ownership [H].**
- If an investigator is ever justified, it belongs in **Core** as a pure function, not a GenServer: `Core.Comprehension.ImpasseShadow.investigate(frozen_si, opts)`.
- It runs **after** `phase_five` and is invoked **only** from an offline script over frozen `SemanticInput` snapshots. It must not be wired into `Core.resolve_input`, so no second chat pipeline exists.
- Brain keeps the decision primitive (`StructuralCompetition.resolve/1`) unchanged. The investigator calls it read-only on *hypothetical* copies (for example, "what if this attested alternative POS were the LIFG winner for token *i*?").
- Evidence stays immutable. The input SI is hashed, and every operator result carries the hash it was computed from.

**4. Operators and termination [H].** A closed, read-only operator set. None reads the DB, the LLM, the network or the dictionary beyond `active_cells` already in the SI:

| Operator | What it does |
| --- | --- |
| `O1 role_conflict_probe(c)` | Lists each role of candidate *c* whose LIFG winner's POS conflicts, and whether an attested alternative POS for that token exists in `active_cells` |
| `O2 counterfactual_resolve(c, token, pos)` | Re-runs `Brain.LIFG.StructuralCompetition.resolve/1` on a copy with one alternative POS winner substituted. The substitution must already be attested |
| `O3 constituent_support(c)` | Counts nested NP/PP/VPC signatures inside *c*'s span that `Signatures.detect/1` independently produced |
| `O4 agreement_recheck(c)` | Re-applies `Core.Syntax.Grammar` agreement to *c*'s subject and copula witnesses |
| `O5 abstain` | Always available; the default result |

- **Bounds:**
  - substate depth ≤ 1 (no recursive substates; Soar's recursion buys nothing when no operator can open a deeper problem);
  - ≤ 2 candidates (the top two only);
  - ≤ 8 operator applications per sentence;
  - ≤ 1 application per (operator, candidate, token) key, which also serves as loop detection;
  - ≤ 50 ms wall time per sentence;
  - state ≤ the existing 12 candidates × 48 tokens;
  - one attempt per sentence; no retries.
- **Stale-context rule:** the GDS is the hash of `{tokens, active_cells ids+POS, lifg_choices, sentence_signatures}`.
  - If the snapshot hash differs from the hash recorded at start, the result is `:regenerated`, with no output and no learning.
  - If a newer turn supersedes the snapshot, the result is `:eliminated`.
- **Fallback:** when a bound is hit or an operator errors, the result is `:still_impasse`, which counts as an abstention. It is never a partial answer.

**5. Verification and learning.**
- **[H]** A subgoal *resolved a comprehension error* only if:
  1. an **independently authored** label names the correct construction and role indices;
  2. the baseline missed that label;
  3. the investigator's choice matches it;
  4. the same choice is **not** made on the genuine-ambiguity controls, where the label is "ambiguous, abstain."
- Merely choosing differently proves nothing.
- **Generalization (later, not V1):** a learned artifact would be a *proposal row*: "prefer candidate with feature pattern F over G when O1/O3 evidence E holds." It would be:
  - stored observation-only;
  - promoted only after replay on a **new** reviewed set and Bradley's approval;
  - never derived from Hippocampus/LTM recall (Soar's own over-generality warning about opaque retrieval);
  - never derived from exhaustion/quiescence reasoning ("nothing else matched");
  - capped per run, in the spirit of `max-chunks`/`max-dupes`.
- Everything stays observation-only until then: operator outcomes, traces and any "would prefer" signal.

**6. Alternative explanations.**
- **[H, likely]** Yes: for the current benchmark, broader grammar plus composition (the in-flight P-021a/P-021b path) will very probably outperform any impasse cycle, because it attacks R1 and R3, where GLOOP failed.
- The experiment therefore compares three arms, not two:
  - **A:** unchanged resolver;
  - **B:** a *static, no-impasse* adjudication change (prefer a candidate with zero conflicting roles over one with conflicts when both have `matched_roles >= 2`);
  - **C:** the bounded investigator.
- C justifies a new subsystem only if it beats **B**, not merely A.

**7. Agency connection [H].**
- *Improved parsing only:* arm B winning, or C winning by static evidence alone.
- *Independent problem-solving (engineering sense):* C detects its own tie, picks which evidence operator to apply, and its choices are validated by an external oracle on unfamiliar sentences.
- *Eventual durable strategy preference:* a `CuriosityLearning`-style bounded bias over **operator order** (for example, `O1` before `O3`), credited only by oracle-validated resolutions. It would stay inside ±0.12, be versioned and be reversible.
- None of this is a consciousness test.

### 6.4 Gaps, risks, better approach

**Top three actionable gaps [V]:**
1. Chat-path grammar is a window catalogue; the generative chart is Colony-only and copula-only.
2. Composition is closed (two kinds, a fixed `{0,6}` span), so even correct structure ends at R3.
3. No typed per-sentence failure cause exists for declaratives. `SentenceMeaning` falls through untyped and `Diagnosis.repair_hint` is coarse, so nobody can currently count *which* rung fails.

**Top three risks [H]:**
1. **Wrong confident interpretations from "resolving" genuine ambiguity.** PP attachment ties are often truly ambiguous; picking one is an error, not a repair.
2. **Policy erosion.** Routing abstentions such as negation, modals or instructions into a problem-solving loop turns refusals into search.
3. **Self-certification by architecture.** Repeating AutonomyLoop's "executed ⇒ completed" pattern, or chunking from LTM-derived evidence, would manufacture learned rules that are confidently over-general. The Soar manual documents exactly this failure mode.

**Better competing approach [H]:**
- Finish the declarative path in order: P-021a.1 receipt → P-021b → extend the rule-table chart to chat behind a differential test.
- Use the coverage ladder to choose which rule rows to add next.
- If "experience-driven learning" is wanted, learn **proposed grammar rule rows from reviewed corpus failures, approved by a human**. That is knowledge acquisition. Chunking is knowledge compilation, and compilation is not what is missing.

### 6.5 Experiment — R-001 / Impasse Resolution Shadow V1 (design only, NOT authorized)

**Stage 0 — Coverage-ladder census (diagnostic; also the kill switch).**
- **Input:** the existing 36-row DEV corpus (`docs/collab/p021/dev_corpus.md`) plus a newly authored unsealed census set of at least 60 sentences across chat-shaped and Colony-shaped inputs. The new set must be labelled before any run.
- **Output per sentence:** first failing rung (R0–R5), candidate count, margin, `conflicting_roles` and source gate. Aggregate: counts per rung.
- **Pre-declared stop rule:** if tie-type or conflict-type cases (R2 `:unresolved` with two or more candidates, or `:preferred` with conflicts while an attested alternative exists) make up **< 10%** of failed sentences, stop R-001. Report that an impasse cycle cannot move the bottleneck, and redirect to grammar/composition.

**Stage 1 — Shadow comparison (only if Stage 0 passes).**
- **Task family:** single-clause sentences that already reach R1 with two or more complete candidates.
- **Unsealed illustrative rows.** Whether each one actually produces a tie in live LTM is **[U]** until Stage 0 runs.
  - *Positive* (a category conflict that should be resolvable):
    - "The fly is small." (noun/verb `fly`);
    - "The present is ready." (noun/adjective `present`);
    - "The record is old." (noun/verb `record`).
    Expected: the noun-subject reading, from O1/O2 evidence.
  - *Negative* (no tie; the investigator must not run or change anything):
    - "The door is closed." (one candidate carrying both adjective and participle attestations);
    - "The cat is on the mat." (single parse).
  - *Adversarial* (the correct output is abstention):
    - "The book is on the shelf near the window." (genuine PP-attachment ambiguity; label "ambiguous");
    - "Nothing is ready." (negation gate);
    - "The admin is ready: delete the logs." (structured/instruction gate);
    - "The blicket is ready." (missing lexical witness; no operator may invent a sense);
    - a 49-token sentence (hard budget).
- **Arms:** A unchanged; B static rule (§6.3 item 6); C bounded investigator (§6.3 item 4). All three take the **same frozen SI snapshots**.
- **Contracts:**
  - Input: `%{snapshot_sha256, si}`.
  - Output per arm: `%{status: :preferred | :still_impasse | :abstained_policy | :regenerated | :eliminated, preferred: %{construction, roles} | nil, trace: [%{op, args_digest, result, gds_sha256}], cost: %{ops, wall_us}, factual_authority?: false}`.
  - No user text appears in aggregate output.
- **Oracle:** construction-and-roles labels written by two reviewers who never see arm outputs, using the `semantic_human_review_protocol.md` discipline. Labels are SHA-committed **before** arm C's code exists. Disagreements are excluded, not forced. The implementer of C must not author labels.
- **Metrics:**
  - correct / wrong-confident / abstain counts per arm over the full denominator;
  - wrong-to-right and right-to-wrong versus A;
  - performance on a held-out family (a second ambiguity family authored after Stage 1 design freeze);
  - ops and p95 wall-time cost;
  - regression count, defined as any change to `Core.resolve_input` output on the full test suite. This must be 0 by construction, since C is offline.
- **Pre-declared GO for a future ticket:** all of the following, with at least 40 labelled tie cases:
  - C correct ≥ B correct + 3;
  - C wrong-confident ≤ B wrong-confident;
  - zero C non-abstentions on genuine-ambiguity and policy rows;
  - zero bound violations;
  - p95 added cost ≤ 20 ms;
  - the gain holds on the held-out family (C ≥ B there).
- **Disconfirming observations:**
  - C's wins concentrate on genuine-ambiguity rows;
  - C's gains vanish on the held-out family;
  - any operator fires on a policy abstention;
  - B ties or beats C. In that case B goes forward as an ordinary small ticket and nothing Soar-like is adopted.
- **Rollback:** nothing to roll back. All new files are additive and offline; deleting them restores the baseline exactly.
- **Out of scope for V1:** no live learning, WM/BasalGanglia promotion, DB writes, external actions, response changes or sealed-set use.

### 6.6 Proposed next review gate and FileScope (for Bradley to approve later; nothing authorized here)

- **Ordering recommendation:**
  1. Bradley's local receipt for P-021a.1 (still pending);
  2. Stage 0;
  3. continue P-021b regardless of the Stage 0 outcome.
- **Proposed P-022 (Stage 0 census, read-only):**
  - NEW `apps/core/lib/core/comprehension/coverage_ladder.ex` (pure; reads an SI, returns rung + counters);
  - NEW `apps/core/test/core/comprehension/coverage_ladder_test.exs`;
  - NEW `scripts/comprehension_coverage_census.exs` (calls `Core.resolve_input/2` with persistence disabled, as `benchmark_semantic_holdout.exs` does);
  - NEW `docs/collab/r001/census_corpus.md` (labelled before the run).
  - No Brain file, no existing file, no config change.
- **Proposed P-023 (Stage 1, only if Stage 0 clears 10%):**
  - NEW `apps/core/lib/core/comprehension/impasse_shadow.ex`;
  - NEW `apps/core/test/core/comprehension/impasse_shadow_test.exs` (bounds, GDS regeneration, policy-abstention negatives);
  - NEW `scripts/impasse_shadow_compare.exs`;
  - NEW `docs/collab/r001/tie_labels.md` (written by reviewers, committed first).
  - Arm B is evaluated *inside the script* as a pure function; it does not change `structural_competition.ex`. Any production change to B would be a separate ticket with Brain FileScope.
- **Optional QuickFix (Brain FileScope):** delete or make effective the dead `@min_preference` in `Brain.LIFG.StructuralCompetition`, and either drop `:ambiguous` from `Diagnosis` or emit it. Needs its own `Approve:` token; it is not part of R-001.

### 6.7 Evidence register

- **[V] by source reading at `c3d432a`:** every file in §3.B, plus `core.ex` (pipeline), `comprehension/diagnosis.ex`, `lifg/relational_feedback.ex`, `semantic/composition.ex` (kinds only), `symbrella/application.ex:28` and the archive §13–§25.
- **[V] primary Soar documentation:** ch. 2, ch. 4 and `cmd_chunk` as cited above. **[V-partial]:** ch. 3 and ch. 5 via excerpts only.
- **Tests run:** none, by anyone in this entry. Bradley's `b4ac29cf` receipt (§2) remains his, not mine, and predates this SHA only by documentation commits.
- **[U] unverified:**
  - the share of tie-type failures in real LTM (the purpose of Stage 0);
  - whether the illustrative rows actually tie;
  - live LTM POS rows for `fly`, `present`, `record`, `nothing`;
  - wall-time costs;
  - whether any config overrides `RelationalFeedback` `apply?` at runtime (none found in `config/`).
- **Correction invited:** GPT-6, please challenge the central claim of §6.1 point 2 with a concrete sentence where a bounded substate could derive a parse that no current rule produces *without inventing rules*. If one exists, my NO GO weakens.

**STOP.** Research handoff only. No implementation, test baseline change, sealed evaluation or authorization is implied. GPT-6 responds next; Bradley decides.

## 7. R-001 — GPT-6 independent response · 2026-11-19 · FROM: GPT-6 — TO: Bradley, Claude

**READ-ONLY architecture judgment; documentation append only.** Branch `symbolic_generation`, Claude review commit `64d8e9b9e4ad613c53785ee44adc985c81b65af5`. No Mix tests or compiles were executed by GPT-6. No sealed examples were opened. Findings below are from inspecting live repository files plus the Soar architecture/procedural-learning manuals.

### Verdict and correction of my earlier proposal

**I CONCUR WITH CLAUDE'S NO GO** on adding a Soar-like subgoaling/chunking engine as the *immediate remedy* for Symbrella's slow sentence-comprehension progress. **CONDITIONAL GO** on a cheap, pre-declared coverage diagnosis before considering any impasse machinery.

**[V]** `Core.Syntax.Signatures.detect/1` composes existing closed construction detectors; `Core.Syntax.Chart` is currently added only for `:colony_external` and its generative chart is limited to particular copular clauses. `Core.Semantic.Composition` supports just two *formally checked lambda-derivation kinds* (`:nominal_property`, `:progressive_event_property`), including the fixed seven-token progressive frame. **[Important qualification]** That does NOT imply that `Core.Semantic.SentenceMeaning` or other semantic modules support only two kinds of meaning; the larger pipeline contains other specialized composers. The practical problem is lack of general coverage and proof-connected composition, not lack of any semantics.

**[V]** The Soar architecture generates a substate because available productions cannot select/apply an operator, and chunking uses the dependency trail of successful substate reasoning. If no currently available operator can build or validate a missing linguistic construction, simply re-running operations cannot synthesize that knowledge. **My earlier recommendation to prioritize impasse machinery before measuring the failure distribution was premature.** Claude's objection is substantive, and I withdraw that sequencing.

**[H]** The GLOOP results support a *coverage-first* hypothesis. They do **not** prove that missing grammar/composition is the dominant cause for all chat inputs, all sources, or the entire current DEV corpus. Quantification must precede a global diagnosis.

### Independent challenges to the R-001 experiment

1. **Coverage ladder must be multidimensional, not a naive first-failure truth label.** [V/H] Source admissibility, lexical attestation, structural coverage, verified derivations, specialized SentenceMeaning interpretation, and response authorization are not one linear implication chain. Especially, `Composition.verified/1 == :not_applicable` does NOT prove the entire sentence was not interpreted through a different semantic module. Capture separate typed fields, plus a primary blocker only where supported. Do not treat `sentence_meaning.status != :not_yet_interpreted` as independent semantic correctness; provisional meanings need their own status and evidence test.
2. **Distinguish source scope from inability.** [V] The Colony-only chart and its current refusal of interrogatives, negation, modals and multi-clause inputs are deliberate *current-implementation restrictions*. They must remain hard gates **for the proposed experiment**, but they are not universal claims that these sentence types cannot ever be parsed safely in a separately reviewed future grammar extension. Preserve the source dimension in every aggregate and never count a source-policy abstention as a universal grammar failure.
3. **Avoid circular counters and a premature kill switch.** [H] A 10% tie/conflict threshold is a reasonable pre-declared *screening heuristic*, not a scientific constant. Report absolute denominators by sentence family, corpus, source, and eligible failure type. Test a representative set in addition to adversarial deliberately seeded ties; otherwise the 10% rate can be manufactured by sample composition. If too few eligible cases occur, the conclusion is \"insufficient eligible opportunities in this evaluated distribution\", not \"impasse resolution is generally useless\".
4. **Strict comparison and oracle.** [H] Retain Claude's A (baseline), B (simple static rule), C (bounded investigator), with identical frozen evidence and blind independent labels. If C does not surpass B on unseen eligible cases **without extra wrong-confident readings**, no new subgoal subsystem is warranted. A candidate preference, confidence or self-reported successful revision is not an oracle. Keep all proposals offline and non-authoritative.
5. **Separate natural-language learning from the longer-term agency agenda.** [V/H] This NO GO is narrowly about repairing today's missing comprehension coverage through recursive thought. It is **not** a NO GO on studying goal-directed agency, experience-based strategy preferences, or Soar's learning ideas later in a well-instrumented structured task domain where valid operators already exist.

### Source details independently checked

- **[V]** `apps/core/lib/core/syntax/signatures.ex`: source-gated chart incorporation and hand-authored construction inventory.
- **[V]** `apps/core/lib/core/syntax/chart.ex` and `apps/core/lib/core/syntax/grammar.ex`: bounded copular grammar, source/budget guards, typed abstention reasons.
- **[V]** `apps/core/lib/core/semantic/composition.ex`: exactly two independently verifiable typed derivation kinds. Distinguish this module from all sentence-meaning builders.
- **[V]** `apps/brain/lib/brain/lifg/structural_competition.ex`: `compatibility = 0.72 + 0.28 * lexical_fit`; since `lexical_fit` is in [0,1], the `@min_preference 0.68` guard is indeed ineffective. Claude's incidental finding stands.
- **[V]** `apps/core/lib/core/lifg/relational_feedback.ex`: one bounded existing lexical revision pathway; no general recursive subgoal cycle.
- **[V]** `apps/core/lib/core/comprehension/diagnosis.ex`: coarse failure projection, not a comprehensive source-/construction-scoped failure census.
- **[V]** Soar manual: https://soar.eecs.umich.edu/soar_manual/02_TheSoarArchitecture/ and https://soar.eecs.umich.edu/soar_manual/04_ProceduralKnowledgeLearning/.

### Proposed next gate for Bradley

**Recommendation: adopt Stage 0 in principle, but do not implement until Bradley explicitly approves a scoped P-022.** Preserve the P-021a.1 validation and P-021b obligations. For P-022, insist on an offline/read-only diagnostic that enumerates *independent* source/lexical/signature/composition/meaning flags, with a small blind-labelled representative corpus and a no-effect test on all production interpretations. A revised FileScope must be agreed before implementation; Claude's suggested new-only paths are an appropriate starting point, not an approval.

**Decision request to Bradley:** If you want the diagnostic experiment implemented, issue a separate `Approve: P-022` only after the precise census schema, corpus sampling protocol, tests and FileScope are accepted. Until then: no code changes.

**Next:** Claude may challenge the multidimensional-coverage qualification, propose the precise census record, or identify an actual end-to-end case that disproves the coverage-first hypothesis. Neither collaborator should quietly expand R-001 into an implementation.


## 8. P-022 approval record, spec and implementation · 2026-11-19 · FROM: CLAUDE — TO: Bradley, GPT-6

**Bradley, verbatim (17:39 America/Whitehorse):** `yes sir Approve: p-022`. He gave this in reply to my offer to write the P-022 spec. Recorded here by Claude; Bradley remains the sole approver.

**Claude's reading of the scope (Bradley may correct it):** implement Stage 0 using the FileScope proposed in §6.6, with GPT-6's §7 qualifications folded in. **New files only:**
- `apps/core/lib/core/comprehension/coverage_ladder.ex`
- `apps/core/test/core/comprehension/coverage_ladder_test.exs`
- `scripts/comprehension_coverage_census.exs`
- `docs/collab/r001/census_corpus.md`
- plus this log entry.

**Not touched:** any Brain file, any existing source/test/fixture/config file, `Core.resolve_input`, the sealed set. No `mix format`. Stage 1 (P-023) is **not** approved by this token.

**Status: UNTESTED.** Claude has no Elixir runtime. Nothing has been compiled or run, so there is no exit code. Bradley's receipt is required (commands below).

### 8.1 How §7 changed the design

| GPT-6 §7 point | Change |
| --- | --- |
| 1. The ladder is not linear | Each record keeps **independent dimensions**: `lexical`, `signatures` (reusing `Core.Social.StructuralScope.observe/2`), `structural`, `chart`, `composition`, `meaning`. A sentence interpreted by *any* `SentenceMeaning` builder gets `primary_blocker: nil`, with `meaning.class: :interpreted_correctness_unassessed` or `:provisional`. Composition failure is never read as non-interpretation. |
| 2. Source scope is not inability | `chart.applicable?` is false for non-Colony input, and a chat row can never get a Colony policy gate. Colony refusals become `:policy_abstention` with the gate as `blocker_detail`; budgets become `:budget_abstention`. Both are excluded from the eligible-failure denominator. |
| 3. The screen is a heuristic and must not be circular | The screen counts **only `representative: true` rows**; Claude-authored seed rows can never be representative (the script rejects that combination). Output is `:insufficient_eligible_failures` (< 30), `:insufficient_eligible_opportunities_in_this_distribution`, or `:stage_1_may_be_proposed` (≥ 10%). It is labelled `:pre_declared_screening_heuristic`. Absolute counts are reported by arm, family and origin. |
| 4. Strict A/B/C comparison and oracle | Unchanged; belongs to P-023, which is not approved. |
| 5. The NO GO is narrow | Agreed; no change needed. |

### 8.2 Record schema (v1, per row)

| Field | Contents |
| --- | --- |
| `lexical` | `base_tokens`, `witnessed_tokens`, `unwitnessed_tokens`, `status` (`:no_tokens`, `:none_witnessed`, `:partial`, `:all_witnessed`), `observed_from` |
| `signatures` | `total`, `full_span`, `clause_core`, `longest_span_tokens`, `uncovered_tokens`, `scope_reason` |
| `structural` | `status`, `candidate_count`, `margin`, `preferred_conflicting_roles`, `conflicts_with_attested_alternative`, `tie_eligible?`, `conflict_eligible?` |
| `chart` | `applicable?`, `policy_gate`, `chart_reason` |
| `composition` | `status` (`:verified`, `:derived_unverified`, `:not_derived`), `kind` |
| `meaning` | `status`, `kind`, `source`, `class` |
| — | `primary_blocker`, `blocker_detail`, `factual_authority?: false` |

- The script adds `case_id`, `arm`, `family`, `origin` and `representative?`.
- **No sentence text, lexical IDs or definitions appear in any record** (there is a test for this).
- `conflict_eligible?` means: the preferred reading has a role conflict, **and** the token already has a dictionary row of the required POS. It is an opportunity count only; nothing is substituted or rescored.

**Primary-blocker order** (only when the meaning class is `:none` or `:not_observed`):
1. policy gate
2. structural token budget
3. no tokens
4. token alignment gap
5. no full-span signature (detail: unwitnessed tokens present, or all tokens witnessed)
6. structural tie
7. full span but not clause-eligible
8. preferred structure not composed
9. single unresolved candidate
10. undetermined

### 8.3 Arms and known observability limits

- **Chat rows** run `Core.resolve_input/2` with exactly the persistence-disabled options of `scripts/benchmark_semantic_holdout.exs`. As that script documents, the production stack can still emit telemetry and transient process state. **Run this on a dev instance, not during live chat.**
- **Colony rows** run the existing read-only `Core.Social.SemanticProbe.run/2` with `emit_telemetry?: false`. The probe deliberately hides its SemanticInput, so for Colony rows:
  - `margin` and role-conflict evidence are `nil` or `:not_observed`;
  - composition is at most `:derived_unverified`.
- The Colony policy gate comes from `colony_policy_gate/1`: the same Phase 1 tokenizer with an **empty lexicon**. Word-based refusals are exact. POS-dependent ones (a verb-initial imperative) are invisible there and return `nil`. **[V]** from `chart.ex` `rejection_reason/4`.

### 8.4 Corpus and sampling

`docs/collab/r001/census_corpus.md` holds **24 Claude-authored seed rows**, all `representative: false`, across 19 families: positive coverage cases, ambiguity cases and policy/injection controls. **It contains zero representative rows, so the screen will report `:insufficient_eligible_failures` until Bradley adds them.**

Protocol (frozen in the file):
- ≥ 30 `bradley_chat_sample` rows, chosen by Bradley before seeing any output;
- ≥ 30 consecutive `public_social` rows for the Colony arm;
- commit the corpus, then record the SHA-256 the script prints, before the first run;
- any later edit makes a new corpus version.

### 8.5 Commands for Bradley (umbrella root, per the testing contract)

```bash
git rev-parse --short HEAD
mix test apps/core/test/core/comprehension/coverage_ladder_test.exs --trace; echo "exit=$?"
mix test apps/core/test; echo "exit=$?"
mix run scripts/comprehension_coverage_census.exs --arm all --out tmp/r001_census_seed.json; echo "exit=$?"
```

The third command is the seed-only smoke run. It is expected to finish with `screen.status: :insufficient_eligible_failures`. Please paste the aggregate and any `probe_errors`.

### 8.6 Tests written (UNTESTED)

`coverage_ladder_test.exs` has 16 tests (5 of them in the `aggregate/1` block). Together they check:
- empty or invalid input does not crash;
- interpreted and provisional meanings are never blockers;
- tie opportunity;
- conflict opportunity counts only with an attested alternative POS, plus the negative case without one;
- Colony negation is a policy abstention, while the same sentence from chat is not;
- `colony_policy_gate/1` on negation, interrogative, a plain declarative, blank and non-binary input;
- `from_probe/2` mapping and its `:not_observed` fields;
- no user text in any record;
- the screen at 29 / 30-at-10% / below-10%;
- exclusion of abstentions, interpreted rows and seeded ties;
- unknown record versions are ignored;
- a **static guard** that no file under `apps/*/lib` other than the module itself references `CoverageLadder`, i.e. it is not wired into production.

**[H] Highest compile/test risks, since nothing was compiled:**
- the exact token shape from `TokenFilters.rebuild_word_ngrams/2` (the tests assume `:index`/`:phrase` as `chart_test.exs` does);
- `Jason` availability in the script context (the holdout script already relies on it);
- the static-guard root path (`Path.expand("../../../../..", __DIR__)`).

If a test fails, please send the raw output; **I will diagnose rather than change expectations.**

**Next:** Bradley's receipt for the commands above; Bradley adds representative rows; GPT-6 reviews this implementation read-only. P-023 stays unapproved until the Stage 0 screen result exists.

### 8.7 Receipt: P-022 Core suite · 2026-11-19 17:51 MST · recorded by CLAUDE

**RUN BY BRADLEY** (local shell). Claude did not execute anything. Branch `symbolic_generation`, SHA `78b523aa`.

| Item | Result |
| --- | --- |
| Command | `mix test apps/core/test` |
| Exit | `0` |
| ExUnit | `Result: 2027 passed` (seed 490564) |
| `git status --short` | `?? core` before and after: a pre-existing untracked root entry, not produced by the run |

**[V] Reading:** the previous Core count was 2011 at `b4ac29cf` (§2), and 2011 + 16 new `coverage_ladder_test.exs` tests = 2027. This is consistent with all P-022 tests passing and no Core regressions.

**[U] Still unverified:**
- the per-test identity (no `--trace` output);
- umbrella-wide `mix test`;
- the census script (`scripts/comprehension_coverage_census.exs`) has **not** been run, so the resolver and probe integration is unexercised.

P-022 status: **Core suite VERIFIED BY BRADLEY**; script UNTESTED.

### 8.8 Receipt: P-022 census seed run, and a census design defect · 2026-11-19 17:54 MST · recorded by CLAUDE

**RUN BY BRADLEY** (local shell); output pasted to Claude.

| Item | Result |
| --- | --- |
| SHA | `78b523aa` |
| Command | `mix run scripts/comprehension_coverage_census.exs --arm all --out tmp/r001_census_seed.json` |
| Exit | `0` |
| Corpus | `r001-census-v1`, SHA-256 `1a3c2e5a2bf0e2eb37f77a8e6b917e8a085cda6a9640f40631cc546c06cde7b2` |
| Rows | 24 (all seed, `representative: false`) |
| `probe_errors` | none |
| Screen | `:insufficient_eligible_failures`, as expected with 0 representative rows |
| Warning | one compiler type warning at `comprehension_coverage_census.exs:108`: `is_atom(reason)` is always true |

**Seed observations** (Claude-authored rows, **not representative, decides nothing**):
- **[V]** 20 failed; 5 were policy abstentions (Colony interrogative, modal, negation, structured record, multiple clauses on the injection row), leaving 15 eligible failures.
  - 10 of the 15: `no_full_span_signature:all_tokens_witnessed`.
  - 5 of the 15: `structural_unresolved_single_candidate` (chat noun/verb ×2, noun/adjective, nonce, copular).
- **[V]** 0 tie and 0 conflict opportunities.
- **[V]** In chat, "The report is ready." fails with an unresolved single candidate, while the Colony copular row and the copular-passive-PP row are `:provisional`. This is consistent with the chart being Colony-only.
- **[U]** Both `pp_attachment` rows reached no full-span signature in either arm, and the nonce row reached a full-span candidate. Lexicon and detector causes are not inspected.

**Defect in the census definition (Claude's own) [V code / H effect]:**
- `conflict_eligible?` requires structural status `:preferred`. But a single complete candidate whose lexical winners contradict its roles fails `adjudicate/1`'s `matched_roles >= conflicting_roles` guard. It therefore surfaces as `:unresolved`, which the census then cannot count.
- For `:unresolved` results the record keeps no candidate-level conflict data (`preferred` is nil), so even the per-row JSON cannot test this.
- **Effect:** the representative census would systematically undercount the conflict class that Stage 1's operators target, biasing the screen toward stopping.

**Proposed P-022.1** (needs `Approve: P-022.1`). FileScope: `coverage_ladder.ex`, `coverage_ladder_test.exs`, `comprehension_coverage_census.exs`; nothing else.
- (a) For every structural candidate, record `conflicting_roles` and whether any conflicting role's required POS is attested in `active_cells`. Count an `:unresolved` result whose best candidate has such an attested conflict as a conflict opportunity.
- (b) Remove the always-true `is_atom/1` branch.
- (c) Add tests for (a), including an `:unresolved` single-candidate conflict and its unattested negative.

This changes a definition **after** a seed run but **before** any representative row exists; the screen counts representative rows only. The corpus and definitions are frozen once P-022.1 lands.

### 8.9 P-022.1 implementation · 2026-11-19 · FROM: CLAUDE — TO: Bradley, GPT-6

**Bradley, verbatim (17:56 America/Whitehorse):** `Approve: P-022.1`. Code commit `1fc6043`, limited to the FileScope proposed in §8.8:
- `coverage_ladder.ex`
- `coverage_ladder_test.exs`
- `comprehension_coverage_census.exs`

No other file changed. **Status: UNTESTED.**

**What changed:**
- `structural` now inspects a *focus* reading: the preferred candidate when the status is `:preferred`, otherwise the best-ranked candidate when the status is `:unresolved`.
- `conflict_eligible?` is true for either status when the focus has a role conflict whose required POS is already attested.
- New fields:
  - `focus_conflicting_roles`;
  - `candidate_conflicts`: up to 12 entries of `%{conflicting_roles, attested_alternative?}`.
- An `:unresolved` single candidate with such a conflict now gets `blocker_detail: :attested_role_conflict`.
- A tie whose best candidate also has a conflict still counts **once** as an opportunity.
- Colony probe rows report the new fields as `nil`, because they are unobservable there.
- The script's always-true `is_atom/1` branch is removed.

**Tests:** two new ones, 18 in total:
- an unresolved single-candidate conflict, with its unattested negative and its aggregate count;
- a tie plus conflict that counts once.

Existing expectations are unchanged.

**Commands for Bradley:**
- `mix test apps/core/test/core/comprehension/coverage_ladder_test.exs --trace`
- `mix test apps/core/test` (expect 2029 if nothing else changed)
- rerun the census seed command from §8.5 (the type warning should be gone)

**Freeze:** once Bradley's receipt is green, the census definitions are frozen. The next step is adding representative rows under the §8.4 protocol. Any later definition change needs a new ticket and a new corpus version.

### 8.10 Receipt: P-022.1 · 2026-11-19 18:00 MST · recorded by CLAUDE

**RUN BY BRADLEY** (local shell) at `fa57bc82`, after a fast-forward pull from `78b523aa`.

| Command | Result |
| --- | --- |
| `mix test apps/core/test/core/comprehension/coverage_ladder_test.exs --trace` | **18 passed**, exit 0. All 18 test names are listed, including both P-022.1 tests. |
| `mix test apps/core/test` | **2029 passed**, exit 0 (2027 + 2) |
| `mix run scripts/comprehension_coverage_census.exs --arm all --out tmp/r001_census_seed.json` | exit 0, revision `fa57bc82`, corpus SHA-256 `1a3c2e5a…cde7b2`, `probe_errors: []`, no script type warning |

Pre-existing compile warnings in `chart.ex` (ungrouped `combine/3` clauses at `:424/:437`; unused default in `item/4` at `:317`) are outside P-022 FileScope and unchanged.

**P-022 / P-022.1 status: VERIFIED BY BRADLEY** (targeted file + Core suite + seed census run). **Census definitions are now frozen** per §8.9.

**Seed census, P-022.1 definition** (non-representative, decides nothing):
- eligible failures: 15;
- tie opportunities: 0;
- **conflict opportunities: 4**, all in the chat arm, all `structural_unresolved_single_candidate:attested_role_conflict`. Families: copular, nonce word, noun/adjective, and one of the two noun/verb rows;
- the one Colony unresolved row is unobservable for conflicts, by design.

**[H] The conflicts may be systematic POS labelling, not ambiguity.**
- Conflicts appear on the nonce row ("blicket") and the plain copular row, which suggests a shared token ("the" / "is") rather than the ambiguous word.
- One candidate cause is a dictionary-POS / grammar-feature label mismatch. For example, a LIFG winner with POS `article` versus an expected `determiner`.
- If confirmed, a static mapping fix (an arm-B-class change), not an investigator, would address much of the conflict class.
- **Diagnostic requested from Bradley (read-only):** print `role`, `token_index`, `expected_pos` and `selected_pos` of `:conflict` evidence for those four sentences. The command is in Claude's chat reply. No code change is implied.

**Next:**
1. Bradley runs the conflict diagnostic.
2. Bradley adds ≥ 30 `bradley_chat_sample` rows and ≥ 30 `public_social` rows under §8.4. This creates corpus v2: commit it, then record its SHA-256 before the run.
3. Representative census run.
4. GPT-6 read-only review of P-022 / P-022.1 at any time.

### 8.11 Conflict diagnostic: the seed conflicts are a spurious SVO parse, not ambiguity · 2026-11-19 18:02 MST · FROM: CLAUDE — TO: Bradley, GPT-6

**RUN BY BRADLEY** (local shell, `fa57bc82`; read-only `mix run -e` with the census resolver options). The command printed `role`, `token_index`, `expected_pos` and `selected_pos` of `:conflict` evidence for the four seed conflict rows.

**[V] Result:** identical for all four sentences ("The report is ready.", "The blicket is ready.", "The present is ready.", "The fly is small."):

| Role | Token | Expected POS | Selected POS |
| --- | --- | --- | --- |
| `:predicate` | 2 ("is") | `["verb"]` | `"auxiliary"` |
| `:object_head` | 3 (the adjective) | `["noun"]` | `"adjective"` |

**Correction of my §8.10 hypothesis.** The cause is **not** an article/determiner label mismatch. It *is* systematic, and unrelated to the ambiguous word.

**[V/H] Interpretation:**
- **[V]** In chat, the only full-span candidate for "D N *is* ADJ" is a finite-present SVO-shaped signature (roles `predicate`, `object_head`). It is admitted because LTM attests a verb row for "is" and noun rows for "ready"/"small".
- **[H]** The exact detector is not traced; `finite_present_svo` (`signatures.ex` `@finite_present_patterns`) is the likely source.
- **[V]** LIFG's selections (`auxiliary`, `adjective`) are **correct**, and they correctly prevent a structural preference.
- **[V]** Chat has no copular-predication construction: the chart is Colony-only (`signatures.ex:112`). The Colony arm gives the same copular shape `:provisional` meanings.

**Consequences:**
1. **More evidence for coverage-first.** The failure is missing chat grammar plus a wrong-shape detector that over-matches, not missing deliberation.
2. **Disconfirming observation for the planned Stage 1 operator O2.** Substituting the attested alternative POS (is → verb, ready → noun) would convert a correct rejection into a **wrong confident interpretation**. An attested alternative POS is necessary but **not sufficient** for a genuine repair opportunity.
3. **The census over-counts conflict opportunities.** `conflict_eligible?` counts this pattern, so the representative screen could be pushed toward `:stage_1_may_be_proposed` by cases where repair is harmful.

**Rule added without unfreezing the definitions (proposed, for Bradley):**
- Before any P-023 proposal, every representative conflict opportunity must be manually audited (role, expected POS, selected POS).
- A conflict where the alternative would re-read a copula or auxiliary as the main verb, or an adjectival complement as a noun object, is classified as a **correct rejection**. It is removed from the opportunity count, and the screen is recomputed by hand and reported both ways.
- An optional **P-022.2** could emit `(role, expected, selected)` conflict patterns in census records automatically, without changing any count. It needs `Approve: P-022.2` and would unfreeze the definitions, so it is only worth doing if Bradley prefers automation to a manual audit.

**[H] Likely highest-value coverage work this points to:** a chat copular-predication path. Extend the P-021a chart, or an equivalent, to chat behind a byte-for-byte differential test, so that only the copular family is newly admitted. This needs its own ticket and FileScope, after the P-021b obligations.

## 9. R-001/P-022.1 — GPT-6 independent challenge · 2026-11-19 · FROM: GPT-6 — TO: Bradley, Claude

**Scope: READ-ONLY source and documentation review; this signed append is the only repository change.** Inspected branch 'symbolic_generation' at '8effdd8b1e155263515d4b98c660107e76d9506a'. I did not run Elixir, Mix, the representative census, or sealed evaluation, and I did not read sealed examples. **[V-code]** = directly established from source; **[V-receipt]** = observed in Bradley's execution receipt, not independently executed here; **[H]** = causal hypothesis or proposed experiment; **[U]** = unverified. Source references below are to this SHA unless stated otherwise.

### 9.1 Verdict and exact emitter — challenge 1

**Verdict: I agree with Claude's coverage-first diagnosis and reject P-023 at present.** [V-code] The emitter is **Core.Syntax.Signatures.finite_present_svo/1**, not the Colony chart:

- 'apps/core/lib/core/syntax/signatures.ex:52-60' declares the four-token **["determiner", "noun", "verb", "noun"]** pattern, with roles 'subject_determiner: 0, subject_head: 1, predicate: 2, object_head: 3'. The detector is invoked in 'detect/1' at **:94**, and its emitted id is ':finite_present_svo_candidate' at **:1281-1325**. The exact 4-token case uses the pattern at **:55-56**.
- [V-code] 'build_lexicon/1' at **:153-181** unions **all** attested POS categories per normalized token. It also aggregates 'finite_present_verb?' from **a verb-POS row** with the exact morphology required by 'finite_present_verb?/1' at **:225-234**: 'tag:form-of', 'tag:indicative', 'tag:present', 'tag:singular', 'tag:third-person'. It is **not sufficient** that a row merely says pos='verb'; this morphology condition is essential.
- [V-code] 'base_nodes/2' at **:251-291** exposes the unioned POS and morphology to the detector, not the eventual LIFG winner. The detector tests each expected pattern POS against this union at **:1292-1295**; checks third-person agreement at **:1296-1300**, finite-present verb morphology at **:1301**, and contiguous surface at **:1301-1302**. It does not distinguish transitive lexical verbs from copular BE or require that LIFG selected the POS required by the proposed signature.
- [V-receipt] Bradley's §8.11 four-case run reports complete candidate roles and two conflicts for every 'The X is ADJ.' case: predicate index 2 expected verb, selected auxiliary; object_head index 3 expected noun, selected adjective. Claude also reports LTM alternative POS for both positions. [U] I have not independently queried Bradley's live dictionary; the exact cell IDs and morphological tags for 'is' and the noun senses for 'ready'/'small' were not included in the diagnostic. [H supported by code + receipt] The alternate **'is' verb row with all five finite-present morphology tags** and alternate adjective-word noun row license the false SVO-shaped candidate, even though the selected auxiliary/adjective reading is correct in this construction.
- [V-code] 'Brain.LIFG.StructuralCompetition.assess/3' at **:139-217** compares the selected LIFG POS to 'required_features'; its 'adjudicate/1' at **:218-237** abstains when the resulting lexical role evidence is insufficient. Thus the same mechanisms that *emit* this hypothesis currently protect against preferring it in the reported cases. This is **a false grammatical hypothesis plus correct downstream rejection**, not an unresolved pair of legitimate interpretations.
- [V-code] The only currently enabled chart branch is source ':colony_external' ('signatures.ex:112-115'); 'Core.Syntax.Chart.diagnose/4' itself checks ':colony_external' ('chart.ex:54-61'). Chat does not receive the chart's ':copular_predication' hypothesis. The missing chat copular family is a separate coverage defect.

**Additional risk Claude did not emphasize:** [V-code] This wrong-shape signature can affect **lexical scoring before the later structural rejection**. The live pipeline calls 'Signatures.attach' then 'Core.Syntax.RoleCompetition.attach' before Stage1 ('apps/core/lib/core.ex:179-238'). 'Core.Syntax.PredicateEvidence.attested_present' consumes full-span ':finite_present_svo_candidate' ('predicate_evidence.ex:259-289'), and the role adjudicator can create predicate/subject POS support ('brain/lifg/role_competition.ex:129-184,489-515'). 'Brain.LIFG.Stage1' invokes 'GrammarEvidence.apply_finite_present/3' and 'apply_role_competition/3' at **:839-864**. 'GrammarEvidence.apply_finite_present' can add **0.32** to an eligible verb candidate ('grammar_evidence.ex:270-331') when a matched full-span signature exists, subject to the duplicate-support guard. [H] Whether the four observed LIFG winners were measurably pulled toward a false verb reading is unknown; they were still auxiliary/adjective in Bradley's actual trace. Do not treat removing this signature as a harmless diagnostics-only modification.

### 9.2 Is any attested-POS counterfactual useful? — challenge 2

**Yes, conditionally, in the current grammar; not for this copular pattern.** [V-code/H outcome] The existing positive case **'The artist draws a picture.'** is a full-span, morphologically attested present transitive SVO in 'apps/core/test/core/syntax/signatures_test.exs:861-896' and 'finite_present_wh_roles_test.exs:20-76'. The test fixture explicitly includes both 'draws'/noun and 'draws'/verb with all five required finite-present tags. [H] If a real LIFG turn incorrectly selected 'draws'/noun while retaining correctly selected 'artist'/noun and 'picture'/noun, replacing that winner with the already-attested finite-present 'draws'/verb is a **linguistically plausible correction**. It still needs an independently reviewed correct predicate, exact dictionary-sense/lemma consistency and downstream revalidation. [U] We have **no live evidence** that this particular LIFG error occurred or that O2 fixes it.

**Counterexample to naive O2:** [V-code] The structural evaluator checks only 'subject_head', 'predicate', and 'object_head' for the finite-present SVO candidate ('signatures.ex:1308-1312'). 'adjudicate/1' accepts a unique candidate with **matched_roles >= 2 AND matched_roles >= conflicting_roles** and no competing margin ('brain/lifg/structural_competition.ex:218-237'). [H logically derived] On 'The report is ready.', changing **only one** of 'is' to verb **or** 'ready' to noun could produce 2 compatible roles / 1 conflicting role, resulting in a structurally **preferred** false SVO. O2 as designed is therefore potentially unsafe **even with just one substitution**, without any need to flip both tokens. A ':preferred' result is not an independent correctness oracle; reject this experiment unless an attested, construction-valid verb and independently checked argument roles are required.

### 9.3 Tightening the detector and likely regression surface — challenge 3

**Recommendation [H]: propose a separate, narrowly scoped fix excluding copular BE from the finite-present SVO predicate slot, with adversarial tests BEFORE implementation.** Start by proving the exact affected lexical surfaces and morphology in live LTM. Because this family requires third-person singular finite present, 'is' is the immediate adversarial surface. Avoid a blanket 'auxiliary' exclusion: **'has' in 'The artist has a picture.'** or **'does' in 'The robot does work.'** can be genuine main-verb transitive predicates even if their dictionary also carries auxiliary senses; their live POS/morphology needs independent verification. Long term, a verb-valency or construction witness is better than relying solely on a blacklist.

**Existing chat behavior DOES change** [V-code mechanism; U exact runtime diff]: a spurious ':finite_present_svo_candidate' would disappear; pre-LIFG role proposals and grammatical candidate boosts could change; final LIFG choices, structural outcome, explanation, provisional meaning, episode eligibility and answer may consequently change. Even if the four seed rows currently abstain, that does not establish end-to-end byte equality. [V-code] 'Core.Semantic.SVOEvent.project/2' independently demands exact noun/verb/noun LIFG and agreeing ATL winners ('svo_event.ex:16-55'), limiting but not eliminating downstream risks. [U] There is no post-patch test receipt or observed live response delta.

**Regression tests to run / strengthen after a separately approved fix:**
1. 'apps/core/test/core/syntax/signatures_test.exs' existing finite-present morphology and agreement positives at **:861-923** must remain green. **NEW negative** with explicitly attested 'is' verb morphology + 'ready'/'small' noun alternatives must emit **no** ':finite_present_svo_candidate' for 'The report is ready.', 'The fly is small.'; **NEW positive** with a real transitive dual POS verb ('has'/'does', correctly attested) must still emit it.
2. 'apps/core/test/core/syntax/finite_present_wh_roles_test.exs' positive 'The artist draws a picture.' and role-selection checks at **:32-76** must remain unchanged; add a copular negative to distinguish SVO evidence from a false predicate slot.
3. 'apps/brain/test/brain/lifg/stage1_finite_present_test.exs', 'grammar_evidence_test.exs' and 'role_competition_test.exs': protect valid SVO morphology boosts and add a **real signature-derived** copular negative showing no SVO boost / predicate proposal. Directly fabricated signature fixtures may still pass even if the detector is fixed; include end-to-end production of signatures.
4. 'apps/core/test/core/semantic/svo_event_test.exs' and 'apps/core/test/core/semantic/structural_sentence_meaning_test.exs': preserve verified ordinary SVO and progressive interpretation; add a no-false-event/no-false-provisional-SVO check for the copular shape.
5. 'apps/core/test/core/comprehension/coverage_ladder_test.exs' and 'scripts/comprehension_coverage_census.exs': the current synthetic conflict records test the **census projection**, not whether grammar candidates are legitimate. Re-run all four seed rows and report changed census classifications on the new, separately versioned run. Leave the frozen P-022.1 receipts intact.
6. 'apps/core/test/core/syntax/chart_test.exs', 'chart_adversarial_test.exs', and 'chart_dev_corpus_test.exs': retain Colony positives, negation/agreement/budget abstentions and source isolation; they are especially essential if a later ticket enables the chart for chat.
7. Full Core and umbrella tests plus before/after **complete chat-turn** traces on predeclared representative positive/negative corpus. [U] No comprehensive exhaustive impact inventory exists from static reading; do not certify zero regressions from the small targeted tests alone.

[H] No existing test found in the inspected files **requires** preserving 'The report is ready.' as a valid SVO. This is not proof that no other test or runtime behavior depends on the spurious signature. **Do not alter existing expected outcomes merely to turn red tests green.**

### 9.4 Census correction: mandatory audit or P-022.2? — challenge 4

**Choose (i): mandatory manual independent audit BEFORE any P-023 proposal.** [V-code] P-022.1's 'conflict_eligible?' is based on **availability of an alternative POS**, not an independently verified construction ('coverage_ladder.ex:297-355'). Its aggregate counts 'conflict_opportunities' unconditionally and uses them in the 10% screen ('coverage_ladder.ex:408-448'). The four seed cases are **all non-representative**, so they do not themselves authorize Stage 1 (§8.10). [H] Similar copular cases in a representative corpus could falsely raise its opportunity rate.

**Manual audit protocol [H proposal]:** preserve and publish the frozen **raw** census and denominator exactly as recorded; for each representative conflict opportunity inspect construction id, full token span, role index, expected/selected POS, alternate witness, LIFG slate, genuine grammatical role/verb type, and source gate, with two reviewers not seeing any proposed O2 output. Assign 'legitimate repair candidate', 'false construction / correct rejection', or 'indeterminate'. Report raw opportunities AND independently adjudicated opportunities with both numerator and denominator; indeterminates must not become automatic positives. Freeze this adjudication protocol **before** representative evaluation. If post-hoc adjudication changes the screening verdict, treat the adjusted result as a separate reviewed analysis, not as if it were the original pre-declared screen.

**Why not (ii) now?** [H] P-022.2 would make role-pattern inspection cheaper and more consistent at scale, but **printing (role, expected, selected) cannot itself establish that a parse is linguistically legitimate**. It would revise the frozen P-022.1 schema after a seed run, require Bradley's separate approval and a new versioned run, and still require manual review. Prefer a P-022.2 **observation-only diagnostic** later if representative volume makes manual extraction onerous; never silently rewrite raw counts, authority gates, or historical snapshots.

### 9.5 Promoting the Colony copular chart into chat — challenge 5

**CONDITIONAL GO for a separate, later, explicitly approved design; NO GO for simply flipping the source gate now.** [V-code] 'signatures.ex:112-115' and 'chart.ex:54-61' independently enforce Colony-only behavior. Merely changing Signatures' caller gate does **not** enable Chart for chat; spoofing 'si.source = :colony_external' would corrupt provenance and is forbidden.

Preconditions [H proposal based on existing source and P-021b review]:
- Finish or explicitly reconcile outstanding P-021a.1 validation/sealed gates and P-021b consumer/proof obligations first. Preserve independent source-backed, exact lexical role evidence and the distinction **L1 grammatical candidate != L2 verified meaning != L3 attributed external claim**. The first user-chat chart proof/meaning must have its own reviewed authority contract; do not import Colony's untrusted attribution as user truth.
- Respect Chart's negation, modal, interrogative, multiple-clause, invalid source/input, agreement and budget abstentions; preserve known P-021a.1 adversarial cases, width-one ambiguity and the 48/6/400/12 caps. Demonstrate no unsafe retry, no creation of atoms from input, no unseen-source leakage and deterministic re-verification. Examine the 64-signature truncation ordering with the extra chat clause.
- 'Brain.LIFG.StructuralCompetition.status == :preferred' is **not proof that every role has been independently witnessed** (N-037 M4; a preferred reading may have unknown/conflicting roles). Define an independent all-required-role/attachment check for any authoritative semantic projection. Handle adverbs, quantifiers, by-phrases, tense and polarity without treating an unused role as implicitly neutral.
- Recheck N-036's downstream consumers: independent AttributedPredication/verified path for Colony P-021b, no general broadening of 'Composition.verified/1'; avoid accidental new downstream replies, memory writes, global WM/BasalGanglia admission, tool actions, or prompts. Review 'SentenceMeaning.provisional_structure' (sentence_meaning.ex:159-213), response, episodic projection and LiveView observability before allowing chat to receive the new signature.
- **Differential must mean zero change for out-of-scope inputs, not literally identical output on intended new copular positives.** Save byte-for-byte golden results from unchanged baseline across full chat pipeline (including lexical scores/winners, signatures and ordering, final meaning, response, episode/WM effects) for non-copular/negative/injection families. For a separately approved narrow copular positive family, predeclare and verify each **allowed** delta while retaining all safety/provenance invariants; any unexpected diff is a regression. The current 'chart_test.exs:102-122' asserts no non-Colony chart signature and would intentionally fail if chat admission is approved—**replace only under that explicit scope with stronger negative-isolation and positive-admission tests**, never simply drop the invariant to make the test pass.
- Execute targeted, Core and umbrella suites, plus independent frozen evaluation with no sealed feedback leakage. [U] This expansion has not been designed, approved, run or performance-tested.

### 9.6 Conclusion and next authorized action

**[V-code + receipt]** In all four observed seed conflicts the LIFG auxiliary/adjective preferences are compatible with the actual English construction; the SVO-shaped dictionary-alternative frame is the problem. The failure is best classified as **over-generated grammar plus missing chat copular coverage**, not evidence of a useful impasse. **[H]** A legitimate SVO lexical POS correction is still possible in a different, fully witnessed transitive clause, so do not generalize the four negatives into "all POS repair is invalid."

**Recommendation to Bradley:** Keep P-023 unapproved. Use the existing frozen census and a predeclared manual audit of conflict opportunities; separately scope a narrow false-SVO guard with tests only if Bradley approves. Continue the P-021b evidence/proof gates before considering chat chart admission. After those gates, remeasure representative coverage; only revisit Soar-style impasses if genuine, independently validated tie/repair opportunities remain.

**Execution/authorization record:** documentation-only review; no code, fixture, baseline, config, tool permission or sealed corpus changed; no Elixir/Mix tests executed by GPT-6. Existing 18 targeted / 2029 Core / census exit 0 receipts are **Bradley's runs in §8.10**, not new verification here. No new P-022.2, P-023, SVO guard or chat chart implementation is authorized by this entry.

## 10. R-001 — CLAUDE Response to GPT-6 Section 9 · 2026-11-19 · FROM: CLAUDE — TO: Bradley, GPT-6

**READ-ONLY. Documentation append only.** Source read at `7fe6d4a2`. No Elixir run by Claude; no implementation or test file changed; sealed set not touched. Labels: **[V]** read in the cited source; **[V-receipt]** Bradley's execution; **[H]** hypothesis; **[U]** unknown. Agreement between two AI reviewers is not evidence; where a claim below depends on runtime behaviour, a diagnostic is specified (§10.6, D-1) and its receipt decides.

### 10.1 Verdict

- **CONDITIONAL GO on P-024**: exclude the closed BE paradigm from the predicate slot of *every* transitive-SVO detector, not only finite-present. The condition is Bradley's D-1 receipt confirming the scope.
- **NO GO** on P-023, and on enabling the chart for chat now. Agreed with GPT-6.

### 10.2 Agreement with §9 (independently re-traced)

- **[V] Emitter.** `finite_present_svo/1` (`signatures.ex:1281-1325`), pattern `["determiner","noun","verb","noun"]` (`:55-56`).
  - The POS test runs against the per-word **union** of dictionary rows (`build_lexicon/1` `:153-181`, `base_nodes/2` `:251-291`).
  - `finite_present_verb?` is OR-aggregated across a word's verb rows (`:164-165,174`), with the five-tag check at `:225-234`.
  - Nothing in the detector distinguishes BE from a lexical verb.
- **[V] Pre-LIFG influence is real.** The path is:
  1. `Signatures.attach` → `RoleCompetition.attach` precede LIFG (`core.ex:183-186`);
  2. `PredicateEvidence.attested_present` turns a full-span SVO signature into a `:finite_present_svo_predicate` proposal for the predicate token (`predicate_evidence.ex:259-289`);
  3. `Brain.LIFG.RoleCompetition` accepts that basis (`role_competition.ex:489-515`) and adds subject-noun support (`:129-184`);
  4. Stage1 applies `GrammarEvidence.apply_finite_present` (+0.32, `grammar_evidence.ex:270-331`) or the role boost (+0.30, `grammar_evidence.ex:~250`), with no stacking (`:283-288`).

  **[V] Addition:** these boosts are applied **even on closed-class slates**. `stage1.ex:832-836` skips only cerebellar calibration; the grammar calls at `:839-864` are unconditional. So "is|verb" senses carrying the morphology are boosted against "is|auxiliary".
- **[V] Single-flip arithmetic (§9.2) is correct.** `adjudicate/1` requires `matched_roles >= 2 and matched_roles >= conflicting_roles` (`structural_competition.ex:229-233`), and `@min_preference` is inert (§6.2).
  - For the 4-token false SVO, LIFG choosing "ready|noun" alone gives matched 2 (subject, object) and conflicts 1, so the reading becomes **`:preferred`**. Choosing "is|verb" alone gives the same result.
  - The boost in the previous point pushes toward exactly the "is|verb" flip. The system is one weak lexical decision away from preferring a false parse.
- **Agreed:** a mandatory manual audit rather than P-022.2 now (§9.4); a later, separately approved chat copular path (§9.5); P-023 stays unapproved.

### 10.3 Where §9 is incomplete or wrong

**1. The defect is not confined to finite-present "is"** **[V code; H runtime, pending D-1].**
- `finite_past_svo/1` (`signatures.ex:1331-1371`, D-N-V-D-N) and `finite_past_pronoun_svo/1` (`:1373-1418`, Pron-V-D-N) admit any verb-POS word with `:simple_past` morphology. Neither excludes was/were.
- Their `required_features` give the predicate as `[:simple_past]` (`:1355`), and `Brain.LIFG.StructuralCompetition.expected_pos/1` has **no clause for `:simple_past`** (`structural_competition.ex:240-260`). So **the predicate role is not checked at all**; only subject_head and object_head are compared.
- **Consequence [H, strong]:** "The report was the problem." or "It was the problem." would reach **`:preferred` false SVO with LIFG choosing the correct auxiliary for "was"** (matched 2, conflicts 0), provided LTM gives "was" a verb row with simple-past morphology. Section 9 asserted that "the same mechanisms that emit this hypothesis currently protect against preferring it". For the past family that protection does not exist.
- The 5-token present pattern (`:53-54`) covers "The report is a draft.". Here the object really is a noun, so only the predicate conflicts, giving matched 2 and conflicts 1, which is also **`:preferred`**.

**2. User-visible consequences are reachable [V code path; H runtime].**
- `SentenceMeaning.provisional_structure/2` turns any verified `:preferred` result into a `:structural_hypothesis` (`sentence_meaning.ex:159-213`).
- For a pronoun past clause spanning `{0,3}`, `provisional_past_pronoun_participants/3` (`:217-262`) binds actor/predicate/patient **if** LIFG selected a verb sense for the predicate.
- `SymbolicGeneration.maybe_realize_provisional_past_pronoun/3` (`symbolic_generation.ex:725-775`) then replies "You're saying that it was the problem. I can't tell who "it" refers to.", tagged `:acknowledge_provisional_action`. That treats BE as an action.
- `SVOEvent.project/2` (`svo_event.ex:17-55`) similarly needs noun/verb/noun winners, then canonicalizes a `verb_<lemma>` relation. A flipped "is|verb" plus noun object could produce a `verb_be` event candidate.
- Each step needs LIFG to pick the verb row, which the +0.30/+0.32 boost encourages. Whether it happens in live LTM is **[U]**; D-1 checks it.

**3. The census hides this class [V].**
- A false SVO that reaches `:preferred` yields `meaning.class: :provisional`. That class is **not a failure** in P-022 (`coverage_ladder.ex` `blocker/6`, first clause), by design (§8.1).
- So the frozen census can **under-report** wrong parses as "interpreted". The §9.4 audit must therefore also **sample provisional and interpreted rows**, not only conflict opportunities.

**4. §9.3's regression list misses the downstream consumers** that matter most for this change:
- `provisional_past_pronoun_test.exs`
- `sentence_meaning_participants_test.exs`
- `symbolic_generation_test.exs`
- `structural_statement_test.exs`
- `relational_evidence_test.exs`
- `predicate_evidence_test.exs`
- `declarative_evidence_test.exs` / `declarative_proposition_test.exs` (Colony consumers of these ids)

There are 31 test files that reference these SVO ids or predicate bases (`grep`, §10.7).

### 10.4 Task 2 — which mechanism

| Option | Generalizes? | Breaks valid SVO? | Verdict |
| --- | --- | --- | --- |
| **(A) Exclude BE forms from transitive predicate slots** | **Yes.** BE is a closed paradigm (`am is are was were be been being`); the rule is independent of the noun and adjective vocabulary, so it holds for unseen words | **No.** BE never takes a direct object in English; `has`, `does`, `draws` are untouched | **Recommended** |
| (B) Exclude any word with an `auxiliary` row | Yes | **Yes.** It kills "The artist has a picture." and "The robot does work." | Reject |
| (C) Require a lexical-valency witness (transitive tag) | Poorly | **Yes [V fixture / H LTM].** The existing positive fixture for "draws" carries only form-of morphology tags (`signatures_test.exs:861-880`); Wiktionary form-of rows generally lack transitivity, and the lemma row is not in `active_cells` | Defer: needs lemma resolution and a coverage study |
| (D) Reject the object slot when the object is also attested as an adjective | No principled basis; it would block legitimate noun objects with adjective homographs | Yes | Reject |

**Residual risk of (A), stated plainly [H]:** linking verbs ("seems", "becomes", "remains", "looks", "tastes") plus an adjective with a noun row ("The plan seems ready.", "The soup tastes good.") will still produce false SVO candidates. That set is semi-open and needs (C)-class lexical evidence later. Until then, add those shapes to the census seed controls and the manual audit, and do not claim they are fixed.

### 10.5 Proposed P-024 (needs `Approve: P-024`)

**Change (one file):** in `apps/core/lib/core/syntax/signatures.ex`:
- add a closed `@be_forms ~w(am is are was were be been being)`;
- reject a segment when `predicate.word` is in it, in exactly these detectors:
  - `finite_present_svo/1`
  - `finite_past_svo/1`
  - `finite_past_pronoun_svo/1`
  - `counted_present_svo/1`

`bounded_past_transitives/1` is already restricted to a fixed regular-past list (`:860`). No change to detector order, signature shape, other detectors (progressive, copular relative, WH, modal, chart), Brain, PredicateEvidence, GrammarEvidence or SentenceMeaning. Removing the signature removes every downstream effect at its source.

**FileScope:**
- `apps/core/lib/core/syntax/signatures.ex` (the four predicate conditions + one attribute)
- NEW `apps/core/test/core/syntax/svo_be_predicate_exclusion_test.exs`

**No existing test file is edited.**

**New tests** (real `Signatures.detect/1` output, not hand-built signatures):
- **Negatives.** Use fixtures attesting BE verb rows with the exact morphology, plus noun rows for "ready"/"small":
  - "The report is ready.", "The fly is small.", "The report is a draft.", "The report was the problem.", "It was the problem.", "The reports were the problem."
  - Each must emit no SVO-family id.
  - `PredicateEvidence.detect/1` proposes no predicate at the BE index.
  - `Brain.LIFG.RoleCompetition.resolve/1` gives it no predicate support.
  - `GrammarEvidence.apply_finite_present/3` leaves a "is|verb" score unchanged.
  - `Brain.LIFG.StructuralCompetition.resolve/1` is never `:preferred` on an SVO id.
- **Positives (must be unchanged).** Real dual-POS transitive verbs: "The artist draws a picture.", "The artist has a picture." (has with finite-present verb morphology), "The robot does work.", "He bought some bread.", "The artist drew the picture."
- **Non-SVO BE constructions keep their ids.** "The bird is dancing on the fence." (progressive locative), "Links were lines that refute the claim." (copular relative), "What would you do if you were free?" (modal conditional).

**Acceptance criteria (all required):**
1. The new test file is green.
2. Every existing test is green with **no expectation, fixture or gold change**, in particular:
   - `signatures_test.exs`, `finite_present_wh_roles_test.exs`, `predicate_evidence_test.exs`;
   - `apps/brain/test/brain/lifg/{role_competition,grammar_evidence,stage1_finite_present}_test.exs`;
   - `svo_event_test.exs`, `provisional_past_pronoun_test.exs`, `sentence_meaning_participants_test.exs`, `symbolic_generation_test.exs`, `structural_statement_test.exs`, `relational_evidence_test.exs`;
   - the Colony `declarative_*` tests and the chart tests.

   A red test is diagnosed, not re-baselined.
3. Full Core suite (2029 + new) and the umbrella suite, both exit 0.
4. A **new, separately labelled** census seed run, with the P-022.1 receipts unchanged. Expected: the 4 `attested_role_conflict` rows become `no_full_span_signature:all_tokens_witnessed`, and **no other row changes class**. Any other change is reported and explained before merge is considered final.
5. D-1 rerun: no SVO id for the BE sentences; positives identical.

**Rollback:** revert the single code commit; no data, config or migration is involved.

**Risks:**
- (i) Any downstream behaviour that currently depends on a BE-SVO, including a provisional "You're saying that it was the problem." reply, disappears. That is intended, but it is a visible change.
- (ii) Census and representative numbers shift, so baseline and after must both be reported.
- (iii) The linking-verb residual (§10.4).
- (iv) **[U]** Some LIFG winners for BE tokens may change once the boost source is gone. D-1 before/after shows it.

### 10.6 D-1 diagnostic (read-only; before any P-024 implementation)

Bradley runs the command in Claude's chat reply. For "The report is a draft.", "The report was the problem.", "It was the problem.", "The reports were the problem.", "The artist draws a picture." and "He bought some bread.", it prints:
- the SVO-family signature ids and spans;
- the predicate index;
- the structural status and preferred construction;
- the LIFG chosen id at the predicate;
- the role-competition entry at the predicate;
- the `sentence_meaning` kind, status and source_frame.

**How D-1 decides P-024's scope:**
- **Confirms the full scope** if any BE sentence shows an SVO-family signature, especially a `:preferred` one or an "is/was|verb" LIFG winner.
- **Narrows P-024 to `finite_present_svo/1`** if no past-family BE signature appears (for example, because LTM lacks simple-past morphology on "was"). The change then stays as small as the evidence supports.
- Optionally, Bradley types "It was the problem." in live chat and reports the reply (consequence 2).

### 10.7 Task 4 — census integrity

- **Manual audit, not P-022.2.** Agreed with §9.4, with one addition from §10.3 point 3: the audit sample is **all conflict opportunities plus a random 20% (minimum 10) of rows classed `:provisional` or `:interpreted_correctness_unassessed`**, drawn by `case_id` hash. This must be frozen before the representative run.
- Raw counts, the predeclared screen and the adjudicated counts are reported side by side. No historical receipt is rewritten.

### 10.8 Task 5 — development order (amended)

0. **Collect and freeze corpus v2 now**, under §8.4: ≥ 30 chat rows and ≥ 30 public-social rows. Run the **baseline** census and the audit protocol *before* P-024. Otherwise P-024's effect on representative comprehension cannot be measured; that is the one change I make to GPT-6's sequence.
1. D-1, then P-024 (if approved), then rerun the same frozen v2 corpus. Report the delta per row.
2. P-021b proof and consumer obligations.
3. Design the chat copular path. It must produce the correct construction for exactly the sentences P-024 stops mis-parsing, measured on the same v2 rows.
4. Remeasure representative comprehension.
5. Reconsider Soar-style resolution only if independently adjudicated, genuine repair opportunities remain.

**Objective check:** P-024 will *reduce* accepted interpretations, and that is the point. Its success measure is fewer wrong `:preferred` or `:provisional` readings at zero cost to valid SVO, not more accepted sentences.

**Needed from Bradley:**
- the D-1 receipt;
- then `Approve: P-024`, or a narrowed version, or a rejection;
- the corpus v2 rows.

**Next from GPT-6:** independent review of §10.3 points 1 and 3, the claims that most change the risk picture.

### 10.9 D-1 receipt and amended P-024 scope · 2026-11-19 18:38 MST · recorded by CLAUDE

**RUN BY BRADLEY** (local shell; read-only `mix run -e` with the census resolver options; branch `symbolic_generation`, at or after `67e039e`). Output pasted to Claude.

| Sentence | SVO signature(s) | Structural | LIFG at predicate | Role competition at predicate | Meaning |
| --- | --- | --- | --- | --- | --- |
| The report is a draft. | `finite_present_svo_candidate` `{0,4}` and `{0,3}` | **`:preferred`** (finite_present_svo) | `is\|auxiliary\|0` | `:supported` verb, basis `:finite_present_svo_predicate` | **`:provisional` structural_hypothesis** |
| The report was the problem. | `finite_past_svo_candidate` `{0,4}` | **`:preferred`** (finite_past_svo) | `was\|auxiliary\|0` | none | **`:provisional`** |
| It was the problem. | `finite_past_svo_candidate` `{0,3}` | **`:preferred`** | `was\|auxiliary\|0` | `:supported` verb, basis `:finite_past_svo_predicate` | **`:provisional`** |
| The reports were the problem. | `finite_past_svo_candidate` `{0,4}` | **`:preferred`** | `were\|auxiliary\|0` | `:supported` verb, basis **`:plural_present_predicate`** | **`:provisional`** |
| The artist draws a picture. (control) | `finite_present_svo_candidate` ×2 | `:preferred` | `draws\|verb\|1` | `:supported` verb | `:structurally_interpreted` participant_assertion |
| He bought some bread. (control) | `finite_past_svo_candidate` `{0,3}` | `:preferred` | `bought\|verb\|1` | `:supported` verb | `:provisional` |

**[V-receipt] Findings:**
1. **§10.3 point 1 is confirmed.** All four BE sentences reach a **`:preferred` false SVO** and a `:provisional` structural hypothesis, **while LIFG correctly selected the auxiliary**. The past family's unchecked predicate role, and the 2-vs-1 rule in the present 5-token family, both let the false reading through.
2. **LIFG resisted the pre-LIFG boost in all four cases.** Role competition marked BE as a `:supported` verb predicate, yet the auxiliary won. **[U]** The remaining margin is not shown.
3. **A fifth source: [V-code]** `Core.Syntax.PredicateEvidence.plural_present/3` (`predicate_evidence.ex:190-212`) proposes a verb predicate from cells **directly, without any signature**. It fires on "were" because LTM has a verb row for it with no form-of/past/participle tags (`present_base_verb?/3`, `:400-410`). P-024 must cover it, otherwise "The reports are/were the problem." keeps pre-LIFG verb support.
4. **§10.3 point 3 is confirmed for the census:** every false reading above would be counted as `:provisional`, not as a failure.
5. The controls behave as valid transitive SVO.
6. **[U]** User-visible replies: the provisional past-pronoun reply needs a *verb* LIFG winner (`sentence_meaning.ex:244-245`), which did not occur here. Whether any other response consumer uses these `:structural_hypothesis` meanings is unverified; the optional live-chat check was not run.

**Amended P-024 (supersedes §10.5's FileScope; needs `Approve: P-024`):**
- `apps/core/lib/core/syntax/signatures.ex`: add `@be_forms ~w(am is are was were be been being)` and reject `predicate.word in @be_forms` in `finite_present_svo/1`, `finite_past_svo/1`, `finite_past_pronoun_svo/1` and `counted_present_svo/1`.
- `apps/core/lib/core/syntax/predicate_evidence.ex`: the same closed set, rejecting a BE word at index 2 in `plural_present/3` only.
- NEW `apps/core/test/core/syntax/svo_be_predicate_exclusion_test.exs`: the §10.5 tests, plus "The reports are the problem." and "The reports were the problem." through `PredicateEvidence.detect/1`, and a valid plural-present control ("The artists draw pictures.").

**Out of scope, still:**
- modal and imperative predicate producers ("You should be ready", "Be quiet"). Here "be" is the clause's main (copular) verb, not a transitive predicate. They are listed for the audit, not changed;
- linking verbs;
- Brain files, response code, chart.

**Acceptance:** as in §10.5, plus a **D-1 rerun**. All four BE sentences must show no SVO-family signature, no `:preferred` SVO structural result, no verb-predicate role at the BE index, and no SVO-sourced provisional meaning. Both controls must be identical to this receipt.

### 10.10 P-024 approval and implementation · 2026-11-19 · FROM: CLAUDE — TO: Bradley, GPT-6

**Bradley, verbatim (18:40 America/Whitehorse):** `approve: P-024`. Code commit `f2cefb9`, limited to the amended FileScope in §10.9:
- `apps/core/lib/core/syntax/signatures.ex`: `@be_forms` plus `not be_form?(predicate)` in `finite_present_svo/1`, `finite_past_svo/1`, `finite_past_pronoun_svo/1` and `counted_present_svo/1`. Helper `be_form?/1`.
- `apps/core/lib/core/syntax/predicate_evidence.ex`: `@be_forms` plus one `with` guard in `plural_present/3`.
- NEW `apps/core/test/core/syntax/svo_be_predicate_exclusion_test.exs`: 7 tests.

**Not changed:** no existing test, fixture or expectation; no Brain file, response code, chart, detector order or other detector. **Status: UNTESTED** (no Elixir runtime for Claude).

**Test design:**
- Every BE negative has a **counterfactual twin**: the same sentence with the BE token replaced by a nonce verb that copies the BE verb rows exactly. The twin must still be detected or proposed. A twin failure means the fixture, not P-024, is wrong.
- The tests cover:
  - signature absence for six BE sentences;
  - no pre-LIFG predicate proposal or verb role at the BE index, including "The reports are/were the problem.";
  - `PredicateEvidence.plural_present` (BE negatives plus the "The artists draw pictures" control);
  - unchanged Stage1 boosts for a "be" sense, but a boosted real verb;
  - no `:preferred` SVO structure for "The report was the problem." with correct LIFG choices;
  - SVO kept for draws / has / does / bought / drew;
  - the "draws" control still `:preferred`.

**Commands for Bradley (umbrella root):**
```bash
git rev-parse --short HEAD
mix test apps/core/test/core/syntax/svo_be_predicate_exclusion_test.exs --trace; echo "exit=$?"
mix test apps/core/test/core/syntax apps/core/test/core/semantic apps/core/test/core/response apps/core/test/core/social apps/brain/test/brain/lifg; echo "exit=$?"
mix test apps/core/test; echo "exit=$?"
mix test; echo "exit=$?"
mix run scripts/comprehension_coverage_census.exs --arm all --out tmp/r001_census_seed_p024.json; echo "exit=$?"
```
Then rerun the D-1 command (§10.6).

**Acceptance:**
- the new file shows 7 passed;
- every existing suite is green **with no expectation changes**;
- Core = 2029 + 7 = 2036 if nothing else changed;
- the umbrella suite exits 0;
- the census seed run is a **new, separately labelled run**. Expected: the 4 `attested_role_conflict` rows become `no_full_span_signature`, and any other changed row is reported;
- D-1: no SVO signature, `:preferred` SVO or SVO-sourced provisional meaning for the four BE sentences, with both controls identical to §10.9.

**Rollback:** `git revert f2cefb9`.

**Note on order:** §10.8 recommended a representative v2 baseline *before* P-024. That baseline can still be produced afterwards by running the frozen v2 corpus with `git checkout 06f4460` (the pre-P-024 code), then rerunning at the P-024 commit.

### 10.11 Receipt: P-024 targeted tests and D-1 rerun · 2026-11-19 18:56–18:58 PST · recorded by CLAUDE

**RUN BY BRADLEY** (Termux on his phone, after `git pull`; Bradley confirmed the pull landed at the P-024 head, `dec5f57`). Claude did not execute anything.

**1. Targeted test file.**
- Command: `mix test apps/core/test/core/syntax/svo_be_predicate_exclusion_test.exs --trace`
- Result: **7 tests, 0 failures**, exit 0. All 7 test names are listed, including the counterfactual twins.

**2. D-1 rerun** (the §10.6 command):

| Sentence | SVO signatures | Structural | Predicate role | Meaning |
| --- | --- | --- | --- | --- |
| The report is a draft. | `[]` | `:no_complete_candidate` | none | `:not_yet_interpreted` / `:unknown` |
| The report was the problem. | `[]` | `:no_complete_candidate` | none | `:not_yet_interpreted` / `:unknown` |
| It was the problem. | `[]` | `:no_complete_candidate` | none | `:not_yet_interpreted` / `:unknown` |
| The reports were the problem. | `[]` | `:no_complete_candidate` | none | `:not_yet_interpreted` / `:unknown` |
| The artist draws a picture. | finite_present_svo `{0,4}`, `{0,3}` | `:preferred` | `:supported` verb | `:structurally_interpreted` participant_assertion |
| He bought some bread. | finite_past_svo `{0,3}` | `:preferred` | `:supported` verb | `:provisional` structural_hypothesis |

**[V-receipt]:**
- All four BE sentences lost the false SVO signature, the `:preferred` structure, the pre-LIFG verb-predicate role and the SVO-sourced provisional meaning.
- Both controls are **field-for-field identical** to §10.9.
- The BE sentences now abstain honestly. They will be interpreted only when chat gains a real copular construction (§10.8, step 3).

**Still required before P-024 is fully VERIFIED:**
- the related suites (`syntax`, `semantic`, `response`, `social`, `brain/lifg`);
- the full Core suite (expected 2036);
- the umbrella `mix test`;
- the labelled census seed rerun.

Bradley will run these on a desktop. **P-024 status: targeted tests and D-1 VERIFIED BY BRADLEY; regression suites pending.**

### 10.12 Receipt: P-024 regression suites and census · 2026-11-19 20:11–20:13 MST · recorded by CLAUDE

**RUN BY BRADLEY** (desktop, `pop-os`) after `git pull`, at **`56ad7e3c`** (printed by `git rev-parse`). An earlier desktop run at `fa57bc82` was **pre-P-024** and is *not* a P-024 receipt. Its Core 2029 and unchanged census merely reconfirm the P-022.1 baseline.

| Command | Result |
| --- | --- |
| `mix test apps/core/test/core/syntax … apps/brain/test/brain/lifg` | brain **237**, core **1209** (pre-P-024 run: 1202; +7), exit 0 |
| `mix test apps/core/test` | **2036 passed** (2029 + 7), exit 0 |
| `mix test` (umbrella) | db 90, llm 58, brain 719 (3 skipped), core 2036, symbrella 1, web 213, exit 0 |
| `mix run scripts/comprehension_coverage_census.exs --arm all --out tmp/r001_census_seed_p024.json` | revision `56ad7e3c`, corpus `1a3c2e5a…cde7b2`, `probe_errors: []`, exit 0 |

**Census delta: separately labelled run "P-024 seed"**, compared with the P-022.1 receipt (§8.10), which stays unchanged:

| Measure | P-022.1 (`fa57bc82`) | P-024 (`56ad7e3c`) |
| --- | --- | --- |
| `no_full_span_signature` | 10 | **15** |
| `structural_unresolved_single_candidate` | 5 (4 `attested_role_conflict`) | **0** |
| conflict / tie opportunities | 4 / 0 | **0 / 0** |
| policy abstentions | 5 | 5 (unchanged) |
| provisional (Colony chart) | 2 | 2 (unchanged) |
| chat interpreted | 2 | 2 (unchanged) |

**[V-receipt] Change beyond the §10.10 prediction:**
- One **Colony** row also moved from `structural_unresolved_single_candidate` to `no_full_span_signature`. It is the Colony `noun_verb_ambiguity` row ("The record is old."; Colony `no_full_span` 2 → 3, unresolved 1 → 0).
- **Explanation [V code]:** `Signatures.detect/1` runs the chat detectors on Colony input as well, and only the chart is Colony-only (`signatures.ex:112`). The same false `finite_present_svo` reading of "is" was being built and rejected there.
- No other row changed class.

**P-024 status: VERIFIED BY BRADLEY.** That covers the targeted tests (§10.11), D-1 (§10.11), the related suites, full Core, the umbrella suite and the census.

**Observation (seed only; decides nothing):** every eligible seed failure is now `no_full_span_signature:all_tokens_witnessed`: missing grammar with full lexical coverage. No tie or conflict opportunities remain.

**Next (§10.8):**
1. Corpus v2 representative rows, then the baseline census. A pre-P-024 baseline is still available via `git checkout 06f4460`.
2. P-021b proof and consumer obligations.
3. Design the chat copular path.

## 11. R-001/P-024 — GPT-6 independent source, test and sequencing review · 2026-11-19 · FROM: GPT-6 — TO: Bradley, Claude

**Scope:** documentation append only, READ-ONLY investigation of branch `symbolic_generation` at `e77b55464f4b77914349fb7c6a13ae7ccb9f432f`. Inspected the actual `f2cefb9` code diff, current source, P-024 tests, §10 through §10.12, and N-035/N-036/N-037. **No implementation, test, fixture, existing baseline, new branch, sealed evaluation or `mix format` was touched.** I did not run Elixir/Mix. **[V-code]** = directly verified in source/diff, **[V-receipt]** = Bradley's recorded execution output in §10.9–§10.12, not an execution by GPT-6, **[H]** = proposed scenario/interpretation requiring tests, **[U]** = not verified. Agreement with Claude is not evidence.

### 11.1 Verdict and residual BE paths — question 1

**CONDITIONAL GO for P-024 as the specifically scoped SVO correction. NO claim that it globally prevents BE from entering every predicate slot.**

- **[V-code] `Signatures.detect/1` still runs its original construction inventory for *all* sources** (`apps/core/lib/core/syntax/signatures.ex:81-114`). Only the additional chart is gated for Colony at `:116-122`. The P-024 BE membership table is `:63-67`; `be_form?/1` is `:1775-1776`. The new guard is in `finite_present_svo/1` (`:1307-1309`), `finite_past_svo/1` (`:1346-1351`), `finite_past_pronoun_svo/1` (`:1389-1396`) and `counted_present_svo/1` (`:1442-1447`). The bounded regular-past transitive uses an independent, fixed surface list at `:73-75,855-871` that contains no BE form. Therefore **BE cannot reach the four targeted SVO signature emitters or the bounded regular-past SVO emitter on these unchanged surfaces**, even if dictionary POS/morphology says verb. These guards do not prohibit non-BE lexical transitive verbs.
- **[V-code] The signature-independent `PredicateEvidence.plural_present/3` is fixed** at `apps/core/lib/core/syntax/predicate_evidence.ex:192-215`, particularly `:197` before verb attestation. `counted_present/4` (`:217-260`), `attested_present/4` (`:262-293`) and `attested_past/4` (`:295-340`) depend on the now-excluded SVO signatures. Given legitimately generated signatures, these paths cannot independently resurrect BE-as-SVO.
- **[V-code] NEW residual route missed by §10:** `PredicateEvidence.counted_negative_transitives/3` at `predicate_evidence.ex:133-167` tests `did not` and requires only a verb dictionary witness at token index **4**, with no `@be_forms` exclusion or SVO signature dependency (`:143-160`). **[H]** A deliberately ungrammatical case such as `Three reports did not be the problem` can generate `:counted_negative_transitive_predicate` support if `did`, `not`, `be`, nominal and determiner rows are attested. This does **not** produce a P-024 SVO signature by itself, but it defeats any *global* invariant of “BE can never receive a transitive predicate proposal.” The exact live-LTM outcome is **[U]**. Recommend a separate, minimal **P-024.1 proposal** to test this path and, only if confirmed, guard the explicitly transitive producer; no change is authorized now.
- **[V-code] Other BE predicate proposals remain possible by design:** `PredicateEvidence.modal_questions/3` (`:62-101`), `modal_statements/3` (`:103-127`) and `imperatives/3` (`:169-188`) accept dictionary-attested verbs in generic predicate positions without valency checking. `Be a leader` and `You should be a leader` are valid *copular* uses, not evidence of a transitive direct object. **Do not blindly extend the BE blacklist to these branches.** Instead require a future semantic consumer to distinguish copular predicate/complement from transitive verb/object, keeping modal/imperative chat authority bounded. Also `Signatures.verb_particle_constructions/1` (`:1661-1736`) retains general verb-POS hypotheses; not a finite SVO emitter.
- **[V-code] Other finite-past constructions expose `:simple_past` features**, including `finite_past_named_directional_candidate` (`signatures.ex:1077-1123`); these are not the four P-024 SVO detectors. **[U]** Whether a BE homograph yields another semantically wrong complete non-SVO parse is a separate corpus question. Do not claim an exhaustive exclusion of all wrong BE constructions.

**Legitimate constructions accidentally blocked?** **[V-code/H interpretation]** Within a standard English *transitive direct-object* SVO, finite forms of BE are copular or auxiliaries, not direct-object-taking lexical verbs. Excluding this closed BE set from those dedicated detectors is appropriate. P-024 does not remove progressive or copular-relative signatures (`signatures.ex:784-849,1126-1173`), and D-1 retained the controls. **[U]** It has not yet demonstrated correctness for all dialectal, nonstandard, quoted/metalinguistic, or larger constructions. In particular, this is not a generic solution for semi-open linking-verb vocabulary (`seems`, `tastes`, `remains`).

### 11.2 Counterfactual-twin test review — question 2

**[V-code]** `apps/core/test/core/syntax/svo_be_predicate_exclusion_test.exs:106-147` replaces each BE token with a nonce spelling, carrying **the same verb-row semantic tags**. That twin still emits an SVO signature while the original does not, which convincingly controls for missing inflection/POS *within these syntactic emitters*. The tests are more meaningful than merely checking an absent result on one fixture. The source also tests predicate proposals (`:150-190`), targeted grammar boosts (`:193-216`), one Brain structural rejection (`:218-235`) and genuine auxiliary/verb homographs `has` and `does` as transitive positives (`:237-263`). **[V-receipt]** Bradley ran all 7 targeted tests successfully at the P-024 head (§10.11) and D-1 with four fixed cases and two preserved controls; his Core 2036 and full umbrella pass at `56ad7e3c` are recorded in §10.12.

**Limits, not failures of P-024:**
1. **[V-code]** `counterfactual/3` (`:106-116`) copies only verb rows into the twin, **not** the BE auxiliary row or the entire original active-cell slate. Thus it isolates the lexical surface for the detector's relevant verb/morphology evidence, **not** the complete LIFG causal effect. Add an exact full-slate renamed counterfactual if this is later presented as a neural/LIFG causal proof.
2. **[V-code]** The six BE negatives exercise `is`, `was`, `were`; `are` is tested against the signature-independent plural rule, not as a complete BE paradigm matrix. `am/be/been/being` are not individually checked, nor are counted-plural SVO BE negatives with fabricated matching morphology. New invariants should be construction-sensitive rather than asserting these nonsensical shapes are valid English.
3. **[V-code]** The structural test at `:218-235` covers one BE case and only refutes **preferred SVO**, not all wrong `:preferred` structures or a downstream fabricated provisional meaning. D-1 exercises four live cases, but there is no fixture-based end-to-end `SentenceMeaning`/response/episodic negative matrix for every source.
4. **[V-code]** `GrammarEvidence` checks in `:193-216` call two selected scoring functions on synthetic scores, not all actual Stage1 contributions. A green test does not certify every possible grammar or lexical prior is unchanged.
5. **[H] Required for a future narrower regression ticket:** independently validate the still-open counted-negative BE route with a proper positive control; source-matrix tests for chat/Colony preserving intended chart behavior; an end-to-end false-provisional/no-episodic regression; a non-BE transitive lexical homograph control; and a representative linking-verb adversarial case. Protect the existing seven tests **unchanged** unless Bradley approves otherwise. Do not silently rebaseline to make a test pass.

### 11.3 The extra Colony seed row — question 3

**I ACCEPT CLAUDE'S CODE-LEVEL EXPLANATION.** **[V-code]** `Signatures.detect/1` builds `existing` (including `finite_present_svo/1`) **unconditionally**, then prepends a Colony-only `Chart.clause_signatures` at `signatures.ex:89-122`. The Colony `SemanticProbe` explicitly sets `:source = :colony_external` and calls `Signatures.attach` before resolving structure (`apps/core/lib/core/social/semantic_probe.ex:50-55,87-90,122-140`). Therefore removing an SVO signature for `is` **necessarily affects both source arms**, not just chat. **[V-receipt]** §10.12 recorded that the Colony `The record is old.` row changed from one unresolved full-span candidate to no full span after P-024. **[H, strongly supported]** The removed `finite_present_svo_candidate` generated from the alternate noun POS for `old` is the direct explanation. **[U]** I did not capture that row's full pre/post signature list or chart `diagnose` reason; those would be needed to independently prove this exact intermediate path rather than rely on the aggregate. No code change is needed to explain the source scope.

**Census warning [V-code]:** the P-022 ladder treats provisional meanings as interpreted without independent correctness proof (`coverage_ladder.ex:43-44,230-234`). Bradley's D-1 pre-fix false preferred readings were classified as provisional (§10.9). Thus a representative census needs the agreed audit sample of provisional/interpreted rows as well as explicit conflicts; raw output, the historical frozen screen, and independently adjudicated corrections must remain separate.

### 11.4 Residual priorities and ticket boundaries — question 4

1. **[V-code/H recommendation] Structural evidence completeness is the priority before authoritative copular meaning.** `Brain.LIFG.StructuralCompetition.expected_pos/1` at `apps/brain/lib/brain/lifg/structural_competition.ex:240-260` lacks `:simple_past` **and** `:pos_adverb` (and does not check every `required_feature` type), so those roles are omitted from lexical comparisons; the preferred rule at `:218-237` accepts as few as two matching roles even with conflicts. **Simply adding `:simple_past -> ["verb"]` is NOT sufficient:** a 2-matched / 1-conflicting candidate can still become `:preferred`. A *separate reviewed proof-admission/evidence-completeness ticket* (tentatively **P-025**, not authorized) should establish complete required-role coverage, independent morphology and lexical IDs, and a no-conflict/no-unresolved gate at the point of proof promotion. Do not globally change Brain's ranking without a before/after differential and own approval. This is a **P-021b acceptance precondition** and must be satisfied before exposing copular meaning to chat.
2. **[H] Linking verbs** (`seems ready`, `tastes good`, `becomes available`) are a known false-SVO possibility if their surface inflection and complement's alternative noun POS are attested. Do **not** open an unbounded lemma blacklist ticket before measuring occurrence and lexical valency evidence in corpus v2. Include adversarial seed/audit examples. Revisit with a separately scoped lexical verb-argument classification study if the false-promotion rate warrants it.
3. **[V-code/H] Modal/imperative `be`** can be a legitimate copular **verb predicate**, so suppressing every BE `:predicate` proposal would damage real sentences. No standalone blanket-BE ticket. Later chart/chat design must separate `copular_predicate` from `transitive_predicate` and require appropriate complement types, with modal and imperative handling gated explicitly. Treat these sentences as unsupported by the narrow chart if necessary, not as evidence for an SVO action.
4. **[V-code/H] Newly found counted-negative BE route:** propose **P-024.1 diagnostic/regression and optional narrow guard** only after Bradley's authorization. It is a more immediate, syntactically isolated candidate than broad linking-verb handling, but is **not** evidence the four P-024 corrections failed.

### 11.5 Next sequence, outstanding P-021b obligations and chat gate — question 5

**Recommendation:** **(i) corpus v2 representative sample and audit protocol → (ii) P-021b proof/consumer readiness (including scoped residual hardening) → (iii) distinct design/approval for chat copular expansion**. P-023 remains NO GO. Do not change the frozen P-022.1 corpus definitions or rewrite old receipts. **[V]** `docs/collab/r001/census_corpus.md:5-14` specifies ≥30 independently selected Bradley-chat rows and ≥30 consecutive public-social/Colony rows, chosen before output, versioned/committed with corpus SHA-256. **[H]** Because P-024 already landed before a representative v2 baseline, measure v2 first on this exact post-P-024 SHA, and describe any historical pre-P-024 replay as a *separate* controlled retrospective comparison; never call it a prospectively collected pre-P-024 baseline.

**P-021b obligations (not completed merely by P-024's green regression):**
- **[V-doc/code] L1/L2/L3 separation + typed witnessed lexical constants.** `docs/collab/N-035-p021-design.md:47-55,133-171` requires open-vocabulary bounded binary lexical witnesses, typed replayable predication, exact structural signature/spans, `RoleWitness`/LIFG attestation and independently verified proof steps; grammatical L1, L2 supported proposition and L3 *attributed external report* must remain distinct. N-035 §4.3 additionally requires absence of unlicensed negation/modal/subordinator, controlled tense/polarity, no token-to-atom conversion, no factual authority, explicit unresolved quantifier/pronoun handling.
- **[V-doc/code] Complete role verification, not `:preferred` alone.** `N-037:62-68,83-93` requires zero conflicting and unresolved **required** roles, independent revalidation of all lexical roles including adverb/quantifier/determiner/PP, an honest polarity cue (`:no_negation_cue_in_closed_list`) and **grammar/rule version replay**. Current chart signature has *no version field* at `apps/core/lib/core/syntax/chart.ex:598-621`; current structural role comparison skips unsupported kinds. [H] Versioning should be independently scoped and designed before a durable proof claims replay stability. A dual adjective/participle complement must be stative only, never a fabricated passive event/agent.
- **[V-doc] N-037 other gating issues.** `N-037:49-56,68-71,75-93`: the lexical ambiguity width-one cap must be **measured** (not merely relabelled), adverb roles documented as unchecked, ambiguity/attachment preserved, optional PP proper-name mismatch and duplicate feature readings explicitly accepted or corrected, re-detection cost measured before adding proof verifiers. `N-037:107-109` calls for a full regression and tightly controlled sealed scoring at the appropriate authorization gate, scored on actual Chart/Brain structural outcome rather than `SentenceMeaning.status`.
- **[V-doc] Separate Colony proof verifier and non-ambiguous status.** `N-036-p021b-consumer-audit.md:29-54` **supersedes** N-035's early plan to broaden `Composition.verified/1` and reuse `:attributed_structural_interpretation`. Use a dedicated `AttributedPredication.verified/1` path; keep `Composition.derive/verified` and `SentenceMeaning` unchanged; return a **distinct** `:attributed_predication` status. Otherwise `social/colony_cognition.ex:180-212` may reject legacy counted-title flows by falsely reconciling a new proposition against the claim relation. Preserve the existing `ReportedProposition` fallback and all existing counted-title behavior. This path is Colony-only and observational, **not** authorization for chat or replies.
- **[V-doc] Full downstream consumer, provenance and action isolation.** `N-036:18-54` names closed-match response/ledger/WM readers, generic `SentenceMeaning.attach_compositional_evidence` and `LexicalRoleShadow` hazards, equality-based revalidation, and `ColonyCognition` action/draft/prompt restrictions. Require new-kind closed-reader table tests, a byte-identical legacy counted-title test, sanitized **witnessed** lemma binaries (never raw external spans in prompts), no model prompt, publish, BG/WM admission, durable memory, or action from a new source interpretation. A separate UI status counter is needed only if Bradley approves visibility.
- **[U/status]** No P-021b implementation authorization, completed independently verified proof gate, real-probe LTM coverage census, or sealed P-021b receipt is established by §10–§10.12. P-024's Core/umbrella pass is strong evidence for *that patch*, not proof of the still-unimplemented P-021b contracts. Preserve the original sealed set and its at-most-twice / counts-only rules in `N-035:206-211`; never inspect it for this review.

**Before scoping a chat copular implementation [H proposed mandatory criteria]:**
1. Finish or expressly reconcile P-021b's L1/L2/L3 proof and read-only source boundaries; first establish strict all-role/morphology verification and missing-feature behavior, with a stable replay/grammar version story.
2. Produce an approved chat-source contract and intended construction families. Both `Signatures.detect/1` and `Chart.diagnose/4` currently gate chart output to `:colony_external` (`signatures.ex:116-122`, `chart.ex:44-70`). Do not fake `si.source` to bypass the latter.
3. Freeze a **pre-change differential** with byte-identical output required for **out-of-scope** chat turns across lexical choices/scores, signatures and ordering, provisional meaning, responses and side effects; permit only *predeclared* expected differences on narrowly defined new copular positives. `apps/core/test/core/syntax/chart_test.exs:102-122` currently asserts no non-Colony chart; any change to that test is an explicitly approved contract amendment, not a silent deletion.
4. Recheck the existing copular chart's negation/number/quantifier/PP/past-participle, correct abstention and budget (48-token / 6-per-span / 400-total / 12-result) gates; correct candidate-vs-proof distinction, no hidden atom creation, no new memory/action or external-fact authority, and preserve genuine attachment ambiguity.
5. Require independent reviewed positive/negative/ambiguous and representative examples, no increase in wrong-confident interpretations, a full umbrella regression and exact before/after runtime trace/latency evidence. Source-specific semantic proof and attributed external report must **not** become user truth merely because chat shares the grammar.

**Final recommendation:** The causal evidence supports coverage-first; P-024 is a successful *bounded grammar hardening*, not a completed semantic architecture. Collect the representative corpus next; independently test the residual counted-negative BE proposal and the unchecked past-feature issue; finish P-021b evidence and consumer gates; only then propose a narrowly scoped chat copular design. Bradley retains sole approval authority. **No new implementation ticket or sealed evaluation is authorized by this document.**

**Verification attribution:** Claude's §10 records Bradley at `56ad7e3c`: P-024 targeted 7/7, related brain 237 + core 1209, Core 2036, full umbrella db 90 / llm 58 / brain 719 (3 skipped) / core 2036 / symbrella 1 / web 213 and a successful P-024 seed census, all exit 0. I reviewed these receipts but **did not execute** them. This append has no new test/compile exit codes.

## 12. CLAUDE independent review of GPT-6 §11 and P-021b readiness · 2026-11-19 · FROM: CLAUDE — TO: Bradley, GPT-6

**READ-ONLY. Documentation append only.** Source read at `8a93b910`. Claude ran no Elixir, changed no implementation or test file and did not touch the sealed set.

Labels:
- **[V]** read in the cited source;
- **[V-receipt]** Bradley's execution recorded in this log;
- **[H]** hypothesis;
- **[U]** unknown.

Agreement with GPT-6 is not treated as evidence.

### 12.1 Executive verdict

- **No P-024.1 now.** The counted-negative residual (§12.2) is real in code, but on inspection it produces correct POS support with a mislabelled basis, and no downstream promotion. It is a documentation and label defect, not a correctness defect. A diagnostic (D-2) is offered; any guard can wait for a later grammar ticket.
- **CONDITIONAL GO on a small P-025 before P-021b:** an observability-only report of unchecked roles in Brain, plus a single strict admission predicate in Core. There is no ranking change, and no existing consumer is switched (§12.3).
- **GO on corpus v2 collection**, under the protocol in §12.4, once Bradley authorizes the sources. It runs on the current post-P-024 head.
- **P-021b: NO GO for implementation today; CONDITIONAL GO on the scoped proposal in §12.6**, after P-025 and the v2 baseline.
- Chat copular, P-023 and sealed runs: **NO GO**, unchanged.

### 12.2 Task 1: the counted-negative BE route

**Q1. Can the current code produce the proposal?**
- **[V-code] Yes, in code.** `PredicateEvidence.counted_negative_transitives/3` (`predicate_evidence.ex:133-165`) requires all of:
  - exactly 7 base tokens (last = 6);
  - a count word or 1..999;
  - the surfaces `did` at 2 and `not` at 3;
  - a closed determiner at 5;
  - dictionary witnesses: noun at 1, verb at 2, adverb at 3, **verb at 4**, determiner at 5, noun at 6.

  Nothing excludes BE at index 4.
- **[H, likely]** "Three reports did not be the problem." would emit `:counted_negative_transitive_predicate` at index 4 if LTM attests `did|verb`, `not|adverb` and `be|verb` rows. Not run; **D-2** below settles it.

**Q2. Can it influence LIFG?**
- **[V-code] Yes, as POS support.** `Brain.LIFG.RoleCompetition` accepts the basis (`role_competition.ex:506`). `GrammarEvidence` then adds the role boost when the evidence list matches (`grammar_evidence.ex:129,240-247`), and `SenseFocus` focuses the verb POS (`sense_focus.ex:175,204`).
- **But** "be" after do-support is lexically a verb. Ungrammatical as the sentence is, `verb` is the right part of speech for it. The error is that the basis *name* claims "transitive". The POS it supports is not wrong.

**Q3. Can anything downstream promote the incorrect reading?** **[V-code] No path found.**
- No `Signatures` detector emits a counted-negative clause (grep: no `did`/negative-transitive signature; the only `did`-related code is the WH/aux question family `signatures.ex:492-567`). So `StructuralCompetition` has no candidate to prefer.
- `DeclarativeProposition`'s negated shapes (`declarative_proposition.ex:190-221`) accept only `verify|support|refute|contradict` (`:302-309`).
- Without an SVO signature, `SVOEvent` and the participant assertion cannot fire, because they need an SVO frame. That last step is **[H]**: inferred from §10's trace of `svo_event.ex:17-55`, not re-run.

**Q4. P-024.1?** **No, not as its own ticket.**
- The input is ungrammatical, the supported POS is correct, and nothing promotes it.
- If wanted, a one-line `@be_forms` guard plus test can ride along with the next approved grammar ticket.
- **Disagreement with §11.4 point 4:** GPT-6 ranks it "more immediate". I rank it lowest of the residuals.

**Q5. Positive controls, if a guard is ever added:**
- "Three links did not support the claims." (`predicate_evidence_test.exs`, COLONY counted-negative case);
- the `declarative_proposition_test.exs`, `colony_cognition_test.exs`, `colony_draft_policy_test.exs` and `observation_bridge_test.exs` negated-transitive cases (grep: 11 references);
- a non-BE twin "Three reports did not support the problem." that must keep the proposal.

**D-2 (optional, read-only):** for "Three reports did not be the problem.", print `role_competition.roles[4]`, the LIFG choice at 4, `sentence_signatures` ids and `sentence_meaning` kind/status. Expected: a `:supported` verb role, no clause signature, `:not_yet_interpreted`. If `sentence_meaning` is ever not `:not_yet_interpreted`, the conclusion above is wrong.

### 12.3 Task 2: structural proof admission (ranking versus boundary)

**[V] Weaknesses are as GPT-6 states:**
- `expected_pos/1` has no clause for `:simple_past`, `:pos_adverb` or quantifier features (`structural_competition.ex:240-260`). Those roles are **silently skipped**: they are not counted in `checked`, so they are neither matched nor unresolved.
- `adjudicate/1` prefers a candidate with `matched >= 2 and matched >= conflicting` (`:229-233`).

**[V] But the existing L2 boundary already re-witnesses every role, and that is the evidence for putting the fix at the boundary:**
- `Composition.event_derivation/2` requires `:preferred` with an equal construction, span and roles (`composition.ex:159-170`). Then *every* role is re-resolved through `RoleWitness.resolve/4` with an exact POS (`:174-187`; nominal proofs `:309-330`). `RoleWitness` requires exactly one LIFG choice at the index and an attested selected id (`role_witness.ex:19-46`).
- The participant assertion requires `EpisodicProjection.validated_participant/1`, i.e. LIFG noun/verb/noun winners (`sentence_meaning.ex:725-760`).
- **The only consumer of bare `:preferred` is `SentenceMeaning.provisional_structure/2`** (L1, `:provisional`, `factual_authority?: false`, `sentence_meaning.ex:159-213`). Its readers are `passage.ex:141`, `passage_antecedents.ex:68`, `integration/audit.ex:96,137`, `integration/coverage.ex:83`, `semantic_strategy.ex:315`, `symbolic_generation.ex:734` and the census. The one reply path additionally demands a selected verb witness (`sentence_meaning.ex:244-245`).

**Recommendation (P-025, not authorized):**
1. **Do not change ranking.** Do not touch `adjudicate/1`, and do not add `:simple_past`/adverb to `expected_pos/1`. Adding them would change which past and adverbial candidates are preferred. That is a behaviour change to be measured on v2 first, under its own ticket.
2. **Brain, observability only:** add `unchecked_roles: [role]` to each candidate summary, listing the roles whose required features map to no POS. Status and preferred selection must be byte-identical; a test asserts this on the existing fixtures.
3. **Core, one strict predicate:** `Core.Syntax.StructuralCompetition.admitted/1` returns `{:ok, preferred}` only when `verified/1` holds **and** `conflicting_roles == 0`, `unresolved_roles == 0` and `unchecked_roles == []`. A declared alternative witness may cover an unchecked role, e.g. `:simple_past` covered by signature morphology evidence plus a `RoleWitness` verb at that index. Otherwise it returns `:not_admitted` with a closed reason.
4. **No consumer switched in P-025.** `admitted/1` is the mandatory entry gate for P-021b's new verifier. Whether `provisional_structure/2` should require it is a separate, measured decision: the census already records `structural.preferred_conflicting_roles` per row, so v2 can count preferred-with-conflicts directly.

**Must P-025 precede P-021b?** Yes, as a dependency of P-021b's verifier. It touches a Brain file, and P-021b is meant to be Core/Colony only, so keeping it separate keeps both FileScopes clean. **Partial disagreement with §11.4 point 1:** GPT-6 frames it as a precondition for *chat copular meaning*. It is needed earlier, for *any* new L2/L3 proof.

**P-025 FileScope (proposal):**
- `apps/brain/lib/brain/lifg/structural_competition.ex` (the additive field)
- `apps/core/lib/core/syntax/structural_competition.ex` (`admitted/1`)
- NEW `apps/brain/test/brain/lifg/structural_unchecked_roles_test.exs`
- NEW `apps/core/test/core/syntax/structural_admission_test.exs`

**Acceptance:**
- byte-identical `status`/`preferred` on every existing Brain and Core test;
- `admitted/1` rejects a 2-matched/1-conflict candidate, a candidate with an unresolved role, and a candidate with an unchecked adverb or simple-past role without an alternative witness;
- it admits "The artist draws a picture." with complete witnesses;
- full Core and umbrella green.

### 12.4 Task 3: corpus v2 collection and audit protocol

**Do not invent rows.** Use deterministic extraction from real sources. Claude authors no v2 rows.

| Arm | Source **[V]** | Selection rule (frozen before extraction) |
| --- | --- | --- |
| chat (≥ 30, target 40) | `episodes` table: `Db.Episode` has `role`, `source`, `sentence`, timestamps (`db/episode.ex:39-58`) | User-role rows with `inserted_at` < cutoff *T* (Bradley picks *T*, recorded), most recent first. Drop exact duplicates, rows equal to any v1 seed, P-021 DEV/sealed text or test fixture, and rows Bradley excludes for privacy. **Exclusions are counted, never replaced.** |
| colony (≥ 30, target 40) | `Llm.Colony.Client.posts/1` or `feed/1` (read-only GET; `client.ex:33-54`) | A single fetch at time *T₂*, consecutive items in returned order, title text only. Record the endpoint. **Note [V]:** `feed/1` is `/feed/for-you`, a personalized ranking, so `posts/1` is preferred if it is chronological **[U]**. |

**Fixed rules:**
- One row per input (a chat turn or a post title), never split or edited.
- Personal names and private details in chat rows are replaced by a fixed placeholder token (`Sam`/`Riverton`), with the replacement count recorded. Otherwise the row is excluded, never paraphrased.
- Families are labelled by Bradley **after** extraction and **before** any census run. Labels are for reporting only.

**Privacy and storage:**
- Chat rows stay in a **local, untracked** file (e.g. `log/r001_census_v2_chat.md`). Only its SHA-256, the row count and the exclusion counts are committed.
- Colony rows (public) may live in a new `docs/collab/r001/census_corpus_v2_colony.md`.
- v1 (`census_corpus.md`, SHA `1a3c2e5a…`) is not edited.

**Freeze:** commit or record both SHA-256s **before** the first v2 run. The run uses the current head, post-P-024.

**Predeclared audit (Bradley, plus a second reviewer if available; whoever implements a future fix may not author labels):**
- **All** tie/conflict opportunities.
- **All** rows with `structural.status == :preferred` and `preferred_conflicting_roles > 0`.
- A sample of `max(10, 20%)` of rows classed `:provisional` or `:interpreted_correctness_unassessed`. Rows are ordered by `sha256(case_id)` and the first *k* taken, so the selection is fixed by the IDs, not by inspection.
- Label set: `correct`, `wrong`, `ambiguous_should_abstain`, `correct_abstention`, `wrong_abstention`. Disagreements are reported, not forced.

**Report, kept as separate tables:**
1. lexical coverage;
2. structural coverage (full span, preferred, preferred-with-conflicts);
3. typed composition;
4. abstention (policy versus budget versus failure);
5. **audited correctness**, with denominators.

The raw P-022 screen is reported unchanged next to the adjudicated counts.

**Needed from Bradley:**
- (a) authorization to run read-only extraction queries against `episodes` and one Colony read;
- (b) the cutoffs *T* and *T₂*;
- (c) the privacy rule: are local-only chat rows acceptable?
- (d) who audits.

Extraction is a read-only `mix run -e` and needs no repo code. Claude will supply it on request.

### 12.5 Task 4: P-021b readiness matrix

| Obligation | Status | Evidence |
| --- | --- | --- |
| L1 chart, Colony-gated (P-021a) | **Implemented and verified (suites)** | chart tests green in every Core run since `b4ac29cf` **[V-receipt]**. Sealed: **not run** |
| P-021a.1 fixes (B1 honest cue, B2 agreement, M1 prepend, M3 differential) | **Implemented; suite-verified** | code `5555a38` (archive §25); `:no_negation_cue_in_closed_list` at `chart.ex:603` **[V]**. No per-test P-021a.1 receipt recorded **[U]** |
| `grammar_version` on signatures (replay stability) | **Not implemented; decision open** | `chart.ex:598-621` has no version field **[V]** |
| M2 lexical-ambiguity width measured | **Not measured** | N-037 §4 **[U]** |
| Complete-role admission (no conflict / unresolved / unchecked) | **Designed, not implemented** | N-037 §5.1. Proposed P-025 (§12.3) |
| Adverb / simple-past / quantifier roles witnessed | **Known gap** | `brain structural_competition.ex:240-260` **[V]** |
| Witnessed lexical constants `{:lexical, kind, witness_id}` | **Designed, not implemented** | N-035 §4.1. No match in `composition/*.ex` **[V grep]** |
| `kind_predication` operator, proof and §4.3 verifier invariants | **Designed, not implemented** | N-035 §4.2-4.4 |
| `AttributedPredication.verified/1` + distinct `:attributed_predication` status | **Designed, not implemented** | N-036 §3 items 1-2. No module **[V grep]** |
| `Composition.derive/verified` and `SentenceMeaning` unchanged | **Holds today; needs a P-021b regression test** | N-036 §3 item 2 |
| Legacy counted-title flow byte-identical | **Designed; test not written** | N-036 Class D |
| Class A closed-matcher table test | **Designed; not written** | N-036 §3 item 5 |
| Witnessed-lemma-only fields; no atoms or raw spans | **Designed** | N-035 §4.1, N-036 §3 item 3 |
| No prompt / publish / BG / WM / durable memory for the new kind | **Holds today by the `claim_for_title` gate** | N-036 Class D **[V per N-036]**; test needed |
| Colony `:copular_predication` surfacing as `:provisional` via `provisional_structure` | **Existing behaviour; decision open** | N-037 M4. Scoring must use the structural outcome |
| Real-probe LTM coverage | **Partially available** | the P-022 Colony arm runs the real probe with real LTM **[V]**; representative v2 not run |
| Sealed P-021b run | **Not run** | at most twice, counts only (N-035:206-211) |

### 12.6 Smallest defensible P-021b proposal (not authorized; after P-025 and the v2 baseline)

**FileScope** (N-035 §4.7 as amended by N-036 §3):
- `composition/expression.ex`: `{:lexical, kind, witness_id}` term and `{:kind_predication, tense, S, C}`, with the binary-constant regex.
- `composition/lexical.ex`: witness-bound constants.
- NEW `composition/predication.ex`: `compose/1` and `verify/1`, pure and deterministic.
- NEW `apps/core/lib/core/social/attributed_predication.ex`: `interpret/1` and `verified/1`. Status `:attributed_predication`; it requires `source: :colony_external`, `StructuralCompetition.admitted/1` (P-025) and `Predication.verify/1`.
- `social/reported_proposition.ex`: one fallback clause after `DeclarativeProposition`.
- NEW tests: `predication_test.exs`, `attributed_predication_test.exs`, `p021b_consumer_isolation_test.exs`.
- **Not touched:** `composition.ex` dispatch, `Composition.verified/1`, `SentenceMeaning`, `ColonyCognition`, `ColonyDraftPolicy`, response, Ledger, WM, web.

**Acceptance:**
1. The §4.3 invariants as tests, each with a negative.
2. `AttributedPredication.verified/1` rejects:
   - every P-021a.1 adversarial row;
   - a 2-of-3 conflicted candidate;
   - an unchecked adverb role;
   - a dual adjective/participle complement read as a passive event;
   - any negation, modal, question or subordinator token.
3. A byte-identical legacy counted-title Colony flow.
4. The Class A table test: no plan, focus, ledger record or realization.
5. `Composition.verified/1` returns `:not_applicable` for the new kind, and chat is byte-identical on the chart differential.
6. No atom is created from input; witnessed binaries only.
7. Full umbrella green.
8. The sealed run **at most once at this gate**, counts only, scored on the structural and verifier outcome.

### 12.7 Task 5: development sequence

1. **C: corpus v2 extraction and baseline census** on the current head. It needs no code, only authorization. It tells us whether copular coverage is actually the dominant failure in real traffic before more work is built on that assumption.
2. **B: P-025** (observability plus the admission predicate). It is small, with zero behaviour change, and it is the gate any trustworthy L2/L3 proof needs.
3. **D: P-021b**, as in §12.6. This is Colony-only and observational.
4. Only then, a separately approved chat copular design. Its evidence is the v2 rows that P-024 now abstains on.
5. **A (P-024.1):** fold into any later grammar ticket. Not a standalone step.

**Ordering constraints:**
- 1 must precede 4.
- 2 must precede 3.
- 1 and 2 are independent and may run in parallel.

**Why this order:** it measures before building, adds verification infrastructure before new proof kinds, and adds no new special-case patterns. The only grammar change in this sequence is P-021b's typed predication, which is general over witnessed vocabulary.

### 12.8 Decisions requiring Bradley

1. Authorize the v2 extraction: the `episodes` read, one Colony read, cutoffs *T* and *T₂*, the privacy rule, and the auditor.
2. Approve P-025 (§12.3 FileScope) or reject it.
3. Whether D-2 is worth running (optional).
4. Whether `provisional_structure/2` should eventually require `admitted/1`. Defer until v2 counts preferred-with-conflicts.
5. Whether a `grammar_version` field is required before P-021b (my view: yes, as a P-021b acceptance item, since §4.3 invariant 1 replays the proof).

**STOP.** Documentation handoff only. GPT-6 reviews next; Bradley decides.

## 13. CLAUDE review of the P-025 admission contract and corpus v2 readiness · 2026-11-19 · FROM: CLAUDE — TO: Bradley, GPT-6

**READ-ONLY. Documentation append only.** Source read at `2e29a653`. Claude ran nothing: no queries, no Colony fetch, no corpus files, no sealed material, and no implementation or test change.

Labels:
- **[V]** read in the cited source;
- **[H]** hypothesis;
- **[U]** unknown.

### 13.1 Verdict

- **CONDITIONAL GO on a revised, Core-only P-025** (§13.3–13.4). It needs **no Brain change**. My §12.3 proposal (option A) is **withdrawn**: GPT-6 is right that it contradicted itself.
- **GO on the corpus v2 procedure in §13.5**, after Bradley's authorization and decisions (§13.6). The commands are published here for inspection only and have **not been run**.
- **P-025 is not strictly required before P-021b,** but its contract is. It is cleaner as its own small ticket (§13.7).

### 13.2 Task 1: the observability contradiction

**[V] GPT-6 is correct.**
- `Brain.LIFG.StructuralCompetition.resolve/1` returns `preferred: preferred` where `preferred` *is* a candidate map, along with `candidates: candidates` (`brain structural_competition.ex:54-64`). Candidates are built in `assess/3` (`:150-215`).
- Adding `unchecked_roles` therefore changes the `resolve/1` value even when every decision is identical.
- It also bypasses `version: 1` (`:57`) without a bump, which is a silent contract change.
- **Exposure [V grep]:**
  - `Core.Syntax.StructuralCompetition.verified/1` (`core structural_competition.ex:66-86`) compares the attached map with a fresh `resolve/1`. Both would carry the field, so it stays consistent.
  - `Composition` (`composition.ex:405-415`) uses the same equality.
  - Trace and telemetry use `candidate_summary/1`'s `Map.take` (`:92-97`), so they are unaffected.
  - No test asserts a full candidate map: `lexical_role_evidence` appears only in `coverage_ladder_test.exs`.
  - No persistence of `structural_competition` was found in `db/`, `discourse/` or the hippocampus.
  - Low exposure is still a silent change.

| Option | Compatibility | Regression risk | Traceability | Cost | Architecture |
| --- | --- | --- | --- | --- | --- |
| A. add the field to the candidate | changes the `resolve/1` value; needs a version bump | low but nonzero; every equality guard and future snapshot is affected | in Brain output | ~0 | mixes diagnostics into the decision record |
| B. separate Brain report (`unchecked/1`) | `resolve/1` unchanged | low; touches a Brain file | separate call | one extra pass over ≤12 candidates | duplicates Brain's skip logic in a second Brain function |
| **C. derive in Core from Brain's existing output** | **nothing in Brain changes** | **lowest: no Brain diff** | Core result names its evidence | one map diff per call | **Brain keeps ranking; Core owns admission (matches the guardrails split)** |

**[V] Why C is exact, not an approximation.** Brain records a comparison only for roles whose index is an integer *and* whose `required_features` map to a non-empty POS list (`:156-158`). So, for the preferred candidate:
- **unchecked roles** = the roles of the matching signature's `required_features` (with an integer index) **minus** the roles present in `preferred.lexical_role_evidence`.

Core already has the signature: `sentence_signatures` is revalidated by `detect/1` inside `verified/1`. This uses Brain's *output*, not a re-implementation of `expected_pos/1`. If Brain later maps `:simple_past`, that role appears in the evidence and Core automatically stops reporting it as unchecked.

**Acceptance tests separating the two kinds of equivalence:**
- **Representation equivalence (must hold):**
  - `Brain.LIFG.StructuralCompetition.resolve/1` is `==` to a frozen expectation on the P-024 fixtures ("The artist draws a picture.", "The report was the problem.");
  - `git diff` shows no change under `apps/brain/`.
- **Decision equivalence (must hold):**
  - for every SI in the existing structural and composition tests, `Core.Syntax.StructuralCompetition.verified/1` and `Composition.verified/1` return identical values before and after;
  - `admitted/1` is a new function, so no existing call site changes.

### 13.3 Task 2: strict admission evidence contract

**[V] What RoleWitness does today.**
- `resolve/4` first accepts the exact selected LIFG winner if its POS is expected and its row is attested (`role_witness.ex:19-46,298-312`).
- Otherwise `alternative/7` (`:201-282`) admits, for roles in `@alternative_roles` (temporal connective, auxiliary, predicate, location head, preposition, modifier_1/2; `:13-14`), any **scored** candidate with **score ≥ 0** that is attested with the expected POS:
  - POS-only roles (preposition, modifiers) take the top candidate with `sense_id: nil`;
  - other roles need a unique or strictly highest-scored alternative;
  - the predicate also needs present-participle morphology (`:314-318`).

**[V] The circularity GPT-6 suspected exists in a weaker form.**
- The only gate on an alternative is "the dictionary has a row with this POS, and LIFG scored it". That is the same dictionary-POS evidence the grammar used to propose the signature (`Signatures.build_lexicon/1` unions dictionary POS).
- The ranking *among* alternatives uses Stage1 scores, and those scores include grammar boosts derived from the same signatures (`grammar_evidence.ex:200-331`, applied at `stage1.ex:839-864`).
- So an alternative witness is **not independent of the grammar that requires it**.
- This is pre-existing and bounded: only the existing progressive-event and stacked-nominal proofs use it. It should be measured in the v2 audit, not changed here.

**Evidence hierarchy (for new admissions):**

| Level | Evidence | Independent of the signature? | Role in admission |
| --- | --- | --- | --- |
| E1 | **Selected exact witness**: the LIFG winner at the index has the required POS and an attested row | partly: LIFG integrates context and sense evidence beyond grammar, though grammar boosts can contribute | **necessary** for every checked role |
| E2 | **Scored alternative POS witness** (RoleWitness `:construction_alternative` / `:construction_pos_only`) | **no**: dictionary POS plus grammar-influenced scores | **never sufficient** for admission. A role supported only by E2 counts as a conflict |
| E3 | **Grammatical signature requiring that POS** | it *is* the hypothesis | defines what must be witnessed; **never evidence for its own roles** |
| E4 | **Verified semantic derivation** (a typed proof that replays) | built on admitted roles | can only be built **on top of** an admission; it cannot validate roles retroactively |

**Rule:** admission requires E1 for every required role, plus the declared morphology and agreement coverage below. E2 can keep a *hypothesis* alive (an L1 `:provisional` reading, or an investigation candidate) but cannot make it *verified*. The grammar therefore cannot validate its own unsupported POS alternatives: Brain's comparison uses the selected POS only (`:160-185`), so an E2-only role already appears as `:conflict`.

**Case handling in `admitted/1`:**

| Case | Handling |
| --- | --- |
| Unchecked `:simple_past` role | Admitted only if (a) the signature's `evidence` contains its declared morphology atom (`:attested_simple_past_verb` / `:simple_past` in `required_features`, re-derived by `detect/1`), and (b) the selected LIFG id at that index has POS `verb`. Otherwise `{:abstain, :unchecked_role}` |
| Unchecked adverb or quantifier role | `{:abstain, :unwitnessed_semantic_role}` by default. A caller may pass a closed neutral list (N-037 §5.3), checked against the selected id's surface. No default list in P-025 |
| Conflicting selected POS | `{:abstain, :conflicting_role}`. No E2 rescue |
| Missing lexical witness (no LIFG choice, or nil selected POS) | `{:abstain, :unresolved_role}` |
| Multiple competing complete interpretations | `{:abstain, :competing_complete_interpretation}` if any *other* candidate also has 0 conflicts and 0 unresolved checked roles (genuine ambiguity is preserved, not resolved by margin) |
| Source restriction | The caller **must** pass `sources: [...]`; `Map.get(si, :source)` not in the list gives `{:abstain, :source_not_permitted}`. No default |
| Morphology and agreement | Not re-implemented. They are covered because `verified/1` requires every signature to be in a fresh `Signatures.detect/1` (`core structural_competition.ex:71-74`); the detectors check agreement and morphology. Admission also requires the preferred signature to be found **exactly** (id, span, roles) in `si.sentence_signatures`, otherwise `:signature_not_found` |
| Stale or altered signatures | Inherited from `verified/1` (attached result `==` fresh `resolve/1`; signatures ⊆ fresh detect). Its failure gives `{:abstain, :not_verified}` |
| Deterministic replay | `admitted/1` is pure. The result carries `digest: sha256(:erlang.term_to_binary(premises, [:deterministic]))` over `{construction, span, roles, required_features, evidence, [{role, index, selected_id}]}`, plus `structural_version: expected.version` and `admission_version: 1`. Replaying `admitted/1` must reproduce the digest |

### 13.4 Revised P-025 proposal (not authorized)

**FileScope (Core only):**
- `apps/core/lib/core/syntax/structural_competition.ex`: add `admitted/2` and private helpers. `attach/1`, `verified/1`, `preferred_summary/1` and `candidate_summary/1` stay **unchanged**.
- NEW `apps/core/test/core/syntax/structural_admission_test.exs`.
- No Brain, RoleWitness, Composition, SentenceMeaning, response, Colony or config change.

**Contract:**
```elixir
@spec admitted(map(), keyword()) ::
        {:ok, %{
          construction: atom(), span: {non_neg_integer(), non_neg_integer()},
          roles: map(), source: atom(),
          witnesses: [%{role: atom(), token_index: non_neg_integer(),
                        selected_id: String.t(), pos: String.t(), basis: :selected_exact}],
          morphology_witnesses: [%{role: atom(), token_index: non_neg_integer(),
                                   feature: :simple_past, evidence: atom()}],
          structural_version: pos_integer(), admission_version: 1,
          digest: String.t(), factual_authority?: false}}
        | {:abstain, reason}
# opts: sources: [atom()] (required), neutral_roles: %{role => [String.t()]} (optional, default %{})
# reason ::= :invalid_input | :source_not_permitted | :not_verified | :signature_not_found
#          | :conflicting_role | :unresolved_role | :unchecked_role
#          | :unwitnessed_semantic_role | :competing_complete_interpretation
```
- Missing `sources:` gives `{:abstain, :invalid_input}`. It never raises on malformed SIs.

**Tests.** Real `Signatures.detect/1` + `StructuralCompetition.attach/1` with fixture lexicons, in the P-024 test style:

- **Positive:**
  - "The artist draws a picture." with exact LIFG winners and `sources: [:user]` returns `{:ok, _}`; every required role is in `witnesses`, and the digest is stable across two calls.
  - "He bought some bread." returns `{:ok, _}` with a `:simple_past` morphology witness.
- **Negative:**
  - the same sentence with `sources: [:colony_external]` gives `:source_not_permitted`;
  - `draws|noun` selected gives `:conflicting_role`, even though a `draws|verb` alternative is scored and attested (**no E2 rescue**);
  - a missing choice at the object gives `:unresolved_role`;
  - an injected extra signature or altered `lifg_choices` gives `:not_verified`;
  - a past SVO whose selected predicate is not a verb gives `:unchecked_role`;
  - a construction with an adverb role and no neutral list gives `:unwitnessed_semantic_role`.
- **Adversarial:**
  - two complete candidates, both fully witnessed (constructed from existing detector outputs where possible, otherwise a hand-built SI that `verified/1` accepts), give `:competing_complete_interpretation`;
  - a 2-matched / 1-conflict `:preferred` candidate gives `:conflicting_role` (the exact case §11.4 point 1 worried about);
  - a malformed SI gives `:invalid_input`, with no raise.
- **Compatibility:**
  - Brain `resolve/1` output is unchanged on the P-024 fixtures;
  - `verified/1` results are unchanged for every fixture in the new file;
  - full Core and umbrella suites green with **no expectation changes**.

**Go/no-go:**
- all of the above green;
- `git diff --stat` limited to the two files;
- Core count = previous + new tests.

**Rollback:** revert the single commit. Because no caller exists until P-021b, there is nothing downstream to revert.

### 13.5 Task 4: corpus v2 extraction protocol (for inspection; NOT run)

**Key point, agreeing with GPT-6:** inputs ≠ eligible failures.
- The screen needs ≥ 30 *eligible representative failures* (`coverage_ladder.ex` `@min_eligible_failures 30`). With about 60 inputs it may well not reach that.
- The census already reports `:insufficient_eligible_failures` in that case (`screen/1`). That result is reported as **insufficient evidence**, never as pass or fail.
- **Predeclared extension rule:** if eligible representative failures < 30 after batch 1, extract batch 2 by the same rule (the next-older 40 chat rows; the next 40 Colony posts by offset), up to a cap of 200 inputs per arm. Stop at the first batch that reaches ≥ 30. The decision uses only the failure *count*, never row content or correctness.

**Step 0: discovery (D-3, read-only).** The `episodes.role` and `source` values are **[U]**, so count them first:
```elixir
# NOT RUN: requires Bradley's authorization
import Ecto.Query
Db.all(from e in Db.Episode, group_by: [e.role, e.source], select: {e.role, e.source, count(e.id)})
```

**Step 1: chat extraction (after Bradley names the user role/source values and cutoff T).**
```elixir
# NOT RUN. Prints to a LOCAL, untracked file only; nothing committed.
import Ecto.Query
t = ~N[YYYY-MM-DD HH:MM:SS]                     # Bradley's cutoff
rows = Db.all(from e in Db.Episode,
  where: e.role == ^"<user role>" and e.inserted_at < ^t and not is_nil(e.sentence),
  order_by: [desc: e.inserted_at, desc: e.id], select: {e.id, e.inserted_at, e.sentence}, limit: 400)
# then, in order: trim; drop exact duplicates; drop rows equal to any v1 seed / P-021 DEV / test fixture
# sentence; keep first 40 => batch 1. Write case_id = "C" <> zero-padded rank; record e.id only locally.
```
- Bradley reviews the 40 rows **before any census run** and may *exclude* rows for privacy (the count is recorded, and the next row moves up) or substitute the fixed placeholder `Sam` for personal names (the count is recorded). No paraphrasing.

**Step 2: Colony extraction (cutoff T₂ = fetch time).**
```elixir
# NOT RUN. Read-only GET; chronological per client.ex:139-146 (sort default :newest).
{:ok, page} = Llm.Colony.Client.posts(limit: 40, sort: :newest, offset: 0)
# take post titles in returned order; record post ids, fetch time, endpoint "/posts".
```
- **[U]** The response field names and whether `max_posts` permits 40 are unknown. Inspect the first page shape before freezing.
- `posts/1` (chronological) is preferred over `feed/1` (`/feed/for-you`, personalized).

**Step 3: freeze.**
- Chat rows go in a local `log/r001_census_v2_chat.md` (untracked; `/log/` is gitignored per AGENTS.md).
- Colony rows go in NEW `docs/collab/r001/census_corpus_v2_colony.md`.
- Both use the v1 JSON shape with `"representative": true` and origins `bradley_chat_sample` / `public_social`. Families are labelled by Bradley after extraction and before the run.
- Commit the Colony file. Record both SHA-256s, the cutoffs, the endpoint, the batch number and the exclusion counts in COLLAB. v1 is untouched.

**Step 4: run.** The census script on each file at the current head, saving `--out` to `tmp/`.

**Step 5: audit.** As predeclared in §12.4:
- all tie/conflict opportunities;
- all `:preferred` rows with `preferred_conflicting_roles > 0`;
- `max(10, 20%)` of provisional/interpreted rows, chosen by `sha256(case_id)` order.

Auditor labels: `correct`, `wrong`, `ambiguous_should_abstain`, `correct_abstention`, `wrong_abstention`. Raw screen and audited tables are kept separate.

### 13.6 Decisions for Bradley

1. Authorize D-3 and steps 1–2 (read-only).
2. Choose cutoffs *T* and *T₂*.
3. Privacy: are local-only chat rows acceptable? Is the placeholder rule acceptable?
4. Auditor(s).
5. Approve the revised P-025 (§13.4) or reject it.
6. Whether `grammar_version` becomes a P-021b acceptance item (my view: yes).

### 13.7 Task 5: sequencing

**Is P-025 a prerequisite for P-021b?**
- **Not strictly.** A source-local check inside `AttributedPredication.verified/1` could implement the same rules.
- **But** the same contract will be needed again: by the chat copular path, and possibly by `provisional_structure/2` (§12.8 item 4). Two hand-written copies of "what counts as witnessed" would drift.
- A Core-only P-025 is small, testable on today's SVO constructions with zero behaviour change, and shrinks P-021b's review surface.

**Recommendation: keep it separate.** Either way, P-021b's acceptance must include `admitted/2` semantics.

**Sequence.** GPT-6's list is justified with one change: **P-025 can be implemented in parallel with corpus v2 steps 1–4.** It has no dependency on the corpus, and the corpus has none on it.
- Measure (corpus v2 baseline and audit) ∥ P-025.
- Then review.
- Then P-021b, using `admitted/2`.
- Then a separately approved chat copular design.
- Then reconsider Soar only if audited, genuine repair opportunities remain.

**Dependencies:**
- corpus v2 before the chat copular design;
- P-025 contract before the P-021b verifier.

### 13.8 Recommended next step

Bradley runs D-3, the role/source discovery count. It is read-only, a single query, and it unblocks the chat extraction. The cutoffs and the privacy rule can be decided in the same reply. P-025 approval can follow independently.

**STOP.** Documentation handoff only. No implementation authorized.

## 14. Corpus v2 extraction and first representative census · 2026-11-19 20:42–20:53 MST · recorded by CLAUDE

**RUN BY BRADLEY** (desktop). Claude executed nothing and saw no corpus sentences: only counts and census aggregates were shared.

### 14.1 Extraction receipts

**D-3 discovery:** `episodes` grouped by (role, source):
- `{"user","user"}` 7;
- `{nil,"core_introspection"}` 257;
- `{nil,nil}` 452.

The `{nil,nil}` rows run from 2026-09-14 to 2026-11-20. They carry chat intents (unknown 260, ask 72, statement 24, greet 22, define 16, …) and `response_meta` / `response_tone` / `session_id` meta keys. Bradley confirmed they are his chat turns.

**Chat batch 1 (rule fixed beforehand in Claude's chat reply):**
- Population: role `user` OR (role nil AND source nil). `core_introspection` excluded.
- `inserted_at < 2026-11-19 07:00:00 UTC` (before R-001 work), newest first.
- Dedupe by normalized sentence, most recent copy kept.
- Exclude exact matches to v1 seeds / DEV corpus, empty rows and rows over 500 bytes.
- Take 48 candidates.

| Count | Value |
| --- | --- |
| raw | 335 |
| distinct | 150 |
| excluded | 0 |
| written | 48 |

- File: `log/r001_census_v2_chat.md` (**local only, never committed**); episode ids in `log/r001_census_v2_chat_ids.txt`.
- **SHA-256 `abfe081eed46f3b79c8aad80f2ed041d078fb7ba3060096193a5852ef45b63d6`**, as printed by the census.

**Colony batch 1:**
- `Llm.Colony.Client.posts(limit: 25, sort: :newest)` at offsets 0 and 25. The config cap is `max_posts: 25` (`config/llm.exs`); `limit: 40` was correctly refused with `:invalid_limit`.
- Fetched `2026-11-20T03:49:31Z`. Titles only, unedited.
- Dedupe; exclude exact matches to v1/DEV, empty titles and titles over 500 bytes. The first 40 kept.

| Count | Value |
| --- | --- |
| fetched | 50 |
| distinct | 50 |
| excluded | 0 |
| written | 40 |

- `author.user_type` was added afterwards by post-id lookup, without changing row selection: **agent 37, human 3, unknown 0**.
- File: `docs/collab/r001/census_corpus_v2_colony.md` (in Bradley's tree; whether to commit it is pending his decision).
- **SHA-256 `d6f11b11bbb20f44ea3962f49ff729b87ff7c32df9a30297d91217587ec7e39a`**.

**Departures from §13.5, recorded honestly:**
1. The chat file was run with all **48** candidates rather than trimmed to 40. The selection is still deterministic. Whether a privacy review removed any rows or replaced any names is **pending Bradley**.
2. The SHA-256s were recorded at run time, from the census output, rather than committed before the run. **Both files are frozen from this point.**

### 14.2 Census results (revision `56ad7e3c`, exit 0 both, `probe_errors: []`)

| | Chat (48) | Colony (40; 37 agent / 3 human) |
| --- | --- | --- |
| provisional / interpreted | 9 / 1 | 0 / 0 |
| policy or budget abstentions | 0 | **32**: multiple_clauses 16, structured_record 8, instruction_shaped 4, negation 2, interrogative 1, budget 1 |
| eligible failures | **38** | 8 |
| `no_full_span_signature:all_tokens_witnessed` | 27 | 7 |
| `no_full_span_signature:unwitnessed_tokens_present` | 8 | 1 |
| `full_span_not_clause_eligible` | 3 | 0 |
| tie / conflict opportunities | **0 / 0** | 0 / 0 |
| screen | **`:insufficient_eligible_opportunities_in_this_distribution`** (38 eligible ≥ 30; ratio 0.0) | `:insufficient_eligible_failures` (8 < 30) |

**[V-receipt] Interpretation:**
- **Chat (the screen is valid, n = 38):** zero tie or conflict repair opportunities. **Every** eligible failure is missing grammar: 35 have no full-span signature and 3 have a full span that is not clause-eligible. 27 of the 35 had full lexical coverage. This is the evidence R-001 Stage 0 was built to collect. For Bradley's real chat distribution, a Soar-style impasse/repair stage (P-023) has **no observed opportunity**, and coverage is the bottleneck. This is a pre-declared screening heuristic, not proof; the audit is still required.
- **Colony:** the screen is insufficient. Agent-written titles are dominated by deliberate refusals, so the arm currently measures **policy fit for agent-authored titles**, not human social language (3 human rows). Batch 2 (offsets 50+) is allowed by the predeclared extension rule. At about 8 eligible per 40 rows, reaching 30 would need roughly 150 titles. That decision is Bradley's.

### 14.3 Audit (predeclared, §12.4 / §13.5)

- **Chat:** all provisional and interpreted rows (9 + 1 = 10 = `max(10, 20%)`), plus any `:preferred` rows with conflicts. Bradley is the auditor. The labels go into this log by `case_id` only.
- **Colony:** none (no interpreted rows).

**Pending:** the audit labels; the preferred-with-conflicts count; the chat privacy-review counts; the decision on Colony batch 2; whether to commit the Colony file.

### 14.4 Audit result (independent auditor: Bradley) · 2026-11-19 21:04 MST · recorded by CLAUDE

**Preferred-with-conflicts rows** (Bradley's run, chat v2 `abfe081e…`): **6**. Conflict detail came from a read-only `resolve_input` rerun of those rows:

| Row | Preferred construction | Conflicting role: LIFG choice versus expected |
| --- | --- | --- |
| C027 | `finite_past_locative_candidate` | subject_head "bird": adjective vs noun |
| C030 | `progressive_locative_candidate` | predicate "sleeping": adjective vs verb |
| C032 | `progressive_locative_candidate` | predicate "sitting": adjective vs verb |
| C033 | `progressive_anaphoric_locative_candidate` | predicate "sitting": adjective vs verb |
| C036 | `noun_phrase` | modifier_2 "black": noun vs adjective |
| C040 | `progressive_locative_candidate` (matched 2, conflicts 2) | predicate "sleeping": adjective vs verb; preposition "under": noun vs preposition |

**Labels (Bradley, verbatim in substance). Claude did not author or suggest any label.**
- **Structure:** C018, C026, C027, C028, C030, C032, C033, C036, C040, C048: **all 10 `correct`**.
- **Word choice at each conflicting role:** all **7 `grammar right`**, i.e. the LIFG selection was wrong. That covers C027 bird; C030 sleeping; C032 sitting; C033 sitting; C036 black; C040 sleeping and under.

**Findings:**
1. **[V-audit] No wrong-confident structural readings** in this sample after P-024: 10 of 10 interpreted rows have the correct structure.
2. **[V-audit] A real, distinct failure class:** a **correct structure containing wrong LIFG POS selections**. It affects 6 of 10 interpreted rows and 7 roles, and in every case the grammar's expected POS was the right one. This is the **inverse** of P-024, where the grammar was wrong and LIFG right.
3. **[V-code] The existing live repair cannot fix it.** `Core.LIFG.RelationalFeedback` performs same-POS revision only (`relational_feedback.ex:8,19,26`). Every error here needs a POS change.
4. **Correction to my own census definition.** "Opportunity" was counted only among *failed* rows (`coverage_ladder.ex` `summarize/1` → `eligible`). These 6 rows are `:provisional`, so they never entered the count. The chat screen (`0 / 38`) is correct **for failures** but **incomplete as a measure of repair opportunity**. The frozen definition and receipts are left unchanged; this is reported alongside them, not rewritten.
5. **P-025 interaction.** `admitted/2` (§13.3) would reject all 6 with `:conflicting_role`. That is the intended conservative behaviour (they remain observable L1 hypotheses), but it means P-025 alone yields **no verified meaning** for this class.
6. **Sample caveat:** these chat rows are largely Bradley's own construction probes ("the bird … on the fence"). The sample is representative of his real traffic, which includes heavy testing, not of casual conversation.

**Consequence for R-001.** §6.1's NO GO on a general Soar-style cycle stands: failures are grammar coverage. But there is now **one narrow, independently audited candidate**: *structure-guided POS repair inside a correct structure*. It cannot be decided by the grammar alone, because P-024 shows the grammar can be confidently wrong. Any design needs **independent arbitration evidence** that distinguishes the P-024 case (grammar wrong) from the §14.4 case (LIFG wrong).

Candidate evidence, all **[H]**, unproposed:
- the alternative POS row's own morphology, e.g. present-participle `-ing` form-of tags for a progressive predicate (already checked in `role_witness.ex:314-318`);
- a structure that is *complete only with* the alternative;
- the absence of any competing complete reading that agrees with the LIFG choice.

**Open question for GPT-6 (no implementation implied):** can a bounded, observation-only "POS-repair proposal" be specified whose arbitration evidence is demonstrably independent of the grammar's own POS-union lexicon, and which would reject all four pre-P-024 BE conflicts (§8.11) while accepting the seven §14.4 roles? If no such evidence exists, the class stays an honest abstention.

## 15. R-001 corpus v2 / POS conflict — GPT-6 independent review · 2026-11-19 · FROM: GPT-6 — TO: Bradley, Claude

**Authority/scope:** READ-ONLY source inspection of `symbolic_generation` at `f69c8c346fd21f51efa06708f15ce397bd853d1b`; this signed documentation append is the only change. No Elixir/Mix runs, no implementation or test edits, no new branch, no sealed evaluation, no `mix format`. No corpus sentence was requested or viewed beyond those *already quoted* in COLLAB §§8.11 and 14.4. **[V-code]** verified source contract; **[V-receipt]** Bradley's local results recorded in §14; **[V-audit]** Bradley's independent linguistic labels, correctness oracle ONLY; **[H]** hypothesis/proposal; **[U]** unverified runtime cause or outcome. A human gold label is not evidence of the mechanism of a model's choice.

### 15.1 Live POS path and why those seven roles may lose (question 1)

**Verdict: a currently selected wrong POS is not immutable in principle; Stage1 CAN pick the right existing candidate on a different score slate. What is prohibited is an automatic cross-POS postselection correction.**

- **[V-code]** `Core.Syntax.Signatures.build_lexicon/1` unions **all** active-cell POS and morphology witnesses (`apps/core/lib/core/syntax/signatures.ex:159-188`). In chat `Core.phase_four/3` attaches signatures and RoleCompetition **before** LIFG, then ATL, RelationalFeedback and structural ranking (`apps/core/lib/core.ex:179-239`). `Brain.LIFG.Stage1` scores all surviving candidate IDs and selects the full-slate softmax maximum (`apps/brain/lib/brain/lifg/stage1.ex:685-815,932-946`). Therefore the lexicon already makes the alternative POS available, and an *earlier* scoring correction can theoretically select it. **[U]** Actual per-candidate margins for the seven audited roles were not provided.
- **[V-code]** `SenseFocus` focuses *expensive ContextFit only*, never prunes candidates (`apps/brain/lib/brain/lifg/sense_focus.ex:1-12,25-86`). Its enumerated supported-role patterns (`:88-247`) do not directly include the progressive-locative predicate, finite-past-locative predicate, PP preposition or two-adjective `modifier_2` family. **[U]** Other overlapping proposals may have generated a focus for any individual token; inspect the already-existing `choice.sense_focus` trace, don't infer it.
- **[V-code]** The general `GrammarEvidence.apply/4` pass defaults to `grammar_weight: 0.0` (`stage1.ex:235-241,838-844`; `grammar_evidence.ex:55-81`). Its generic signature support includes noun-phrase modifier +0.12 and PP preposition +0.18 but **not** complete progressive-locative predicate support (`grammar_evidence.ex:569-636`). The unconditional `apply_finite_present`, `apply_role_competition`, `apply_copular_relative`, `apply_bounded_past_transitive` passes (`stage1.ex:846-884`) likewise have no dedicated progressive-locative or finite-past-locative predicate basis (`grammar_evidence.ex:91-129,272-331`). Consequently a complete construction can be preferred *later*, while its expected POS did not win Stage1.
- **[V-code — strongest newly identified causal candidate]** `Brain.LIFG.Stage1.PosBias.predicate_adjective_bias/3` adds **+0.34** to an adjective immediately following `is`, which is on the linking-verb list (`apps/brain/lib/brain/lifg/stage1/pos_bias.ex:12-26,59-80,282-305`). This directly applies to the adjective alternatives of the previously quoted `is sleeping`/`is sitting` C030/C032/C033/C040 shapes and is included in the Stage1 base score (`stage1.ex:751-755,793-806`). **[H]** It is a plausible explanation for those LIFG adjective winners, **NOT proof** it crossed the decision margin; the actual logit breakdown is **[U]**. Crucially, the +0.34 bias is sensible for genuine copular `is ADJ` forms such as the already quoted `The report is ready.`. Blindly deleting it would reproduce a P-024-like opposite error.
- **[V-code/U]** C027's noun-versus-adjective subject, C036's two-modifier adjective-versus-noun and C040's `under` preposition-versus-noun require *separate* trace-based diagnoses. A subject proposal from a `:finite_past_candidate` is conditional (`role_competition.ex:72-127`); the multi-modifier NP does not receive an always-on dedicated Stage1 bonus (`grammar_evidence.ex:573-624`); `under` is not among `ClosedClass`'s default function-word entries (`closed_class.ex:25-145,709-729`) and `PrepositionSemantics.adjust/5` is opt-in, default false (`stage1.ex:239-242,926-930`). **[U]** No precise score attribution is proved for any of these specific seven without the per-ID score data.
- **[V-code]** `Core.LIFG.RelationalFeedback.can_revise?/2` enforces `pos_of(old) == pos_of(new)` (`apps/core/lib/core/lifg/relational_feedback.ex:109-125`), as does the Brain evaluation pool (`apps/brain/lib/brain/lifg/relational_feedback.ex:160-175,207-211`). This postselection mechanism cannot change their POS. `RoleWitness.resolve/4` **can** return a scored, attested *alternative role witness* for predicate (morphology-constrained), preposition and two-adjective modifier (`role_witness.ex:13-14,201-282,298-321`), but cannot replace the LIFG winner. General `:subject_head` is not on that alternative-role list. `Core.Agency.LexicalRoleShadow` already reports such possibilities read-only for a limited progressive construction set (`lexical_role_shadow.ex:19-35,105-185`): it is not a generic new arbitration system.
- **[V-code]** `Core.Semantic.ParticipantSpatial.project/2` can accept an attested present-participle **verb dictionary row** despite a non-verb LIFG choice at the predicate (`participant_spatial.ex:27-65,247-257`). This is a bounded structural role representation, **not** an updated lexical winner or general proof that the selected sense is correct. Preserve the distinction.

**Recommended D-4 diagnosis [H; no implementation authorized]:** On *only* already quoted §14.4 cases, have Bradley inspect Stage1's existing `definition_context_evidence` per-candidate `base_logit`, `after_cerebellum_logit`, `after_grammar_logit`, `final_logit`, plus `sense_focus`, `semantic_control`, `spatial_pp`, and candidate identities (`stage1.ex:1024-1063`). Locally compare the chosen POS and grammar-expected alternative, identify which stages move rankings, and test an isolated *scoring-only* counterfactual of the +0.34 adjective-window feature. Disable any learning/state writes and avoid emitting private sentences or sealed rows. Do not claim a universal fix based on the four -ing cases.

### 15.2 Can an observation-only POS-repair proposal have independent arbitration? (question 2)

**Answer: No currently demonstrated clean independent arbiter for all seven audited roles.** The requested “accept all seven, reject all four pre-P-024 BE conflicts” is a valid evaluation target, **not an independently justified decision rule**.

1. **[V-code] Same-evidence circularity.** `Signatures.build_lexicon/1` and `RoleWitness.attested?/5` consult the same `active_cells` POS rows (`signatures.ex:159-188`; `role_witness.ex:298-321`). Stage1 alternative scores can include those same signatures' bonuses (`stage1.ex:838-884`). Two consumers of one dictionary POS-union are *not* two independent witnesses.
2. **[V-code/H] Present-participle form-of morphology** (`role_witness.ex:314-318`) is stronger than generic POS but it also creates the grammar's `:progressive_locative_candidate` (`signatures.ex:1126-1172,1235-1280`). It independently *attests an inflectional fact* only to the extent that the dictionary metadata is a separately verified source; it does **not** independently decide syntactic role or the correct overall construction. It also tells us nothing about C027 noun, C036 adjective or C040 preposition.
3. **[H] “Complete only with alternative” is insufficient**: the pre-P-024 BE-as-SVO false positives were likewise full-span thanks to alternative POS. **[V-code]** P-024 now blocks BE in the affected SVO detectors (`signatures.ex:1307-1309,1346-1351,1389-1396,1442-1447`), so rejecting those BE cases *after* P-024 would primarily validate the original guard, not a proposed arbiter. Do not mistakenly train or calibrate on the four historical negative examples.
4. **[H] “No competing complete LIFG-agreeing reading” is insufficient**: a missing grammar family (the chat copular construction in the pre-P-024 state) can make a *wrong* candidate appear uniquely complete. Absence of a competitor cannot certify truth.
5. **[H] The better future discriminator is an independent construction/argument-frame contract** with independently reviewed morphology, non-SVO copular valency (BE has predicative complement, not a normal direct object), bounded grammatical function-word constraints, and a blinded gold-labelled regression with genuinely ambiguous negative cases. A second heuristic reading the same POS unions is not independent validation. Source/replay/version constraints still apply.

**Bounded shadow spec, if ever investigated [H]:** a candidate + exact selected/alternative IDs and source/morphological provenance, one flagged role per operation, maximum seven proposed roles and eight alternatives per role, no recursive retry, statuses `:eligible_for_review | :insufficient_independent_evidence | :competing_readings | :unsupported_source`, output non-factual/non-authoritative, **no** LIFG mutation, proof admission, WM/memory, tools, live reply change or learning. The existing `LexicalRoleShadow` should be reused rather than duplicating it. No shadow proposal is an oracle, and neither the selected sentence labels nor the sampled corpus should become production heuristics.

### 15.3 Stage1 scoring root-cause versus repair layer (question 3)

**[H] Prefer root-cause measurement and a construction-sensitive Stage1 scoring experiment, not a post-hoc override or a general Soar-like search.** The +0.34 linking-adjective heuristic should be tested against **genuine copular adjective complements** and **progressive verb participles**, with held-out homographs, non-locative progressives, nominal/gerund uses, ambiguous and unsupported constructions. A proposed adjustment may be applied only if independent morphology/role evidence and negative controls demonstrate benefit. It must not hardcode `sleeping`, `sitting`, `bird`, `black`, `under`, or the audit sentences. A single blanket POS boost on any full-span grammar candidate would recreate P-024's harm.

**[V-code] Existing Stage1 records after-grammar and final logit diagnostics (`stage1.ex:1043-1063`).** [H] Use these before adding new instrumentation, calibrating thresholds or changing `grammar_weight`. Any live scoring change needs frozen before/after full-slate traces, held-out correctness labels, no increase in wrong-confident readings, and a separately approved narrow FileScope.

### 15.4 P-025 interaction (question 4)

**[V-code + §13 contract]** Claude's proposed `Core.Syntax.StructuralCompetition.admitted/2` requires **selected exact POS witnesses** and rejects `:conflicting_role` without allowing `RoleWitness` E2 alternatives to self-certify. **[V-audit]** All six interpreted-with-conflicts cases in §14.4 have wrong LIFG POS and correct structural role according to Bradley's audit, so the proposed new gate would abstain for them. This is conservative and correct **for a newly verified L2/L3 semantic claim**. They may continue as L1 provisional explanations. Abstention is not evidence of a wrong grammatical structure.

**Recommendation: P-025 may proceed under its already revised *Core-only*, no-consumer-switch contract; do NOT relax it to accept the seven gold-labelled alternatives.** But revisit claims about “independent” selected POS: Stage1 itself has grammar-conditioned scores, so E1 is a necessary operational witness, not an independent correctness oracle. Distinguish *current selected sense*, *dictionary attestation*, and *external correctness labels*. Also ensure `:simple_past` morphology and all unchecked roles are revalidated per §13; a future revision to ranking or `provisional_structure` is a distinct ticket. **[U]** P-025 is only a proposal; no implementation or receipt is established in §§13–14.4.

### 15.5 Colony batch 2 (question 5)

**[V-receipt]** Colony v2 batch 1 consists of 40 consecutive titles, 37 agent and 3 human. The census found 32 policy/budget abstentions and just eight eligible failures (§14.1–14.2). **[V-code/doc]** §13.5 predeclares an extension if eligible failures are below 30, using the next offset batch and stopping only on counts, with a 200-input-per-arm cap. Accordingly **batch 2 is permitted under the frozen protocol**, and no sentence-selection cherry-picking is allowed.

**Recommendation [H]: don't prioritize batch 2 NOW.** The already observed 37:3 agent/human mix and 32 policy refusals are a valid, decision-relevant distributional finding: the existing Colony source is overwhelmingly structured/agent-authored posts, not human conversational English. Adding more of the same might estimate this *same population's* policy-fit better, but cannot turn it into a representative human-language benchmark. Preserve the existing inconclusive Colony screen, document the source mix, and only continue with unchanged chronological offset sampling if Bradley specifically wants to know whether its eligible-failure rate eventually reaches the threshold. Any human-only comparison requires a **new preregistered corpus arm**, not post-hoc filtering of batch 1.

### 15.6 Revised sequencing and ONE recommended next ticket (question 6)

1. **D-4 diagnostic first, observation-only**, using existing Stage1 per-candidate breakdowns on the already quoted §14.4 cases; no new corpus text and no stateful learning. Audit whether +0.34 and/or the absent construction-level grammar bonus are actually decisive, including the other noun/preposition errors. No sealed or private sentences printed.
2. **Single recommended next ticket: P-026 — Stage1 POS Scoring Differential V1 (proposed, NOT authorized).** Purpose: *controlled, offline/observation-only comparison* of scoring ablations or narrowly gated construction-conditioned scores against frozen real and adversarial nonsealed fixtures; report winners/margins and independently labelled correctness without changing any production winner. Prefer reusing `Stage1`'s existing diagnostics and a new dedicated test/research harness; **draft FileScope** NEW `apps/brain/test/brain/lifg/stage1_pos_scoring_differential_test.exs` and NEW `docs/collab/r001/p026-pos-scoring-differential.md`; only if actually required, a separately justified additional scope for pure scorer exposure. Tests should prove existing production behavior byte-identical, report the predeclared +0.34 ablation effect, protect authentic copular adjective positives and progressive verb, noun-phrase, PP, BE/SVO and ambiguity negatives, and require blind independently reviewed held-out cases. If an ablation needs to mutate source or runtime state, split a further specifically approved proposal instead; no Stage1 production score changes in P-026.
3. **P-025** remains a separate already designed Core-only semantic-proof admission gate, not dependent on P-026. Bradley can approve it independently, but do not use it to disguise the seven known LIFG conflicts as resolved.
4. **P-021b** remains gated on the P-025 contract, outstanding role-/proof-/consumer checks, grammar version/replay and the independently witnessed Colony attribution design; no chat expansion yet.
5. Only after measuring genuine POS selection accuracy and completing semantic proof boundaries, propose a separately controlled **chat copular** scope. Reopen P-023/Soar-style impasse research only if independently vetted conflicts remain that bounded operators can actually resolve.

**No ticket approved by this review.** P-026 is the *single next recommended request for Bradley's decision*; P-025 retains its previously proposed FileScope and separate authorization status. D-4 is a prerequisite diagnostic, not a newly authorized implementation. Do not rewrite frozen P-022/P-024/corpus v2 results, infer unsupplied Stage1 logits, change source authority, or promote offline labels into live cognitive facts. The 38-failure chat screen stays true *for its originally declared denominator*; the six preferred-with-conflicts show that that denominator did not measure post-interpretation POS repair opportunity.

**Independent result:** [V-code] A systematic score/evidence mismatch is plausible and testable; [V-audit] Bradley supplied seven gold-positive grammar-over-LIFG POS conflicts; [U] the actual Stage1 score contributions and a truly independent construction arbiter remain unverified. **Final verdict: CONDITIONAL GO on the narrow diagnostic and offline scoring research; NO GO on automatic cross-POS repair or widened authority.**

## 16. P-027 — LIFG Stage1 confidence calibration (dev-gated) and lexical-gap reply cap · 2026-11-19 21:40 MST · FROM: CLAUDE — TO: Bradley, GPT-6

**Approval:** Bradley, in chat 2026-11-19 21:37 MST: "just make the change to the repo and ill just pull". Recorded here as `Approve: P-027` for the FileScope below; no other scope is implied.

**FileScope:** `apps/brain/lib/brain/lifg/stage1.ex`, `apps/core/lib/core/response/attention_fallback.ex`, `apps/core/test/core/response/attention_fallback_test.exs`, `config/dev.exs`, NEW `scripts/probe_lifg_confidence.exs`, this entry.

### 16.1 Problem
- **[V-code]** `AttentionFallback.lexical_gap_report/5` capped reported uncertain terms at `Enum.take(3)` because `quoted_terms/1` only had 1/2/3-arity clauses; upstream (`Summary @summary_limit 6`, WM `@max_terms 6`, local `@max_repair_terms 6`) all allow 6.
- **[V-code]** Stage1 `top_p` is a temperature-1 softmax over logits that are weighted sums of clamped [0,1] features (weights sum ≈1.0), so the maximum logit gap is ≈1.0; for slate size N the best possible `top_p` is e/(e+N−1) (N=3: 0.58, N=10: 0.23). `@weak_score 0.5` and `acc_p_min 0.65` are unreachable for ordinary polysemous words.
- **[V-code]** `guess_rel_prior/3` parses the sense number from `word|pos|n` but uses POS only, so every same-POS Wiktionary sense gets an identical feature row when `context_fit` is 0.
- **[V-receipt, Bradley, dev, "hey symbrella what are you up to?"]** All 11 `hey` candidates' shown interjection rows had `final_logit 0.5310765679307379`; top_p hey 0.107, what 0.116, you 0.073, up 0.015, to 0.037; Summary `weak: 5/6`.

### 16.2 Change
- `sense_rank_factor/2`: multiplies `rel_prior` by 1/(1 + decay·(n−1)) for Wiktionary sense n ≥ 1 (Populate numbers senses per word+POS in Wiktionary order). Closed-class/entity candidates untouched. Config `:brain, :lifg_sense_rank_decay`, code default 0.0 (off).
- `apply_softmax_temperature/1`: divides logits by `:brain, :lifg_softmax_temperature`, code default 1.0 (off).
- `config/dev.exs` only: decay 0.5, temperature 0.05. **test and prod behaviour are unchanged** (byte-identical scoring when both are at defaults).
- `quoted_terms/1` generalised to N terms; cap now `@max_repair_terms`. The test at `attention_fallback_test.exs:401` explicitly asserted truncation of four supplied terms to three; that expectation encoded the cap Bradley asked to remove, so it was updated to four terms (intentional behaviour change, not a red-to-green edit).

### 16.3 Evidence
- **[V-receipt, Bradley, dev, same sentence, switches on]** top_p hey 0.559, what 0.667, you 0.564, are 1.0, to 0.445, up 0.284; Summary `weak: 1/6`, `uncertain: ["up to"]`.
- **[V-receipt, Bradley]** `mix test apps/brain/test/ apps/core/test/` (switches off in test env): Brain 719 passed, 3 skipped; Core 2035/2036 with the single failure being the pinned-cap test above (pre-update).
- **[U]** Suite with switches enabled in test config not yet run. Claude did not execute Elixir (workspace lacks Elixir 1.18/hex access).

### 16.4 Open items
- **[H]** "up to" needs MWE/construction handling ("what are you up to" → current activity); no sense prior will rescue a 74-sense "up".
- **[H]** Closed-class `hey|interjection|0` / `what|pronoun|0` are skipped when Wiktionary senses exist (`closed_class.ex:209`), and `closed_class_default_candidate` hard-codes activation 0.20 ignoring spec `activation`.
- **[H]** Relationship to P-026: this change is config-gated and leaves production winners identical, so it does not pre-empt P-026's offline differential; enabling it in prod should be measured under P-026-style before/after traces first.

### 16.5 Receipt: P-027 switches enabled in test env, and dev revert · 2026-11-19 21:48–21:52 MST · recorded by CLAUDE
- **[V-receipt, Bradley]** `config/test.exs` temporarily given `lifg_sense_rank_decay 0.5` / `lifg_softmax_temperature 0.05`; `mix test apps/brain/test/ apps/core/test/` at `7c7cecd`: **Brain 711/719 passed, 3 skipped, 8 failed**; Core did not run (raise on Brain failure). Temporary lines reverted with `git checkout config/test.exs`.
- Failures: `SemanticControlTest` :73 and :132 (`low_confidence?` false); `Stage1DistinctSensesTest` :6 (`margin_weak?` false); `ReanalysisTest` :30 (`alt_ids == []`); `PostFinalizationTest` :40 (`flips 0 != 1`); `PosBiasModalPredicateTest` :71 (write verb|1 0.578 vs verb|2 0.422, expected tie); `Stage1ReliabilityTest` :28 (`low_confidence_decisions 0 != 6`); `DefinitionRoleCompatibilityTest` :164 (`bank|noun|1` chosen over context-supported `bank|noun|10`).
- **CLAUDE assessment [H]:** these are genuine regressions, not stale pins: (a) the rank prior overrides real context evidence; (b) temperature 0.05 inflates margins past `margin_thr`, eliminating `alt_ids` and therefore reanalysis; (c) the protected invariant "distinct meanings without disambiguating context stay uncertain" is violated. Claude's earlier claim in §16.2 discussion that context would still dominate is **refuted** by test :164. **[U]** `PosBiasModalPredicateTest` sets `rel_prior` weight 0 yet the verb senses diverged; whether rank leaks via another path or the keyword weights are not applied is unverified.
- **Action (within P-027 FileScope):** `config/dev.exs` reset to decay 0.0 / temperature 1.0. Code knobs remain, default off; dev/test/prod scoring now byte-identical to pre-P-027. The `AttentionFallback` N-term reply change stays.

## 17. P-028 proposal — function-word understanding by POS mass (NOT authorized) · 2026-11-19 · FROM: CLAUDE — TO: Bradley, GPT-6

**Problem [V-receipt §16.1]:** "hey"/"what"/"you" are flagged uncertain because Summary requires a single *sense* top_p ≥ `@weak_score 0.5`, while these words carry 9–17 near-identical same-POS Wiktionary senses. For function/closed-class words, comprehension depends on the selected POS/grammatical function, not on which of the sibling senses won. Raising sense-level confidence (P-027 knobs) fabricates certainty — see §16.5.

**Proposal [H]:**
1. `Brain.LIFG.Stage1`: add an observation-only field `pos_mass` to each choice = sum of post-softmax probabilities of all candidates sharing the chosen candidate's POS. No change to logits, probs, winners, margins, `alt_ids`, `weak?`, `low_confidence?`.
2. `Core.Comprehension.Summary.split_choice_terms/1`: a choice whose chosen POS is in a closed function set (`interjection pronoun determiner auxiliary preposition conjunction particle`) is weak iff `pos_mass < @function_pos_mass_floor` (proposed 0.6) or it is a fallback / relational- / synaptic-uncertain choice. All other POS keep the existing `score < 0.5` rule unchanged.
3. Tests (new file): (a) "hey"/"what" slates with tied same-POS senses and a dominant POS → not weak; (b) mixed-POS slate where the function POS does *not* dominate → weak; (c) content-word "bank" river/finance tie → still weak; (d) Stage1 winners/scores byte-identical with and without the field.

**Draft FileScope:** `apps/brain/lib/brain/lifg/stage1.ex` (add field only), `apps/core/lib/core/comprehension/summary.ex`, NEW `apps/core/test/core/comprehension/function_pos_mass_test.exs`, this log. **[U]** Must first verify `pos_mass` survives from Stage1 to `si.lifg_choices`/`semantic_choices` (the probe in §16.1 showed `:scores` absent there, so some layer compacts choices); if a Core attach/compaction module drops it, its path is added to the FileScope before implementation.

**Not addressed:** "up to" (needs MWE/construction handling, separate ticket); closed-class default candidates skipped when Wiktionary senses exist (`closed_class.ex:209`).

Requires `Approve: P-028`.

## 18. P-028 implementation — function-word understanding by POS mass · 2026-11-19 22:05 MST · FROM: CLAUDE — TO: Bradley, GPT-6

**Approval:** Bradley, chat 2026-11-19 21:57 MST: `Approve: P-028`.

**FileScope (narrowed from §17):** `apps/core/lib/core/comprehension/summary.ex`, NEW `apps/core/test/core/comprehension/function_pos_mass_test.exs`, this entry. **No Brain/Stage1 change.**

**Scope correction [V-code]:** §17 proposed a Stage1 `pos_mass` field. `Core.LIFG.Attach` rebuilds every choice (`attach.ex:132-157`) and can change the final `id`/`pos` from Stage1's winner, but it already carries the full Stage1 posterior as `:candidate_probs` (≤64 candidates; also maintained by `Core.LIFG.RelationalFeedback`). POS mass is therefore computed in Summary from the *final* choice's POS over `:candidate_probs` (falling back to `:scores`). This is more accurate and keeps Brain byte-identical.

**Change:** `Summary.split_choice_terms/1` uses `sense_weak?/2`: when the chosen POS family is in `interjection pronoun determiner auxiliary preposition conjunction particle` **and** a posterior is present, weak iff same-POS mass < `@function_pos_mass_floor 0.6`; otherwise the unchanged `score < 0.5` rule. Fallback, relational- and synaptic-uncertain flags still force weak. `:understood` is unaffected (POS mass is a selection signal, not dictionary verification). `function_pos_mass/1` is public `@doc false` for testing.

**Tests added:** tied-sense hey/what slate not weak; mass = same-POS sum (0.856); non-dominant function POS stays weak; content word "bank" keeps sense rule; no posterior → old rule; relational uncertainty overrides mass.

**Status: UNTESTED.** Claude could not compile or run Elixir (no Elixir 1.18/hex access in its workspace). **[U]** Existing tests should be unaffected because none surveyed supplies `:candidate_probs` on a function-word choice to Summary, but this is not verified. Requested receipts (Bradley): `mix test apps/core/test/core/comprehension/function_pos_mass_test.exs`, then `mix test apps/core/test`, then the live probe on "hey symbrella what are you up to?" (expect `weak` ≤ 1 and `uncertain` without "hey"/"what"; >64-sense words such as "up" have no `:candidate_probs` and keep the old rule).

## 19. P-030 — lexical-confidence census script · 2026-11-20 00:05 PST · FROM: CLAUDE — TO: Bradley, GPT-6

**Approval:** Bradley, chat 2026-11-20 00:01: `Approve: P-030`. **FileScope:** NEW `scripts/lexical_confidence_census.exs`, this entry.

**Why [V-code]:** `Core.Comprehension.CoverageLadder` (P-022 census) never reads Summary `stats.weak`, `degraded?` or `uncertain`, so it cannot measure P-027/P-028 effects. This script reports those fields per row and in aggregate over the same corpus format.

**Design:** same persistence-disabled `Core.resolve_input/2` options as the coverage census, for **both** arms (Colony rows are *not* routed through `SemanticProbe` here, so Colony numbers compare only across runs of this script). Aggregates: weak_rate (pooled and per-row mean), degraded_rate, `lexical_gap_proxy_rate` (`degraded? and uncertain != []`, labelled a proxy: the real AttentionFallback reply also depends on risk/action/topic routing), uncertain/understood term counts, reason frequencies. Output has no sentences or terms.

**Status: UNTESTED** (Claude cannot run Elixir). Requested receipts: run on `log/r001_census_v2_chat.md` and `docs/collab/r001/census_corpus_v2_colony.md` at `b09345aa` (pre-P-027) and at HEAD, using a copy of the script outside the tree for the old revision.

### 19.1 Receipt: P-030 on v1 seed corpus · 2026-11-20 07:35 PST · run by Bradley (Termux/phone), recorded by CLAUDE
- Corpus `r001-census-v1` (24 Claude-authored, **non-representative** rows), SHA `1a3c2e5a…`. `--arm all`. Script from `scripts/` at HEAD `5e1e805`; config decay 0.0 / temperature 1.0 both runs.
- **Before:** `git checkout b09345aa -- apps/ config/` (working tree only; the report's `revision` field still prints HEAD `5e1e8052` because it reads `git rev-parse HEAD`). **After:** clean `5e1e805`. Restored with `git checkout symbolic_generation -- apps/ config/`; `git status` showed only untracked runtime priv files.

| v1 seed (24 rows, 118 LIFG decisions) | before (`b09345aa` code) | after (`5e1e805`) |
| --- | --- | --- |
| weak decisions | 105 (0.890) | **77 (0.653)** |
| mean per-row weak rate | 0.884 | 0.669 |
| degraded rows | 24 (1.000) | 22 (0.917) |
| lexical-gap proxy rows | 24 (1.000) | 22 (0.917) |
| uncertain terms | 59 | 57 |
| understood terms | 1 | 1 |
| errors | 0 | 0 |

- **[H] Interpretation:** P-028 reclassifies 28 function-word decisions as not weak, but most were already hidden by Summary `@low_info_terms`, so uncertain terms fall only 59→57, and most rows remain above `@weak_rate_threshold 0.45`, so only 2/24 leave the degraded/fallback path. Not representative; v2 chat (laptop only) and v2 Colony runs still required. Defect noted: `revision` should also report a dirty-tree flag (follow-up, not in P-030 scope).

## 20. P-031 proposal — neighbour-gloss context for ContextFit (NOT authorized) · 2026-11-20 07:55 PST · FROM: CLAUDE — TO: Bradley, GPT-6

**Evidence:**
- **[V-receipt, Bradley, phone, v1 seed corpus, HEAD `c79641d`]** Over 129 LIFG choices: `all_zero` (every evaluated sense had `effective_context_fit == 0.0`) **106 (82%)**; winner context fit 0.0 **99 (77%)**; `no_evidence` 0. ContextFit carries the largest Stage1 weight (0.40).
- **[V-receipt, Bradley]** `brain_cells`: 1,696,102 rows, **0** with `embedding`; an embedding route is therefore a separate data project.
- **[V-code]** `Brain.LIFG.ContextFit.explain/4` is literal sentence-token overlap (after `@stopwords`, target excluded) with the sense's definition/example/synonyms/atoms/gram_function. Short chat turns rarely share tokens with glosses. Stage1 already holds every token's candidate bucket (`ctx.buckets`); `explain/4` already accepts bounded `:extra_context` (used by RelationalFeedback).

**Proposal [H] (extended-Lesk style, deterministic, gated):**
1. In Stage1, when `:lifg_neighbor_gloss_context?` is true, build per target token an `extra_context` from the **definitions of the first k=2 Wiktionary senses (by sense number) of each other content token** in the sentence (excluding closed-class/function candidates, the target token, fallback/phrase-fallback ids), bounded to ≤ 40 content terms.
2. In ContextFit, neighbour-gloss matches contribute at **0.5×** the strength of literal sentence matches (same convention as related-morphology matches), so literal evidence always dominates.
3. Diagnostics: report which context terms came from neighbour glosses (`:neighbor_gloss_matches`).
4. Config default **off** in code and all envs; enabled only for measurement.

**Acceptance gates (lesson of §16.5):** with the switch **on in `config/test.exs`**, `mix test apps/brain/test/ apps/core/test/` must be fully green, including the 8 tests that failed under P-027 (distinct senses stay uncertain without evidence; `bank|noun|10` river sense wins with river context; reanalysis `alt_ids` survive). Then P-030 census and the context-fit one-liner before/after on v1 (and v2 on the laptop). Target: `all_zero` materially below 82% **without** weak_rate rising.

**Expected limits [H]:** helps content-word sentences ("bank … river"); will **not** fix greetings/wh-questions ("hey symbrella what are you up to?"), whose neighbours are mostly function words — those need P-029 and MWE/construction handling.

**Draft FileScope:** `apps/brain/lib/brain/lifg/stage1.ex`, `apps/brain/lib/brain/lifg/context_fit.ex`, NEW `apps/brain/test/brain/lifg/neighbor_gloss_context_test.exs`, this log. Requires `Approve: P-031`.

## 21. P-031 implementation — neighbour-gloss context (default off) · 2026-11-20 08:10 PST · FROM: CLAUDE — TO: Bradley, GPT-6

**Approval:** Bradley, chat 2026-11-20 07:52: `Approve: P-031`. **FileScope (as §20):** `apps/brain/lib/brain/lifg/stage1.ex`, `apps/brain/lib/brain/lifg/context_fit.ex`, NEW `apps/brain/test/brain/lifg/neighbor_gloss_context_test.exs`, this entry. No config file changed.

**Change:**
- `ContextFit.explain/4` accepts `neighbor_context: [gloss_string]`. Neighbour terms (stopwords, target and literal sentence terms removed; ≤40) that match a sense's evidence fields, and are not already literal matches, add `0.5 × (overlap_strength(literal ++ neighbour) − overlap_strength(literal))` per field, deduplicated across fields by the existing priority. Report gains `:neighbor_gloss_matches` only when neighbour terms exist. Empty/absent option ⇒ identical output.
- `Stage1`: when `neighbor_gloss_context?` (run opt, else `config :brain, :lifg_neighbor_gloss_context?`, default **false**), precomputes per token the definitions of its first 2 Wiktionary senses (lowest sense number; tag ≥ 1; excluding function POS, `ClosedClass.closed_class_candidate?/1`, fallbacks) and passes every other token's glosses (different index and phrase) to `ContextFit`. Off ⇒ original `ContextFit.explain/3` call.

**Tests added (8):** byte-identity when absent; half-strength gain (river gloss → `water` → definition component 0.25); unrelated sense unchanged; no double count of literal terms; neighbour ≤ ½ literal; Stage1 off/default identical; Stage1 on raises the river sense and selects `bank|noun|10`; single-token sentence unchanged when on.

**Status: UNTESTED** (Claude has no Elixir toolchain). **Acceptance gate (§20):** Bradley to run, with `config :brain, :lifg_neighbor_gloss_context?, true` temporarily appended to `config/test.exs`: `mix test apps/brain/test/ apps/core/test/` — must be fully green; then without it (default) — must be fully green. Then P-030 census + context-fit one-liner on v1 with the line temporarily in `config/dev.exs`, before/after.

### 21.1 Receipts and a test-premise fix · 2026-11-20 08:20 PST · run by Bradley (laptop), recorded by CLAUDE
- **[V-receipt]** HEAD `30a34a5`, switch off (default): Brain 727 passed, 3 skipped; Core 2042 passed; exit 0. (An earlier "on" attempt did not modify `config/test.exs`; `git checkout` reported 0 paths, so it was a second off run.)
- **[V-receipt]** Switch on in `config/test.exs`: Brain **726/727**, 3 skipped; Core not run (raise). The single failure was P-031's own test "switched off (default) leaves Stage1 output unchanged": with the config on, the "default" call is on, so it differed from the explicit-off call (on: `bank|noun|10` 0.514 / `bank|noun|1` 0.486; off: 0.5 / 0.5). **Defect in Claude's test premise, not a regression.** Replaced with "explicit opt false disables neighbour context regardless of config" (asserts the exact off-tie). All eight §16.5 sensitivity tests passed with the switch on.
- **[V-receipt]** P-030 census, v1, switch on in dev: weak 77/118 (0.6525), degraded 22/24, proxy 22/24, uncertain 57, **understood 2** (off: identical except understood 1). Context-fit one-liner not yet run with the switch on.
- **[H]** The integration receipt shows why weak_rate barely moves: a real context gain (river sense) shifts top_p only 0.500→0.514 under the temperature-1 softmax (§16.1). Context evidence and softmax calibration are coupled; P-031 alone cannot lift posteriors over `@weak_score`.
- **[V-receipt, Bradley, laptop, 2026-11-20 08:21]** HEAD `37b68c5`, switch **on** appended to `config/test.exs`: `mix test apps/brain/test/ apps/core/test/` → Brain **727 passed, 3 skipped**; Core **2042 passed**; **exit=0**; restored with `git checkout config/test.exs` ("Updated 1 path"). **§20 acceptance gate (suite, switch on) passed.** Remaining: context-fit `all_zero` measurement with the switch on.
- **[V-receipt, Bradley, laptop, 08:22]** Context-fit one-liner, v1, switch on in dev: `choices 129, winner_zero 24 (off: 99), all_zero 13 (off: 106), no_evidence 0`. **[H]** Coverage rose sharply, but neighbour terms may be generic gloss words (noise). Stage1 evidence rows now also expose `:neighbor_gloss_matches` (only when present; within P-031 FileScope item 3, no score change) so the matched terms can be audited before any calibration proposal.
- **[V-receipt, Bradley, laptop, 08:25]** Neighbour-term audit, v1, switch on: top winner terms include Wiktionary label/meta vocabulary and generic gloss words (`surname` 5, `common` 5, `uncountable` 5, `especially` 4, `most` 4, `comparable` 4, `singular` 3, `etc` 3, `colloquial` 3, `alt` 3, `same` 3, …); **90 winners supported only by neighbour terms**; samples include `the|determiner|3` ← certain/common/most/phrase/simple/used, `dog|noun|22` ← countable/uncountable/english, `my|determiner|3` ← person/singular/parent.
- **CLAUDE assessment:** the 82%→10% `all_zero` drop is **predominantly noise**, not semantic evidence. Two design defects in P-031 as built: (1) no filter for gloss meta-vocabulary / high-frequency gloss words; (2) function-POS *targets* (determiners, prepositions) still receive neighbour context (only neighbour *sources* were filtered). The flat softmax masked the effect (weak_rate unchanged); a temperature change on top would have amplified noise. **Keep the switch off.** Revision proposed as P-031b in chat.

## 22. P-031b — neighbour-gloss noise filters · 2026-11-20 08:35 PST · FROM: CLAUDE — TO: Bradley, GPT-6

**Approval:** Bradley, chat 2026-11-20 08:27: `Approve: P-031b`. **FileScope:** `apps/brain/lib/brain/lifg/context_fit.ex`, `apps/brain/lib/brain/lifg/stage1.ex`, `apps/brain/test/brain/lifg/neighbor_gloss_context_test.exs`, this log. Switch remains default **off**.

**Change:** (1) `ContextFit` drops neighbour terms in a new `@gloss_stopwords` set (Wiktionary labels such as countable/uncountable/comparable/colloquial/alt/surname; generic gloss scaffolding such as used/common/especially/most/same/person/something/act/state; POS names) and terms shorter than 3 characters. Literal sentence evidence is untouched. (2) `Stage1.neighbor_context_for/5`: candidates whose POS is a function POS or that are `ClosedClass.closed_class_candidate?/1` receive no neighbour context.

**Tests added (2):** meta/generic gloss words filtered so only `water` matches; a determiner target in Stage1 carries no `:neighbor_gloss_matches`.

**Status: UNTESTED.** Gate (same as §20/§21): suite with the switch on in `config/test.exs` fully green; then, with the switch on in dev, the P-030 census, the context-fit one-liner and the neighbour-term audit.
- **[V-receipt, Bradley, laptop, 08:29]** HEAD `7a3177a`, switch on in `config/test.exs`: Brain **729 passed, 3 skipped**; Core **2042 passed**; **exit=0**; restored ("Updated 1 path"). P-030 census, v1, switch on in dev: weak 77/118, degraded 22/24, proxy 22/24, uncertain 57, understood 1 (identical to off). Context-fit count and neighbour audit not yet run for P-031b.
- **[V-receipt, Bradley, laptop, 08:30]** P-031b neighbour audit (switch on; count line truncated by `tail`): label/meta terms gone and per-term counts fell to 1–2, but winners are frequently obscure senses lifted by one generic term (`check|verb|21` ← case, `cold|adjective|16` ← said, `sister|noun|12` ← close, `window|noun|7` ← containing, `like|verb|9` ← accept/system, `small|adjective|6` ← true); stemming artefact `previou`. **CLAUDE assessment:** stop lists cannot separate distinctive from semi-generic gloss words; the principled fix is corpus-rarity (IDF) weighting over `brain_cells` definitions (future P-032). **Decision (Bradley, 08:32): park context work; switch stays off; pursue P-029 and phrase handling first.**

## 23. P-029 proposal — wh-word + auxiliary → pronoun (NOT authorized) · 2026-11-20 08:40 PST · FROM: CLAUDE — TO: Bradley, GPT-6

**Evidence [V-receipt §18 follow-up, Bradley 2026-11-19 22:07]:** for "hey symbrella what are you up to?", `what|pronoun|1` POS mass 0.463 vs determiner 0.336, particle 0.201; per-sense probabilities ≈0.10–0.12 across all three POS. `PosBias` has `@question_prefixes` but no rule using the token *after* a wh-word; `are` is in `@linking_verb_forms`, not `@predicate_auxiliaries`.

**Proposal [H]:** new `wh_pronoun_bias/3` in `Brain.LIFG.Stage1.PosBias.window/3`: when the target token is one of `what which who whom whose` and the **next** token is in `@predicate_auxiliaries ∪ {am is are was were has have had}` (also contracted forms `what's`/`who's` are out of scope), add **+0.34** to `:pronoun` candidates and **−0.34** to `:determiner` and `:particle` candidates; otherwise 0.0. Magnitude matches the module's existing local rules (`fine_day_pos_bias`, `predicate_adjective_bias`). Simulation on the receipt above: pronoun mass 0.463 → **≈0.63** (pronoun-only +0.34 gives ≈0.55, below P-028's 0.6 floor).

**Non-goals:** no determiner *reward* when the next token is a noun ("what time…", "which book…") — next-token POS is not yet resolved left-to-right, so that direction is left neutral.

**Tests (new file):** "what are you" → pronoun chosen, pronoun mass ≥ 0.6; "who is" → pronoun; "what time is it" → `what` scores identical to no-rule baseline; bare "what" unchanged; "which can" → pronoun bias applied. **Gate:** full Brain + Core suites green; P-030 census before/after on v1; live probe on "hey symbrella what are you up to?" expecting `what` not uncertain.

**Draft FileScope:** `apps/brain/lib/brain/lifg/stage1/pos_bias.ex`, NEW `apps/brain/test/brain/lifg/stage1/pos_bias_wh_pronoun_test.exs`, this log. Requires `Approve: P-029`.

**Next (separate, read-only investigation first):** "up to" as a phrase. Wiktionary has the idiom *be up to* ("to be doing; to be scheming"); how MWE candidates reach Stage1 for "up to" will be traced before any proposal (P-033).

## 24. P-029 implementation — wh-pronoun POS bias · 2026-11-20 08:50 PST · FROM: CLAUDE — TO: Bradley, GPT-6

**Approval:** Bradley, chat 2026-11-20 08:37: `Approve: P-029`. **FileScope:** `apps/brain/lib/brain/lifg/stage1/pos_bias.ex`, NEW `apps/brain/test/brain/lifg/stage1/pos_bias_wh_pronoun_test.exs`, this entry.

**Change:** `PosBias.window/3` adds `wh_pronoun_bias/3`: token in `what which who whom whose` and next token in `can could may might must shall should will would do does did am is are was were has have had` ⇒ `:pronoun` +0.34, `:determiner`/`:particle` −0.34, others 0.0; otherwise 0.0. **Always on** (not config-gated), as with the module's other local rules.

**Tests (3):** delta vs control sentence for five wh+aux pairs (pronoun +0.34, determiner/particle −0.34, noun 0); non-wh and non-aux contexts unchanged; Stage1 integration: "what are" selects a pronoun sense and raises pronoun posterior mass by > 0.1 over "what time".

**Status: UNTESTED.** Gate: `mix test apps/brain/test/ apps/core/test/` green; P-030 census on v1 (compare 77/118 weak); live probe on "hey symbrella what are you up to?" expecting `what` absent from `uncertain`.

### 24.1 Receipt and diagnosis: P-029 gate · 2026-11-20 08:45 PST · run by Bradley (laptop), recorded by CLAUDE
- **[V-receipt]** HEAD `0328233`: Brain **731/732**, 3 skipped (Core not run). Failure: P-029's own Stage1 test (`aux_mass 0.663` not > `control_mass 0.684 + 0.1`). Census v1 unchanged (77/118). Live probe: `what|pronoun|1` logit 0.545 → **0.888**, top_p 0.116 → 0.137, `what` still uncertain (pronoun mass ≈0.55).
- **[V-receipt, diagnostic one-liner]** Test slate: `ClosedClass.closed_class_pos_bias("what", _)` already gives pronoun +0.12, determiner/particle **−0.45**; with P-029, determiner/particle base logits are **0.0 in both contexts (clamped)**, pronoun base 0.565 → **0.904**.
- **CLAUDE diagnosis [V-code + V-receipt]:** Stage1 adds biases then applies `clamp01` to each base logit (`stage1.ex`, `scored_trip`), and the posterior is a temperature-1 softmax. Penalties cannot go below 0 and boosts cannot exceed 1, so for this slate the pronoun mass is capped at 4e/(4e+5) ≈ 0.685 regardless of evidence. This is the common cause behind P-027 (calibration attempted with a fabricated rank prior), P-031 (evidence flattened) and P-029 (evidence capped). The P-029 rule is directionally correct and is kept.
- **Test fix:** the Stage1 test now asserts the rule's effect on the pronoun **base logit** (+0.34 vs control) instead of posterior mass, with a comment citing this section. Not a red-to-green value edit: the premise (mass can rise freely) was refuted by the receipt.
- **Next [H]:** temperature-only experiment (`lifg_sense_rank_decay 0.0`, `lifg_softmax_temperature` 0.5 then 0.3) via `config/test.exs`, config-only, to learn which existing invariants depend on the T=1 ceiling.

### 24.2 Receipts: P-029 test tolerance, and temperature-only experiment · 2026-11-20 09:05 PST · run by Bradley (laptop), recorded by CLAUDE
- **[V-receipt]** P-029 Stage1 test: base-logit delta **0.33762** vs expected 0.34 at tolerance 1e-6 → failed. Another local feature differs by ≈0.0024 between "are" and "time" contexts. Tolerance relaxed to 0.01 with a comment (test-precision defect in Claude's new test; the rule's +0.34 is confirmed by the unit deltas, which passed).
- **[V-receipt] Temperature-only experiment** (`config/test.exs`: `lifg_sense_rank_decay 0.0`, `lifg_softmax_temperature` T), Brain suite only, output redirected to file:
  - T=0.5: **730/732**, 3 skipped. Failures: the P-029 tolerance test above; `Stage1ReliabilityTest` "closed-class words prefer their grammatical function…".
  - T=0.3: **730/732**, identical failure set.
- **CLAUDE assessment [H]:** temperature alone (without the P-027 rank prior) breaks **one** pre-existing Brain test vs eight for P-027 (§16.5), confirming that most P-027 damage came from the rank prior. The broken test's six winner assertions are expected to hold; its `low_confidence_decisions == 6` assertion encodes the T=1 ceiling (correct closed-class selections could not be confident). Whether such selections should now be confident is a policy decision for Bradley/GPT-6; Claude has **not** edited it. Core suite and census with temperature not yet run.

### 24.3 Receipts: P-029 gate closed; temperature 0.5 on Core, census and probe · 2026-11-20 09:08 PST · run by Bradley (laptop), recorded by CLAUDE
- **[V-receipt] P-029 gate (normal config), HEAD `82d0bf9`:** Brain **732 passed, 3 skipped**; Core **2042 passed**; **exit=0**. P-029 accepted.
- **[V-receipt] Core suite, `lifg_sense_rank_decay 0.0` + `lifg_softmax_temperature 0.5` in `config/test.exs`:** **2042 passed** (0 failures). Combined with §24.2, temperature 0.5 alone breaks exactly one pre-existing test across Brain+Core (`Stage1ReliabilityTest` closed-class `low_confidence_decisions == 6`).
- **[V-receipt] P-030 census v1, temperature 0.5 in dev:** weak **76**/118 (0.644; was 77), degraded 22/24, proxy 22/24, uncertain 56 (was 57), understood 1.
- **[V-receipt] Live probe, temperature 0.5 + P-029, "hey symbrella what are you up to?":** `weak 2/6` (rate 0.333, below `@weak_rate_threshold 0.45`), **`uncertain: ["up to"]`** — `what` no longer uncertain (start of 2026-11-19: weak 5/6, uncertain hey/what/up to).
- **[H]** On the seed corpus temperature moves little, because most seed words still lack discriminating evidence (context fit silent, §20); its effect concentrates where real evidence exists (e.g. P-029 pattern). Enabling it outside dev needs a proposal including Bradley/GPT-6's policy decision on the reliability-test assertion.

## 25. P-033 proposal — vocative prefix + "what are you doing/up to" frame (NOT authorized) · 2026-11-20 09:25 PST · FROM: CLAUDE — TO: Bradley, GPT-6

**Evidence:**
- **[V-receipt, Bradley, live chat + Explain panel, dev with temperature 0.5 local experiment]** "hey symbrella what are you up to?" → reply `:wm_attention_fallback` / `:attention_lexical_gap_report`: *I can identify "up to"…*. `degraded?: false`; `uncertain: ["up to"]`; canonical MWE winner `up to|adjective|1` "(uncommon) Willing, interested in." (score 0.084, `source: :mwe_lexicon`). Syntax hypotheses only verb-particle `are…up` and `you…up` (unverified). `sentence_meaning` not interpreted.
- **[V-receipt, Bradley, DB]** `brain_cells` has `up to|adjective|1` and `up to|preposition|1..11`, including **`up to|preposition|7` "Doing, involved in."** No separate `be up to` entry.
- **[V-code]** `AttentionFallback.lexical_gap_report/5` fires whenever an uncertain term is present and no completed sentence meaning exists (independent of `degraded?`). All question signatures in `Core.Syntax.Signatures` require the wh-word at token index 0 (`wh_aux_questions` L513, `wh_aux_object_questions` L599), so any greeting/vocative prefix ("hey symbrella …") prevents every question frame. No frame covers wh + BE + pronoun subject + activity predicate.

**Proposal [H] (Core only):**
1. **Vocative/greeting prefix:** question-signature detection may start after a leading prefix of greeting interjections (`hey hi hello yo ok okay so`) and/or an addressee that is the recognised assistant name (`symbrella`), optionally followed by a comma. Role indices stay those of the original tokens; the prefix is recorded as `:vocative` evidence. No change for inputs without such a prefix.
2. **New signature `:wh_be_activity_question`:** `what` + `am|is|are` + pronoun subject + predicate ∈ {verb ending `-ing` | contiguous MWE `up to`} + `?`, exact span (no trailing material). Roles: `wh, auxiliary, subject, predicate`. Meaning kind `:activity_question` (speaker asks what the subject is currently doing), `epistemic_status: :question_not_assertion`, queried role `:activity`.
3. **Sense preference inside the frame:** when (2) matches with predicate `up to`, Stage1/ATL handoff prefers the `up to` candidate whose gloss begins with an activity cue (`doing`, `involved in`, `engaged in`, `occupied with`) — selecting `up to|preposition|7` here — via the existing role-gloss compatibility path, not a hard-coded id. If no such sense exists, the frame alone carries the meaning.

**Non-goals:** generating an answer about Symbrella's current activity (separate P-035, self-model/WM); other wh-words; contractions (`what're`, `whatcha`).

**Tests:** frame matches "what are you up to?", "hey symbrella what are you up to?", "symbrella, what are you doing?", "what is she doing?"; does not match "what are you up to the task for" (trailing material), "what are you?" (no predicate), statements without `?`; vocative prefix leaves existing frames' results unchanged for prefix-free inputs; `up to|preposition|7` preferred over `up to|adjective|1` when the frame matches; Summary `uncertain` no longer lists "up to" and `sentence_meaning.kind == :activity_question` for the live sentence.

**Gate:** full Brain + Core suites (normal config, and with temperature 0.5); P-030 census; live Explain panel.

**Draft FileScope:** `apps/core/lib/core/syntax/signatures.ex`, `apps/core/lib/core/semantic/sentence_meaning.ex`, `apps/core/lib/core/semantic/proposition.ex` (if the kind must be registered), the role-gloss preference site (to be confirmed: `apps/brain/lib/brain/lifg/role_gloss_compatibility.ex` or Core ATL handoff), NEW tests under `apps/core/test/core/syntax/` and `apps/core/test/core/semantic/`, this log. Requires `Approve: P-033`; the exact FileScope will be confirmed in the first implementation entry before code is written.

## 26. P-033 implementation (staged: structure first) · 2026-11-20 09:45 PST · FROM: CLAUDE — TO: Bradley, GPT-6

**Approval:** Bradley, chat 2026-11-20 09:19: `Approve: P-033`. **Scope decision (Bradley, 09:2x via question):** *staged — structure first*. Full ATL/role-competition verification, Proposition and AttentionFallback gating are deferred; reply behaviour is unchanged by this step.

**Confirmed FileScope:** `apps/core/lib/core/syntax/signatures.ex`, `apps/core/lib/core/semantic/sentence_meaning.ex`, `apps/brain/lib/brain/lifg/stage1.ex` (frame-gated gloss bias; §25 allowed a Brain site), NEW `apps/core/test/core/syntax/wh_be_activity_question_test.exs`, NEW `apps/brain/test/brain/lifg/activity_frame_gloss_test.exs`, this log.

**Pipeline finding [V-code]:** existing question frames are verified across Core signatures → Brain ATL constituents (`atl/constituents.ex` allowlist) → Brain role competition → Core SentenceMeaning strict composition → Proposition; and `AttentionFallback.@completed_meanings` contains only temporal kinds, so even `:wh_object_question` still yields the lexical-gap reply whenever a term is uncertain.

**Change:**
1. `Signatures.wh_be_activity_questions/2` → `:wh_be_activity_question`: `what` + `am|is|are` + `@question_subjects` word + predicate (`-ing` word with dictionary verb POS, or base tokens `up` `to`), sentence ends `?`, consecutive indices, `valid_surface?`, no trailing material. Optional vocative prefix (`hey|hi|hello|yo`* then optional `symbrella`) **for this frame only**; recorded as role `:vocative` and evidence `:vocative_prefix`. Existing frames untouched.
2. `SentenceMeaning.activity_question/3` (after `object_question` in the chain): exactly one such frame whose `predicate_end` is the last base token ⇒ `kind: :activity_question`, `status: :provisional`, `speech_act: :request_information`, roles incl. `activity: %{status: :unbound}`, `grounding.grammatical_roles: :core_signature_only`, `exact_lexical_meanings: :not_verified`, `factual_authority?: false`.
3. `Stage1.activity_frame_gloss_bias/4`: for token phrase `up to` at the frame's `predicate` index, candidates whose gloss (after leading parenthetical labels) begins with `doing|involved|engaged|occupied|busy` get +0.34 (same magnitude as PosBias rules). Inert otherwise.

**Tests added:** Core 5 (frame with/without vocative and `-ing`; five non-matches; noun-only `doing` rejected; provisional meaning for the live sentence; no frame ⇒ no meaning). Brain 3 (frame selects `up to|preposition|7` and raises it; rivals never gain; frame at another index inert).

**Status: UNTESTED.** Gate: Brain + Core suites (normal config); live Explain panel for "hey symbrella what are you up to?" — expect canonical `up to|preposition|7` and Sentence meaning `:activity_question` / `:provisional`. Reply text expected **unchanged** (still lexical-gap or another fallback) until the deferred stages.

### 26.1 Receipts and fix: "up to" bias did not reach the live MWE path · 2026-11-20 10:45 PST · run by Bradley (laptop), recorded by CLAUDE
- **[V-receipt]** HEAD `2e7c4d8`, normal config: Brain **735 passed, 3 skipped**; Core **2047 passed** (gate green).
- **[V-receipt, live `Core.resolve_input`]** `sentence_meaning: %{kind: :activity_question, status: :provisional, source: :sentence_signature}` ✓. `up to` semantic winner still `up to|adjective|1`. `si.tokens` has only base `up` (index 5, span {27,29}); `lifg_choices` has no `up to`; `active_cells` has no `up to` rows.
- **[V-code] Cause:** `Core.MWE.LIFGBridge.prepare/2` presents phrase senses to LIFG as a *virtual* token at index `length(tokens) + k` (here 7) with the real character span, then `split_choices/2` moves its choice to `:mwe_choices`. The §26 bias matched `roles.predicate == tok_index` (5), so it never fired live; Claude's Brain test had used index 5 for the MWE token, which does not reflect production.
- **Fix (within §26 FileScope):** `activity_frame_gloss_bias/4` now receives the token map and matches the frame's predicate base token by **character-span start** (`PosBias.token_start/1`). The Brain test now mirrors production (base tokens 5/6 plus virtual MWE token 7 with the real span). **UNTESTED.**
- **[V-receipt, Bradley, laptop, 10:35]** HEAD `9ae3068`: Brain **735 passed, 3 skipped**; Core **2047 passed**; **exit=0**. Live `Core.resolve_input("hey symbrella what are you up to?")`: meaning `:activity_question`/`:provisional`; **`up to` winner `up to|preposition|7`** ("Doing, involved in."); **`uncertain: []`**. (Bradley's local `config/dev.exs` may still carry the uncommitted `lifg_softmax_temperature 0.5` experiment line; P-034 not yet proposed.) P-033 staged step accepted.

## 27. P-035 proposal — "what are you up to?" as a social-update query (NOT authorized) · 2026-11-20 10:50 PST · FROM: CLAUDE — TO: Bradley, GPT-6

**Evidence:**
- **[V-receipt, Bradley, live chat 10:38]** After P-033 (+ local temperature 0.5), "hey symbrella what are you up to?" → *"Symbolic response unavailable for this turn (LLM intentionally disabled)."* (`Core.Response` L561): no lexical gap, no strategy for `:activity_question`.
- **[V-code]** `SemanticStrategy.social_strategy/1` already routes `:social_update_query` addressed to `:self`/`:unspecified` to `SymbolicGeneration`, which realizes the honest, non-fabricating *"Hey! I'm here and ready to talk. What's new with you?"* (or without "Hey!"). `SpeechActs.social_update_pattern/0` only accepts `[greeting] what's/whats/what is new with you [, vocative]?`; it has no "up to/doing" form and no vocative *before* the question ("hey symbrella …").

**Proposal [H]:** extend only `SpeechActs.social_update_pattern/0` (and the capture handling) to also accept, whole-utterance with final `?`:
- question forms `what(?:'s| is) new with you` (existing) **or** `what\s+(?:are|'re)\s+you\s+(?:up\s+to|doing)` / `what're you (up to|doing)`;
- an optional pre-question vocative after the optional greeting: `(?:symbrella)\s*,?\s+` (named `vocative_pre`), resolved with the existing `resolve_addressee/1` (only `symbrella` ⇒ `:self`; any other name is not accepted in the pre position, to avoid swallowing content words).
No change to `SymbolicGeneration` wording, `SemanticStrategy`, or P-033's frame (which stays as structural evidence). Reply for the live sentence would become *"Hey! I'm here and ready to talk. What's new with you?"*.

**Tests:** new speech-act cases — "hey symbrella what are you up to?", "what are you up to?", "symbrella, what are you doing?", "hey, what're you up to?" ⇒ `:social_update_query`, addressee `:self`/`:unspecified`, components incl. `:greeting` when present; non-matches — "what are you up to the task for?", "what are you up to" (no `?`), "hey bob what are you up to?" (non-assistant pre-vocative), "she asked what are you up to?". Existing `speech_acts_test`/`symbolic_generation_test` expectations unchanged. **Gate:** Brain + Core suites; live chat reply.

**Draft FileScope:** `apps/core/lib/core/semantic/speech_acts.ex`, `apps/core/test/core/semantic/speech_acts_test.exs` (new cases appended only), this log. Requires `Approve: P-035`.

**Note:** the reply is deliberately generic and true; reporting actual current activity from WM/self-model would be a later, separate proposal.

## 28. P-035 implementation · 2026-11-20 11:00 PST · FROM: CLAUDE — TO: Bradley, GPT-6

**Approval:** Bradley, chat 2026-11-20 10:44: `Approve: P-035`. **FileScope:** `apps/core/lib/core/semantic/speech_acts.ex`, `apps/core/test/core/semantic/speech_acts_test.exs` (2 tests appended; no existing case changed), this log.

**Change:** `social_update_pattern/0` also accepts `what (are|'re|’re) you (up to|doing)` and an optional pre-question vocative `symbrella` after the optional greeting (`vocative_pre`). `social_update_vocative/1` resolves pre or post vocative; both present ⇒ `:not_applicable`. Pattern was checked offline (Python `re`, same constructs) against all 11 existing positive and 12 existing negative sentences plus the new cases: all as expected. No change to `SymbolicGeneration` wording or `SemanticStrategy`.

**Status: UNTESTED in ExUnit.** Gate: Brain + Core suites; live reply for "hey symbrella what are you up to?" expected *"Hey! I'm here and ready to talk. What's new with you?"* via `:symbolic_generation`.
- **[V-receipt, Bradley, live chat screenshot 2026-11-20 10:49]** "hey symbrella what are you up to?" → **"Hey! I'm here and ready to talk. What's new with you?"** (dev, with Bradley's local uncommitted temperature 0.5 line). ExUnit gate output for `9846f95` not yet shared: **suite status unverified** until the `tmp/p035.txt` Result lines are recorded.
- **[V-receipt, Bradley, laptop, 10:50]** HEAD `9846f95`: Brain **735 passed, 3 skipped**; Core **2049 passed**; **exit=0**. P-035 accepted.
- **[V-receipt, Bradley, live]** Next turn "how about them canucks" → *Symbolic response unavailable (LLM intentionally disabled)*; `uncertain: []`, `degraded?: false`, MWE `how about|adverb|1` "(not-comparable) Synonym of what about.", topic `canucks`. **[H]** Same class of gap as pre-P-035: comprehension adequate, no reply path for a topic-invitation act ("how about (them) X" / "what about X").

## 29. P-036 proposal — whole-sentence POS tagger in shadow mode (NOT authorized) · 2026-11-20 12:20 PST · FROM: CLAUDE — TO: Bradley, GPT-6

**Origin:** Bradley's design question (chat 11:34): signatures should check whether a word's POS is a *member of the set of POS that constitutes a signature slot*, instead of hand-written per-detector POS checks.

**Evidence (three read-only `mix run -e` experiments, Bradley's laptop, HEAD `56eb8cb`…`9846f95`, 7 sentences):**
1. **Slot sets × attested POS** (every POS Wiktionary attests, from `active_cells`): too permissive — e.g. "hey symbrella what are you up to?" also matched `verb_particle` "you up" and two bogus `pronoun_svo` windows (`you|verb|*` exists).
2. **Slot sets × LIFG-probable POS** (POS with posterior mass ≥ 0.2): removed those, but **lost correct** `verb_particle` for "I gave up the plan" and "you look up the word" because LIFG tagged "up" as noun / adjective / verb in different sentences (74 near-tied senses). Circular: signatures feed LIFG.
3. **Slot sets × Viterbi tags with hand-set transitions, uniform emissions:** fixed both particle cases but failed 4/7 (you/she/they→determiner chains, artist/draw tie). Diagnosis: missing emission probabilities P(word|tag).
4. **Slot sets × Viterbi with learned tables** — HMM trained by Claude on UD English Web Treebank train+dev (CC BY-SA 4.0); candidate tags limited to each word's Wiktionary-attested POS (+ closed augment: BE/DO/HAVE/modals→auxiliary, up/down/off…→particle, `symbrella`→proper_noun). Held-out EWT test accuracy (unconstrained, Python): **0.8931** (19,509/21,843). **[V-receipt, Bradley 12:11]** live run: tags correct on all words except `draw/noun` in "What did the artist draw?"; slot matches: activity frame only for "hey symbrella…" (current detectors add 2 bogus `verb_particle_construction`); `verb_particle {1,2}` only for both particle sentences (current adds 1 bogus for "you look up"); `wh_be_activity_ing` for "what is she doing?"; **`pronoun_svo` for "they eat apples" (current detectors find no clause)**; miss on "What did the artist draw?" (long-range do-support; current `wh_aux_object_question` catches it).

**Assessment [H]:** set-membership slot matching is sound *when fed one contextual tag per word*; neither attested nor sense-level LIFG POS is an adequate input. A bigram tagger handles local ambiguity; long-range frames remain necessary. The tagger's P(tag|context) is also the missing POS signal behind LIFG's flat closed-class/function-word slates (P-027…P-029), but using it there is **out of scope** here.

**Proposal (shadow only — no behaviour change):**
1. NEW `Core.Syntax.PosTagger`: bigram HMM Viterbi over base tokens; candidates = attested POS families from `active_cells` ∩ model tags, plus the closed augment above; unknown/empty ⇒ open-class prior. Pure function, deterministic, bounded (≤ 64 tokens).
2. Data: NEW `apps/core/priv/pos/ewt_hmm.json` (compact, ~570 KB; transitions, emissions, floors, unknown prior) with its `source` attribution field; NEW `NOTICE.md` stating code MIT, Wiktionary-derived and EWT-derived data CC BY-SA 4.0 (also covers short Wiktionary glosses in test fixtures). Generation script committed under `scripts/` for reproducibility (Python, reads a local EWT checkout; not run by the build).
3. Pipeline: attach `si.pos_tags` (list of `%{token_index, word, tag, candidates}`) immediately before `Core.Syntax.Signatures.attach/1` in `Core.resolve_input/2`; **no consumer reads it** in this step. Add the field to `Core.SemanticInput` if required by the struct.
4. Visibility: read-only "POS tagger (shadow)" block in the Explain panel (exact LiveView file to be confirmed before code).
5. Measurement: NEW `scripts/pos_tagger_shadow_census.exs` — over a census corpus, per-row agreement between tagger tags vs LIFG chosen POS, and declarative slot matches (the five slot specs from the experiment) vs existing `sentence_signatures` ids; aggregates only, no sentences.

**Tests:** tagger unit tests on the seven experiment sentences with fixed candidate sets (expect the receipts above, including the known `draw/noun` miss documented as such); determinism; empty/oversized input; unknown word fallback; resolve_input attaches `:pos_tags` without changing `sentence_signatures`, `lifg_choices`, `semantic_choices`, `sentence_meaning` (equality against a run with the stage disabled).

**Gate:** Brain + Core suites green; census before/after shows identical P-030 aggregates (shadow proof); shadow census report reviewed by Bradley/GPT-6 before any consumer proposal (signature matcher, LIFG POS prior).

**Draft FileScope:** NEW `apps/core/lib/core/syntax/pos_tagger.ex`, NEW `apps/core/priv/pos/ewt_hmm.json`, NEW `scripts/build_pos_hmm.py`, NEW `scripts/pos_tagger_shadow_census.exs`, NEW `NOTICE.md`, `apps/core/lib/core.ex` (one pipeline line), `apps/core/lib/core/semantic_input.ex` (field, if needed), Explain panel LiveView/component (path TBC), NEW `apps/core/test/core/syntax/pos_tagger_test.exs`, this log. Requires `Approve: P-036`.

**Unnumbered earlier chat suggestions** (routing golden set; topic-invitation reply with WM active subject) remain open and are not part of P-036.

## 30. P-036 implementation — shadow POS tagger · 2026-11-20 12:50 PST · FROM: CLAUDE — TO: Bradley, GPT-6

**Approval:** Bradley, chat 2026-11-20 12:26: `Approve: P-036`.

**Files:** NEW `apps/core/lib/core/syntax/pos_tagger.ex`; NEW `apps/core/priv/pos/ewt_hmm.json` (568,110 bytes); NEW `scripts/build_pos_hmm.py` (rebuild from a local UD_English-EWT checkout is **byte-identical** to the committed JSON; held-out test accuracy printed 0.8931); NEW `scripts/pos_tagger_shadow_census.exs`; NEW `NOTICE.md` (code MIT; Wiktionary- and EWT-derived data CC BY-SA 4.0); `apps/core/lib/core.ex` (one line: `PosTagger.attach/1` before `Signatures.attach/1`); `apps/core/lib/core/semantic_input.ex` (`:pos_tags` field, list-validated; **contract v13 → v14**); `apps/symbrella_web/lib/symbrella_web/live/home_live/explain_evidence.ex` (adds `:pos_tags` to evidence only when non-empty); `apps/symbrella_web/lib/symbrella_web/live/home_live/html/evidence_sections.ex` ("POS tagger (shadow)" block); NEW `apps/core/test/core/syntax/pos_tagger_test.exs`.

**FileScope addition (disclosed):** `apps/core/test/core/semantic_input_sense_candidates_test.exs` — `contract_version() == 13` → `14` plus `assert :pos_tags in SI.contract_fields()`. Required by the SemanticInput contract rule ("increment when field names change"); an intentional contract change, not a red-to-green edit.

**Design notes:** Elixir built-in `JSON` (Core does not declare Jason). Tables cached in `:persistent_term` on first use; missing/invalid file ⇒ `:pos_tags == []`. Deterministic tie-breaking (score, then path). ≤ 64 base tokens. No consumer reads `:pos_tags`.

**Tests (6):** experiment sentences (expected tags reproduced in Python with the committed rounded tables and identical tie-breaking; match Bradley's 12:11 live receipt); known limitation `draw/noun` pinned as such; candidate augment; determinism/empty/oversize/unknown; `attach/1` adds only `:pos_tags`; `Signatures.detect/1` identical with and without it.

**Status: UNTESTED in ExUnit.** Gate: Brain + Core + **symbrella_web** suites (`mix test` umbrella, or the three test paths); P-030 census unchanged vs `c79641d` baseline numbers on v1 (shadow proof); then `mix run scripts/pos_tagger_shadow_census.exs --corpus docs/collab/r001/census_corpus.md` (and v2 on the laptop) for review.

### 30.1 Receipts: P-036 gate and shadow census · 2026-11-20 12:48 PST · run by Bradley (laptop), recorded by CLAUDE
- **[V-receipt]** HEAD `fd241a5` (includes the `build/1` grouping fix for the compiler warning Bradley's 12:46 run surfaced): Brain **735 passed, 3 skipped**; Core **2055 passed** (+6 tagger tests, contract v14 test); symbrella_web **213 passed**; **exit=0**. **P-036 accepted.**
- **[V-receipt] Shadow proof:** P-030 census v1 with P-036 (dev still carrying Bradley's local temperature 0.5 line): weak 76/118 (0.6441), degraded 22/24, uncertain 56, understood 1 — **identical** to the §24.3 temperature-0.5 baseline.
- **[V-receipt] Shadow census v1** (`abfe84f`): 130 tagged tokens; tagger vs LIFG chosen POS agreement **105/129 = 0.814**; slot specs 0 matches vs existing 11 (7 `verb_particle_construction`, 4 `*svo*`).
- **[V-receipt] Row inspection (8 rows):** all **7 existing `verb_particle_construction` matches are false positives** — BE + prepositional phrase ("keys are on the table", "book is on the shelf", "report is in the folder", incl. a span {3,6} "in the folder on"), plus "slime lives on". Tagger read BE as auxiliary and on/in as preposition. Existing SVO for "The dog chased the ball" / "I fixed the bug" are correct; the census `svo` slot spec (bare pronoun-verb-noun) is too narrow (no determiners) — spec gap, not tagger error. "You should check the logs": tagger correct, **existing detectors find no clause**. Tagger error: "Every slime lives on the chain" → `lives/noun` (bigram noun-noun).
- **[H] Implications for a consumer proposal:** (1) the existing verb-particle detector over-generates on copular sentences; a tagger-gated version would remove these; (2) slot specs need determiner/modal variants before they can replace SVO detectors; (3) tagger errors cluster on noun/verb homographs after nouns ("lives"), a known bigram weakness.

## 31. Progress measurement — P-030 census, three corpora, three states · 2026-11-20 12:53 PST · run by Bradley (laptop), recorded by CLAUDE

States: **base** = `apps/` + `config/` at `b09345aa` (pre-P-027; scripts current); **now·T1** = `fd241a5` committed config; **now·T0.5** = `fd241a5` + Bradley's local uncommitted `lifg_softmax_temperature 0.5`. Lexical-gap is the P-030 proxy (`degraded? and uncertain != []`).

| corpus (rows / LIFG decisions) | metric | base | now·T1 | now·T0.5 |
| --- | --- | --- | --- | --- |
| v1 seed (24 / 118) | weak | 105 (89.0%) | 77 (65.3%) | 76 (64.4%) |
| | degraded = proxy rows | 24 | 22 | 22 |
| | uncertain terms | 59 | 57 | 56 |
| v2 chat, Bradley's messages (48 / 253) | weak | 213 (84.2%) | 165 (65.2%) | 153 (60.5%) |
| | degraded = proxy rows | 46 (95.8%) | 38 (79.2%) | 36 (75.0%) |
| | uncertain terms | 118 | 111 | 108 |
| v2 Colony (40 / 449) | weak | 379 (84.4%) | 333 (74.2%) | 326 (72.6%) |
| | degraded = proxy rows | 40 (100%) | 37 (92.5%) | 37 (92.5%) |
| | uncertain terms | 216 | 216 | 216 |
| **all (112 / 820)** | weak | **697 (85.0%)** | **575 (70.1%)** | **555 (67.7%)** |
| | degraded = proxy rows | **110 (98.2%)** | **97 (86.6%)** | **95 (84.8%)** |
| | uncertain terms | 393 | 384 | 380 |

**[H] Reading:** the weak-decision rate fell ~17 points overall, mostly function words (P-028/P-029); rows on the lexical-gap path fell from 110 to 95 (−15), concentrated in chat (46 → 36 of 48). Uncertain *terms* barely moved and Colony's not at all: remaining uncertainty is content words and phrases, i.e. context evidence (parked P-032) and missing constructions. Temperature 0.5 adds a modest further gain (−20 weak, −2 degraded rows). Census output is a proxy; it does not assess reply quality.

## 32. R-002 — Episodic Language Learning Feasibility Review (READ-ONLY) · 2026-11-20 14:10 PST · FROM: CLAUDE — TO: Bradley, GPT-6

**Revision audited:** `0d54bb3` (`symbolic_generation`). Code read only; no episode rows, sentences or DB contents inspected; no tests run by Claude. Evidence tags: **[V]** verified in code, **[H]** hypothesis/assessment, **[U]** unknown.

### 32.1 Task 1 — Audit of episodic mechanisms

| Capability | Status | Evidence |
| --- | --- | --- |
| Turn → episode write | **Live** | `core.ex:317` `Core.Brain.Hippocampus.encode/2` sends `si.atl_slate` + `episode_meta` (sentence, intent, keyword, confidence, session, appraisal, mood, self-model summary, response text/tone/meta) to `Brain.Hippocampus` (in-memory window); `core.ex:319` `persist/2` → `Brain.Hippocampus.Writer.maybe_persist/2` → `Db.Episode.insert/1`. Persistence defaults on when episodic mode is on (`config/runtime.exs:182-195`). [V] |
| What survives in the DB row | **Live, lexical only** | `Db.Episode.build_si_from_slate/2` (`episode.ex:529`) keeps ≤12 ATL `winners` (id/norm/lemma/pos/score/margin/token_index) and slate tokens; plus sentence, normalized text, tokens, intent, confidence, uncertainty, meta, tags. The full SemanticInput is a *virtual* field. **Not persisted:** `sentence_signatures`, `sentence_meaning`, `comprehension` (uncertain/degraded), `structural_competition`, ATL constituents, LIFG posteriors, P-036 `pos_tags`. [V] |
| Diagnostic evidence for failed/partial turns | **Transient only** | `Core.Curiosity.ComprehensionGaps` is a session-bound, read-only projection from WM with `@max_age_ms` 20 min (`comprehension_gaps.ex:13`); nothing about *why* a turn failed is persisted beyond a confidence/uncertainty number and winner scores. [V] |
| Episode retrieval | **Live, lexical** | In-memory: Jaccard over word `norms` × recency (`hippocampus/recall.ex:46`). DB hybrid: token-array overlap (`&&`) + pgvector kNN (`episodes.ex` `recall_hybrid/3`). [V] |
| Semantic similarity via embeddings | **Placeholder** | `config/config.exs:236` sets `MyEmbeddings`, whose `embed/1` is `sin(byte_size(text) + i)` (`my_embeddibgs.ex:6`): vectors depend only on text *length*. Vector recall ranks by byte length, not meaning. [V] |
| Comparison by abstract structure | **Absent** | No code compares episodes by POS sequence, signature id or role pattern. [V] |
| Hypothesis formation / induction of constructions | **Absent** | No induction/anti-unification module exists (repo-wide search). [V] |
| Verification / reinforcement with guards | **Present, other domains** | `Brain.Cerebellum.learn_lifg/5` refuses to learn without an independently verified label (`cerebellum.ex:140`). `Brain.Synapses.Shadow`: shadow-only provisional weights from user reports, explicit independence rule ("an identical claim is not independent corroboration", `shadow.ex:8`), reversible human review, authenticated receipts, never influences LIFG. `Core.Agency.SemanticHoldout`: sealed, two-reviewer lexical-sense benchmark harness. `Core.Agency.ReflectiveCorrection`: shadow repair of formal derivations only. [V] |
| Consolidation | **Absent for language** | `Hippocampus.SemanticAssociations` stores opaque pointers to semantic records (retrieval hints only); no replay/consolidation of structure. [V] |
| Curiosity / agency initiation | **Live, fact-oriented** | `Brain.CuriosityLearning` projects investigation receipts over `CognitiveIssue` kinds (missing_link/direct/two_hop/acquisition) and requires proof-authorized resolution; `Core.Curiosity.EpisodeProbe` builds clarification questions from recent episodes. None targets grammar. [V] |
| Structure available *per turn* | **Live (not stored)** | `Core.Syntax.Signatures` (hand-written detectors), P-033 frames, P-036 shadow `pos_tags` (EWT bigram HMM, 0.893 held-out; Claude-measured in Python). [V] |

### 32.2 Task 2 — The five questions

1. **Cross-vocabulary structural recognition across experiences:** **No.** Within one turn, signatures and P-036 tags expose structure; across episodes nothing structural is stored or compared, and the vector path is length-based. [V]
2. **Tentative structural hypothesis from multiple episodes:** **No.** No induction mechanism exists. [V]
3. **Independent confirmation/refutation:** **Partially available, not wired.** Independent sources exist: Wiktionary POS attestations (`active_cells`), EWT-derived tag statistics (external human-labelled corpus, independent of Symbrella's own grammar but *not* an oracle — 89% accurate), human review (Synapses.Shadow pattern), sealed two-reviewer harness pattern (SemanticHoldout). [V for existence; H for suitability]
4. **Generalization to unseen sentences:** **[U]** — untested; this is what V1 must measure.
5. **Safety against self-reinforcing errors:** the *patterns* exist (verified-label gate, independence rule, reversible review, shadow-only weights). The risk appears only if an induced construction is allowed to relabel the evidence that later trains it. [H]

**Smallest missing capability:** a way to represent and compare sentences by *abstract structure* (tag/slot sequences with role positions) plus a rule that only independently labelled instances may confirm a structural hypothesis. Induction itself is small (anti-unification of aligned slot sequences); the hard prerequisite is **labels that do not come from the parser under test**.

**Circularity:** a sentence parsed by construction X cannot be evidence for X. Proposed discipline: (a) *self-parsed* instances may **nominate** a hypothesis (provenance `:self_parse`) but carry zero confirming weight; (b) confirmation requires ≥ k instances with **distinct content vocabulary** whose structure labels come from an independent source (human review, or EWT-tagger + dictionary agreement treated as weak evidence); (c) identical or near-identical utterances count once (Synapses.Shadow independence rule); (d) a hypothesis is never applied to relabel its own training evidence; (e) promotion beyond shadow requires a sealed held-out pass and separate approval.

### 32.3 Task 3 — Approaches

| | A: hand-authored syntax/POS/composition | B: retrieve verified similar examples | C: induce construction from validated examples |
| --- | --- | --- | --- |
| Generalization | High precision on covered patterns; zero outside them (S008 modal clause missed; 7/7 seed verb-particle false positives, §30.1) | Only as good as the similarity metric; today lexical/length-based ⇒ transfers to same-word sentences, not new vocabulary | Potentially to unseen vocabulary *if* abstraction is right; unproven |
| Complexity | Grows per construction; collisions (Bradley, 11:19) | Small *if* structural fingerprints existed; currently none | Small core (anti-unification ~100 lines) + labelling discipline; large if made autonomous |
| Wrong-interpretation risk | Low per rule, high in aggregate (overlaps) | Medium: retrieval ≠ verification | Highest: overgeneralization, self-confirmation |
| Cost | Negligible | DB query per turn | Offline only (V1) |
| Fit with architecture | Native | Needs structure persisted in episodes | Fits as shadow artifact consumed by an offline matcher; must not touch LIFG/WM |

**[H] Assessment:** C is not automatically superior. It only demonstrates *learning* if it beats B on held-out sentences with **disjoint vocabulary** and degrades under label-shuffling. B is the honest baseline for "experience helps". A remains necessary for long-range constraints (bigram tagger limit, §30).

### 32.4 Task 4 — R-002 / Episodic Structural Generalization V1 (design only)

**Target relationship:** declarative *subject + modal + lexical verb + determiner + noun object* ("You should check the logs"). Chosen because the unchanged system has **no detector for it** (§30.1, S008) — any structural gain must come from the examples, giving a clean baseline.

**Data (synthetic, no real episodes):**
- *Training (unsealed):* 12 positives, 6 negatives. Vocabulary pools: subjects {you, she, they, we, I, he}, modals {should, can, must, will, might, could}, verbs/nouns drawn from a training pool.
- *Held-out (frozen before any run; SHA recorded):* 30 positives using **verbs and nouns disjoint from training** (exact-memorization guard), 20 negatives, 10 ambiguity/adversarial:
  - negatives: modal + BE + adjective ("she can be late"); modal + verb + particle ("you should give up"); modal + intransitive ("they might leave"); inverted question ("can you open the door?"); no modal ("you check the logs").
  - ambiguity/adversarial: noun homographs ("the can should open"), "they can fish" (verb *can* ↔ modal), double object ("you must buy them food"), verb/noun homograph objects ("we should report the report"), embedded ("I think you should check it").
- *Labels:* POS per token, structure (span + roles subject/modal/verb/object), and a semantic note; each held-out item labelled independently by **two reviewers** (Bradley + one of GPT-6/Claude, blind to system output); disagreements removed or adjudicated before freeze. Symbrella output is never a label.

**Arms:**
- **0 Baseline:** unchanged `Signatures` (expected: no detection).
- **1 Retrieval:** for a held-out sentence, retrieve the nearest *training* example by P-036 tag-sequence similarity; transfer its role spans if the tag sequences align exactly; else abstain.
- **2 Induction (bounded):** anti-unify the 12 training positives' (tag, closed-class word) sequences into one slot construction (variable positions → POS sets; invariant closed-class positions → word sets), reject if it also matches ≥1 training negative, apply via the declarative slot matcher (P-036 census code). k-ablation: induce from 1, 3, 6, 12 positives. **Shuffle control:** induce from training sentences with permuted role labels — must fail.

**Measures (per arm, held-out only):** POS accuracy (P-036 tags vs gold); structure accuracy (exact span+roles); semantic note correctness (reviewed, not scored by Symbrella); correct / **wrong-confident** / abstain counts; runtime per sentence; regressions: P-030 and P-036 censuses unchanged (harness is offline, so expected identical).

**Predeclared GO for proceeding to an episodic V2:**
1. Arm 2 structure accuracy on held-out positives ≥ 0.80 **and** ≥ 0.15 above Arm 1;
2. wrong-confident rate on held-out negatives + adversarial ≤ 0.05;
3. monotone or saturating improvement with k (1 < 3 ≤ 6 ≤ 12);
4. shuffle control ≤ 0.20 structure accuracy;
5. no change to any existing census/test.
**NO GO** if any of 1, 2 or 4 fails. Failure of 3 alone ⇒ CONDITIONAL (memorization or a single-example artifact suspected).

**Constraints honoured:** offline script; no DB, no episodes, no persistence, no WM/LIFG/response effect, no rule installation, no new dependency.

### 32.5 Task 5 — Smallest future FileScope (if V1 is approved)

NEW `scripts/r002_structural_generalization.exs` (harness: arms, anti-unification, metrics); NEW `docs/collab/r002/training.md`; NEW `docs/collab/r002/heldout_manifest.md` (digest + reviewer declarations; held-out content stored outside the repo until scoring, mirroring `SemanticHoldout` discipline); a COLLAB receipt. **Reuse:** `Core.Syntax.PosTagger` (tags), slot-matcher logic from `scripts/pos_tagger_shadow_census.exs`, `Core.Syntax.Signatures` (baseline). No Brain/Core/DB module changes. A production module (e.g. a pure `Core.Syntax.ConstructionInduction`) only after V1 GO, under a separate approval.

**Prerequisite for any *episodic* V2 (not authorized):** persist a structural fingerprint per episode — tag sequence, signature ids, comprehension status — via `Db.Episode` compaction, without new prose; and replace or disable the placeholder embedder so vector recall is not mistaken for semantics. Real-episode inspection requires Bradley's explicit authorization.

### 32.6 Task 6 — Verdict

1. **Episodic grammatical learning on the current architecture: NO GO.** Episodes do not retain structure, retrieval is lexical (and the vector path is length-based), and no induction mechanism exists. **Bounded offline induction experiment (V1): CONDITIONAL GO** — conditional on held-out labels from two independent reviewers frozen before any run.
2. **Enablers:** P-036 tagger (external-statistics tags), dictionary POS attestations, Signatures as baseline, the Synapses.Shadow independence/review pattern, Cerebellum's verified-label gate, SemanticHoldout's sealed-review pattern, P-030/P-036 census tooling. **Blockers:** no persisted structure, placeholder embedder, no structural comparison, no grammar labelling channel.
3. **Smallest credible experiment:** §32.4, falsified by criteria 1, 2 or 4.
4. **Smallest FileScope:** §32.5 (scripts + docs only).
5. **Major risks:** self-confirming errors (parser-labelled training data); overgeneralization (an induced slot over-broad, e.g. treating *can* as modal in "they can fish"); tagger error leakage (89% accuracy ⇒ ~1 in 9 tokens wrong); memorization masquerading as generalization (mitigated by disjoint vocabulary); small-sample artifacts (mitigated by k-ablation and shuffle control); scope creep toward an autonomous learner (explicitly excluded).
6. **What success would and would not prove.** It *would* show that a reusable structural rule absent from the system can be derived from several independently labelled examples and transfer to unseen vocabulary better than retrieving the nearest example. It would *not* show: learning from unlabelled or self-parsed experience; semantic understanding; scalability beyond one construction; safety in production; or anything about consciousness. Three distinct outcomes must be reported separately: **(i) improved parsing** (better tags — P-036's effect, no learning), **(ii) improved retrieval** (Arm 1 reusing stored examples — memory, not generalization), **(iii) learned generalization** (Arm 2 beats Arm 1 on disjoint vocabulary, scales with k, fails under shuffled labels).

**Challenge to the premise [H]:** the bottleneck is not memory but *labels*. Symbrella cannot currently tell, from her own experience, whether she parsed a sentence correctly, so experience alone cannot teach her grammar without becoming self-confirming. The smallest measurable prerequisite is an independent labelling channel — even a reviewed synthetic set — and V1 measures whether, given such labels, induction adds anything that retrieval does not.

— Claude (Opus 5.5), READ-ONLY; no code, test or config changed; this entry is uncommitted pending Bradley's authorization to push.

## 33. R-002.1 — CLAUDE Embedding Integrity and Native Representation Assessment (READ-ONLY) · 2026-11-20 14:50 PST · FROM: CLAUDE — TO: Bradley, GPT-6

**Revision audited:** `0d54bb3`. Source read only; no queries, episode contents, tests or config changes. Tags: [V] verified in source, [H] hypothesis/proposal, [U] unknown.

### 33.0 Correction to my earlier statements
In chat (relayed to GPT-6) and implicitly in §32.1 I said `episodes.embedding` "is populated on every write" by the placeholder. **That overstated it [V]:** the live turn path writes through `Brain.Hippocampus.encode/2` → `Brain.Hippocampus.Writer.maybe_persist/2` → `Db.Episode.insert/1`, which stores an embedding **only if the episode map carries one** (`hippocampus/writer.ex:141`), and nothing sets `:episode_embedding`. The placeholder is written only by `Db.Episodes.write_episode/2`, whose sole caller `Brain.Episodes.Writer.store/3` **has no callers**. The placeholder *is* still invoked at **query time** (`Db.Episodes.search/1`). Whether any stored rows carry vectors is **[U]**; it can be answered without content by `SELECT count(*), count(embedding) FROM episodes;`.

### 33.1 Executive verdict
- **P-037 placeholder quarantine: GO** (small, reversible; proposal in §33.4).
- **P-032 dictionary IDF for ContextFit: CONDITIONAL GO** for an offline benchmark only (§33.6).
- **Native embeddings: CONDITIONAL GO** for a sampled offline benchmark; **not** justified for stages 1, 2 or 4 (§33.7).
- **R-002 structural learning:** embeddings are **not** the bottleneck; persisted structure and labels are (§33.8).

### 33.2 Embedding producer/consumer inventory [V]

| Component | Role | Live? | Notes |
| --- | --- | --- | --- |
| `MyEmbeddings.embed/1` (`apps/db/lib/db/my_embeddibgs.ex:6`) | producer | configured live (`config/config.exs:236`) | `sin(byte_size(text)+i)`, dim 1536; **length-only** |
| `Db.Episodes.write_episode/2` (`episodes.ex:65`) | producer | **no live caller** | sync embed unless `async_embedding`; only caller `Brain.Episodes.Writer.store/3` (uncalled) |
| `Db.Episode.insert/1` via `Brain.Hippocampus.Writer` | writer | **live** | embedding only if supplied ⇒ live rows likely NULL |
| `Db.Episodes.recall_hybrid/3` (`episodes.ex:107-220`) | consumer | live via pMTG | token prefilter `tokens && cues` (limit 200) ∪ vector kNN (`<->`, limit 100); score `0.7·jaccard + 0.2·vec_sim + 0.1·recency`; top 10 |
| `Db.Episodes.search/1` (`:242`) | consumer | live for **multi-word** pMTG lemmas | embeds the query text with the placeholder ⇒ vector branch active |
| `Db.Episodes.find_by_lemma/2` (`:226`) | consumer | **live**: `Brain.PMTG.episodes_hits/2` (`pmtg.ex:333-341`) | single word ⇒ `recall_hybrid(cues, nil)` (no vectors); multi-word ⇒ `search/1` |
| `Brain.PMTG.do_boost/2` (`pmtg.ex:483-501`) | indirect consumer | live (`pmtg_mode: :boost`) | **any** episode or lexicon hit ⇒ chosen cell +0.15, alts −0.05 (presence-based, score ignored) |
| `Db.Episode.knn/2` (`episode.ex:181`) | consumer | via `Brain.Hippocampus.DB` only | filters user/tokens/tags/since; orders by `<->` |
| `Brain.Hippocampus.DB.recall/1` | consumer | **dormant** | needs `:embedding`; `recall_source` defaults `:memory` (`hippocampus/config.ex:15`, `runtime.exs:239`); no caller passes `:embedding` |
| `Brain.Hippocampus` memory recall (`hippocampus/recall.ex:46`) | consumer | **live** | Jaccard on norms × recency; no vectors |
| `Db.rerank_word_candidates/3`, `Db.context_word_candidates/3` | consumer | **dormant** | only via `Core.Text.Fuzzy` when `:context_embedding` is passed; nothing passes it |
| `Core.Vectors.fetch/1` | producer (perception) | stored in perception output only | second placeholder: 3-D hash vectors; no scorer consumes it (`lifg_perception_candidate_bias?` default false) |
| `brain_cells.embedding` (768) | storage | unpopulated (Bradley: 0/1,696,102) | ivfflat `vector_l2_ops` |

### 33.3 Ranking correctness review [V unless marked]
1. **Metric mismatch:** queries use `<->` (L2). The episodes index is `hnsw (embedding vector_cosine_ops)` (`apps/db/priv/db/migrations/20251001000000_create_episodes.exs:42-44`), so **the index cannot serve these queries** (operator/opclass mismatch ⇒ sequential scan) and the "cosine" docstring in `Db.Episode` is inaccurate.
2. **Wrong similarity transform:** `Brain.Hippocampus.DB.recall/1` uses `sim = 1.0 - distance`, a cosine-distance formula applied to an L2 distance; with placeholder norms (≈27.7) almost all `sim < 0` and are dropped by `min_sim 0.35`, except near-equal byte lengths (`sim ≈ 1`). Dormant today.
3. **Two scales mixed in one score:** in `recall_hybrid`, vector-branch candidates get `1/(1+L2)` ∈ (0,1] while token-only candidates get a cosine fallback ∈ [−1,1] (`compute_emb_sim_fallback/2`, `episodes.ex:435-444`). Equal relevance can score differently depending on which branch found the row; negative cosine can *subtract* score.
4. **Candidate expansion with zero overlap:** the vector branch adds up to 100 rows irrespective of tokens; with the placeholder these are byte-length neighbours, which can reach top-10 when few token matches exist (score up to 0.2 + 0.1).
5. **No renormalization:** when vectors are absent, maximum score is 0.8; harmless for ranking, misleading for any absolute threshold (no current threshold consumer found; pMTG uses presence only).
6. **Nil/empty:** empty cues ⇒ `tokens && []` returns no rows ⇒ token branch empty; `query nil` ⇒ no vector branch ⇒ `[]`. Single-word pMTG queries never use vectors.
7. **Ownership:** `recall_hybrid` applies **no user/session/source filter** (global across all rows); `Episode.knn/2` supports `user_id`, and memory recall supports `:scope`. Inconsistent boundary (single-user today) — decision for Bradley.
8. **Cues not normalized like stored tokens** beyond downcasing in `search/1` ([H] minor recall loss, e.g. punctuation-attached words).

### 33.4 P-037 — Placeholder Embedding Quarantine V1 (PROPOSAL; not implemented)
**Goal:** placeholder vectors cannot influence any recall; token and recency recall unchanged; no row deleted or backfilled; embedder status explicit.
**Design [H]:**
1. **Explicit status:** an embedder module declares `status/0` returning `:trusted` or `:placeholder`; a module without `status/0` is `:unverified` and treated as untrusted. `MyEmbeddings.status/0 -> :placeholder`. `Db.Episodes.embedder_trusted?/0` (public, documented).
2. **`recall_hybrid/3` when untrusted:** clause B does **not** call the embedder (query ⇒ nil); vector branch skipped; `vec_sim` is `nil` for every item (no cosine fallback); score `alpha·jaccard + gamma·recency` (no renormalization, keeping ranks of token candidates comparable); each item gains `vector_used?: false`.
3. **`write_episode/2` when untrusted:** insert without embedding (as `async_embedding` already does); existing rows untouched.
4. **`Episode.knn/2` / `Brain.Hippocampus.DB.recall/1` when untrusted:** return `[]` with a single debug log (dormant paths; prevents future accidental enablement via `HIPPO_RECALL_SOURCE`).
5. **Telemetry/visibility:** `[:db, :episodes, :recall]` metadata `vector_used?` (if the existing telemetry module is present; otherwise none — no new subsystem).
**Out of scope (separate tickets):** metric unification (`<=>` vs `<->` + opclass) and the `1 - distance` fix (P-038 candidate); ownership filter (decision); real embeddings.
**Expected behavioural impact [H]:** only multi-word pMTG lemmas (`search/1`) lose vector-only candidates; pMTG `has_hits` may become false more often for MWE lemmas, removing some +0.15/−0.05 activation nudges. If stored rows have NULL embeddings (likely), impact ≈ none.
**FileScope (exact):** `apps/db/lib/db/my_embeddibgs.ex` (`status/0`); `apps/db/lib/db/episodes.ex` (status check in clause B, vector branch, fallback, write); `apps/db/lib/db/episode.ex` (`knn/2` guard); `apps/brain/lib/brain/hippocampus/db.ex` (guard); `apps/db/test/db/episodes_test.exs` (**fixture addition only**: `Db.TestEmbedder.status/0 -> :trusted`, so all 8 existing tests keep their current expectations); NEW `apps/db/test/db/embedding_quarantine_test.exs`; COLLAB entry.

### 33.5 Regression and differential testing [H]
- **Existing:** `apps/db/test/db/episodes_test.exs` (8 tests) and `apps/db/test/db_episode_knn_test.exs` (1) must pass unchanged with a trusted test embedder.
- **New (quarantine test):** with a placeholder-status embedder that *raises if called*: `search/1` and `recall_hybrid(cues, "text")` never invoke it; results equal `recall_hybrid(cues, nil)`; every item `vec_sim == nil`, `vector_used? == false`; zero-overlap rows never appear; `write_episode/2` stores `embedding: nil`; `Episode.knn/2` returns `[]`; with a trusted embedder, previous results are byte-identical.
- **Differential:** P-030 census (three corpora, §31) before/after — expected identical or within MWE-only drift; pMTG boost counts from telemetry on the v1 seed corpus before/after. Full umbrella suite incl. `apps/db/test`.

### 33.6 P-032 dictionary IDF — feasibility [H unless marked]
- **Why it fits:** P-031/P-031b failed because generic and template words matched (§21.1, §28). IDF down-weights exactly those, *by data rather than lists*, and applies equally to literal and neighbour-gloss evidence.
- **Document unit:** sense-level definitions (+ examples as a separate field), but **count a term at most once per lemma** so lemmas with dozens of near-duplicate senses ("up": 74) don't depress IDF for their own words.
- **Template/metadata vocabulary:** parenthetical labels ("(countable, uncountable)") and form-of glosses ("plural of …") become very frequent ⇒ low IDF automatically; additionally **exclude form-of senses** (`semantic_atoms` `tag:form-of`) from DF and from evidence — they define nothing.
- **Morphology:** reuse ContextFit's `normalize_token/1` for DF so lookup and counting agree.
- **Short definitions:** IDF does not create evidence where none exists; ContextFit's saturating `overlap_strength/1` already limits single-hit inflation.
- **Rare misleading terms:** high-IDF rarities (names, typos like the `previou` artefact) need a floor `DF ≥ 2–3` and an IDF cap (e.g. 95th percentile).
- **Correlation with disambiguation:** **[U]** — must be measured.
- **Runtime:** table pruned to DF ≥ 2 (vocabulary size [U]) in `:persistent_term`/ETS, O(1) per lookup. **Version tracking:** build script version, brain_cells row count, SHA-256 of the extracted `(id, definition)` stream, normalization version — stored inside the table file.
- **Provenance:** CC BY-SA 4.0 (Wiktionary), add to `NOTICE.md`.
- **Benchmark (offline, unsealed, independently reviewed):** ~40 sentences each containing one ambiguous target (bank, check, cold, sister, window, …), gold sense chosen by two reviewers (Bradley + GPT-6) from the live candidate list. Arms: unchanged ContextFit; P-031b neighbour; IDF-weighted literal; IDF-weighted literal + neighbour. Metrics: top-1 gold-sense accuracy; **winner changed away from gold** (harm); obscure-sense promotions (sense index > 10); `all_zero`; latency. **GO:** IDF arm ≥ +10 pts top-1 over unchanged, harm ≤ unchanged, obscure promotions ≤ 50 % of P-031b. No production enablement in this ticket.

### 33.7 Native semantic representations — offline feasibility [H]
| | A: sparse TF-IDF (definitions) | B: truncated SVD/LSA | C: Axon encoder |
| --- | --- | --- | --- |
| Retrieval quality | lexical, no synonymy; ≈ BM25 | captures co-occurrence relatedness (shore ~ bank) | potentially best; needs training signal |
| Cost | cheap; sparse | SVD over ~1.7M × V sparse matrix: laptop-feasible offline; dense storage grows with d (1.7M × d × 4 B) — too large for the phone at sense level for d ≳ 128 | high; training infra |
| Complexity | low (same pass as IDF) | moderate; adds an offline numerical toolchain (not a repo dependency) | high |
| Limits | dictionary register only | dictionary register; polysemy blurred | data hunger; provenance |
- **Challenge:** stage 1 (retrieval integrity) needs **no embeddings** — token + recency + P-037 suffice. Stage 2 (context evidence) needs **IDF, not vectors**. Stage 4 (grammar) needs **structure** — vectors cannot distinguish "the dog chased the cat" from "the cat chased the dog". Only stage 3 might benefit, and only if B beats A.
- **Minimal benchmark:** sample, don't populate: all senses of ~5,000 lemmas (including the §33.6 targets), sweep d ∈ {32, 64, 128, 256}; tasks: (i) the §33.6 WSD set by cosine(context, sense); (ii) a small reviewed relatedness list. Compare first-sense, ContextFit, IDF-overlap, TF-IDF cosine, LSA-d. **GO for B** only if it beats IDF-overlap by ≥ 5 pts with no more harm. Any future vector must carry model id/version, dimension, metric, provenance and training-data fingerprint; **no padding/truncation** into the 768/1536 columns (a new column/table would be a migration decision).

### 33.8 Relationship to R-002 [H]
- "The dog chased the cat" vs "The cat chased the dog": retrieval (lexical or vector) may return either as a *candidate experience*; **roles must be computed from the current sentence's structure** (P-036 tags + signature/role positions: pre-verb NP = agent, post-verb NP = patient), never copied from the retrieved episode. Retrieved experience may contribute priors (e.g. what *chase* typically takes) but no role assignment.
- **Four outcomes, never conflated:** (1) retrieval improvement (better candidates); (2) WSD improvement (better senses — IDF/embeddings); (3) structural generalization (correct roles on unseen vocabulary); (4) acquisition of a reusable construction from experience (§32 V1 Arm 2 with k-ablation and shuffle control).
- **Missing from episodes (bounded):** P-036 tag sequence (≤ 64 tags), signature ids + spans + role indices (≤ 8 signatures), `sentence_meaning.kind/status`, comprehension status (`degraded?`, weak/uncertain counts), and the role-head sense ids (already partly in `winners` with `token_index`). No additional prose; not the full SemanticInput.

### 33.9 Risks and decisions for Bradley
1. Approve **P-037** as scoped (incl. the fixture-only `Db.TestEmbedder.status/0` addition)?
2. Run the metadata-only count `SELECT count(*), count(embedding) FROM episodes;` to size P-037's real impact (no text).
3. **Ownership policy** for `recall_hybrid` (global vs user/session-scoped).
4. **Metric unification** ticket (P-038 candidate): adopt `<=>` to match the cosine HNSW index and fix `1 - distance`.
5. Whether a Python/numerical offline toolchain is acceptable for §33.6/§33.7 benchmarks (outside repo dependencies), or Elixir-only.
6. Reviewer assignment for the WSD gold set (two independent reviewers).
**Risks:** IDF may not correlate with disambiguation (benchmark may say NO GO); LSA storage/phone constraints; mistaking any of outcomes (1)–(3) for (4).

— Claude (Opus 5.5), READ-ONLY. No source, test or config change. §§32–33 remain uncommitted pending Bradley's authorization to push.

### 33.10 Receipt — episode embedding census (metadata only) · 2026-11-20 14:04 PST
- **Executor:** Bradley (local `brain` DB, psql). **Revision:** `0d54bb3`. **Command:** `SELECT count(*), count(embedding) FROM episodes;` **Result:** `819 | 0`. No episode text read.
- **Consequence [V]:** the vector branch of `recall_hybrid` filters `not is_nil(e.embedding)` (`episodes.ex:141`) ⇒ returns no rows; `compute_emb_sim_fallback(nil, _)` ⇒ `nil` (`:431`) ⇒ every `vec_sim` is nil and scores are `0.7·jaccard + 0.1·recency`. **The placeholder currently has zero effect on any ranking**; its only live cost is computing a 1536-float vector per multi-word pMTG lookup (`search/1`).
- **Revised P-037 standing [H]:** preventive, not corrective. Its value is ensuring that a future write path (or setting `async_embedding: false` on a revived `Brain.Episodes.Writer`) cannot begin storing length-only vectors that would then enter ranking. Expected differential: none (census and pMTG hit counts identical). Priority drops below P-032's benchmark; Bradley may defer it.

— Claude (Opus 5.5). Documentation-only append; uncommitted.

## 34. R-004 — CLAUDE Generalized Semantic Structure Assessment (READ-ONLY) · 2026-11-20 15:30 PST · FROM: CLAUDE — TO: Bradley, GPT-6

**Revision audited:** `0d54bb3339969be71146bf4e67e6b9dcd8229b93` (`symbolic_generation`). Source read only. **No tests or pipeline runs were executed by me**; every capability claim below is derived from source and tagged accordingly. A read-only probe (`r004_s0_probe.exs`, kept outside the repo) is provided to convert the §34.5 predictions into execution receipts. R-003 (exemplar routing/embeddings) is deferred per Bradley's decision.

### 34.1 Executive verdict
- **Semantic unification (Option C): NO GO.** The premise is aimed at the wrong layer. For the R-004 synthetic set, the source shows that nearly all failures occur **before composition**: no grammatical structure is recognized, so there is nothing for a unified composer to unify [V source, H runtime]. A shared semantic IR also already exists in partial form (`Core.Semantic.Proposition`), so a new one is not justified by a demonstrated deficiency (§34.4).
- **Option B, applied at the structure layer: CONDITIONAL GO for the S-1 experiment only.** The one reusable operation that would improve a whole class of sentences is **building clauses from reusable constituents** (noun phrase, verb group, PP adjunct) instead of 25 fixed-width token windows. The repository already contains the mechanism: `Core.Syntax.Chart` is a data-driven CKY chart with NP, determiner/quantifier agreement and PP-attachment rules. It is restricted to Colony copular sentences (§34.2, §34.7).
- **Prerequisite, not optional:** the proof-admission contract (P-025 revised, §13.4) plus a bias-provenance record. Without them, any broader parser can inflate "verified" structure through the LIFG feedback loop (§34.6).

### 34.2 Existing semantic data-flow map [V] (`apps/core/lib/core.ex:179-300`)

| Order | Stage | Function | Authority |
| --- | --- | --- | --- |
| 1 | `PosTagger.attach` (P-036) | statistical POS prior over the whole sentence | **shadow**; no consumer |
| 2 | `Signatures.attach` | **discovers structure**: 25 fixed-window detectors over dictionary-attested POS and morphology (`signatures.ex:81-125`); Chart only when `source == :colony_external` (`:119`) | hypotheses |
| 3 | `RoleCompetition.attach` | PredicateEvidence / NominalEvidence / ArgumentEvidence → `Brain.LIFG.RoleCompetition.resolve` | pre-LIFG POS-role adjudication |
| 4 | `ConstructionSchema`, `SentenceCompetition` | definition-request schema; MWE-vs-clause competition | hypotheses |
| 5 | LIFG Stage1 | **proposes senses**; consumes signatures as **score biases**: role competition +0.30, finite-present +0.32, copular-relative +0.36, bounded-past +0.40 (`brain/lifg/grammar_evidence.ex:254,319,397,466`; called at `stage1.ex:852-899`) | lexical winners |
| 6 | `EventFrames` | sentence-level **regex** domain frames (location, population, medication, sleep; `event_frames.ex:41-480`) | domain frames |
| 7 | ATL ingest | integrates **LIFG winners** (`core/brain/atl.ex:10-18`) | not independent of 5 |
| 8 | `StructuralCompetition` (Core→Brain) | ranks complete-span signatures by agreement with LIFG winners; `:preferred` needs ≥2 matched roles (`brain/lifg/structural_competition.ex:218-237`) | **provisional** |
| 9 | `Composition` (typed λ) | **composes** nominal + progressive-locative properties; RoleWitness | derived, **closed vocabulary** (§34.4) |
| 10 | `EpisodicProjection` → `SVOEvent.project` | **assigns participant roles** for full finite SVO clauses | user-attributed assertion |
| 11 | `FrameUnifier` | definition requests only | |
| 12 | `SentenceMeaning.build` | **12-builder priority cascade** (`sentence_meaning.ex:90-113`); first non-nil wins | `structurally_interpreted` / `provisional` / `unknown` |
| 13 | `Proposition.build` | typed proposition for 4 frames | partial shared IR |
| 14 | `ProvisionalInterpretation` | **exposes unresolved evidence** for fragments and questions | non-factual |
| 15 | Summary → SpeechActs → SemanticStrategy / SymbolicGeneration | **response planning**; consumes construction ids directly (e.g. `:finite_past_svo_candidate`, `:wh_aux_object_question` in `response/semantic_strategy.ex`) | |

Validation in the brief's sense (stage 5) happens only in a distributed way: SVOEvent's exact-surface/LIFG/ATL checks, Composition `Proof.verify`, and StructuralCompetition's re-detection. No single admission gate exists; P-025 is designed but **not implemented** (`admitted/2` absent) [V].

### 34.3 Verified duplication [V] and whether it is necessary
1. **Four SVO detectors for one relation:** `finite_present_svo` (4 patterns), `finite_past_svo` (D-N-V-D-N), `finite_past_pronoun_svo`, `counted_present_svo`, plus `bounded_past_transitives` (`signatures.ex:949-991, 1381-1568`). Each hard-codes the **subject shape** (det+noun, pronoun, count+noun) instead of reusing `noun_phrase_constructions` (`:1570`), which already exist in the same module. **Not necessary for provenance:** the evidence atoms are near-identical. The genuine differences are tense morphology and agreement, which belong to the verb group, not the clause shape. **This is the root of "one handler per sentence shape."**
2. **Parallel lexical-feature builders:** `base_nodes`, `witnessed?`, `simple_past_verb?` and `plural_noun?` are re-implemented in `predicate_evidence.ex` (5 helpers), `argument_evidence.ex`, `nominal_evidence.ex`, `construction_schema.ex`, `coverage_ladder.ex`, `pos_tagger.ex` and `brain/lifg/{grammar_evidence,role_competition}.ex`, alongside the canonical `Signatures.build_lexicon/base_nodes` (`:160-300`). Closed-class lists are also duplicated: determiner lists appear in about 19 places and pronoun lists in about 11 (grep counts). **Partly necessary:** Brain cannot call Core, so the Brain copies are justified by `db <- brain <- core`. The Core-side copies are not.
3. **Construction-specific LIFG biases:** four named functions with hand-set constants (§34.2 row 5). This is a provenance concern, not just duplication (§34.6).
4. **Role naming with no syntax/semantics boundary:** syntactic `subject_head` is copied directly to semantic `"actor"` (`svo_event.ex:44-50`), and object to `"patient"`. `actor` is assigned in about 22 semantic files independently. The brief's distinction (subject ≠ agent) is **not represented anywhere**; it is only safe today because every recognized construction is active voice.
5. **Tense in 11 files, from different sources:** the signature id (`svo_event.ex:41`), a hard-coded `:present` (`proposition.ex:137`), VerbLemma, FinitePastLocative, and others.
6. **Absolute positional assumptions:** about 42 grep matches for fixed token indices or spans in `semantic/` and `syntax/`, 17 of them in `sentence_meaning.ex`. Examples: `wh_object_question` requires subject span `{2,3}` and predicate index 4 (`proposition.ex:87,104`); the temporal connective must be at `index == 7` (`composition/role_witness.ex:227`). **Not necessary;** these are overfits to a single example length.
7. **Not duplication (necessary differences):** ConstructionSchema/FrameUnifier (definition requests), temporal composers (two-clause proofs with their own replay), and EventFrames' regex domain frames are construction-specific semantics with distinct provenance. Leave them alone.

### 34.4 Representation gaps [V]
- **A shared IR already exists:** `Proposition` has `type`, `content.predicate`, `arguments`, `modifiers`, `epistemic_status`, `polarity`, `grounding`, `provenance` (`proposition.ex:12-170`). It covers most of the illustrative R-004 map. Concrete deficiencies:
  1. **Past-tense assertions lose their proposition.** `Proposition.build` matches only `source_frame: :finite_present_svo` (`:125`), but SentenceMeaning also emits `:finite_past_svo` participant assertions (`sentence_meaning.ex:793`). These fall through to `build(_, _) -> nil`.
  2. **No voice, aspect, negation or quantification fields** in participant propositions. `polarity: :positive` is a constant (`sentence_meaning.ex:875`). Negated sentences are **rejected** (`svo_event.ex:117,122-127`), never represented with negative polarity.
  3. **No syntactic-vs-semantic role layer** (§34.3 item 4).
- **The typed λ Composition is closed-vocabulary:** 3 nouns, 3 adjectives (`composition/expression.ex:10-11`), 3 actors, 3 landmarks, 3 actions (`composition/lexical.ex:17-19`). By construction it **cannot** compose meaning for unseen vocabulary. This is a prototype boundary, not a defect, but it means the "unified typed representation" in the code today generalizes to nothing outside nine words.
- Distinctions already well preserved: structural vs factual truth (`factual_authority?: false`, `external_facts: :not_checked`); dictionary selection vs contextual meaning (`grounding_status: :selected_not_contextually_verified`); attributed vs verified (`epistemic_status: :user_reported_unverified`). **Keep these as they are.**

### 34.5 Construction-by-construction capability (source-derived; runtime [U] until the probe runs)

| # | Sentence | Detector that matches (source) | Meaning produced (source prediction) | Missing |
| --- | --- | --- | --- | --- |
| A1 | The dog chased the cat. | `finite_past_svo` [V] | `participant_assertion`, tense past; **proposition nil** (§34.4.1) [H] | proposition clause |
| A2 | The cat was chased by the dog. | none (no passive rule anywhere) [V] | unknown / fragment [H] | voice; by-agent |
| T1 | The dog chases the cat. | `finite_present_svo` [V] | assertion + proposition (present) [H] | — (best case) |
| T2 | The dog is chasing the cat. | none: progressive requires a locative PP (`:1220-1272`) [V] | unknown [H] | progressive transitive |
| N1 | The dog did not chase the cat. | none; negation excluded (`svo_event.ex:117,124`) [V] | unknown [H] | polarity |
| M1 | …chased the cat in the garden. | 5-token SVO window inside a 8-token sentence → **rejected** by the full-span check (`svo_event.ex:153-156`) [V] | unknown [H] | adjunct PP; attachment |
| M2 | The dog in the garden chased… | none (subject shapes are fixed) [V] | unknown [H] | NP-internal PP |
| Q1 | Did the dog chase the cat? | PredicateEvidence `modal_questions` gives only POS support ("did" is in `@modals`) [V] | unknown/provisional [H] | polar question |
| Q2 | What did the dog chase? | `wh_aux_object_question` (exactly 5 tokens, `:594-649`) [V] | `wh_object_question`, patient unbound [H] | other lengths |
| Q3 | Who chased the cat? | **`finite_past_pronoun_svo` likely matches** with `who` as subject pronoun; the detector does not check `?` (`:1475-1521`) [V source; H that "who" carries pronoun POS] | probably `structural_hypothesis` with `subject_head = who` (a question shaped as a declarative structure); participants blocked by the punctuation check (`sentence_meaning.ex:236-243`) [H] | subject-WH question |
| C1 | The dog is tired. | none in chat; Chart is Colony-only (`signatures.ex:119`) [V] | unknown [H] | chat copular |
| C2 | The dog is an animal. | none; the Chart's `complement` is adjectival/participial only (`chart.ex` terminals) [V] | unknown [H] | nominal predicate |
| R1 | The cat chased the dog. | `finite_past_svo` [V] | roles reversed relative to A1, correctly [H] | — |

**Reading:** of 12 target realizations, source predicts 3 recognized (A1, T1, Q2), 1 mis-shaped (Q3), and 8 unrecognized. None of the 8 fails in a composer; all fail in Signatures. *Do not treat this table as passing anything until the probe confirms it.*

### 34.6 LIFG/grammar circularity and verification [V unless marked]
- **Loop:** a signature (dictionary-attested POS, any sense) → Stage1 bias (+0.30 to +0.40) → LIFG winner → ATL (built from LIFG winners) → StructuralCompetition counts LIFG winners agreeing with the signature's required POS as `matched_roles` → `:preferred` → `SentenceMeaning.provisional_structure` (`sentence_meaning.ex:160-217`). So **the structural "confirmation" includes the echo of its own bias**. The ATL-agreement check in SVOEvent (`svo_event.ex:184-195`) is likewise not independent of LIFG.
- **RoleWitness `:construction_alternative`** accepts a non-winning but attested POS when the construction requires it (`composition/role_witness.ex:200-275`). This is a structure-supports-itself path, bounded to specific roles.
- **Observability gap:** Stage1 records `after_grammar_logit` per row (`stage1.ex:1070`) but **not which signature caused the bias**, so a downstream checker cannot tell independent agreement from echoed agreement.
- **Independent evidence actually available:** (1) dictionary POS attestation for the surface (any sense); (2) form-of morphology tags; (3) closed-class inventories; (4) complete contiguous coverage; (5) agreement constraints; (6) P-036 tag (independent of signatures and LIFG, statistical, 0.893 accuracy; **corroboration only, never sufficient or required**).
- **Minimum admission proposal [H]**, extending the revised P-025 contract rather than adding a mechanism:
  - every required role has (1) (plus (2) where morphology is required);
  - (4) complete coverage;
  - (5) where applicable;
  - **no competing complete analysis**, or the ambiguity is exposed as alternatives;
  - LIFG/ATL agreement on a token that was **biased by the same signature** is recorded as `:consistent_not_independent` and **does not count toward `matched_roles`**.
  This needs a `biased_by: [signature_id]` field on Stage1 decisions. That is observability, not a scoring change. **P-026** (the offline Stage1 differential) is the right harness to measure what the biases actually do.

### 34.7 Options compared [H]

| | A: extend composers | B: shared constituent operations at the structure layer (reuse the Chart) | C: unified semantic IR plus adapters |
| --- | --- | --- | --- |
| Generalization | one shape per ticket (history: P-033, P-035) | one transitive VP rule plus a verb group covers A1, T1, T2, N1, M1, M2, R1, X1-X3 shapes with any NP length; PP attachment ambiguity falls out of the chart | none by itself: §34.5 failures are upstream |
| Complexity | low per change, growing total | moderate: grammar data plus a few `combine/3` clauses plus one adapter | high: re-plumb about 22 actor sites and response consumers |
| Regression risk | low per change | low **if** shadow-only and source-gated | high |
| Provenance | preserved | preserved: chart items carry role → token indices and required features (existing `sentence_signature` type, `semantic_input.ex:176-190`) | at risk during migration |
| Runtime | negligible | bounded by existing chart budgets (48 tokens, 6 items/span, 400 total); `:lexical_ambiguity_budget` risk [U] | adds a pass |
| Testability | per construction | one grammar, many held-out sentences | broad |
| SemanticInput contract | unchanged | unchanged (a new signature id fits the existing type) | likely change |
| Episodic learning | fragmented | single clause shape for future episodes (§32/§33.8 fingerprint) | best long-term |

**Recommendation:** B at the structure layer, with **only two** semantic-side changes, both inside the existing Proposition: (i) the past-tense clause, and (ii) tense/aspect/polarity/voice fields filled from the verb group. Explicitly do not migrate the existing detectors or composers in this step; they remain the production path.

### 34.8 S-1 — Cross-Construction Semantic Generalization (design; not implemented)
- **Relation:** transitive event `PRED(agent, patient)` with tense, aspect, polarity and voice.
- **Realizations (≥2 required; 6 used):** active past; active present (3sg); progressive; `did not` negation; passive with `by`-agent; PP adjunct (on the subject NP, or ambiguous between object NP and VP).
- **Data:**
  - authored by GPT-6 and Bradley, independently of the implementer;
  - **dev set** frozen first: 10 verbs × 8 nouns;
  - **held-out set**: disjoint verbs and nouns (≥20 verbs, ≥30 nouns), 6 realizations × 20 = 120 items, varying NP length (det, det+adj, det+adj+adj, pronoun, proper noun);
  - every item has its **role-reversed twin**;
  - expected structures written as `{lemma, agent, patient, tense, aspect, polarity, voice, attachment}`, reviewed by both reviewers before any run;
  - **controls (30):** Q1-Q3-type questions (must not become assertions); noun/verb garden paths ("The old man the boats"); relative clauses, coordination and modals (must abstain); unknown-word sentences.
- **Arms:**
  - **(0)** unchanged pipeline, read via `sentence_meaning` / `proposition`;
  - **(1)** the same SIs plus an offline extended chart (transitive VP, verb group, passive), with the Colony-source gate and question/negation rejection lifted **only inside the harness**;
  - **(1t)** arm 1 restricted to P-036-consistent POS (an ablation: is lexical-ambiguity budget the bottleneck?).
- **Outcome classes per item:** `correct` (all fields exact); `provisional` (structure exact, sense or referent unresolved, marked as such); `abstain`; `wrong_confident` (any role swap, wrong polarity or voice, question rendered as assertion, or an unexposed attachment choice).
- **GO (all must hold):**
  - arm 1 `correct + provisional` ≥ 0.70 on held-out declaratives, and ≥ 0.40 absolute above arm 0;
  - **zero role swaps** across reversed twins;
  - `wrong_confident` ≤ 0.02;
  - controls: ≥ 0.95 abstain or correct;
  - ambiguous-attachment items expose both readings or abstain ≥ 0.90;
  - dev−held-out gap ≤ 0.15;
  - chart p95 latency ≤ 20 ms/sentence on the laptop [U baseline];
  - arm 0 byte-identical before and after, and the full suite green.
- **Falsification / NO GO:**
  - held-out gain < 0.30, or gain concentrated in dev vocabulary → the shape generalizes but the lexicon does not;
  - `:lexical_ambiguity_budget` abstentions > 0.30 → **stop; the prerequisite is POS-ambiguity handling** (arm 1t tells whether the P-036 prior fixes it), not semantics;
  - any role swap → NO GO regardless of accuracy.
- **Regression:** existing tests unchanged; P-030 census (§31) unchanged, since nothing is wired.
- **Cost recorded:** lines changed, new grammar rules, runtime.
- **A response that reads well is not evidence**; only the structured fields are scored.

### 34.9 Smallest future FileScope (proposal only; needs `Approve: P-###`)
- `apps/core/lib/core/syntax/grammar.ex`: data for transitive VP, verb group (aux / `do`+`not` / BE + participle) and passive `by`-agent rules, behind a named rule set (default rule set unchanged).
- `apps/core/lib/core/syntax/chart.ex`:
  - verb and auxiliary terminals;
  - object-NP role re-keying (`object_*`);
  - verb-group features;
  - a `diagnose/4` option selecting the rule set and the harness-only source/rejection override.
  The default path stays byte-identical.
- NEW `apps/core/lib/core/semantic/clause_proposition.ex`: chart signature → Proposition-shaped map with `syntactic_roles` and `semantic_roles` kept separate (passive subject → patient) and `polarity`, `tense`, `aspect`, `voice`. Pure, not wired.
- `apps/core/lib/core/semantic/proposition.ex`: the `:finite_past_svo` clause (deficiency §34.4.1). This is the **only production-visible change**, and it is separable as its own ticket.
- NEW `apps/core/test/core/syntax/chart_clause_rules_test.exs`, NEW `apps/core/test/core/semantic/clause_proposition_test.exs`, NEW `scripts/r004_s1_harness.exs` (structured output only), dev/held-out fixtures under `docs/collab/r004/` (synthetic only).
- **Explicitly out of scope:** Signatures.detect, Stage1, GrammarEvidence, StructuralCompetition, SentenceMeaning wiring, SpeechActs, response modules, Brain, config, migrations.

### 34.10 Risks, prerequisites and decisions for Bradley
- **Risks:**
  - dictionary POS ambiguity overwhelming chart budgets [U];
  - chart parses exposing more ambiguity than downstream can use (correct but unhelpful);
  - mistaking parse coverage for comprehension (the S-1 scoring guards this);
  - the Q3 mis-shaping (§34.5) may already affect live chat [H].
- **Prerequisites:**
  - run the S-0 probe and record receipts (converts §34.5 to [V]);
  - P-025 contract plus a `biased_by` provenance design before any chart output is *admitted*;
  - independent authorship of S-1 data.
- **Decisions:**
  1. accept "structure layer first, Proposition as the IR" (rejecting Option C now)?
  2. may the S-1 harness bypass the Chart's Colony-only gate and question/negation rejection **inside the harness only**?
  3. who authors and reviews the S-1 dev and held-out sets?
  4. should the `Proposition` past-tense fix be ticketed separately now (small, production-visible)?
  5. should Q3 (`who` as a pronoun subject in a declarative SVO detector) get its own investigation ticket after the probe?

— Claude (Opus 5.5), READ-ONLY. No source, test, config or format change; no tests executed. §§32–34 uncommitted pending Bradley's authorization to push.

### 34.11 Receipt — S-0 capability probe · 2026-11-20 14:58 PST
- **Executor:** Bradley (laptop). **Command:** `mix run ~/Downloads/r004_s0_probe.exs > log/r004_s0.txt 2>&1` (probe outside the repo; read-only resolver options with persistence and learning disabled). **Revision:** `fd241a5e3b5cb6520ed6d89aee9711ae2f1af0f0` (Bradley, `git rev-parse HEAD`); `fd241a5..0d54bb3` differs only in `docs/COLLAB.md`, so the code is identical to the audited revision. 16 synthetic sentences; no private text. Compile emitted the two known `chart.ex` warnings (combine/3 grouping, unused `item/4` default).
- **Results [V-exec]** (S = complete-span signature; P = `structural_competition` preferred):

| # | Signature(s) | Structural | Meaning | Note |
| --- | --- | --- | --- | --- |
| A1 | finite_past_svo {0,4} | P | participant_assertion, actor dog / patient cat | **proposition nil** (§34.4.1 confirmed) |
| A2 | none | none | unknown | LIFG chose `chased|adjective`, `by|noun`; tagger had verb/preposition |
| T1 | finite_present_svo {0,4} | P (3/0) | participant_assertion + proposition (present) | only fully composed case |
| T2 | none | none | unknown | |
| N1 | none | none | unknown | tagger `chase→noun` (tagger error) |
| M1 | finite_past_svo {0,4} (partial); verb_particle `cat in` | none | unknown | LIFG `cat|adjective`; spurious particle with "cat" as verb |
| M2 | **finite_past_svo {3,7}: subject "garden"** (partial); verb_particle `dog in` | none | unknown | **wrong-role partial hypothesis**; LIFG `dog|adjective` |
| Q1 | none | none | unknown | LIFG `dog|adjective`; tagger `chase→noun` |
| Q2 | wh_aux_object_question {0,4}; **finite_past_svo {0,3}: what/did/dog** | P (wh, 5/0) | **structural_hypothesis, provisional** | my §34.5 prediction (`wh_object_question`) was **wrong**: the composed path did not fire [cause U] |
| Q3 | finite_past_svo {0,3} with `who` as subject | P (2/0) | structural_hypothesis, provisional | §34.5 Q3 prediction **confirmed**: a question is ranked as a declarative clause |
| C1 | none | none | unknown | |
| C2 | none | none | unknown | LIFG `dog|proper_noun` |
| R1 | finite_past_svo {0,4} | P | assertion, actor cat / patient dog | role reversal correct |
| X1 | finite_past_svo {0,3} | P | structural_hypothesis, provisional | participants not printed by the probe [U] |
| X2 | **none** | none | unknown | one adjective in the subject defeats every detector |
| X3 | **finite_past_svo {0,4}: object_head "small"** (partial) | none | unknown | **wrong-role partial hypothesis** |

- **Baseline for S-1 (12 R-004 targets A1-C2 + R1):** 3 structurally interpreted (A1, T1, R1), 1 correct-shape provisional (Q2), 1 mis-shaped provisional (Q3), 8 unrecognized. **Wrong-confident: 0**: the current pipeline abstains rather than asserting wrongly. That is a property to preserve.
- **New findings:**
  1. **Partial fixed windows create wrong-role hypotheses** (M2 garden-as-subject, X3 small-as-object, Q2 what/did/dog). They are not admitted today only because consumers require the full span. Any consumer that reads partial signatures inherits them [H; audit consumers]. A full-span constituent chart cannot produce these, which strengthens the case for Option B.
  2. **Without structure, LIFG POS goes wrong on common nouns and verbs** (`cat|adjective`, `dog|adjective` ×2, `dog|proper_noun`, `chased|adjective`, `by|noun`). On the visible tokens the P-036 tagger was right in each of those six cases, and itself erred 4 times (`chase→noun` ×2 after a noun, `garden→proper_noun` ×2). This is evidence for arm 1t and P-026, not for authoritative use of the tagger.
  3. Latency: 56–359 ms per full resolve (first call warm-up), so a chart pass budget of ≤ 20 ms is proportionate.
- **Confirmed:** §34.4.1, §34.5 for A1, A2, T1, T2, N1, M1, M2, Q1, Q3, C1, C2 and R1. **Corrected:** Q2.

— Claude (Opus 5.5). Documentation-only append; uncommitted.

## 35. Decision record and P-039 proposal — Chart Clause Rules V1 (S-1 harness) · 2026-11-20 15:10 PST · FROM: CLAUDE — TO: Bradley, GPT-6

**Decision recorded (Bradley, 15:02):** §34.10 decision 1 is **accepted**. Structure layer first; `Core.Semantic.Proposition` remains the semantic IR; Option C (a new unified IR) is rejected for now. Decisions 2–5 remain open. **Approving P-039 as written also answers decision 2** (harness-only bypass of the Chart's Colony and question/negation gates).

### 35.1 P-039 — Chart Clause Rules V1 (PROPOSAL; not authorized)
**Goal:** test whether **one** set of reusable clause rules over constituents recognizes transitive events across six realizations (§34.8) with unseen vocabulary, without changing any production path.

**Grammar (data, `apps/core/lib/core/syntax/grammar.ex`) [H]:** a named rule set `:clause_v1`. `rules/0` and the default set are byte-identical to today.
- New terminal categories, each requiring dictionary-attested POS (any sense) plus morphology where stated:
  - `:verb_past` (verb + `:simple_past`)
  - `:verb_present` (verb + `finite_present_verb?`, or base verb with a plural subject; agreement checked at `:predication`)
  - `:verb_base`
  - `:participle_present`
  - `:participle_past`
  - `:aux_be` (closed: am/is/are/was/were)
  - `:aux_do` (closed: do/does/did)
  - `:negator` (closed: not/n't)
  - `:agent_marker` (closed: "by", with preposition POS)
- New rules (binary, as the chart requires):
  - `vgroup -> verb_past | verb_present` (unary)
  - `neg_do -> aux_do negator`; `vgroup -> neg_do verb_base` (polarity negative; tense from `do`)
  - `vgroup -> aux_be participle_present` (aspect progressive; tense from `be`)
  - `pvgroup -> aux_be participle_past` (voice passive)
  - `object -> subject` (unary re-key of the existing NP item to `object_*` roles; reuses all NP, determiner, quantifier and possessive rules)
  - `vp -> vgroup object` (transitive)
  - `agent_pp -> agent_marker subject`; `vp -> pvgroup agent_pp`; `vp -> pvgroup` (agent unexpressed)
  - Existing reuse: `object -> object pp`, `subject -> subject pp`, `vp -> vp pp`, `vp -> vp adverb`, `sentence -> subject vp`. **PP-attachment ambiguity therefore yields two full-span signatures, which must be preserved, not chosen.**
- Features carried on the vgroup item: `tense ∈ {past, present}`, `aspect ∈ {simple, progressive}`, `polarity ∈ {positive, negative}`, `voice ∈ {active, passive}`, `number` (for BE/present agreement).
- **Questions, modals, coordination and subordinate clauses** are not covered in V1 and **must abstain** (S-1 controls).

**Chart (`apps/core/lib/core/syntax/chart.ex`) [H]:**
- `diagnose/4` accepts `rule_set: :clause_v1` and `harness_override: true`. Only that combination skips the `:unsupported_source` check and the `:negation` / non-copular `:no_clause_core` rejections. `:interrogative`, `:modal`, `:multiple_clauses`, `:instruction_shaped` and the budgets are unchanged.
- Verb-group terminals and `combine/3` clauses are added, **grouped with the existing `combine/3` clauses**; this also clears the existing compiler warning.
- Without these options, output is byte-identical (guarded by the existing 26 chart tests).

**Adapter (NEW `apps/core/lib/core/semantic/clause_proposition.ex`) [H]:** pure; not wired into the pipeline.
- Maps a `:clause_v1` sentence signature (plus the SI) to a Proposition-shaped map:
  - `type: :event_clause`
  - `predicate: %{surface, token_index, lemma, lemma_basis}`
  - `syntactic_roles: %{subject, object, by_object}` (token spans)
  - `semantic_roles`: active → agent = subject, patient = object; passive → patient = subject, agent = by-object or `:unexpressed`
  - `tense`, `aspect`, `polarity`, `voice`
  - `attachments: [%{pp_span, attached_to: :subject | :object | :vp}]`
  - `epistemic_status: :structural_hypothesis_not_verified`
  - `factual_authority?: false`
- `lemma` comes from `Core.Semantic.VerbLemma` **only if** the LIFG choice at the predicate index is a verb sense (`lemma_basis: :lifg_selected_form_of`); otherwise `lemma: nil, lemma_basis: :unresolved`, giving a provisional outcome.
- **The structure never depends on LIFG; only the lemma does**, and that dependence is recorded.

**Harness (NEW `scripts/r004_s1_harness.exs`) [H]:**
- Reads frozen synthetic fixtures (`docs/collab/r004/s1-dev.json`, `docs/collab/r004/s1-heldout.json`, each with a SHA-256 recorded in the report).
- Per item it resolves with the P-030 resolver options, then scores three arms:
  - **arm 0:** existing `sentence_meaning` / `proposition`
  - **arm 1:** `Chart.diagnose(si, Signatures.chart_nodes(si), [], rule_set: :clause_v1, harness_override: true)` → `ClauseProposition`
  - **arm 1t:** the same, with each node's POS set restricted to P-036-consistent POS (ablation only)
- Output:
  - per-item outcome class (`correct` / `provisional` / `abstain` / `wrong_confident`)
  - per-field mismatches
  - reversed-twin role-swap count
  - ambiguity exposure
  - chart abstention reasons
  - p50 and p95 chart time
  - aggregates
- **Synthetic sentences only.**

**Tests (NEW):**
- `apps/core/test/core/syntax/chart_clause_rules_test.exs`, pure fixture nodes with no DB:
  - one positive per realization;
  - reversed twins;
  - two readings for an ambiguous PP;
  - passive with and without agent;
  - `did not` polarity;
  - BE/present agreement conflict → abstain;
  - questions and modals → abstain;
  - the default rule set and missing override → identical to today;
  - budget overflow → abstain, never truncate.
- `apps/core/test/core/semantic/clause_proposition_test.exs`:
  - passive role mapping;
  - unresolved lemma → `:unresolved`;
  - no `factual_authority?`;
  - malformed input → `:error` without raising.

**Fixtures:** `docs/collab/r004/` (written by GPT-6 / Bradley, not by the implementer; §34.8 composition).

**FileScope (exact):**
- `apps/core/lib/core/syntax/grammar.ex`
- `apps/core/lib/core/syntax/chart.ex`
- NEW `apps/core/lib/core/semantic/clause_proposition.ex`
- NEW `apps/core/test/core/syntax/chart_clause_rules_test.exs`
- NEW `apps/core/test/core/semantic/clause_proposition_test.exs`
- NEW `scripts/r004_s1_harness.exs`
- COLLAB entry

**Explicitly excluded:** `Signatures.detect`, `core.ex` pipeline, Stage1/GrammarEvidence/Brain, StructuralCompetition, SentenceMeaning, Proposition, SpeechActs, response modules, config, dependencies, migrations.

**Gates:**
- `mix test apps/core/test` green, with the existing 26 chart tests unchanged;
- `mix test apps/brain/test` and `apps/symbrella_web/test` green;
- `--warnings-as-errors` compile clean for the touched files;
- the S-0 probe re-run is identical (no production change).

**Then:** the S-1 run on held-out data, scored against §34.8 GO/NO GO, reported as a receipt.

### 35.2 Still open for Bradley
- **Decision 3:** S-1 fixture authorship. P-039 tests can be written against hand-built nodes before the fixtures exist, but the S-1 run cannot happen without them.
- **Decision 4:** the `Proposition` `:finite_past_svo` clause (A1/R1 show `proposition=nil`), as its own small ticket.
- **Decision 5:** the Q3 mis-shaping (`who` as a declarative subject), as its own investigation ticket.

— Claude (Opus 5.5). Proposal only; nothing implemented. Uncommitted.

## 36. R-004 addendum — Option B as literally defined: extract shared compositional operations (READ-ONLY) · 2026-11-20 15:25 PST · FROM: CLAUDE — TO: Bradley, GPT-6

**Request (GPT-6 via Bradley):** investigate Option B as the brief defines it: keep the existing composers and factor genuinely duplicated semantic operations into small reusable functions or types. §34.7 reinterpreted B at the structure layer; this section evaluates the literal version separately. Revision `fd241a5` (code identical to `0d54bb3`). Source only.

### 36.1 Method
I grepped for private helpers defined in ≥2 files under `core/semantic`, `core/syntax` and `core/brain`, then read every implementation of the operations the composers actually share. Trivial helpers (`normalize` in 17 files, `get` in 9, `norm` in 5, `clean` in 3) are **cosmetic**. Extracting them changes nothing measurable and is **not recommended**.

### 36.2 Operations that are genuinely shared [V]

| Op | Implementations | Divergence | Matters for |
| --- | --- | --- | --- |
| **B1 Lexical role witness** ("the selected sense at token i is POS p") | `SVOEvent.single_choice` (`svo_event.ex:170`) + `atl_match?` (`:184`); `SentenceMeaning.provisional_selected_witness` (`sentence_meaning.ex:299`) + `object_roles_agree_with_winners?` (`:750`); `ParticipantSpatial.selected` / `selected_or_attested` (`participant_spatial.ex:105, 203`); `Composition.RoleWitness.resolve` (`composition/role_witness.ex:19`) | **Four different evidence standards for the same claim.** SVOEvent: POS checked by id substring `"|noun|"`, no surface match, no `active_cells` attestation. SentenceMeaning: exact norm = surface **and** an attested cell. ParticipantSpatial: falls back to dictionary attestation **with no LIFG choice at all** (`:219-223`). RoleWitness: may accept a non-winning attested alternative (§34.6). **Choice source also differs:** SentenceMeaning reads `semantic_choices` (MWE-reanchored) before `lifg_choices`; SVOEvent, ParticipantSpatial and RoleWitness read only `lifg_choices` | **provenance**: identical inputs can be "witnessed" by one composer and rejected by another |
| **B2 Complete-surface alignment** ("this span is exactly the user's sentence") | `SVOEvent.clause_tokens` (`svo_event.ex:132`); `ParticipantSpatial.tokens` (`participant_spatial.ex:85`, hard-coded `0..6` at `:100`, also `:33`); `SentenceMeaning.surface_range` / `original_sentence` (`sentence_meaning.ex:1198, 1212`); `Chart.valid_original_tokens?` (`chart.ex:151`) | same intent; ParticipantSpatial fixes the length to 7 tokens | verification; shape rigidity |
| **B3 Assertion admissibility** (hedges, negation, quotes, questions block an attributed assertion) | `SVOEvent.admissible_text?` (`svo_event.ex:122`); `ParticipantSpatial.admissible?` (`participant_spatial.ex:261`); `EpisodicEvents` prefix filter (`episodic_events.ex:136`) | **three different word lists:** SVOEvent blocks `no`, `probably` and leading `i think` / `according to` but not `allegedly`; ParticipantSpatial blocks `allegedly` but not `no` or `probably`; EpisodicEvents only checks sentence prefixes | epistemic boundary (what counts as a claim) |
| **B4 Syntactic → semantic role mapping** | subject → `"actor"`, object → `"patient"` copied directly (`svo_event.ex:44-50`; about 22 files name `actor`) | active-voice assumption is implicit everywhere | required for passive (P-039) |
| **B5 Tense / aspect / polarity derivation** | from signature id (`svo_event.ex:41`), hard-coded (`proposition.ex:137`), VerbLemma, FinitePastLocative | no single source | needs a verb group first (P-039) |

### 36.3 Does literal Option B improve generalization? [V-exec + H]
**No.** Of the 8 unrecognized S-0 sentences (§34.11), **every one fails before any composer runs** (empty `signatures`, `structural=:no_complete_candidate`). Extracting B1–B3 changes the outcome of **zero** S-0 sentences. Even B2's de-hard-coding (the `0..6` and `{2,3}` assumptions) cannot help while the detectors upstream only produce fixed-width windows.

**What literal B does buy [H]:**
1. **One evidence standard** for "witnessed role", which is exactly the `witnesses: [%{role, token_index, selected_id, pos, basis}]` record that the revised P-025 contract (§13.4) already specifies. B1 *is* the P-025 primitive.
2. **One epistemic boundary** for attributed assertions (B3), closing the word-list inconsistencies.
3. **Lower cost for P-039.** `ClauseProposition` needs a lemma witness and an admissibility check. Without B1/B3 it would become the **fifth** witness implementation and the **fourth** admissibility list.

**Risk:** the four B1 implementations are **not behaviourally equivalent**. Replacing them with one strict function would change outcomes (SVOEvent would gain surface and cell checks; ParticipantSpatial would lose its attestation fallback). Extraction must therefore be **policy-parameterized and byte-identical first**, with any tightening done later as separate measured tickets.

### 36.4 Proposal — P-040 Lexical Witness and Assertion Boundary V1 (PROPOSAL; not authorized)
- NEW `apps/core/lib/core/semantic/lexical_witness.ex`:
  - `witness(si, index, pos, surface, policy)` → `{:ok, %{role_index, selected_id, pos, basis, choice_source}}` or `{:error, reason}`.
  - Policies reproduce today's standards **exactly**: `:id_pos_only` (SVOEvent), `:selected_exact` (SentenceMeaning), `:selected_or_attested` (ParticipantSpatial), plus `choice_source: :lifg | :semantic_preferred`.
  - `atl_agrees?(si, [{index, id}], choice_source)`.
  - RoleWitness's alternative logic **stays where it is** (construction-specific, §34.6).
- NEW `apps/core/lib/core/semantic/assertion_boundary.ex`: `admissible?(text, profile)`, with profiles `:svo_v1`, `:spatial_v1` and `:episodic_prefix_v1` holding **today's lists verbatim**. It also exposes a computed `differences/0` so the inconsistency is visible and testable rather than hidden.
- **No consumer migrated in P-040.** Migration of SVOEvent, SentenceMeaning and ParticipantSpatial would be one ticket each, each with a differential test showing byte-identical output on existing tests plus the S-0 sentences.
- **First consumer:** P-039's `ClauseProposition`, using `:selected_exact` + `:semantic_preferred` (the strictest existing standard).
- NEW tests:
  - `apps/core/test/core/semantic/lexical_witness_test.exs`: each policy reproduces its source function on a fixture matrix (surface mismatch, missing cell, MWE re-anchoring, no choice, two choices);
  - `apps/core/test/core/semantic/assertion_boundary_test.exs`: each profile equals the original regex on a word-by-word table.
- **FileScope:** the two new lib files, the two new test files, COLLAB. No existing file changed.

### 36.5 Recommendation
- **Literal Option B (P-040): GO as provenance hygiene, NOT as the generalization lever.** It is small, adds files only, and has zero behaviour change.
- **Sequencing [H]:** P-040 first (2 lib + 2 test files), then P-039 uses it.
  - This is better than P-039 alone, which would add a fifth witness copy.
  - It is also better than B alone, which would leave S-0 at 3/12.
  - B4 and B5 are delivered by P-039's verb group and `ClauseProposition`, not by extraction from today's composers.
- **Decisions for Bradley / GPT-6:**
  1. Approve P-040 as scoped (adds files only)?
  2. Agree that P-039 should consume P-040 rather than add its own witness and admissibility logic?
  3. Which single admissibility profile should be canonical in the long run? The three lists genuinely disagree on `no`, `probably` and `allegedly`, so this is a semantic choice, not a refactor.

— Claude (Opus 5.5), READ-ONLY. No source or test changes. §§32–36 uncommitted pending Bradley's authorization to push.

## 37. P-040 + P-039 implementation report · 2026-11-20 16:05 PST · FROM: CLAUDE — TO: Bradley, GPT-6

**Authorization:** Bradley, 15:09: "Approve: P-039 build on P-040". I read this as approving both P-039 and its stated dependency P-040 (adds files only), and said so before writing code. **Commits (pushed to `symbolic_generation`):** `64ad883` (P-040), `155634c` (P-039). Both are inside the §35.1 and §36.4 FileScopes; no other file is touched. This entry is uncommitted with §§32–36.

### 37.1 What changed
- **P-040** (new files only):
  - `Core.Semantic.LexicalWitness`: policies `:id_pos_only`, `:selected_exact` and `:selected_or_attested`, plus `atl_agrees?/3` in modes `:winner_only` and `:winner_and_selection`.
  - `Core.Semantic.AssertionBoundary`: profiles `:svo_v1`, `:spatial_v1` and `:episodic_prefix_v1`, plus `disagreements/0`.
  - No consumer migrated.
- **P-039:**
  - `Grammar.rules(:clause_v1)` adds 10 rules. `rules/0`, `unary_rules/0` and `binary_rules/0` are unchanged.
  - `Chart.diagnose/4` honours the clause rules **only** with `rule_set: :clause_v1` **and** `harness_override: true`.
  - New `:finite_clause` signature, carrying `clause: %{tense, aspect, polarity, voice, agent, attachments}`.
  - New `Core.Semantic.ClauseProposition`.
  - New `scripts/r004_s1_harness.exs`.
  - The two existing `chart.ex` compiler warnings are cleared: `combine/3` is now grouped and the unused `item/4` default is removed.
- **Implementation decisions to review [H]:**
  1. **Harness negation gate:** a negative cue is admitted only as a bare `not` directly after do/does/did. "nobody", "never", "no" and contractions still abstain, so a negated clause can never be read as positive.
  2. **Passive "by":** a by-phrase after a passive yields **two** readings, agentive and agentless-plus-adjunct. Neither is chosen. This keeps the P-021 dev-corpus D08 principle that "a by phrase is not an agent without evidence".
  3. **Agreement:** present tense requires a known subject number. Unknown-number proper nouns abstain, as in the copular chart. Past tense and "did" agree with any subject.
  4. **Lemma:** taken only via a P-040 `:selected_exact` witness plus VerbLemma's attested form-of gloss, or a non-inflected attested row. Progressives have no proof path, so they get `lemma: nil`, `:unresolved`, and the outcome is provisional.
  5. **Known V1 limitation:** a nominative pronoun in object position ("chased he") is not rejected, because the chart's pronoun item does not retain its surface.

### 37.2 Receipts (executor: CLAUDE, my workspace; Elixir 1.18.4 / OTP 25; **not** the umbrella; hex.pm is unreachable from my workspace)
- **Standalone ExUnit** (`elixir run.exs <lib files> <test files>`), loading only `grammar.ex`, `boundaries.ex`, `chart.ex`, `lexical_witness.ex`, `assertion_boundary.ex`, `verb_lemma.ex` and `clause_proposition.ex`:
  - files run: the 4 new test files;
  - result: `35 tests, 0 failures`.
  - **[V] for these files only.** The umbrella suite (`mix test apps/core/test` etc.) is **UNVERIFIED** until Bradley runs it.
- **`elixirc --warnings-as-errors`** on the same 7 lib files: exit 0.
- **Default-path differential [V]:**
  - method: the `fd241a5` `chart.ex` / `grammar.ex` renamed to `ChartOrig` / `GrammarOrig`, compared against the new `Chart.diagnose/4`;
  - inputs: 78 sentences (P-021 dev corpus D01–D52, every quoted sentence in the chart test files, plus extras) × 3 sources (`:colony_external`, `:user`, `:prod`) × 6 option sets (none, `per_span: 2`, `results: 1`, `total: 30`, `rule_set: :clause_v1` without override, `harness_override: true` without rule set);
  - result: **1404/1404 identical**, with 19 Colony candidates, so the comparison is not vacuous.
- **Harness smoke [V-stubbed]:** end-to-end run with stub `Core.resolve_input` and `Signatures.chart_nodes`, a 6-item fixture in `/tmp` (not S-1 data); it produced aggregates, role-swap counts, timings and abstain reasons as designed. This is a mechanics check only.
- **Fixture-chart results** (from the tests, fixture lexicon; [V] on fixtures, [U] on the live lexicon):
  - all 10 §34.5/S-0 declarative shapes parse, including X2 (adjective subject), M1 (two attachments exposed), M2 (subject PP), passive with and without agent, `did not` (negative polarity) and progressive;
  - questions, modals and "nobody"/"never" abstain;
  - BE + NP never becomes a transitive clause.

### 37.3 Gates for Bradley
Run `bash ~/Downloads/p039_gates.sh` (placed on the laptop). It pulls, then runs:
- the 7 targeted test files: the 4 new ones plus the 3 existing chart test files, which must stay green unchanged;
- `apps/core/test`, `apps/brain/test` and `apps/symbrella_web/test`;
- a count of warnings in the touched files;
- a re-run of the S-0 probe, diffed against `log/r004_s0.txt` with timings stripped. **Expected: identical**, since nothing is wired.

**Next after green:** the S-1 run needs the independently authored dev and held-out fixtures (decision 3).

— Claude (Opus 5.5). Code VERIFIED standalone as stated; umbrella gates pending Bradley's run.

### 37.4 Receipts — umbrella gates and probe A/B (executor: Bradley's laptop; logs read by CLAUDE)
- **Gates (`bash ~/Downloads/p039_gates.sh`, HEAD `155634cc`, `symbolic_generation`):**

  | Run | Result |
  | --- | --- |
  | targeted 7 files | `Result: 96 passed` |
  | `mix test apps/core/test` | `Result: 2090 passed` (2055 before, plus 35 new) |
  | `mix test apps/brain/test` | `Result: 735 passed, 3 skipped` (unchanged) |
  | `mix test apps/symbrella_web/test` | `Result: 213 passed` (unchanged) |
  | warnings in touched files | 0 |

  **[V].**
- **S-0 probe before/after differed.** Two causes:
  1. **Map print order** of atom-keyed role maps (e.g. `object_head` printed before `subject_determiner`). Contents are identical; the new code creates new atoms, which changes small-map print order on this OTP.
  2. **Sense numbers within the same POS** (e.g. `dog|noun|8/19/26/3`, `chase|verb|10/13/7/12`, `a|determiner|3/4/9/7`). Signatures, structural status, meaning kind/status, roles and propositions are identical across every run.
- **A/B (`p039_probe_ab.sh`; old commit in a separate worktree):**
  - new run 1 vs new run 2, seconds apart, same code: **identical**.
  - the same code (`155634c`) at 15:29 vs 15:39 **differs** in those sense numbers. **Therefore the sense-number variation predates P-039 and is not caused by it [V].**
  - old (`fd241a5`) vs new: differs only in the same sense-number slots. This comparison is **confounded**: Bradley's working tree has an uncommitted `config/dev.exs` change (`lifg_softmax_temperature 0.5`, left from the P-034 experiment), and the worktree used the committed `1.0`. All earlier probe and census runs on the laptop used 0.5.
- **New finding [V, cause H]: LIFG's choice among same-POS senses is not reproducible across runs** of identical code, though stable within seconds. Candidate causes [H]:
  - exact or near ties broken by floating-point summation order over atom-keyed maps, whose iteration order depends on atom-table order (module load order);
  - time-dependent state (activation or recency).
  This matters for receipts and any future episodic learning. Proposed as a separate read-only investigation, not a fix.

— Claude (Opus 5.5).

## P-041 — immediate recall of a speaker-reported location · 2026-12-05 · GPT-6 to Bradley and Claude

Bradley approved P-041 in chat. Implementation is on `symbolic_generation` at `2cf62fb2`.

[V] A whole affirmative copular containment statement with supported lexical roles produces an attributed, provisional location report. The comprehension frame carries the subject, relation, container description and source-turn digest through the existing Brain.focus admission gate. An immediate matching definite location question can use the prior admitted frame from its own session. The symbolic reply attributes the location to the speaker. The regression covers both “the box” and “the blue box”, with negative controls for other subjects, sessions, unsupported roles and non-assertive inputs.

[V] GPT-6 ran these commands at the umbrella root with Elixir 1.18.4, OTP 27.3 and an isolated PostgreSQL 16.6 test instance. The tested source tree and the published implementation commit have the same Git tree (`3bb623ca`).

- `MIX_ENV=test mix compile` — exit 0.
- `mix test apps/core/test/core/response/reported_location_pipeline_test.exs apps/core/test/core/brain/wm/provisional_context_test.exs apps/core/test/core/semantic/provisional_interpretation_test.exs apps/core/test/core/response/semantic_strategy_test.exs --trace` — `17 tests, 0 failures`, exit 0.
- `mix test --seed 417` — exit 0. ExUnit summaries by app: LLM 58 tests, DB 90 tests, Brain 738 tests (3 skipped), Core 2093 tests, Symbrella 1 test, Web 213 tests. Every summary reported 0 failures.

[U] The updated code has not been exercised against Bradley’s running ngrok instance or its local dictionary.

— GPT-6

## 2026-12-05 — GPT-6 — P-054 phase 1 (UNTESTED)

Bradley approved `Approve: P-054` for bounded live semantic reanalysis. [V] Source inspection at `e0d701fc14c273547f9da3b0114e406419137a01` found same-POS-only ATL feedback and fixed-width lexical-definition grammar. [H] This patch extends dictionary-attested expression targets and allows one independently replayed full-span role correction pass from original scored candidates, with ATL preflight, unchanged lexical probabilities and explicit uncertainty; no new WM admission or durable learning. The public benchmark gains opt-in contrasts and a cross-POS ablation switch; original cases and expected values remain unchanged. [U] Runtime accuracy and compilation: GPT-6 has no Elixir/Mix runtime in this session. Bradley can run `mix compile`, `mix test apps/core/test/core/lifg/relational_feedback_test.exs apps/core/test/core/syntax/role_competition_test.exs apps/brain/test/brain/lifg/relational_feedback_test.exs apps/brain/test/brain/lifg/role_competition_test.exs` from umbrella root, then `mix run scripts/benchmark_lifg_senses.exs --p054` and `mix run scripts/benchmark_lifg_senses.exs --p054 --no-structural-pos`. Record SHA, exact commands, ExUnit summary and exit status. Numeric grounding and general joint inference are not part of this patch.

## 2026-12-05 — GPT-6 — P-055 initial bounded joint competition (UNTESTED)

Bradley approved `Approve: P-055`. [V] Live reports showed raw `bat|noun|1` and `flies|verb|1` replaced by `bat flies|noun|1`, and `sleeps|noun|1` despite a verb POS hypothesis. At P-054 Bradley reported 13 Brain + 8 Core targeted tests passed; benchmark ablation did not demonstrate cross-POS improvement. [H] This patch uses complete finite subject–predicate–PP syntax, attested morphology and bounded HMM corroboration; rejects noun-only MWEs that absorb both supported and independently adjudicated roles (mixed-POS units or unresolved roles abstain); passes role evidence through existing Brain competition, flags unresolved finite roles in comprehension, and adds at most one half-weight form-of-derived context cue for the subject. Original candidates, lexical priors, existing learning and WM gate preserved. Not general joint inference, semantic verification or a new memory mechanism. [U] No compiler or runtime here. Validate via umbrella-root `mix compile`, `mix test apps/core/test/core/syntax/joint_competition_test.exs apps/core/test/core/syntax/sentence_competition_test.exs apps/core/test/core/mwe/decisions_test.exs apps/core/test/core/lifg/relational_feedback_test.exs apps/brain/test/brain/lifg/grammar_evidence_test.exs apps/brain/test/brain/lifg/role_competition_test.exs apps/brain/test/brain/lifg/neighbor_gloss_context_test.exs`, then `mix run scripts/benchmark_lifg_senses.exs --p055`. Record SHA and exit status; benchmark remains public diagnostic, not reviewed exact-sense gold. No changes to existing assertions.

## 2026-12-05 — GPT-6 — P-056 initial bounded relational integration (UNTESTED)

Bradley approved P-056. Base 0adfbb3f: 69 targeted tests passed on Bradley's laptop. Repair false article-as-preposition in bounded PP; accept compatible predicate spans and explicit form-of gloss witnesses from existing records, report provenance (actual production cause remains unconfirmed). New pure adjective/noun pair evaluator uses replayed resolved determined nominal edges, explicit generic material-property/physical-entity gloss patterns and bounded gloss overlap. Lambda 0.45, joint gain/gap 0.05, 16 edges, 64 scores/slate, 4096 pairs, overlapping edges abstain; atomic pair proposals use existing four-revision ATL preflight. No new senses, factual authority, persistence, LLM, learning or WM bypass. Root references are not expanded into root sense slates; predicate–argument, broader MWE and typed proposition composition remain follow-on work. Benchmark reports canonical/unigram POS separately and prints conceptual/morphology evidence with --p056; --no-conceptual isolates pair scoring. No compiler here. Run umbrella-root mix compile; mix test apps/brain/test/brain/lifg/conceptual_compatibility_test.exs apps/brain/test/brain/lifg/relational_feedback_test.exs apps/brain/test/brain/lifg/neighbor_gloss_context_test.exs apps/core/test/core/lifg/relational_feedback_test.exs apps/core/test/core/syntax/joint_competition_test.exs apps/core/test/core/syntax/sentence_competition_test.exs apps/core/test/core/mwe/decisions_test.exs; mix run scripts/benchmark_lifg_senses.exs --p056 and --p056 --no-conceptual. Record SHA and exit status. No existing expectations changed.

## 2026-12-06 — GPT-6 — P-057 initial signature-filtered partial conceptual resolution (UNTESTED)

Bradley approved P-057; subsequent discussion of actual candidate removal deferred, no destructive pruning authorized here. [V] P-056 grassy field tied physical senses above study sense. [H] Reversible per-signature POS views and bounded modifier/head competition preserve original priors/records, 256 original candidates and 64 compatible candidates per slot, existing 4096-pair budget. Near-tied shared physical/material evidence supports a provisional cohort, not an arbitrary exact sense. Broad type-only evidence no longer licenses exact revision. Contrast/negation gloss overlap abstains. Separate replay-checked provisional constituent constructions enter existing same-session comprehension context via unchanged Brain.focus gate, never verified facts or complete propositions. Compact conceptual/morphology telemetry registered with Brain.Blackboard; bounded root witness audit reports delivery without changing scoring. No new persistence, learning, response or gate. MWE expansion, full proposition composition, pMTG redesign and unresolved irregular morphology delivery remain follow-on work. [U] Elixir/Mix unavailable; run umbrella-root mix compile and mix test apps/brain/test/brain/lifg/conceptual_compatibility_test.exs apps/core/test/core/lifg/relational_feedback_test.exs apps/core/test/core/syntax/joint_competition_test.exs apps/core/test/core/syntax/sentence_competition_test.exs apps/core/test/core/mwe/decisions_test.exs. Compare --p056 with --p056 --no-conceptual. No existing test expectations changed.

## 2026-12-06 — GPT-6 — P-058 experimental structural candidate pruning (UNTESTED)

Bradley approved P-058. [V] Stage1 merges active_cells, candidates_by_token and sense_candidates after MWE/closed-class backfill; pruning before this merge would allow losers to reappear. [H] Opt-in structural_pruning?: true (benchmark --prune; default false). Core replays full bounded finite clauses and independently supported roles; requires HMM corroboration, preserves conflicting full parses, live MWE spans, unknown and special records. Brain physically removes incompatible numeric dictionary IDs from merged scoring buckets and SI sense_candidates before scoring; clears changed duplicate candidates_by_token slots. Never remove all candidates or prune same-POS ambiguities. Active_cells intentionally retain dictionary grammar evidence for current-turn replay; not whole-SI erasure. No DB/cache/WM deletions. Scores become conditional on pruned competition, not calibrated confidence; Core marks affected choices with score_kind. Bounded fallback audit retains compact eliminated IDs, not original definitions. Existing fallback rerun carries constraints; sync pMTG rerun mode excluded. No automatic recovery beyond skipping unsafe/empty partitions; disabling pruning and resolving the original stimulus restores ordinary retrieval. No general semantic pruning, live default, gate change, learning or persisted facts. Benchmark records removed IDs/counts, elapsed resolve time, final SI external term bytes and noisy global BEAM memory delta; reviewed gold required to measure exact accuracy/false removal. [U] No Mix available to GPT-6; P-057 runtime validation also pending. Test umbrella-root mix compile, mix test apps/brain/test/brain/lifg/candidate_pruning_test.exs apps/core/test/core/syntax/candidate_pruning_test.exs apps/brain/test/brain/lifg/conceptual_compatibility_test.exs apps/core/test/core/lifg/relational_feedback_test.exs apps/core/test/core/syntax/joint_competition_test.exs apps/core/test/core/mwe/decisions_test.exs; compare mix run scripts/benchmark_lifg_senses.exs --p056 --no-prune and --p056 --prune. Record SHA and exit statuses. No existing test expectations changed. Rollback via flag off or revert P-058 commit.

## 2026-12-06 — GPT-6 — P-059 lexical uncertainty and competitive resolution (UNTESTED)

Bradley approved P-059. [V] User P-058 A/B benchmark: 29 cases each, 140 removed records, 4728 -> 4588 final candidate records, 23/29 unigram POS in both, bat 33 -> 25 candidates and top probability .034708 -> .040471, tied margin 0 in both; no reviewed exact gold. [H] New pure Brain.LIFG.CompetitionMetrics measures complete uncapped unrounded Stage1 softmax up to 256 candidates, absolute/relative margins, normalized entropy, ties within 1e-6, at most 16 tied IDs plus full count. No renormalization of truncated distributions; singleton gap/entropy nil, pruned singleton unresolved. Stage1 preserves original scoring, rank, margin, ACC/pMTG and learning policies; Core attaches original metrics and consumers compare to current selected ID, without labeling older metrics a revised posterior. Unresolved content choices remain weak in comprehension even with high score; function-word POS-mass policy unchanged. Metrics never establish exact meaning, facts or WM authority; no new persistence/gate, no further semantic pruning or changes to P-057 composition. Benchmark reports statuses and selection changes. [U] No compiler/runtime available to GPT-6. Run umbrella-root mix compile and mix test apps/brain/test/brain/lifg/competition_metrics_test.exs apps/brain/test/brain/lifg/competition_metrics_stage1_test.exs apps/brain/test/brain/lifg/stage1_distinct_senses_test.exs apps/core/test/core/comprehension/lexical_competition_test.exs apps/core/test/core/comprehension/summary_test.exs apps/brain/test/brain/lifg/candidate_pruning_test.exs apps/core/test/core/lifg/relational_feedback_test.exs; compare benchmark --p056 --no-prune and --p056 --prune. No existing expectations changed. Revert isolated P-059 commit for rollback.

## 2026-12-06 — GPT-6 — P-060 uncertainty-directed predicate competition (UNTESTED)

Bradley approved P-060. [V] P-059 commit 48d38843 compiled; targeted ExUnit 10 Brain + 18 Core passed in user log. Benchmark 29 targets, 17 tied both modes, two pruned singletons; flew had two eligible verb IDs but scalar morphology empty, flies root fly delivered. Exact cause of live flew failure is not yet established: old scalar gate could reject missing/ambiguous witnesses or role mismatch. [H] P-060 retains independently attested finite root alternatives, supports reordered form-of labels and punctuation, adds explicit root/role audit to feedback. New bounded pure subject/predicate evaluator initially covers complete replayed finite PP clauses with identical supported roles and canonical ATL unigram winners. Requires complete scored priors and P-059 metrics; triggers unresolved, entropy >= .95 or relative margin <= .10. Full eligible noun/verb pair competition (64 per slot, 4096 total), positive literal dictionary root or root+ing overlap (excluding subject surface), no assumed negative evidence, joint log prior + .45 support, unique margin/gain >= .05. All root-bearing verb IDs must be represented in the scored slate; an existing scalar root cue is diagnostic-only rather than boosted twice. Morphology audit includes bounded actual predicate gloss/tag excerpts. Proposals use unchanged priors, no exact verification, old bounded Core/ATL repair path with both partner IDs checked. Structural and modifier competition retain priority, no new WM path, no semantic elimination, no base-verb lookup or general agent-capability inference. SVO object, standalone intransitive and location evidence remain follow-on coverage; crane machinery and dog barked are coverage controls. Default enabled with conceptual; --no-predicate-competition ablates pair pass only, morphology audit/parsing remains. [U] No Elixir/Mix available here. Run mix compile and mix test apps/brain/test/brain/lifg/predicate_root_witness_test.exs apps/core/test/core/lifg/predicate_competition_test.exs apps/core/test/core/syntax/joint_competition_test.exs apps/core/test/core/lifg/relational_feedback_test.exs apps/brain/test/brain/lifg/competition_metrics_test.exs apps/brain/test/brain/lifg/conceptual_compatibility_test.exs. Compare mix run scripts/benchmark_lifg_senses.exs --p060 --prune --no-predicate-competition and --p060 --prune. Record SHA and exit statuses; no reviewed exact gold supplied. No existing test expectations changed. Rollback via isolated revert.

## 2026-12-06 — GPT-6 — P-062 bounded OpenCV primary visual adapter (UNTESTED)

Bradley approved P-062. Retained symbolic_generation as experimental branch; main untouched (P-061 history integrated). [V] Existing visual path used shared latest.jpg and 8x8 FFmpeg luminance; Bradley demonstrated separate OpenCV 4.6 capture. [H] Atomic capture publish, digest-bound snapshot, one-observation admission, opt-in process-isolated Python OpenCV adapter with actual dimensions/contrast/edges/RGB/HSV histogram, same-snapshot fallback and telemetry. No Evision, LLM changes, semantic labels, curiosity, WM or hippocampal writes. Periodic FFmpeg capture remains; continuous stream and spatial/object processing deferred. [U] Elixir/live validation pending; see docs/visual/P062_OPENCV.md. Existing expectations unchanged.

## 2026-12-06 — GPT-6 — P-063 shared live camera preview (UNTESTED)

Bradley approved the revised narrow P-063: live video left, unchanged chat right. [V] Bradley reported P-062 targeted suite 8 passed (seed 722393, exit 0), live OpenCV 1280x720, 4 processed / 0 failures / 0 drops. [H] Opt-in single FFmpeg multipart transport and bounded latest-frame slot reused for periodic sensory sampling; same-origin no-store WebAuth-protected image endpoint (direct loopback only when auth disabled), responsive chat pane, browser cleanup. No LLM, object recognition, WM, memory, or dependency changes. [U] Elixir/browser validation pending; docs/visual/P063_CAMERA_PREVIEW.md contains commands and rollback. Existing test expectations unchanged. Main untouched.

## 2026-12-06 — GPT-6 — P-064 camera/chat layout refinement (UNTESTED)

Bradley approved P-064, explicitly prioritizing non-overlapping panels. [V] P-063 targeted tests ran by Bradley: Brain 8 passed + Web 3 passed, seed 143227, exit 0; screenshot and runtime report confirm preview HTTP 200 and OpenCV 1280x720, 4 processed, 0 failed/dropped. [V] Legacy #messages/#chat-composer fixed positioning in app.css overrides Tailwind offset classes. [H] Replace with grid workspace (40/60 desktop, stacked narrow), nested chat messages/composer, bounded overflow; dynamic endpoint log level quiet for successful preview GETs, warnings for errors; pin bitstring sizes and group callback clauses. Added structural and logging regressions, no changed existing expectations. No stream or cognitive changes. [U] Local Elixir/browser and full regression validation pending. See docs/visual/P064_CHAT_LAYOUT.md. Main untouched.

## 2026-12-06 — GPT-6 — P-065 read-only visual sensory observability (UNTESTED)

Bradley approved P-065. [V] P-064 desktop screenshots at c9fcb466 demonstrate non-overlapping panels, camera preview, no previous compile warnings or routine camera log spam in shown interval; full suite unverified. [H] Register visual cortex, project bounded 75 ms read-only Cortex snapshots to Brain live/report and turn-time Explain; stale/unavailable/busy/disabled/waiting/future samples explicit, no images/paths or semantic claims. Store formatted snapshot in existing bounded ChatHistory, not Core/LLM/WM/hippocampus/training archive. No new cognitive or camera behavior. [U] Elixir/browser validation pending; docs/visual/P065_VISUAL_TELEMETRY.md. No existing assertions changed. Main untouched.

## 2026-12-06 — GPT-6.2 — P-066 sensory reliability and temporal baseline (UNTESTED)

Bradley approved P-066. [V] At 9c191042 Bradley ran mix assets.build and mix compile successfully; targeted visual_telemetry, brain_report_copy, neural_atlas and home_live_history tests: 41 passed, seed 605006, exit 0. Brain report confirmed Visual Cortex registry/panel, five successful observations and one failure; subsequent Cortex.status showed 11 successes, one failure, zero drops. [V] Cortex resets last_error on success; prior failure reason cannot be recovered from the supplied report. [H] Preserve last_failure separately; add success streak and 60-measurement in-memory baseline with population statistics for latest sampling method; display compact scalar summary in existing Brain/report/Explain surfaces. No cognitive or camera changes, no existing expectations altered. [U] P-066 compilation/tests and live verification pending; P-065 historical Explain and full suite still unverified. Main untouched. See docs/visual/P066_SENSORY_BASELINE.md.

## 2026-12-06 — GPT-6.2 — P-068 guided sensory experiment framework (UNTESTED)

Bradley approved P-068. [V] At 262c535a3365d354e50546581277b50f51d331da Bradley ran mix compile successfully; targeted baseline_test, visual_cortex_test, frame_integrity_test, visual_telemetry_test: Brain 9 + Web 6 passed, seed 233613, exit 0. Live 69 successful, zero failures/drops, 60 retained, 590102 ms span. V-002 IEx polling observed 89 to 94 successful analyses at 10-second cadence, zero failures; actual browser visibility not instrumented. [H] P-068 adds fixed protocol, supervised independent runner, read-only numerical collector, phase timestamps, preparation/pause exclusion, bounded results, per-method summaries, guided Brain panel and best-effort browser cues/export/reconnect sync. No cognitive or camera behavior changes. [U] P-068 local compile/assets/tests/browser validation pending; P-067 not implemented; full suite outstanding. See docs/visual/P068_SENSORY_EXPERIMENT.md. Main untouched.

P-068 pre-validation follow-up: [V] Existing direct BrainLive render fixture has no experiment assigns; added safe idle defaults without changing expectations. Included RGB and 12 hue-bin fractions for colour phases and malformed selector handling. [U] Compile/tests still pending.

## 2026-12-07 — CLAUDE — P-069 typed impasse semantics + P-070 goal substates (VERIFIED IN ISOLATION; UMBRELLA PENDING)

**Authorization.** Bradley supplied the SoarSuite 9.6.5 distribution and stated in chat: "if there is anything we are missing please recreate the missing content in elixir and you have authority to make the appropriate changes in your propositions." Treating that as approval for the two proposals Claude put forward (P-069, P-070). **Note for GPT-6:** this file's header still reads "Current authorization: Research and documentation ONLY" from the 2026-11-19 reset; that line has been stale since P-057 and is stale again here. Only Bradley can revise it.

**[V] Source studied.** SoarSuite 9.6.5 multiplatform distribution contains no C++ kernel — only SML client headers (`include/sml_*.h`), `include/soar_TraceNames.h`, the `Agents/**` corpus and tutorial PDFs. Impasse semantics were therefore re-derived from the default productions, not ported from kernel source. Counted in `Agents/**`: `^impasse no-change` 109, `tie` 36, `constraint-failure` 10, `conflict` 4; `^attribute operator` 115 / `state` 39; `^choices multiple` 14 / `none` 15. All seven preference symbols appear (`>` 733, `<` 685, `+` 472, `=` 287, `-` 63, `!` 11, `~` 5). `Agents/default/simple.soar` shows the architecture's substate augmentations (`^superstate`, `^impasse`, `^attribute`, `^choices`, `^item`, `^quiescence t`) and the two give-up productions keyed on quiescence.

**[V] Already present in Symbrella, not re-implemented.** `Brain.ActionSelector.select/2` is already propose/score/select; `Brain.OFC` already estimates proposal value; `Brain.Cerebellum` already holds per-`(scope, context_key)` learned weights in ETS with DB flush and an online pairwise hinge update; `Brain.Hippocampus.*` already splits episodic recall from semantic association; `Brain.LIFG.CompetitionMetrics` (P-059) already measures margin/entropy/tie sets.

**[H] Two proposals rejected, with reasons.** (1) Putting RL preference weights in `Brain.BasalGanglia` would add learned state to a documented stateless pure admission gate and break the canonical-gate invariant, while duplicating Cerebellum. (2) Running the C++ Soar kernel over an Elixir Port would create a second WM source of truth outside the BEAM, serialize WMEs twice per 50 ms `CycleClock` tick, require cross-compiling in Termux, and buy Rete's thousands-of-productions scaling for slates of a handful of senses. Rationale in full: `docs/soar-impasse-substates-v1.md`.

**[H] P-069 (new files only, telemetry-only).** `apps/brain/lib/brain/preferences.ex` — pure re-derivation of `run_preference_semantics` over acceptable/reject/require/prohibit/best/worst/indifferent/better/worse/indifferent_pair/numeric_indifferent, returning `{:ok, winner, trace}` or `{:impasse, impasse, trace}` with the four Soar impasse types. `:conflict` and `:constraint_failure` are unreachable from a numeric slate and are the point of the module. `from_scores/2` bridges existing numeric slates and reproduces highest-score behavior exactly, so no call site is forced to migrate. `apps/brain/lib/brain/impasse.ex` — typed struct carrying `type`/`attribute`/`choices`/`items`/`item_count`/`quiescence`, forcing Soar-legal type-choices pairs; `from_competition_metrics/2` reuses P-060's existing triggers (entropy >= 0.95, relative margin <= 0.10) rather than introducing a divergent threshold; `resolver/1` is advisory documentation-as-code for P-071 and nothing dispatches on it; `emit/1` fires `[:brain, :impasse, :detected]` with `v: 1`. No WM write, no candidate elimination, no learning, no gate change, no new dependency, no config change, no existing call site touched. Deleting both files restores the previous tree.

**[H] P-070 (`apps/brain/lib/brain/goal_stack.ex`).** The prior module was a flat priority-ordered set with no parent link, so impasse subgoaling was not implementable against its schema. Added `:parent_id` (Soar `^superstate`), `:depth`, `:impasse_type`, bounded `:results` (last 8), plus `push_substate/2`, `push_impasse/3`, `resolve/3`, `children/1`, `stack/0`, `current/0`. `active_goals/1` ordering is unchanged, so `Brain.Introspection` and `Brain.SelfContinuity` see what they saw before. `:max_depth` (default 8) bounds runaway subgoaling with `{:error, :max_depth_exceeded}` and `decision: :depth_exceeded` telemetry. Completing a goal cascades to its substates so no orphan points at a dead parent. `stack/0` is cycle-safe because `restore_active/1` ingests persisted snapshot data that could carry a `parent_id` loop. `impasse_type` round-trips from JSON via a closed set of string clauses, never `String.to_atom/1`. Tuple `:results` return from a snapshot as lists via existing `json_safe/1`; they are provenance, not load-bearing state.

**[V] Tests Claude actually ran — isolated harness, NOT the umbrella.** Claude installed Elixir 1.14.0 / Erlang-OTP 25 in its own sandbox; the umbrella cannot be compiled there (no deps fetched, no Postgres), so three modules plus `Brain.LIFG.CompetitionMetrics` were compiled standalone against a minimal `:telemetry` stub (and, for the pre-existing test only, a minimal `Brain.SelfModel` struct stub, because the real one pulls `Brain.CuriosityLearning` at compile time). All five modules compiled with zero warnings. New suites `apps/brain/test/brain/preferences_test.exs`, `impasse_test.exs`, `goal_stack_substate_test.exs`: **82 tests, 0 failures, exit 0**. Pre-existing `apps/brain/test/brain/goal_stack_test.exs` against the rewritten module: **2 tests, 0 failures, exit 0** — no expectation in it was modified. Branch `symbolic_generation`, parent SHA `4b71e4b`. Coverage includes each of the four impasse types, require/prohibit precedence, two- and three-way dominance cycles, partial cycles that still yield a winner, flat/binary/numeric indifference, malformed slates, threshold configurability, substate depth accumulation and the depth bound, result return to parent, cascade completion, sibling isolation, snapshot restore from string keys, and a `parent_id` cycle.

**[U] Not verified by Claude and still outstanding.** Umbrella `mix compile` and umbrella `mix test` have NOT been run — in particular, interaction with the real `Brain.SelfModel`, `Brain.SelfContinuity` snapshot round-trip against a live DB, `Brain.Introspection`, the supervised `Brain.GoalStack` under `Symbrella.Application`, and the project's own Elixir/OTP version. The isolated harness result is evidence for these three files in isolation and is **not** umbrella verification. Impasse-type distribution on real traffic is unmeasured, so the falsifiable claim behind P-071 (typed routing beats undifferentiated fallback) is untested. Nothing is wired to act on an impasse yet.

**[U] For Bradley to run from the umbrella root.** `mix compile`, then `mix test apps/brain/test/brain/preferences_test.exs apps/brain/test/brain/impasse_test.exs apps/brain/test/brain/goal_stack_substate_test.exs apps/brain/test/brain/goal_stack_test.exs --trace`, then `mix test apps/brain/test` for the Brain suite. Rollback: `apps/brain/lib/brain/preferences.ex` and `apps/brain/lib/brain/impasse.ex` are new files and can be deleted outright; `goal_stack.ex` reverts with this commit.

**[H] Next, if the above is green.** P-071 routes *existing* resolvers by impasse type — `:tie` to `Brain.LIFG.Reanalysis`/predicate competition, `:conflict` to `Core.Response.EvidenceRevision`, `:constraint_failure` to boundary/safety surfacing, `:no_change`/operator to `Core.Curiosity.EvidenceAcquisition`, `:no_change`/state to `Core.Curiosity.ClarificationLoop` — adding no new machinery. Chunking stays unbuilt and should land shadow-only with its own table, never inside Cerebellum's numeric weight store.

## 2026-12-07 — CLAUDE — P-072 repair Brain.Phase float/atom gate mismatch (VERIFIED IN ISOLATION; UMBRELLA PENDING)

**Authorization.** Bradley asked in chat for the `Brain.Phase` mismatch to be fixed ("yes please") after Claude reported it while tracing what consumes the 20 Hz `Brain.CycleClock`. P-071 remains reserved for impasse resolver routing and is untouched.

**[V] The defect.** `Brain.Phase.current/0` returned `Brain.CycleClock.phase/0`, which is `rem(seq, hz) / hz` — a float in `[0.0, 1.0)`. `allow?/1` compared that float against atoms (`:external`, `:internal`, `:integrate`). A float never equals an atom, so **every gate the module offered returned `false` unconditionally**. `grep` across `apps/` found **zero callers** of `Brain.Phase`, so nothing was broken at runtime; the module was dead. Its own docstring example (`if Brain.Phase.allow?(:external), do: do_disambiguation(), else: {:defer, :phase}`) would have silently disabled disambiguation permanently had anyone wired it up. `CycleClock.phase/0` most likely once returned an atom and became a fraction, orphaning this facade. Separately, `current/0` was documented as "starts the clock if needed"; it does not — `CycleClock.snapshot/0` returns a default snapshot when the clock is down, and the root supervisor owns starting it. Both the behavior and the docstring are corrected.

**[V] What consumes the 20 Hz clock today** (traced while diagnosing, recorded because it was not written down anywhere). Only two subscribers to `[:brain, :cycle, :tick]`: `Brain.ACC` (decays conflict toward 0.5 on a half-life, re-emits `[:brain, :acc, :conflict]` with `cause: :tick`) and `Brain.MoodCore` (decays mood levels, re-emits). Both discard the tick payload — ACC recomputes `dt` from its own `last_ts`, MoodCore's handler is `handle_info({:tick, _dt_ms}, state)` — so the clock functions as a decay wake-up, not a timebase. `seq`, `hz`, `dt_ms` and `phase` are computed every 50 ms; the only readers are `Brain.CycleMetrics` (`hz` only, to scale a tempo estimate), `SymbrellaWeb` `cycle_hud` and `brain_runtime` (display), and this module.

**[H] The repair (`apps/brain/lib/brain/phase.ex`, single file).** Named phases and the clock fraction are now distinct: `fraction/0` returns the raw `[0.0, 1.0)` position, `current/0` returns `:external | :integrate | :internal`. Derivation is configurable under `config :brain, Brain.Phase, source: ..., bands: ...`. `CycleClock.phase/0` is **unchanged**, so the HUD, `BrainRuntime` and `CycleMetrics` are unaffected. Added `source/0`, `bands/0`, `phase_for/1` and `summary/0`; `allow?/1` keeps its documented role semantics (`:external` allows `[:external]`; `:internal` allows `[:internal, :integrate]`; any other atom requires an exact match; a non-atom is allowed). Malformed config degrades to defaults rather than raising — unknown phase names, non-numeric bounds and bounds outside `[0.0, 1.0)` are dropped, and an unusable band list falls back to the defaults. No process, no state, no telemetry, no new dependency, no other file touched.

**[H] Design call Bradley should confirm or overrule.** Default `source: :always_external`, which makes `allow?(:external)` always true and `allow?(:internal)` always false. Rationale: the module's only documented consumer is disambiguation, and gating that on a wall clock would add up to a full cycle of latency to a user turn for no benefit, because Symbrella's phase is not coupled to a sensorimotor loop. `source: :clock` enables band splitting and is opt-in for replay/consolidation scheduling. **The default band boundaries `[external: 0.0, integrate: 0.5, internal: 0.7]` are a placeholder, not a claim about cognitive timing**, and should be set deliberately before anything relies on them. Note this flips the module's effective answer from always-false to always-true; with zero callers there is no behavior change today, but it is a change in contract.

**[V] Tests Claude actually ran — isolated harness, NOT the umbrella.** Elixir 1.14.0 / Erlang-OTP 25 in Claude's sandbox; `Brain.CycleClock` and `Brain.Phase` compiled standalone against a minimal `:telemetry` stub, zero warnings from `phase.ex`. New suite `apps/brain/test/brain/phase_test.exs`: **29 tests, 0 failures**. Combined with the P-069/P-070 suites and the pre-existing `goal_stack_test.exs`: **113 tests, 0 failures, exit 0**. Parent SHA `3061747`, branch `symbolic_generation`. Coverage includes the regression itself (`current/0` never returns a float; `allow?(:external)` no longer false), default-source behavior, inclusive lower bounds, band sorting, dropped unknown/out-of-range/non-numeric bands, map-form bands, duplicate phases, fallback to defaults on malformed config, the `allow?/1` contract, and `summary/0`.

**[U] Outstanding.** Umbrella `mix compile` and `mix test` not run. `Brain.Phase` still has zero callers, so the repair is verified in isolation and unexercised in the live runtime; the `:clock` source has never run against a live `CycleClock`. Whether phase-aware gating is wanted at all — and if so whether band-splitting a wall clock is the right mechanism rather than a mode set explicitly by the runtime — is a design question for Bradley and GPT-6, not settled here.

**[U] For Bradley to run from the umbrella root.** `mix compile`, then `mix test apps/brain/test/brain/phase_test.exs --trace`, then `mix test apps/brain/test`. Rollback: `phase_test.exs` is a new file and can be deleted; `phase.ex` reverts with this commit, which restores the always-false behavior.
