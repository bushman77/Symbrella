# Stimulus understanding before articulation

Proposal P-042: read-only experimental instrumentation for the symbolic_generation branch.

The Brain interface is the primary research instrument. The chat interface supplies stimuli. This increment adds a versioned stimulus receipt to the existing comprehension-summary trace; it does not change response generation, semantic winners, memory admission, or curiosity eligibility.

The receipt distinguishes lexical coverage, sentence interpretation, explicit unresolved semantic slots, topic anchors, reference arbitration, and proposition provenance. A missing field is not observed, not zero. A structural interpretation is not certified comprehension. Speaker reports remain unverified. Global telemetry contains only bounded counts and allowlisted statuses, never conversation text.

## Experimental matrix

Use an isolated chat session; record the selected trace ID and inspect the Semantic Report for exact session-scoped fields. Do not rerun the production pipeline to reconstruct a past receipt.

- Novel concept: I have a Veltrion in my pocket. Check whether the concept is unresolved, and whether any proposed relationship is supported; never infer size or function as fact.
- Speaker report: The key is in the blue box. Check proposition provenance and relation in the semantic carrier.
- Follow-up: Where is it? Check reference arbitration; a missing receipt is not proof a referent is absent.
- Natural plural follow-up: Tell me about honeybees. Then: How do they find flowers? Compare topic anchors, reference evidence, lexical choices and sentence interpretation.
- Correction: The key is in the red box. Inspect contradiction and provenance; no automatic truth update is introduced by this patch.

Do not count a fluent answer, zero lexical gaps, or a successful trace span as comprehension. Preserve unsupported interpretations as provisional or unresolved.

## Validation

Run mix test for core comprehension diagnosis, cognitive trace, web trace store and cognitive trace panel, then the complete suite. Inspect a live trace in /brain. Future patches should address actual semantic composition and reference binding using failing fixtures from this experiment, without introducing sentence-specific shortcuts.

Rollback: revert this single commit if adopted. No schema migrations or runtime state changes.
