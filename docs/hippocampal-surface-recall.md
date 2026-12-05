# P-043 — Surface recall and experiential evidence (shadow)

Risk: bounded runtime behavior change (window deduplication); no schema migration.
The original Veltrion episode has six lexical norms but retains its original sentence.
The location query has three lexical norms and an unresolved Veltrion token.
This proposal adds a separate surface-only lookup of prior ordinary same-session
episodes with exact observed terms missing from their lexical index. It derives the
index from retained sentences in the existing window (up to 300 entries, 128 terms
per bounded sentence); no rewriting, deletion, new DB index, or lexical sense
creation. Legacy recall and its ranking/attachment are unchanged. The shadow
ranks matching episodes by overlap count then recency and reports up to three.
These are candidates, not recalled facts or live cognitive inputs.

New ordinary runtime episodes carry reported sentence-meaning status. Older
episodes and database-warmed entries without this status are unknown. The
existing DB metadata compaction does not persist this new status in this
increment. Warmed episodes can be searched only if original sentence and session
are available. No guarantee is made for previously collapsed or expired entries.

Prevent consecutive session-bound episodes with different original sentences,
sessions, or comprehension outcomes from collapsing merely because their
lexical norms match. This can consume more window slots; ordinary capacity stays
unchanged. No change to explicit memory-write permissions or WM admission.

Observe the actual pre-LIFG stage in Brain > Neural Atlas > Turn trace. Compare
legacy attached count to same-session surface-only matches, shadow candidate
count, reported prior outcomes, and explicit non-admission. Neither count proves
which specific legacy episodes were used. No raw terms, session IDs or episode
payloads enter the global trace. Existing scoped private turn archive remains
unchanged.

Validation: unit and API tests for Veltrion, unrelated session, exact match,
duplicate protection, receipt sanitization and UI. In a fresh isolated chat
repeat "I have a Veltrion in my pocket.", then "Where is the Veltrion?".
Observe a surface hit with at least one candidate if the original interpretation
still lacks a lexical winner and both episodes remain in the window. The response
need not improve: actual LIFG/ATL modulation, semantic reconstruction, and
MetaMonitor-triggered recovery remain later work. A shadow hit is not evidence
of semantic comprehension. Test unrelated and changed-location reports before
allowing any influence. Rollback: revert this commit; no schema migration.
