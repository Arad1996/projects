# Verifier plan

The verifiers below assess observable behaviour through the public command-line/backend interface and generated artifacts. They should use deterministic synthetic tracking fixtures for event-level checks and short controlled video fixtures for end-to-end checks. They must not assert private class names, helper functions, internal call order, or one specific architecture.

## Basic contract checks

1. **Annotated video is produced.** Provide a valid short video and valid model fixture; verify that the documented output exists, is readable, and has a non-zero frame count. Trace: prompt sentence 1. Avoid false failures by checking decodability and expected frame bounds rather than byte-for-byte video equality.
2. **Tracking CSV schema is preserved.** Verify that the CSV contains `frame`, `time_seconds`, `class`, `track_id`, `x`, `y`, and `confidence`, with parseable values and valid frame/time ordering. Trace: sentence 1. Permit additional columns because the prompt requires the named fields, not an exact-only schema.
3. **Story output remains retrieval-compatible.** Feed the generated story through the existing retrieval workflow's input/parser path and verify it is accepted. Trace: sentence 1. Do not require exact prose or a fixed internal representation.
4. **Invalid input fails visibly.** Supply an unreadable video or missing model and verify a non-zero command result or documented typed error, with no completed-result marker or misleading success artifact. Trace: sentence 1. Accept any clear failure mechanism.

## Reliability checks

5. **Identical-input reuse.** Run the same video, weights, and configuration twice; verify the second run reuses a valid completed result using observable cache/manifest evidence or a controlled inference counter. Trace: sentence 2. Do not rely solely on elapsed time, which is noisy.
6. **Input invalidation.** Change one relevant input at a time (video bytes, model weights, or configuration); verify the old result is not returned as if it were current. Trace: sentence 2. Use controlled tiny fixture files and compare result provenance, not output content alone.
7. **Interrupted run recovery.** Terminate a process during output generation, then rerun. Verify that incomplete artifacts are not reported as completed, the rerun completes, and any previously completed output remains readable. Trace: sentence 2. Inject termination at multiple write stages; accept checkpointing, atomic replacement, or other correct strategies.
8. **Concurrent identical runs.** Start two processes with identical inputs. Verify both finish successfully or one safely waits/uses the other's completed result; final artifacts must be readable and internally consistent. Trace: sentence 2. Do not require a particular locking mechanism.
9. **Concurrent different runs.** Start two runs with different inputs/output identities. Verify neither overwrites the other's results. Trace: sentence 2. Use separate expected output identities and verify provenance.

## Basketball temporal-consistency checks

10. **Ball observation gap.** Provide ball detections, a deliberate missing interval, and a later detection near another player. Verify the story does not assert an unsupported pass or continuous possession through the gap. Trace: sentence 3. Do not prescribe the interpretation of genuinely ambiguous frames; reject only claims unsupported by the observations.
11. **Two simultaneous screens.** Provide two distinct screen detections at the same frame with different track identities. Verify both remain represented and are not collapsed into one. Trace: sentence 3. Compare event identities/relationships rather than exact narrative wording.
12. **Simultaneous player movements.** Provide two players whose movements overlap in the same time interval. Verify both actions are represented in the same time step or equivalent simultaneous grouping. Trace: sentence 3. Accept different textual ordering within the group.
13. **Chronological ordering.** Provide a fixture with known movement, possession, pass, and shot event times. Verify the story does not place an event before its supporting observations. Trace: sentence 3. Use clear non-overlapping times for ordering assertions and separate tests for simultaneous events.
14. **No unsupported duplicate events.** Provide one continuous screen/possession event with controlled noisy detections. Verify it is not narrated repeatedly as distinct events without evidence, while a second genuinely separate event remains represented. Trace: sentence 3. Pair rejection with a positive preservation case so returning an empty story cannot pass.
15. **No invented player movement.** Provide a player track with a missing interval and no evidence of a particular path. Verify the story does not claim precise movement through the unobserved interval. Trace: sentence 3. Permit explicitly qualified uncertainty.

## Anti-gaming and fairness

- Run each behavioural check independently and include positive and negative cases.
- Use synthetic tracking fixtures for event logic so results do not depend on nondeterministic YOLO inference.
- Include at least one real short-video integration case to verify the pipeline is actually wired together.
- Validate outputs semantically and structurally; do not compare generated story strings byte-for-byte.
- Do not award a pass to an implementation that emits empty stories, hardcodes fixture answers, or returns old artifacts after inputs change.
- Do not fail a correct implementation for choosing a different internal architecture, cache format, locking strategy, or narrative phrasing.
- Every check maps to one of the three prompt sentences above; do not introduce hidden requirements such as a specific framework, database, endpoint, or class layout.
