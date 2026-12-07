# Completeness Classes

Classes of decision that interviews most often leave unasked. Walk each against the running record. For a class that applies and has no answer, ask a concrete question about it. For one that does not apply, move on without asking.

The names lean toward systems and software; translate them for other topics. For a trip, "failure paths" is a cancelled flight, "the whole life" is booking through rebooking to refund.

## Core classes

- **Failure paths.** What goes wrong at each step: nobody acts, an input is missing, a dependency is down, a precondition fails. Who finds out, and what happens next?
- **The whole life.** Every event beyond creation and the normal course: change or correction midway, pause, cancellation, renewal, reversal, transfer, expiry, wind-down. For each, what becomes of whatever remains? This class is skipped most often; name each event and ask whether it applies.
- **Edge inputs.** Zero, negative, empty, missing, duplicate, out of range: rejected, ignored, or processed, and whether a record is kept.
- **Scope boundary.** What this work owns versus what something upstream, external, or later supplies. An exclusion is a decision to confirm, not a silent omission.
- **Output shape.** Everything the result must contain, field by field, and any figure reported on a different basis from how it is computed.

## When relevant

- **Ordering and concurrency.** The order things are applied in, what happens when two arrive at once, and the tie-break.
- **Timing.** When something takes effect versus when it is recorded, deadlines, and cut-offs.
- **Limits.** Minimums, maximums, caps, and the tolerance below which something is ignored.
- **Method.** Where several accepted methods exist (rounding, a calculation convention, a matching rule), which one. Never assume the common default.
