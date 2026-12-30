---
name: beckn-change
description: Change messages between rider-app and driver-app. Mandatory for edits under Beckn/ or lib/beckn-spec.
---

# Beckn change

Read `docs/backend/05-beckn-protocol-flow.md` first.

1. Define every new tag in `Backend/lib/beckn-spec/src/BecknV2/OnDemand/Tags.hs` before using it.
2. Change both sides: the sender's ACL and the receiver's ACL.
3. The two apps deploy separately. The receiver must accept the message with and without the new field.
4. Do not remove or rename a field or tag the other side still reads.
5. External BPPs and other network participants may send data you do not control: never assume a field is present.
6. Report the deploy order.
