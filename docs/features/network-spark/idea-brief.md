---
status: Draft
owner: "Max Reznik"
updated_at: "2026-12-11"
depth: "medium"
---

# Idea brief — spark-network

## 1. Raw idea

> 1) Я хочу спробувати SPARK (підмножина мови Ада з доказами). Інші бібліотеки не мають підтримки SPARK 2) GNAT.Sockets може кинути виключення на кожному виклику функції, тож код буде або не надійний, або мати безліч begin/exception блоків. 3) я хочу спробувати побудувати це навколо потоків Stream та Listener які викликаются коли є якись події. Зроби worktree з гілкою topic/update, там у мене є якийсь прототип. Я чув, що у SPARK можна використовувати інтерфейси,поліморфізм якщо додати `Global => null` на методах. Щоб дати кристовачу можливість доступу до глобальних даних, як то файлова система, годинник, тощо, я хочу спробувати додати формальний параметер-тип Context, який буде передаватися як параметер між усіма визовами.

## 2. Problem

- Ada code that uses `GNAT.Sockets` must expect an exception from almost every call, so it is
  either unreliable or cluttered with many `begin ... exception` blocks (owner-reported).
- No existing Ada network library supports SPARK, so network code cannot be formally verified
  (owner-reported; not independently surveyed, see §6).
- Desired outcome: an asynchronous, event-driven network library written in SPARK, where errors are
  values rather than exceptions and both the library and its users' code can be proved
  (owner-reported intent; Silver was chosen as the proof level, see §7).
- Proposed solution shape (owner's, not yet validated): `Stream` and `Listener` interfaces whose
  callbacks fire on events; polymorphism kept SPARK-compatible by `Global => null` on primitives;
  access to global resources (file system, clock, ...) through a generic formal `Context` type that
  is passed as a parameter through every call.

## 3. Users

- Now: the owner, as an experiment in building a SPARK-proved asynchronous network library
  and learning SPARK along the way (owner-reported, 2026-12-11). The API may change freely.
- Later (planned, not in v1): the owner's own projects, then other Ada/SPARK developers through a
  public Alire crate (owner-reported). No concrete downstream project was named.
- Library users write `Listener` implementations; for them the value is that their callback code
  can also be proved and needs no exception handlers (owner intent).

## 4. Why now

No external trigger or deadline. The owner wants to try SPARK now; a non-SPARK prototype
(`topic/update`, TCP IPv4 connect over epoll) already exists and has taught some lessons
(owner-reported).

## 5. Out of scope

Excluded from the first version (owner decision, 2026-12-11; may come later):

- TCP listen/accept (server side).
- IPv6.
- Platforms other than Linux and poll mechanisms other than epoll.
- Gold-level (functional) proofs; v1 targets Silver.
- API stability guarantees and publishing to Alire; v1 is an experiment.

Owner-required constraints (confirmed 2026-12-11):

- The whole library is in SPARK, including the internal manager/poll core, not only the public API.
- Containers come from `sparklib` (formal containers), added with `alr with sparklib`.
- New work happens in this checkout (`~/network`, branch `topic/spark`); the `topic/update`
  prototype is read-only reference material.
- Repository rules from `AGENTS.md` apply (Ada 2022, no `null;` exception handlers, no extra
  subtype conversions, no Indefinite containers).

## 6. Risks

Weakest consequential assumption: that an event-driven Listener/Stream design can fit SPARK
ownership rules without turning user code awkward. If the Manager has to own every listener and
stream, user code can no longer keep its own pointers to them (the prototype's test listener
stores a `Stream_Access`, for example). Everything else depends on this. It is easy to reverse: v1
is an experiment with no external users.

Other risks:

- The C boundary (socket, connect, epoll, errno) has to be modelled in SPARK with contracts that
  are trusted, not proved. The Silver claim is only as good as those contracts.
- `sparklib` formal containers may not accept elements that are owning access values, which
  affects how the Manager can store listeners and streams (unknown).
- Silver proof of dispatching calls needs class-wide pre/postconditions (`Pre'Class` and
  `Post'Class`) that every implementation satisfies. The cost of this is unknown.

Evidence ledger:

| Claim / question | Class | Source / origin | Finding / limit |
|---|---|---|---|
| GNAT.Sockets raises exceptions on most calls | owner-reported | interview, Q1 | Not re-checked against the GNAT.Sockets spec |
| No other Ada network library supports SPARK | owner-reported | interview, Q1 | No survey done |
| Interfaces, generic formal `Context`, and `Global => null` on abstract primitives are legal SPARK | source-verified | gnatprove FSF 16.2 `--mode=check_all` on a scratch sketch, 2026-12-11 | Legality check only, no proof run on the sketch |
| `'Unchecked_Access` is not allowed in SPARK | source-verified | same run: "attribute Unchecked_Access is not allowed in SPARK" | Prototype uses it throughout `topic/update` (`tests/src/tests-connect.adb`, `source/network-managers-tcp_v4_out.ads`) |
| Storing a listener access in the Manager moves ownership away from the caller | source-verified | same run: E0010 "return from Set with moved value for L" | A `Set` that takes `in out` and nulls the caller's pointer would be legal; not tried |
| Arrays/records of owning access-to-class-wide values and generic private formals instantiated with them are legal | source-verified | same tool, scratch `reg.ads`, 2026-12-11 | Not checked for `sparklib` containers specifically |
| Prototype relies on non-SPARK units (Ada.Containers.Vectors, Ada.Finalization, `Interfaces.C` calls) | source-verified | `topic/update` @ ee96897, `source/network-managers.ads`, `source/network-polls.ads` | — |
| `topic/update` diverges from this checkout's layout (`gnat/`, `tests/` vs root gpr, `testsuite/`; MIT vs Apache-2.0 WITH LLVM-exception) | source-verified | `topic/update` @ ee96897 vs HEAD 8a28438 | Code ported from the prototype needs relicensing and relayout |

Critique was done inline by the interviewer, not by an independent reviewer. The idea is an
experiment that is easy to reverse and has no public contract yet.

## 7. Recommendation

Direction (owner-accepted, 2026-12-11): build `network` again as a library written entirely in
SPARK, with a Silver-level proof (absence of runtime errors and exceptions). Errors are returned as
values. It is event-driven through `Stream`/`Listener` interfaces whose primitives have
`Global => null`. Global resources are reached through a generic formal `Context` passed to every
call. Containers come from `sparklib`. v1 covers only outgoing TCP IPv4 connections on
Linux/epoll.

Intended result: `gnatprove` reports Silver for the whole library, and a testsuite scenario like
the prototype's `Tests.Connect.First` (connect, write, read until EOF, close) passes against a real
loopback socket.

Major tradeoff: SPARK ownership rules probably force the Manager to own listeners and streams.
That is less convenient than the prototype's free use of aliased pointers, and it is the price of
proving the whole library.

Rejected alternatives:

- SPARK only for the public API, with the core under `SPARK_Mode => Off`. This is simpler, but
  the owner chose the full-SPARK experiment (Q2).
- Gold-level proofs: too costly for a first experiment (owner chose Silver, Q3).
- A no-change option (keep the prototype on top of `Interfaces.C` without SPARK) does not meet the
  experiment's purpose.

Owner-accepted next action: write the specification. The first increment should be a thin
end-to-end slice (connect → write → read → close) proved at Silver, so the ownership risk in §6
shows up early. Design can reuse ideas from the `topic/update` prototype, but not its
non-SPARK mechanisms.

Outcome: ready-for-specify

## 8. Open questions

| Question | Consequence | Blocking? | Verification action | Owner |
|---|---|---|---|---|
| How do user code and the Manager share listeners/streams under SPARK ownership (move into Manager, borrow during callbacks, handles/ids, ...)? | Shapes the whole public API | Nonblocking for specify; must be settled in design | Design-stage sketch checked with `gnatprove --mode=check_all` | Max Reznik |
| Do `sparklib` formal containers accept owning access-to-class-wide elements? | Decides how the Manager stores listeners/streams | Nonblocking for specify | Instantiate the chosen `sparklib` container with an owning access type under gnatprove | unassigned |
| How are socket/epoll/errno C calls modelled (trusted contracts, `SPARK_Mode => Off` bodies)? | Defines what the Silver claim covers | Nonblocking for specify | Decide in design; list trusted units explicitly | Max Reznik |
| Is the `Context` formal practical for real resources (clock, file system) while keeping `Global => null`? | If not, the polymorphism approach needs rethinking | Nonblocking | Include a clock/timeout use in the first slice | Max Reznik |
| Does the prototype's API style (`Wide_Wide_String` addresses and error strings) carry over? | API shape and proof effort | Nonblocking | Settle in specify/design | Max Reznik |
