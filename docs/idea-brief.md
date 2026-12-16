---
status: Draft
owner: "Max Reznik"
updated_at: "2026-12-16"
depth: "medium"
---

# Idea brief — split-stream-listener

## 1. Raw idea

~~~~text
$sdd-interview Split Stream_Listener from Listener. Давай зробимо базовий Stream_Listener з операціями Can_Read, Can_Write, xxx_Closed, Closed та Error параметром з типом Boolean. Connected, Rejected та Last_Error винесемо в окремий інтерфейс, може Connection_Listener, що була можливість перевикористовувати Stream_Listener для HTTP, TLS, тощо. Наприклад:   Last_Error має надавати деталі транспортної помилки. Тут ще потрібно визначити, хто зберігає її стан — потік, обробник чи менеджер.

  ## 3. Safe_HTTP.HTTP_Listener

  type HTTP_Listener is limited interface
    and Managers.Stream_Listener;

  procedure Headers_Received
    (Self    : in out HTTP_Listener;
     Headers : Safe_HTTP.Headers;
     Context : in out Application_Context)
  is abstract;

  HTTP додає власні події й діагностику, успадковуючи загальну модель роботи з потоком.

  ## Ієрархія інтерфейсів

                  Stream_Listener
                  ├── Can_Read
                  ├── Can_Write
                  ├── Input_Closed
                  ├── Output_Closed
                  └── Closed
                         │
            ┌────────────┴────────────┐
            │                         │
   Connection_Listener          HTTP_Listener
   ├── Connected                ├── Headers_Received
   ├── Rejected                 └── HTTP-specific events
   └── Transport diagnostics

  Це добре узгоджується з майбутнім TLS. Його транспортна обгортка може реалізовувати Connection_Listener, а HTTP використовуватиме спільний
  Stream_Listener.
~~~~

## 2. Problem

The current Listener requires all seven callbacks, including connection establishment and rejection (source-verified, §6). The owner wants a protocol listener to reuse stream events without implementing transport callbacks or interpreting transport error types (owner-reported, §1).

## 3. Users

The owner names HTTP and TLS implementers (§1). Client and server authors also depend on the existing listener type (source-verified, §6).

## 4. Why now

Future protocol reuse motivates the change (owner-reported, §1). No deadline was given.

## 5. Out of scope

Proposed exclusion (assumption) — implementing HTTP or TLS. Both serve as examples of reuse.

## 6. Risks

Independent critique identified three possible regressions. The following contracts are source-verified at 3117e5e under source/. No failures were observed.

- network-connections.ads:216–226,319–324 and network-connections.adb:535–556 distinguish the two end causes. A shared error could misattribute a failure when the other direction closes normally.
- network-generic_managers.ads:45–51,83–88 and network-generic_managers.adb:220–242 show that Rejected and Closed receive no stream and precede release. Stream-only diagnostics could be inaccessible there.
- network-generic_managers.ads:28–43,140–154,168–180 ties both Connect and Create_Listener to Listener_Access. A stream-only factory result would lack the promised Connected callback.

## 7. Recommendation

Owner-accepted direction (§1 and answers 5–6) — Stream_Listener covers Can_Read, Can_Write, Input_Closed, Output_Closed and Closed. A protocol listener can implement these five callbacks without handling transport establishment or rejection. Keeping Listener unchanged would still require those overrides.

Owner decision (answer 2) — only Input_Closed and Output_Closed take Error of type Boolean. Closed keeps its current signature. Rejected retains the full transport error.

Owner decision (answer 3) — Last_Error must expose the cause of the current failed direction only during its callback. Applications needing it later copy the details before returning.

Owner decision (answer 5) — each concrete transport stream owns its error state and exposes Last_Error with its own error type. Connection_Listener adds only Connected and Rejected. The common stream interface stays independent of transport diagnostics.

Owner decision (answer 6) — replace Listener and Listener_Access with Connection_Listener and Connection_Listener_Access for clients and server factories. Migrate examples and tests. The owner accepts source incompatibility and declines a compatibility adapter.

Next action — specify the split. Verify that an accepted connection still receives Connected first and that a failed direction followed by a clean close reports the correct cause and flags.

Outcome: ready-for-specify

## 8. Open questions

- Nonblocking for specification (unknown) — callbacks receive Stream'Class and Network.Connections is private (source-verified, source/network-generic_managers.ads:67–81 and source/network-connections.ads:18–50). Design must establish a public, type-safe way to read the current cause even when the socket has already been released (source/network-connections.adb:455–477,535–556). Check with a client callback for each direction. Owner unassigned.
