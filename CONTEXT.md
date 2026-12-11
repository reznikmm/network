---
status: Living
updated_at: "2026-12-11"
---

# Domain Context — network

## Glossary

- Application developer — a person who writes code that uses the library: implements Listeners, defines the Context, and drives the Manager. NOT Library maintainer (who develops and proves the library itself).
- Context — an application-defined type, given to the library as a generic formal parameter and passed through every call, that is the only way library and Listener code reach global resources and application state. NOT a global variable, and NOT the Manager.
- Error kind — a value from a finite set of error categories, returned together with the operating-system error code, that reports why an operation failed. NOT an exception (nothing is raised).
- Library maintainer — a person who develops the library and proves it at the Silver level. NOT Application developer (who only uses the library).
- Listener — an application object whose callbacks the Manager calls on events of a connection and its Stream (connected, rejected, can read, can write, input closed, output closed, closed). NOT Stream (the Listener reacts to events, the Stream carries bytes).
- Manager — the library object that owns every connection, Stream and Listener handed to it, waits for operating-system events, and dispatches them to Listeners. NOT the operating-system polling mechanism it uses underneath.
- Silver — the SPARK proof level at which the proof tool shows absence of runtime errors (no exceptions, no overflow, no out-of-range access). NOT Gold (proof of functional correctness).
- Stream — one bidirectional byte connection to a remote peer, through which the application reads and writes. NOT the Ada root stream type used for serialization.
- Trusted contract — a contract on an operating-system call that the proof assumes rather than proves. NOT a proved contract.
