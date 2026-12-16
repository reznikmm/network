# TCP echo server

Run `alr run` here to listen on `127.0.0.1:8080`. Stop the process with
Ctrl-C. To test a fresh instance, run `alr build` and `python3 smoke.py`
with the port free.

One of 33 slots holds the server. Provision heap space for the server
and up to 32 simultaneous handlers, each with a 16 KiB buffer, plus
allocator overhead. The example assumes allocation succeeds. A slow
reader applies backpressure when its buffer contains unsent bytes.
After EOF the handler flushes the remaining bytes and closes output.

Invalid setup releases the caller's server and shuts down an open manager.
A full manager refuses the excess peer and continues. A kernel admission
failure stops the event loop and releases all registrations. Connection
errors close just the affected stream. The example does not log peer data.
