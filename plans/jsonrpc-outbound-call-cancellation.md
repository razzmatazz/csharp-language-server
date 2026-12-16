# JSON-RPC: cancel an outbound call

## Problem

`Runtime/JsonRpc.fs` has no way to cancel a call it sent (`sendJsonRpcCall`,
`sendJsonRpcCallWithTimeout`):

- the request id is picked inside the transport loop (`SendCall`) and never returned;
- cancelling the caller's async only stops the wait: no `$/cancelRequest` goes out, and the
  call stays in `PendingOutboundCalls` until a reply or its timeout;
- a timeout (`CheckTimeouts`) fails the call locally without telling the peer.

The server rarely calls the client, so this hasn't mattered there. The test client shares
the transport, though, and tests of long-running requests (e.g. a held
`workspace/diagnostic` poll, `plans/workspace-diagnostics-long-poll.md`) need to cancel
them. Today such a test finds the id in the client's rpc log and sends `$/cancelRequest`
by hand.

## Plan

1. In `sendJsonRpcCall`/`sendJsonRpcCallWithTimeout`, take the caller's
   `Async.CancellationToken`. On cancellation, post a new `CancelOutboundCall id` event.
2. `CancelOutboundCall id`: if the call is still pending, remove it, reply
   `Error -32800 "Request cancelled"`, and enqueue `$/cancelRequest { id }`. A reply that
   arrives later is dropped like one for a timed-out call (`RecentlyTimedOutCalls`).
3. Send `$/cancelRequest` on a call timeout too, so the peer can stop the work.
4. Test client: let `Request` take a `CancellationToken` (or add `RequestAsync`), then
   switch the held-poll cancellation test in `DiagnosticTests.fs` to it.

## Tests (`TransportTests.fs`)

- Cancelling a pending call sends `$/cancelRequest` with its id and fails the call with
  -32800.
- A reply arriving after the cancel is dropped, without an error.
- Cancelling an already answered call does nothing.
