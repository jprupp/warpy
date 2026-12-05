# Changelog

All notable changes to warpy and warpy-server are documented in this file.
The two packages are released together, with the same version.

The format is based on [Keep a Changelog](https://keepachangelog.com/en/1.0.0/),
and this project adheres to [Semantic Versioning](https://semver.org/spec/v2.0.0.html).

## [0.1.0]

### Added

- `warpy`: endpoints as values (`Endpoint i o`), described with an
  applicative request (`Request i a`) of path segments, captures, query
  parameters, headers and a body, each read with a codec (`Codec a`) that the
  server parses with, the client renders with and the documentation shows.
- `warpy`: responses (`Response o`) from aeson `Encoding`s, with statuses and
  headers chosen by the value, text, bytes and a choice of two forms.
- `warpy`: schemas (`Schema`) and their validator, the property `conforms`
  that holds a hand-written schema to its encoder, and the OpenAPI 3.1
  generator, as JSON and YAML.
- `warpy`: a client on http-client (`call`, `callEach` for lists read one item
  at a time, `connect` for WebSocket endpoints), over TCP, TLS or a Unix
  socket, whose failures are values (`Failure e`).
- `warpy`: JSON-RPC methods as values (`Warpy.Rpc`): typed parameters by
  position, results with their codecs, batches, the envelopes of JSON-RPC
  1.0, 1.1 and 2.0, and failures as values, over the client's transports.
- `warpy-server`: the server on Warp: a router over a trie of path segments,
  handlers in `IO`, application metadata on routes and a wrapper around every
  request (`around`), responses streamed in pieces read and encoded ahead,
  WebSocket endpoints on the same router, and the documentation page with a
  vendored Swagger UI.
