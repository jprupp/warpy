# Changelog

All notable changes to warpy are documented in this file. The server,
[warpy-server](https://github.com/jprupp/warpy-server), has its own, and is
released with the same version.

The format is based on [Keep a Changelog](https://keepachangelog.com/en/1.0.0/),
and this project adheres to [Semantic Versioning](https://semver.org/spec/v2.0.0.html).

## [0.1.0]

### Added

- Endpoints as values (`Endpoint i o`), described with an applicative
  request (`Request i a`) of path segments, captures, query parameters,
  headers and a body, each read with a codec (`Codec a`) that the server
  parses with, the client renders with and the documentation shows.
- Responses (`Response o`) from aeson `Encoding`s, with statuses and headers
  chosen by the value, text, bytes and a choice of two forms.
- The errors of an API (`Errors e`), with the error of a wrong method,
  which a server answers 405 with `Allow`.
- Schemas (`Schema`) and their validator, the property `conforms` that holds
  a hand-written schema to its encoder, and the OpenAPI 3.1 generator, as
  JSON and YAML.
- A client on http-client (`call`, `callEach` for lists read one item at a
  time, `connect` for WebSocket endpoints), over TCP, TLS or a Unix socket,
  whose failures are values (`Failure e`).
- JSON-RPC methods as values (`Warpy.Rpc`): typed parameters by position,
  results with their codecs, batches, the envelopes of JSON-RPC 1.0, 1.1 and
  2.0, and failures as values, over the client's transports.
- Tests that need no server package: the client and the JSON-RPC client
  talk over real sockets to a small HTTP server of the tests.
