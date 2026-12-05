# warpy

JSON web APIs whose endpoints are plain Haskell values: one description that
the server serves, the client calls and the OpenAPI file documents.

This package holds the descriptions, the codecs of parameters and of JSON, the
schemas and their validator, the OpenAPI generator, and the typed client on
http-client: everything that a program that only calls an API needs. The server
on Warp is the package `warpy-server`, released with it under the same version.

The guide, a complete example and the status of the project are in the README
of the repository: <https://github.com/jprupp/warpy#readme>. The reasons for
the design are in its `DESIGN.md`.
