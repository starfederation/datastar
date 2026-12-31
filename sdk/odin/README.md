# Datastar Odin SDK

[![License](https://img.shields.io/crates/l/datastar.svg)](./LICENSE.md)

An implementation of the [Datastar] SDK in Odin.

Supports Datastar **1.0.5**.

# Usage

Runnable examples for every supported framework can be found in
[`examples`](./examples).

For the simple Hello World example: go to `/src/examples` and do `odin run example_datastar.odin -file`. Then go to `http://localhost:8080/` to see the program running.

## SDK conformance

(WIP) Run the official Datastar SDK suite with Go:

```sh
make test-datastar-sdk
```

[Datastar]: https://data-star.dev
