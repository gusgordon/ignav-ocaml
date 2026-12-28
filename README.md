# ignav

Pure OCaml client library for the [Ignav](https://ignav.com) flight prices and booking links REST API.

- **Docs:** [ignav.com/docs/api-reference](https://ignav.com/docs/api-reference) · [docs.page/gusgordon/ignav-ocaml](https://docs.page/gusgordon/ignav-ocaml)
- **License:** MIT
- **Dependencies:** `ocaml >= 4.14.0`, `dune >= 3.0`, `yojson >= 2.1.0` (zero C-library build dependencies)

## Features

- Strongly typed request builders and JSON codecs for seven endpoints covering health, airports and cash fares
  - `GET /api/health`
  - `GET /api/airports`
  - `POST /api/fares/one-way`
  - `POST /api/fares/round-trip`
  - `POST /api/fares/search` (1 to 4 legs, open-jaw & multi-city)
  - `POST /api/fares/cheapest-dates` (up to 31 departure dates)
  - `POST /api/fares/booking-links` (`ignav_id` and manual lookups, directional & multi-leg responses)
- Normalized `Ignav.Error.t` envelope parsing with `Ignav.Error.is_retryable`.
- Transport-agnostic `Ignav.Make (Http : Ignav.HTTP_CLIENT)` functor — plug in `cohttp-lwt-unix`, `cohttp-eio`, `piaf`, `curl`, or a synchronous in-memory mock in tests.
- Pure `Ignav.Request` builders and `Ignav.Http.percent_encode` for low-level HTTP pipelines.

## Installation

Install the [v0.1.0 source release](https://github.com/gusgordon/ignav-ocaml/tree/v0.1.0) in your opam switch.

```bash
opam pin add ignav.0.1.0 'git+https://github.com/gusgordon/ignav-ocaml.git#v0.1.0'
```

## Build a request offline

Add `ignav` to your executable’s `(libraries ...)` in Dune. Building a request needs neither an API key nor an HTTP client.

```ocaml
let () =
  let req = Ignav.Request.airports ~q:"San Francisco" ~limit:3 () in
  print_endline req.url
```

This prints `https://ignav.com/api/airports?q=San%20Francisco&limit=3`. To send a request, follow the [one-way search example with libcurl](https://docs.page/gusgordon/ignav-ocaml/quickstart). For points and miles, use the [award REST endpoints](https://ignav.com/docs/awards) directly.

## Development

```bash
dune build
dune runtest
dune build @doc
opam lint --strict ignav.opam
```

All unit tests run 100% offline against a mock `Ignav.HTTP_CLIENT` transport.
