# ignav

Pure OCaml client library for the [Ignav](https://ignav.com) flight prices and booking links REST API.

- **Docs:** [ignav.com/docs/api-reference](https://ignav.com/docs/api-reference) · [docs.page/gusgordon/ignav-ocaml](https://docs.page/gusgordon/ignav-ocaml)
- **License:** MIT
- **Dependencies:** `ocaml >= 4.14.0`, `dune >= 3.0`, `yojson >= 2.1.0` (zero C-library build dependencies)

## Features

- Strongly typed request builders and JSON codecs matching the live Ignav OpenAPI specification across all 7 endpoints:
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

```bash
opam install ignav
```

Add `ignav` to your `dune` library or executable stanza:

```lisp
(executable
 (name main)
 (libraries ignav))
```

## Quickstart

Create an account at [ignav.com/signup](https://ignav.com/signup) and grab your API key from the dashboard (includes 1,000 free requests with no credit card required).

### Plugging in an HTTP transport (Cohttp + Lwt example)

```ocaml
module Cohttp_transport : Ignav.HTTP_CLIENT with type 'a io = 'a Lwt.t = struct
  type 'a io = 'a Lwt.t

  let return = Lwt.return
  let bind = Lwt.bind

  let send (req : Ignav.Http.request) =
    let uri = Uri.of_string req.url in
    let headers = Cohttp.Header.of_list req.headers in
    let call =
      match req.meth with
      | Ignav.Http.GET -> Cohttp_lwt_unix.Client.get ~headers uri
      | Ignav.Http.POST ->
          let body =
            Cohttp_lwt.Body.of_string (Option.value ~default:"" req.body)
          in
          Cohttp_lwt_unix.Client.post ~headers ~body uri
    in
    Lwt.catch
      (fun () ->
        Lwt.bind call (fun (resp, resp_body) ->
            let status =
              Cohttp.Response.status resp |> Cohttp.Code.code_of_status
            in
            Lwt.bind (Cohttp_lwt.Body.to_string resp_body) (fun body ->
                Lwt.return (Ok ({ Ignav.Http.status; body })))))
      (fun exn -> Lwt.return (Error (Printexc.to_string exn)))
end

module Client = Ignav.Make (Cohttp_transport)
```

### Searching one-way flights & fetching booking links

```ocaml
let client = Client.create ~api_key:(Sys.getenv "IGNAV_API_KEY") ()

let search_req =
  Ignav.One_way.make
    ~origin:"SFO"
    ~destination:"JFK"
    ~departure_date:"2027-02-18"
    ~max_stops:0
    ~carry_on_bags:1
    ~market:"US"
    ()

(* Execute search, then pass itinerary.ignav_id to Client.booking_links *)
```

### Handling normalized errors

```ocaml
match result with
| Ok response -> (* use response *)
| Error err ->
    if Ignav.Error.is_retryable err then
      (* retry with exponential backoff *)
      ()
    else
      Printf.eprintf "%s\n" (Ignav.Error.to_string err)
```

## Development

```bash
dune build
dune runtest
dune build @doc
opam lint --strict ignav.opam
```

All unit tests run 100% offline against a mock `Ignav.HTTP_CLIENT` transport.
