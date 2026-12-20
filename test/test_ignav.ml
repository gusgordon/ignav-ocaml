open Ignav

let failed = ref 0
let passed = ref 0

let check name cond =
  if cond then incr passed
  else (
    incr failed;
    Printf.eprintf "FAIL: %s\n%!" name)

let check_string name ~expected actual =
  if String.equal expected actual then incr passed
  else (
    incr failed;
    Printf.eprintf "FAIL: %s\n  expected: %S\n  actual:   %S\n%!" name expected
      actual)

let check_int name ~expected actual =
  if expected = actual then incr passed
  else (
    incr failed;
    Printf.eprintf "FAIL: %s\n  expected: %d\n  actual:   %d\n%!" name expected
      actual)

let check_float name ~expected actual =
  if Float.abs (expected -. actual) < 1e-9 then incr passed
  else (
    incr failed;
    Printf.eprintf "FAIL: %s\n  expected: %f\n  actual:   %f\n%!" name expected
      actual)

let check_bool name ~expected actual =
  if expected = actual then incr passed
  else (
    incr failed;
    Printf.eprintf "FAIL: %s\n  expected: %b\n  actual:   %b\n%!" name expected
      actual)

let header_opt key headers = List.assoc_opt key headers

module type SYNC_CLIENT = sig
  type t

  val create : ?base_url:string -> ?api_key:string -> unit -> t
  val base_url : t -> string
  val health : t -> (Health.response, Error.t) result

  val airports :
    t -> ?limit:int -> q:string -> unit -> (Airport.t list, Error.t) result

  val one_way :
    t -> One_way.request -> (Fare_search_response.t, Error.t) result

  val round_trip :
    t -> Round_trip.request -> (Fare_search_response.t, Error.t) result

  val search : t -> Search.request -> (Search.response, Error.t) result

  val cheapest_dates :
    t -> Cheapest_dates.request -> (Cheapest_dates.response, Error.t) result

  val booking_links :
    t -> Booking_links.request -> (Booking_links.response, Error.t) result
end

let make_mock_client handler : (module SYNC_CLIENT) =
  let module Mock = struct
    type 'a io = 'a

    let return x = x
    let bind x f = f x
    let send req = handler req
  end in
  (module Make (Mock) : SYNC_CLIENT)

let json_field key = function
  | `Assoc fields -> List.assoc_opt key fields
  | _ -> None

let test_url_and_percent_encoding () =
  check_string "percent_encode spaces and symbols"
    ~expected:"San%20Francisco%20%26%20Bay%2B1"
    (Http.percent_encode "San Francisco & Bay+1");
  check_string "percent_encode unreserved" ~expected:"AZaz09-._~"
    (Http.percent_encode "AZaz09-._~");
  check_string "build_url strips trailing slashes"
    ~expected:"https://ignav.com/api/health"
    (Http.build_url ~base_url:"https://ignav.com///" "/api/health");
  check_string "build_url with query"
    ~expected:"https://ignav.com/api/airports?q=san%20fran&limit=5"
    (Http.build_url ~query:[ ("q", "san fran"); ("limit", "5") ] "/api/airports")

let test_health () =
  let seen = ref None in
  let module C =
    (val make_mock_client (fun req ->
             seen := Some req;
             Ok
               ({
                  status = 200;
                  body = {|{"ok": true, "release": "2026.12.20-prod"}|};
                }
                 : Http.response)))
  in
  let client =
    C.create ~base_url:"https://ignav.com/" ~api_key:"secret-key" ()
  in
  check_string "base_url normalized" ~expected:"https://ignav.com"
    (C.base_url client);
  (match C.health client with
  | Ok resp ->
      check_bool "health ok" ~expected:true resp.ok;
      check_string "health release" ~expected:"2026.12.20-prod" resp.release
  | Error e -> check ("health unexpected error: " ^ Error.to_string e) false);
  match !seen with
  | None -> check "health sent request" false
  | Some (req : Http.request) ->
      check_string "health method" ~expected:"GET"
        (Http.method_to_string req.meth);
      check_string "health url" ~expected:"https://ignav.com/api/health" req.url;
      check "health omits X-Api-Key"
        (Option.is_none (header_opt "X-Api-Key" req.headers));
      check "health body is None" (Option.is_none req.body)

let test_airports () =
  let seen = ref None in
  let module C =
    (val make_mock_client (fun req ->
             seen := Some req;
             Ok
               ({
                  status = 200;
                  body =
                    {|[{"code":"SFO","name":"San Francisco International","city":"San Francisco","country":"US"},{"code":"OAK","name":"Oakland International","city":"Oakland","country":"US"}]|};
                }
                 : Http.response)))
  in
  let client = C.create ~api_key:"ignav_test_key" () in
  (match C.airports client ~limit:5 ~q:"san fran" () with
  | Ok airports ->
      check_int "airports count" ~expected:2 (List.length airports);
      let first = List.hd airports in
      check_string "first airport code" ~expected:"SFO" first.code;
      check_string "first airport city" ~expected:"San Francisco" first.city
  | Error e -> check ("airports unexpected error: " ^ Error.to_string e) false);
  match !seen with
  | None -> check "airports sent request" false
  | Some (req : Http.request) ->
      check_string "airports url"
        ~expected:"https://ignav.com/api/airports?q=san%20fran&limit=5" req.url;
      check "airports X-Api-Key"
        (header_opt "X-Api-Key" req.headers = Some "ignav_test_key")

let sample_segment_json =
  {|{
    "marketing_carrier_code": "UA",
    "flight_number": "101",
    "operating_carrier_name": "United Airlines",
    "departure_airport": "SFO",
    "departure_time_local": "2027-02-18T08:00:00",
    "departure_timezone": "America/Los_Angeles",
    "departure_time_utc": "2027-02-18T16:00:00Z",
    "arrival_airport": "JFK",
    "arrival_time_local": "2027-02-18T16:35:00",
    "arrival_timezone": "America/New_York",
    "arrival_time_utc": "2027-02-18T21:35:00Z",
    "duration_minutes": 335,
    "aircraft": "Boeing 757-200"
  }|}

let test_one_way () =
  let seen = ref None in
  let body =
    Printf.sprintf
      {|{
        "origin": "SFO",
        "destination": "JFK",
        "departure_date": "2027-02-18",
        "return_date": null,
        "observed_at": "2026-12-20T10:00:00Z",
        "itineraries": [
          {
            "price": {"amount": 249, "currency": "USD", "status": "verified"},
            "outbound": {
              "carrier": "UA",
              "duration_minutes": 335,
              "segments": [%s]
            },
            "inbound": null,
            "cabin_class": "economy",
            "bags": {"carry_on": 1, "checked": 0},
            "baggage_pricing": {"carry_on_bags": 1, "checked_bags": 1, "status": "estimated"},
            "has_mixed_carriers": false,
            "ignav_id": "itn_oneway_001"
          }
        ]
      }|}
      sample_segment_json
  in
  let module C =
    (val make_mock_client (fun req ->
             seen := Some req;
             Ok ({ status = 200; body } : Http.response)))
  in
  let client = C.create ~api_key:"k_ow" () in
  let req =
    One_way.make ~origin:"SFO" ~destination:"JFK" ~departure_date:"2027-02-18"
      ~adults:1 ~cabin_class:Economy ~max_stops:0 ~carry_on_bags:1
      ~checked_bags:1 ~max_price:400
      ~departure_time_range:(Time_range.make ~earliest_hour:6 ~latest_hour:12 ())
      ~airlines_include:[ "UA"; "DL" ] ~allow_mixed_carriers:false
      ~allow_third_party:false ~market:"US" ()
  in
  (match C.one_way client req with
  | Ok resp ->
      check_string "one_way origin" ~expected:"SFO" resp.origin;
      check "one_way return_date None" (Option.is_none resp.return_date);
      check "one_way observed_at"
        (resp.observed_at = Some "2026-12-20T10:00:00Z");
      check_int "one_way itinerary count" ~expected:1
        (List.length resp.itineraries);
      let it = List.hd resp.itineraries in
      check_float "one_way integer amount parsed as float" ~expected:249.0
        it.price.amount;
      check_string "one_way currency" ~expected:"USD" it.price.currency;
      check "one_way price verified" (it.price.status = Price.Verified);
      check_string "one_way ignav_id" ~expected:"itn_oneway_001" it.ignav_id;
      check "one_way baggage_pricing estimated"
        (match it.baggage_pricing with
        | Some bp ->
            bp.carry_on_bags = 1 && bp.checked_bags = 1
            && bp.status = Baggage_pricing.Estimated
        | None -> false);
      let seg = List.hd it.outbound.segments in
      check_int "one_way segment duration" ~expected:335 seg.duration_minutes;
      check "one_way segment aircraft" (seg.aircraft = Some "Boeing 757-200")
  | Error e -> check ("one_way unexpected error: " ^ Error.to_string e) false);
  match !seen with
  | None -> check "one_way sent request" false
  | Some (http_req : Http.request) ->
      check_string "one_way url" ~expected:"https://ignav.com/api/fares/one-way"
        http_req.url;
      check "one_way content-type"
        (header_opt "Content-Type" http_req.headers = Some "application/json");
      let json =
        Yojson.Safe.from_string (Option.value ~default:"" http_req.body)
      in
      check "one_way json has origin" (json_field "origin" json = Some (`String "SFO"));
      check "one_way json omits unset children"
        (Option.is_none (json_field "children" json));
      check "one_way json omits unset airlines_exclude"
        (Option.is_none (json_field "airlines_exclude" json))

let test_round_trip () =
  let seen = ref None in
  let body =
    Printf.sprintf
      {|{
        "origin": "SFO",
        "destination": "JFK",
        "departure_date": "2027-02-18",
        "return_date": "2027-02-25",
        "observed_at": null,
        "itineraries": [
          {
            "price": {"amount": 489.5, "currency": "USD", "status": "verified"},
            "outbound": {"carrier": "UA", "duration_minutes": 335, "segments": [%s]},
            "inbound": {"carrier": "UA", "duration_minutes": 370, "segments": [%s]},
            "cabin_class": "premium_economy",
            "bags": {"carry_on": 1, "checked": 2},
            "baggage_pricing": {"carry_on_bags": 1, "checked_bags": 1, "status": "reported_included"},
            "has_mixed_carriers": false,
            "ignav_id": "itn_rt_001"
          }
        ]
      }|}
      sample_segment_json sample_segment_json
  in
  let module C =
    (val make_mock_client (fun req ->
             seen := Some req;
             Ok ({ status = 200; body } : Http.response)))
  in
  let client = C.create ~api_key:"k_rt" () in
  let req =
    Round_trip.make ~origin:"SFO" ~destination:"JFK" ~departure_date:"2027-02-18"
      ~return_date:"2027-02-25" ~cabin_class:Premium_economy
      ~return_time_range:(Time_range.make ~arrival_latest_hour:21 ())
      ()
  in
  (match C.round_trip client req with
  | Ok resp ->
      check "round_trip return_date" (resp.return_date = Some "2027-02-25");
      check "round_trip observed_at None" (Option.is_none resp.observed_at);
      let it = List.hd resp.itineraries in
      check_float "round_trip amount" ~expected:489.5 it.price.amount;
      check "round_trip inbound present" (Option.is_some it.inbound);
      check "round_trip baggage reported_included"
        (match it.baggage_pricing with
        | Some bp -> bp.status = Baggage_pricing.Reported_included
        | None -> false)
  | Error e -> check ("round_trip unexpected error: " ^ Error.to_string e) false);
  match !seen with
  | None -> check "round_trip sent request" false
  | Some (http_req : Http.request) ->
      check_string "round_trip url"
        ~expected:"https://ignav.com/api/fares/round-trip" http_req.url;
      let json =
        Yojson.Safe.from_string (Option.value ~default:"" http_req.body)
      in
      check "round_trip json cabin_class"
        (json_field "cabin_class" json = Some (`String "premium_economy"));
      check "round_trip json return_date"
        (json_field "return_date" json = Some (`String "2027-02-25"))

let test_search_multi_leg () =
  let seen = ref None in
  let body =
    Printf.sprintf
      {|{
        "legs": [
          {"origin": "SFO", "destination": "DEN", "departure_date": "2027-03-10"},
          {"origin": "COS", "destination": "ORD", "departure_date": "2027-03-14"}
        ],
        "itineraries": [
          {
            "price": {"amount": 382.25, "currency": "USD", "status": "verified"},
            "legs": [
              {"carrier": "UA", "duration_minutes": 150, "segments": [%s]},
              {"carrier": "UA", "duration_minutes": 145, "segments": [%s]}
            ],
            "cabin_class": "economy",
            "bags": null,
            "baggage_pricing": null,
            "has_mixed_carriers": false,
            "ignav_id": "itn_mc_001"
          }
        ],
        "observed_at": "2026-12-20T10:05:00Z"
      }|}
      sample_segment_json sample_segment_json
  in
  let module C =
    (val make_mock_client (fun req ->
             seen := Some req;
             Ok ({ status = 200; body } : Http.response)))
  in
  let client = C.create ~api_key:"k_search" () in
  let req =
    Search.make
      ~legs:
        [
          Search.make_leg_input ~origin:"SFO" ~destination:"DEN"
            ~departure_date:"2027-03-10" ();
          Search.make_leg_input ~origin:"COS" ~destination:"ORD"
            ~departure_date:"2027-03-14" ~max_stops:0 ();
        ]
      ~adults:2 ()
  in
  (match C.search client req with
  | Ok resp ->
      check_int "search legs count" ~expected:2 (List.length resp.legs);
      check_int "search itineraries count" ~expected:1
        (List.length resp.itineraries);
      let it = List.hd resp.itineraries in
      check_int "search itinerary leg count" ~expected:2 (List.length it.legs);
      check "search ignav_id" (it.ignav_id = Some "itn_mc_001")
  | Error e -> check ("search unexpected error: " ^ Error.to_string e) false);
  match !seen with
  | None -> check "search sent request" false
  | Some (http_req : Http.request) ->
      check_string "search url" ~expected:"https://ignav.com/api/fares/search"
        http_req.url;
      let json =
        Yojson.Safe.from_string (Option.value ~default:"" http_req.body)
      in
      check "search json has legs" (Option.is_some (json_field "legs" json));
      check "search json omits top-level origin"
        (Option.is_none (json_field "origin" json))

let test_cheapest_dates () =
  let seen = ref None in
  let body =
    {|{
      "origin": "NYC",
      "destination": "LON",
      "observed_at": "2026-12-20T10:10:00Z",
      "dates": [
        {
          "departure_date": "2027-04-01",
          "return_date": "2027-04-08",
          "price": {"amount": 512, "currency": "USD", "status": "unverified"},
          "status": "priced"
        },
        {
          "departure_date": "2027-04-02",
          "return_date": "2027-04-09",
          "price": null,
          "status": "no_price"
        }
      ]
    }|}
  in
  let module C =
    (val make_mock_client (fun req ->
             seen := Some req;
             Ok ({ status = 200; body } : Http.response)))
  in
  let client = C.create ~api_key:"k_cd" () in
  let req =
    Cheapest_dates.make ~origin:"NYC" ~destination:"LON"
      ~departure_date_range:
        (Departure_date_range.make ~start:"2027-04-01" ~end_:"2027-04-02")
      ~stay_days:7 ~market:"US" ()
  in
  (match C.cheapest_dates client req with
  | Ok resp ->
      check_int "cheapest_dates count" ~expected:2 (List.length resp.dates);
      let d1 = List.nth resp.dates 0 in
      let d2 = List.nth resp.dates 1 in
      check "d1 priced" (d1.status = Cheapest_dates.Priced);
      check "d1 price unverified"
        (match d1.price with
        | Some p -> p.amount = 512.0 && p.status = Price.Unverified
        | None -> false);
      check "d2 no_price" (d2.status = Cheapest_dates.No_price);
      check "d2 price None" (Option.is_none d2.price)
  | Error e ->
      check ("cheapest_dates unexpected error: " ^ Error.to_string e) false);
  match !seen with
  | None -> check "cheapest_dates sent request" false
  | Some (http_req : Http.request) ->
      check_string "cheapest_dates url"
        ~expected:"https://ignav.com/api/fares/cheapest-dates" http_req.url;
      let json =
        Yojson.Safe.from_string (Option.value ~default:"" http_req.body)
      in
      check "cheapest_dates json has stay_days"
        (json_field "stay_days" json = Some (`Int 7))

let test_booking_links_directional_and_multi_leg () =
  let seen = ref None in
  let dir_body =
    Printf.sprintf
      {|{
        "itinerary": {
          "price": {"amount": 249.0, "currency": "USD", "status": "verified"},
          "outbound": {"carrier": "UA", "duration_minutes": 335, "segments": [%s]},
          "inbound": null,
          "cabin_class": "economy",
          "bags": {"carry_on": 1, "checked": 0},
          "baggage_pricing": {"carry_on_bags": 1, "checked_bags": 0, "status": "unknown"},
          "has_mixed_carriers": false
        },
        "booking_options": [
          {
            "legs": ["outbound"],
            "links": [
              {
                "provider_name": "United Airlines",
                "provider_type": "airline",
                "specificity": "exact_flight",
                "fare_name": "Economy",
                "price": {"amount": 249.0, "currency": "USD", "status": "verified"},
                "baggage_pricing": {"carry_on_bags": 1, "checked_bags": 0, "status": "unknown"},
                "url": "https://www.united.com/en/us/fsr/choose-flights?example=1"
              },
              {
                "provider_name": "Example Travel",
                "provider_type": "third_party",
                "specificity": "search_results",
                "fare_name": null,
                "price": null,
                "baggage_pricing": null,
                "url": "https://example-agency.test/flights/123"
              }
            ]
          }
        ]
      }|}
      sample_segment_json
  in
  let module C1 =
    (val make_mock_client (fun req ->
             seen := Some req;
             Ok ({ status = 200; body = dir_body } : Http.response)))
  in
  let client1 = C1.create ~api_key:"k_bl" () in
  let by_id_req =
    Booking_links.by_id ~allow_third_party:true ~ignav_id:"itn_oneway_001" ()
  in
  (match C1.booking_links client1 by_id_req with
  | Ok (Booking_links.Directional resp) ->
      check_int "directional option groups" ~expected:1
        (List.length resp.booking_options);
      let grp = List.hd resp.booking_options in
      check "directional legs" (grp.legs = [ Booking_links.Outbound ]);
      check_int "directional links" ~expected:2 (List.length grp.links);
      let l0 = List.nth grp.links 0 in
      let l1 = List.nth grp.links 1 in
      check_string "l0 provider" ~expected:"United Airlines" l0.provider_name;
      check "l0 airline" (l0.provider_type = Some Booking_links.Airline);
      check "l0 exact_flight" (l0.specificity = Some Booking_links.Exact_flight);
      check "l1 third_party" (l1.provider_type = Some Booking_links.Third_party);
      check "l1 search_results"
        (l1.specificity = Some Booking_links.Search_results)
  | Ok (Booking_links.Multi_leg _) ->
      check "expected Directional response" false
  | Error e ->
      check ("booking_links directional error: " ^ Error.to_string e) false);
  (match !seen with
  | None -> check "booking_links sent request" false
  | Some (http_req : Http.request) ->
      let json =
        Yojson.Safe.from_string (Option.value ~default:"" http_req.body)
      in
      check "by_id json has ignav_id"
        (json_field "ignav_id" json = Some (`String "itn_oneway_001"));
      check "by_id json omits origin" (Option.is_none (json_field "origin" json)));
  let manual_json =
    Booking_links.request_to_json
      (Booking_links.manual ~origin:"SFO" ~destination:"JFK"
         ~departure_date:"2027-02-18" ~outbound_carrier_code:"UA"
         ~outbound_flight_number:"101" ~adults:2 ~market:"US" ())
  in
  check "manual json omits ignav_id"
    (Option.is_none (json_field "ignav_id" manual_json));
  check "manual json has outbound_carrier_code"
    (json_field "outbound_carrier_code" manual_json = Some (`String "UA"));
  let multi_body =
    Printf.sprintf
      {|{
        "itinerary": {
          "price": {"amount": 382.25, "currency": "USD", "status": "verified"},
          "legs": [
            {"carrier": "UA", "duration_minutes": 150, "segments": [%s]},
            {"carrier": "UA", "duration_minutes": 145, "segments": [%s]}
          ],
          "cabin_class": "economy",
          "bags": null,
          "baggage_pricing": null,
          "has_mixed_carriers": false
        },
        "booking_options": [
          {
            "leg_indexes": [0],
            "links": [{"provider_name": "United Airlines", "url": "https://www.united.com/leg0"}]
          },
          {
            "leg_indexes": [1],
            "links": [{"provider_name": "United Airlines", "url": "https://www.united.com/leg1"}]
          }
        ]
      }|}
      sample_segment_json sample_segment_json
  in
  let module C2 =
    (val make_mock_client (fun _ ->
             Ok ({ status = 200; body = multi_body } : Http.response)))
  in
  let client2 = C2.create ~api_key:"k_bl2" () in
  match C2.booking_links client2 (Booking_links.by_id ~ignav_id:"itn_mc_001" ()) with
  | Ok (Booking_links.Multi_leg resp) ->
      check_int "multi_leg itinerary legs" ~expected:2
        (List.length resp.itinerary.legs);
      check_int "multi_leg option groups" ~expected:2
        (List.length resp.booking_options);
      let g0 = List.nth resp.booking_options 0 in
      let g1 = List.nth resp.booking_options 1 in
      check "g0 leg_indexes" (g0.leg_indexes = [ 0 ]);
      check "g1 leg_indexes" (g1.leg_indexes = [ 1 ])
  | Ok (Booking_links.Directional _) ->
      check "expected Multi_leg response" false
  | Error e ->
      check ("booking_links multi_leg error: " ^ Error.to_string e) false

let test_errors_and_retryability () =
  let e400 =
    Error.parse_api_error ~status:400
      {|{"error":{"type":"invalid_request","code":"invalid_airport_code","message":"origin must be a 3-letter IATA code.","field":"origin"}}|}
  in
  (match e400 with
  | Error.Api_error ae ->
      check_int "400 status" ~expected:400 ae.status;
      check_string "400 type" ~expected:"invalid_request" ae.error_type;
      check_string "400 code" ~expected:"invalid_airport_code" ae.code;
      check "400 field" (ae.field = Some "origin")
  | _ -> check "expected Api_error for 400" false);
  check_bool "400 not retryable" ~expected:false (Error.is_retryable e400);
  check "400 to_string contains field"
    (String.length (Error.to_string e400) > 20);

  let e424_retry =
    Error.parse_api_error ~status:424
      {|{"error":{"type":"upstream_error","code":"unable_to_complete_request","message":"Temporary error.","field":null}}|}
  in
  check_bool "424 unable_to_complete_request retryable" ~expected:true
    (Error.is_retryable e424_retry);

  let e424_unsup =
    Error.parse_api_error ~status:424
      {|{"error":{"type":"upstream_error","code":"unsupported_search","message":"Date out of range."}}|}
  in
  check_bool "424 unsupported_search not retryable" ~expected:false
    (Error.is_retryable e424_unsup);

  let e429 =
    Error.parse_api_error ~status:429
      {|{"error":{"type":"billing_error","code":"monthly_spend_limit_reached","message":"Limit reached."}}|}
  in
  check_bool "429 spend limit not retryable" ~expected:false
    (Error.is_retryable e429);

  let e503 =
    Error.parse_api_error ~status:503
      {|{"error":{"type":"billing_error","code":"billing_period_unavailable","message":"Retry shortly."}}|}
  in
  check_bool "503 billing_period_unavailable retryable" ~expected:true
    (Error.is_retryable e503);

  let e502 = Error.parse_api_error ~status:502 "<html>Bad Gateway</html>" in
  (match e502 with
  | Error.Http_error { status; _ } -> check_int "502 fallback" ~expected:502 status
  | _ -> check "expected Http_error for non-JSON 502" false);
  check_bool "502 retryable" ~expected:true (Error.is_retryable e502);

  let module C_err =
    (val make_mock_client (fun _ -> Error "connection refused"))
  in
  let c_err = C_err.create () in
  (match C_err.health c_err with
  | Error (Error.Transport_error msg as err) ->
      check_string "transport msg" ~expected:"connection refused" msg;
      check_bool "transport retryable" ~expected:true (Error.is_retryable err)
  | _ -> check "expected Transport_error" false);

  let module C_404 =
    (val make_mock_client (fun _ ->
             Ok
               ({
                  status = 404;
                  body =
                    {|{"error":{"type":"not_found","code":"itinerary_not_found","message":"Itinerary expired or not found."}}|};
                }
                 : Http.response)))
  in
  let c_404 = C_404.create ~api_key:"k_404" () in
  (match
     C_404.booking_links c_404 (Booking_links.by_id ~ignav_id:"missing" ())
   with
  | Error (Error.Api_error ae as err) ->
      check_int "functor 404 status" ~expected:404 ae.status;
      check_string "functor 404 code" ~expected:"itinerary_not_found" ae.code;
      check_bool "functor 404 not retryable" ~expected:false
        (Error.is_retryable err)
  | _ -> check "expected Api_error 404 from functor" false);

  let module C_bad_json =
    (val make_mock_client (fun _ ->
             Ok ({ status = 200; body = "{not-json" } : Http.response)))
  in
  let c_bad = C_bad_json.create () in
  match C_bad_json.health c_bad with
  | Error (Error.Decode_error _ as err) ->
      check_bool "decode error not retryable" ~expected:false
        (Error.is_retryable err)
  | _ -> check "expected Decode_error" false

let () =
  test_url_and_percent_encoding ();
  test_health ();
  test_airports ();
  test_one_way ();
  test_round_trip ();
  test_search_multi_leg ();
  test_cheapest_dates ();
  test_booking_links_directional_and_multi_leg ();
  test_errors_and_retryability ();
  Printf.printf "ignav tests: %d passed, %d failed\n%!" !passed !failed;
  if !failed > 0 then exit 1
