open Json_util

let default_base_url = "https://ignav.com"

type cabin_class =
  | Economy
  | Premium_economy
  | Business
  | First

let cabin_class_to_string = function
  | Economy -> "economy"
  | Premium_economy -> "premium_economy"
  | Business -> "business"
  | First -> "first"

let cabin_class_of_string = function
  | "economy" -> Ok Economy
  | "premium_economy" -> Ok Premium_economy
  | "business" -> Ok Business
  | "first" -> Ok First
  | other -> Error ("invalid cabin_class: " ^ other)

let cabin_class_to_json c = `String (cabin_class_to_string c)

module Time_range = struct
  type t = {
    earliest_hour : int option;
    latest_hour : int option;
    arrival_earliest_hour : int option;
    arrival_latest_hour : int option;
  }

  let make ?earliest_hour ?latest_hour ?arrival_earliest_hour
      ?arrival_latest_hour () =
    {
      earliest_hour;
      latest_hour;
      arrival_earliest_hour;
      arrival_latest_hour;
    }

  let to_json (r : t) =
    assoc_of_parts
      [
        opt_kv "earliest_hour" (fun v -> `Int v) r.earliest_hour;
        opt_kv "latest_hour" (fun v -> `Int v) r.latest_hour;
        opt_kv "arrival_earliest_hour" (fun v -> `Int v) r.arrival_earliest_hour;
        opt_kv "arrival_latest_hour" (fun v -> `Int v) r.arrival_latest_hour;
      ]

  let of_json json =
    let* fields = expect_assoc json in
    let* earliest_hour = opt_field "earliest_hour" expect_int fields in
    let* latest_hour = opt_field "latest_hour" expect_int fields in
    let* arrival_earliest_hour =
      opt_field "arrival_earliest_hour" expect_int fields
    in
    let* arrival_latest_hour =
      opt_field "arrival_latest_hour" expect_int fields
    in
    Ok
      {
        earliest_hour;
        latest_hour;
        arrival_earliest_hour;
        arrival_latest_hour;
      }
end

module Departure_date_range = struct
  type t = {
    start : string;
    end_ : string;
  }

  let make ~start ~end_ = { start; end_ }

  let to_json (r : t) =
    `Assoc [ ("start", `String r.start); ("end", `String r.end_) ]

  let of_json json =
    let* fields = expect_assoc json in
    let* start = req_field "start" expect_string fields in
    let* end_ = req_field "end" expect_string fields in
    Ok { start; end_ }
end

module Price = struct
  type status = Verified | Unverified

  type t = {
    amount : float;
    currency : string;
    status : status;
  }

  let status_to_string = function
    | Verified -> "verified"
    | Unverified -> "unverified"

  let status_of_string = function
    | "verified" -> Ok Verified
    | "unverified" -> Ok Unverified
    | other -> Error ("invalid price status: " ^ other)

  let to_json (p : t) =
    `Assoc
      [
        ("amount", `Float p.amount);
        ("currency", `String p.currency);
        ("status", `String (status_to_string p.status));
      ]

  let of_json json =
    let* fields = expect_assoc json in
    let* amount = req_field "amount" expect_float fields in
    let* currency = req_field "currency" expect_string fields in
    let* status_str = req_field "status" expect_string fields in
    let* status = status_of_string status_str in
    Ok { amount; currency; status }
end

module Baggage_allowance = struct
  type t = {
    carry_on : int option;
    checked : int option;
  }

  let to_json (b : t) =
    assoc_of_parts
      [
        opt_kv "carry_on" (fun v -> `Int v) b.carry_on;
        opt_kv "checked" (fun v -> `Int v) b.checked;
      ]

  let of_json json =
    let* fields = expect_assoc json in
    let* carry_on = opt_field "carry_on" expect_int fields in
    let* checked = opt_field "checked" expect_int fields in
    Ok { carry_on; checked }
end

module Baggage_pricing = struct
  type status = Estimated | Reported_included | Unknown

  type t = {
    carry_on_bags : int;
    checked_bags : int;
    status : status;
  }

  let status_to_string = function
    | Estimated -> "estimated"
    | Reported_included -> "reported_included"
    | Unknown -> "unknown"

  let status_of_string = function
    | "estimated" -> Ok Estimated
    | "reported_included" -> Ok Reported_included
    | "unknown" -> Ok Unknown
    | other -> Error ("invalid baggage_pricing status: " ^ other)

  let to_json (b : t) =
    `Assoc
      [
        ("carry_on_bags", `Int b.carry_on_bags);
        ("checked_bags", `Int b.checked_bags);
        ("status", `String (status_to_string b.status));
      ]

  let of_json json =
    let* fields = expect_assoc json in
    let* carry_on_bags = req_field "carry_on_bags" expect_int fields in
    let* checked_bags = req_field "checked_bags" expect_int fields in
    let* status_str = req_field "status" expect_string fields in
    let* status = status_of_string status_str in
    Ok { carry_on_bags; checked_bags; status }
end

module Segment = struct
  type t = {
    marketing_carrier_code : string option;
    flight_number : string option;
    operating_carrier_name : string option;
    departure_airport : string;
    departure_time_local : string;
    departure_timezone : string option;
    departure_time_utc : string option;
    arrival_airport : string;
    arrival_time_local : string;
    arrival_timezone : string option;
    arrival_time_utc : string option;
    duration_minutes : int;
    aircraft : string option;
  }

  let to_json (s : t) =
    `Assoc
      [
        ( "marketing_carrier_code",
          string_of_json_opt (fun v -> `String v) s.marketing_carrier_code );
        ( "flight_number",
          string_of_json_opt (fun v -> `String v) s.flight_number );
        ( "operating_carrier_name",
          string_of_json_opt (fun v -> `String v) s.operating_carrier_name );
        ("departure_airport", `String s.departure_airport);
        ("departure_time_local", `String s.departure_time_local);
        ( "departure_timezone",
          string_of_json_opt (fun v -> `String v) s.departure_timezone );
        ( "departure_time_utc",
          string_of_json_opt (fun v -> `String v) s.departure_time_utc );
        ("arrival_airport", `String s.arrival_airport);
        ("arrival_time_local", `String s.arrival_time_local);
        ( "arrival_timezone",
          string_of_json_opt (fun v -> `String v) s.arrival_timezone );
        ( "arrival_time_utc",
          string_of_json_opt (fun v -> `String v) s.arrival_time_utc );
        ("duration_minutes", `Int s.duration_minutes);
        ("aircraft", string_of_json_opt (fun v -> `String v) s.aircraft);
      ]

  let of_json json =
    let* fields = expect_assoc json in
    let* marketing_carrier_code =
      opt_field "marketing_carrier_code" expect_string fields
    in
    let* flight_number = opt_field "flight_number" expect_string fields in
    let* operating_carrier_name =
      opt_field "operating_carrier_name" expect_string fields
    in
    let* departure_airport = req_field "departure_airport" expect_string fields in
    let* departure_time_local =
      req_field "departure_time_local" expect_string fields
    in
    let* departure_timezone =
      opt_field "departure_timezone" expect_string fields
    in
    let* departure_time_utc =
      opt_field "departure_time_utc" expect_string fields
    in
    let* arrival_airport = req_field "arrival_airport" expect_string fields in
    let* arrival_time_local =
      req_field "arrival_time_local" expect_string fields
    in
    let* arrival_timezone = opt_field "arrival_timezone" expect_string fields in
    let* arrival_time_utc = opt_field "arrival_time_utc" expect_string fields in
    let* duration_minutes = req_field "duration_minutes" expect_int fields in
    let* aircraft = opt_field "aircraft" expect_string fields in
    Ok
      {
        marketing_carrier_code;
        flight_number;
        operating_carrier_name;
        departure_airport;
        departure_time_local;
        departure_timezone;
        departure_time_utc;
        arrival_airport;
        arrival_time_local;
        arrival_timezone;
        arrival_time_utc;
        duration_minutes;
        aircraft;
      }
end

module Leg = struct
  type t = {
    carrier : string option;
    duration_minutes : int option;
    segments : Segment.t list;
  }

  let to_json (l : t) =
    assoc_of_parts
      [
        opt_kv "carrier" (fun v -> `String v) l.carrier;
        opt_kv "duration_minutes" (fun v -> `Int v) l.duration_minutes;
        [ ("segments", `List (List.map Segment.to_json l.segments)) ];
      ]

  let of_json json =
    let* fields = expect_assoc json in
    let* carrier = opt_field "carrier" expect_string fields in
    let* duration_minutes = opt_field "duration_minutes" expect_int fields in
    let* segments = req_field "segments" (decode_list Segment.of_json) fields in
    Ok { carrier; duration_minutes; segments }
end

module Health = struct
  type response = {
    ok : bool;
    release : string;
  }

  let response_to_json (r : response) =
    `Assoc [ ("ok", `Bool r.ok); ("release", `String r.release) ]

  let response_of_json json =
    let* fields = expect_assoc json in
    let* ok = req_field "ok" expect_bool fields in
    let* release = req_field "release" expect_string fields in
    Ok { ok; release }
end

module Airport = struct
  type t = {
    code : string;
    name : string;
    city : string;
    country : string;
  }

  let to_json (a : t) =
    `Assoc
      [
        ("code", `String a.code);
        ("name", `String a.name);
        ("city", `String a.city);
        ("country", `String a.country);
      ]

  let of_json json =
    let* fields = expect_assoc json in
    let* code = req_field "code" expect_string fields in
    let* name = req_field "name" expect_string fields in
    let* city = req_field "city" expect_string fields in
    let* country = req_field "country" expect_string fields in
    Ok { code; name; city; country }

  let list_of_json = decode_list of_json
end

module Itinerary = struct
  type t = {
    price : Price.t;
    outbound : Leg.t;
    inbound : Leg.t option;
    cabin_class : string option;
    bags : Baggage_allowance.t option;
    baggage_pricing : Baggage_pricing.t option;
    has_mixed_carriers : bool option;
    ignav_id : string;
  }

  let to_json (it : t) =
    assoc_of_parts
      [
        [
          ("price", Price.to_json it.price);
          ("outbound", Leg.to_json it.outbound);
        ];
        opt_kv "inbound" Leg.to_json it.inbound;
        opt_kv "cabin_class" (fun v -> `String v) it.cabin_class;
        opt_kv "bags" Baggage_allowance.to_json it.bags;
        opt_kv "baggage_pricing" Baggage_pricing.to_json it.baggage_pricing;
        opt_kv "has_mixed_carriers" (fun v -> `Bool v) it.has_mixed_carriers;
        [ ("ignav_id", `String it.ignav_id) ];
      ]

  let of_json json =
    let* fields = expect_assoc json in
    let* price = req_field "price" Price.of_json fields in
    let* outbound = req_field "outbound" Leg.of_json fields in
    let* inbound = opt_field "inbound" Leg.of_json fields in
    let* cabin_class = opt_field "cabin_class" expect_string fields in
    let* bags = opt_field "bags" Baggage_allowance.of_json fields in
    let* baggage_pricing =
      opt_field "baggage_pricing" Baggage_pricing.of_json fields
    in
    let* has_mixed_carriers = opt_field "has_mixed_carriers" expect_bool fields in
    let* ignav_id = req_field "ignav_id" expect_string fields in
    Ok
      {
        price;
        outbound;
        inbound;
        cabin_class;
        bags;
        baggage_pricing;
        has_mixed_carriers;
        ignav_id;
      }
end

module Fare_search_response = struct
  type t = {
    origin : string;
    destination : string;
    departure_date : string;
    return_date : string option;
    itineraries : Itinerary.t list;
    observed_at : string option;
  }

  let to_json (r : t) =
    assoc_of_parts
      [
        [
          ("origin", `String r.origin);
          ("destination", `String r.destination);
          ("departure_date", `String r.departure_date);
        ];
        opt_kv "return_date" (fun v -> `String v) r.return_date;
        [
          ("itineraries", `List (List.map Itinerary.to_json r.itineraries));
          ( "observed_at",
            string_of_json_opt (fun v -> `String v) r.observed_at );
        ];
      ]

  let of_json json =
    let* fields = expect_assoc json in
    let* origin = req_field "origin" expect_string fields in
    let* destination = req_field "destination" expect_string fields in
    let* departure_date = req_field "departure_date" expect_string fields in
    let* return_date = opt_field "return_date" expect_string fields in
    let* itineraries =
      req_field "itineraries" (decode_list Itinerary.of_json) fields
    in
    let* observed_at = opt_field "observed_at" expect_string fields in
    Ok
      {
        origin;
        destination;
        departure_date;
        return_date;
        itineraries;
        observed_at;
      }
end

module One_way = struct
  type request = {
    origin : string;
    destination : string;
    departure_date : string;
    adults : int option;
    children : int option;
    infants_in_seat : int option;
    infants_on_lap : int option;
    cabin_class : cabin_class option;
    max_stops : int option;
    checked_bags : int option;
    carry_on_bags : int option;
    max_price : int option;
    departure_time_range : Time_range.t option;
    airlines_include : string list option;
    airlines_exclude : string list option;
    allow_mixed_carriers : bool option;
    allow_third_party : bool option;
    market : string option;
  }

  let make ?adults ?children ?infants_in_seat ?infants_on_lap ?cabin_class
      ?max_stops ?checked_bags ?carry_on_bags ?max_price ?departure_time_range
      ?airlines_include ?airlines_exclude ?allow_mixed_carriers
      ?allow_third_party ?market ~origin ~destination ~departure_date () =
    {
      origin;
      destination;
      departure_date;
      adults;
      children;
      infants_in_seat;
      infants_on_lap;
      cabin_class;
      max_stops;
      checked_bags;
      carry_on_bags;
      max_price;
      departure_time_range;
      airlines_include;
      airlines_exclude;
      allow_mixed_carriers;
      allow_third_party;
      market;
    }

  let request_to_json (r : request) =
    assoc_of_parts
      [
        [
          ("origin", `String r.origin);
          ("destination", `String r.destination);
          ("departure_date", `String r.departure_date);
        ];
        opt_kv "adults" (fun v -> `Int v) r.adults;
        opt_kv "children" (fun v -> `Int v) r.children;
        opt_kv "infants_in_seat" (fun v -> `Int v) r.infants_in_seat;
        opt_kv "infants_on_lap" (fun v -> `Int v) r.infants_on_lap;
        opt_kv "cabin_class" cabin_class_to_json r.cabin_class;
        opt_kv "max_stops" (fun v -> `Int v) r.max_stops;
        opt_kv "checked_bags" (fun v -> `Int v) r.checked_bags;
        opt_kv "carry_on_bags" (fun v -> `Int v) r.carry_on_bags;
        opt_kv "max_price" (fun v -> `Int v) r.max_price;
        opt_kv "departure_time_range" Time_range.to_json r.departure_time_range;
        opt_kv "airlines_include" string_list_to_json r.airlines_include;
        opt_kv "airlines_exclude" string_list_to_json r.airlines_exclude;
        opt_kv "allow_mixed_carriers" (fun v -> `Bool v) r.allow_mixed_carriers;
        opt_kv "allow_third_party" (fun v -> `Bool v) r.allow_third_party;
        opt_kv "market" (fun v -> `String v) r.market;
      ]
end

module Round_trip = struct
  type request = {
    origin : string;
    destination : string;
    departure_date : string;
    return_date : string;
    adults : int option;
    children : int option;
    infants_in_seat : int option;
    infants_on_lap : int option;
    cabin_class : cabin_class option;
    max_stops : int option;
    checked_bags : int option;
    carry_on_bags : int option;
    max_price : int option;
    departure_time_range : Time_range.t option;
    return_time_range : Time_range.t option;
    airlines_include : string list option;
    airlines_exclude : string list option;
    allow_mixed_carriers : bool option;
    allow_third_party : bool option;
    market : string option;
  }

  let make ?adults ?children ?infants_in_seat ?infants_on_lap ?cabin_class
      ?max_stops ?checked_bags ?carry_on_bags ?max_price ?departure_time_range
      ?return_time_range ?airlines_include ?airlines_exclude
      ?allow_mixed_carriers ?allow_third_party ?market ~origin ~destination
      ~departure_date ~return_date () =
    {
      origin;
      destination;
      departure_date;
      return_date;
      adults;
      children;
      infants_in_seat;
      infants_on_lap;
      cabin_class;
      max_stops;
      checked_bags;
      carry_on_bags;
      max_price;
      departure_time_range;
      return_time_range;
      airlines_include;
      airlines_exclude;
      allow_mixed_carriers;
      allow_third_party;
      market;
    }

  let request_to_json (r : request) =
    assoc_of_parts
      [
        [
          ("origin", `String r.origin);
          ("destination", `String r.destination);
          ("departure_date", `String r.departure_date);
          ("return_date", `String r.return_date);
        ];
        opt_kv "adults" (fun v -> `Int v) r.adults;
        opt_kv "children" (fun v -> `Int v) r.children;
        opt_kv "infants_in_seat" (fun v -> `Int v) r.infants_in_seat;
        opt_kv "infants_on_lap" (fun v -> `Int v) r.infants_on_lap;
        opt_kv "cabin_class" cabin_class_to_json r.cabin_class;
        opt_kv "max_stops" (fun v -> `Int v) r.max_stops;
        opt_kv "checked_bags" (fun v -> `Int v) r.checked_bags;
        opt_kv "carry_on_bags" (fun v -> `Int v) r.carry_on_bags;
        opt_kv "max_price" (fun v -> `Int v) r.max_price;
        opt_kv "departure_time_range" Time_range.to_json r.departure_time_range;
        opt_kv "return_time_range" Time_range.to_json r.return_time_range;
        opt_kv "airlines_include" string_list_to_json r.airlines_include;
        opt_kv "airlines_exclude" string_list_to_json r.airlines_exclude;
        opt_kv "allow_mixed_carriers" (fun v -> `Bool v) r.allow_mixed_carriers;
        opt_kv "allow_third_party" (fun v -> `Bool v) r.allow_third_party;
        opt_kv "market" (fun v -> `String v) r.market;
      ]
end

module Search = struct
  type leg_input = {
    origin : string;
    destination : string;
    departure_date : string;
    max_stops : int option;
    departure_time_range : Time_range.t option;
  }

  let make_leg_input ?max_stops ?departure_time_range ~origin ~destination
      ~departure_date () : leg_input =
    { origin; destination; departure_date; max_stops; departure_time_range }

  let leg_input_to_json (l : leg_input) =
    assoc_of_parts
      [
        [
          ("origin", `String l.origin);
          ("destination", `String l.destination);
          ("departure_date", `String l.departure_date);
        ];
        opt_kv "max_stops" (fun v -> `Int v) l.max_stops;
        opt_kv "departure_time_range" Time_range.to_json l.departure_time_range;
      ]

  type request = {
    legs : leg_input list option;
    origin : string option;
    destination : string option;
    departure_date : string option;
    return_date : string option;
    max_stops : int option;
    departure_time_range : Time_range.t option;
    return_time_range : Time_range.t option;
    adults : int option;
    children : int option;
    infants_in_seat : int option;
    infants_on_lap : int option;
    cabin_class : cabin_class option;
    checked_bags : int option;
    carry_on_bags : int option;
    max_price : int option;
    airlines_include : string list option;
    airlines_exclude : string list option;
    allow_mixed_carriers : bool option;
    allow_third_party : bool option;
    market : string option;
  }

  let make ?legs ?origin ?destination ?departure_date ?return_date ?max_stops
      ?departure_time_range ?return_time_range ?adults ?children
      ?infants_in_seat ?infants_on_lap ?cabin_class ?checked_bags
      ?carry_on_bags ?max_price ?airlines_include ?airlines_exclude
      ?allow_mixed_carriers ?allow_third_party ?market () : request =
    {
      legs;
      origin;
      destination;
      departure_date;
      return_date;
      max_stops;
      departure_time_range;
      return_time_range;
      adults;
      children;
      infants_in_seat;
      infants_on_lap;
      cabin_class;
      checked_bags;
      carry_on_bags;
      max_price;
      airlines_include;
      airlines_exclude;
      allow_mixed_carriers;
      allow_third_party;
      market;
    }

  let request_to_json (r : request) =
    assoc_of_parts
      [
        opt_kv "legs" (fun xs -> `List (List.map leg_input_to_json xs)) r.legs;
        opt_kv "origin" (fun v -> `String v) r.origin;
        opt_kv "destination" (fun v -> `String v) r.destination;
        opt_kv "departure_date" (fun v -> `String v) r.departure_date;
        opt_kv "return_date" (fun v -> `String v) r.return_date;
        opt_kv "max_stops" (fun v -> `Int v) r.max_stops;
        opt_kv "departure_time_range" Time_range.to_json r.departure_time_range;
        opt_kv "return_time_range" Time_range.to_json r.return_time_range;
        opt_kv "adults" (fun v -> `Int v) r.adults;
        opt_kv "children" (fun v -> `Int v) r.children;
        opt_kv "infants_in_seat" (fun v -> `Int v) r.infants_in_seat;
        opt_kv "infants_on_lap" (fun v -> `Int v) r.infants_on_lap;
        opt_kv "cabin_class" cabin_class_to_json r.cabin_class;
        opt_kv "checked_bags" (fun v -> `Int v) r.checked_bags;
        opt_kv "carry_on_bags" (fun v -> `Int v) r.carry_on_bags;
        opt_kv "max_price" (fun v -> `Int v) r.max_price;
        opt_kv "airlines_include" string_list_to_json r.airlines_include;
        opt_kv "airlines_exclude" string_list_to_json r.airlines_exclude;
        opt_kv "allow_mixed_carriers" (fun v -> `Bool v) r.allow_mixed_carriers;
        opt_kv "allow_third_party" (fun v -> `Bool v) r.allow_third_party;
        opt_kv "market" (fun v -> `String v) r.market;
      ]

  type leg = {
    origin : string;
    destination : string;
    departure_date : string;
  }

  type itinerary = {
    price : Price.t;
    legs : Leg.t list;
    cabin_class : string option;
    bags : Baggage_allowance.t option;
    baggage_pricing : Baggage_pricing.t option;
    has_mixed_carriers : bool option;
    ignav_id : string option;
  }

  type response = {
    legs : leg list;
    itineraries : itinerary list;
    observed_at : string option;
  }

  let leg_of_json json : (leg, string) result =
    let* fields = expect_assoc json in
    let* origin = req_field "origin" expect_string fields in
    let* destination = req_field "destination" expect_string fields in
    let* departure_date = req_field "departure_date" expect_string fields in
    Ok ({ origin; destination; departure_date } : leg)

  let itinerary_of_json json : (itinerary, string) result =
    let* fields = expect_assoc json in
    let* price = req_field "price" Price.of_json fields in
    let* legs = req_field "legs" (decode_list Leg.of_json) fields in
    let* cabin_class = opt_field "cabin_class" expect_string fields in
    let* bags = opt_field "bags" Baggage_allowance.of_json fields in
    let* baggage_pricing =
      opt_field "baggage_pricing" Baggage_pricing.of_json fields
    in
    let* has_mixed_carriers = opt_field "has_mixed_carriers" expect_bool fields in
    let* ignav_id = opt_field "ignav_id" expect_string fields in
    Ok
      ({
         price;
         legs;
         cabin_class;
         bags;
         baggage_pricing;
         has_mixed_carriers;
         ignav_id;
       }
        : itinerary)

  let response_of_json json : (response, string) result =
    let* fields = expect_assoc json in
    let* legs = req_field "legs" (decode_list leg_of_json) fields in
    let* itineraries =
      req_field "itineraries" (decode_list itinerary_of_json) fields
    in
    let* observed_at = opt_field "observed_at" expect_string fields in
    Ok ({ legs; itineraries; observed_at } : response)
end

module Cheapest_dates = struct
  type date_status = Priced | No_price

  let date_status_to_string = function
    | Priced -> "priced"
    | No_price -> "no_price"

  let date_status_of_string = function
    | "priced" -> Ok Priced
    | "no_price" -> Ok No_price
    | other -> Error ("invalid cheapest_date status: " ^ other)

  type date = {
    departure_date : string;
    return_date : string option;
    price : Price.t option;
    status : date_status;
  }

  type request = {
    origin : string;
    destination : string;
    departure_date_range : Departure_date_range.t;
    stay_days : int option;
    adults : int option;
    children : int option;
    infants_in_seat : int option;
    infants_on_lap : int option;
    cabin_class : cabin_class option;
    max_stops : int option;
    carry_on_bags : int option;
    checked_bags : int option;
    max_price : int option;
    departure_time_range : Time_range.t option;
    return_time_range : Time_range.t option;
    market : string option;
  }

  let make ?stay_days ?adults ?children ?infants_in_seat ?infants_on_lap
      ?cabin_class ?max_stops ?carry_on_bags ?checked_bags ?max_price
      ?departure_time_range ?return_time_range ?market ~origin ~destination
      ~departure_date_range () : request =
    {
      origin;
      destination;
      departure_date_range;
      stay_days;
      adults;
      children;
      infants_in_seat;
      infants_on_lap;
      cabin_class;
      max_stops;
      carry_on_bags;
      checked_bags;
      max_price;
      departure_time_range;
      return_time_range;
      market;
    }

  let request_to_json (r : request) =
    assoc_of_parts
      [
        [
          ("origin", `String r.origin);
          ("destination", `String r.destination);
          ( "departure_date_range",
            Departure_date_range.to_json r.departure_date_range );
        ];
        opt_kv "stay_days" (fun v -> `Int v) r.stay_days;
        opt_kv "adults" (fun v -> `Int v) r.adults;
        opt_kv "children" (fun v -> `Int v) r.children;
        opt_kv "infants_in_seat" (fun v -> `Int v) r.infants_in_seat;
        opt_kv "infants_on_lap" (fun v -> `Int v) r.infants_on_lap;
        opt_kv "cabin_class" cabin_class_to_json r.cabin_class;
        opt_kv "max_stops" (fun v -> `Int v) r.max_stops;
        opt_kv "carry_on_bags" (fun v -> `Int v) r.carry_on_bags;
        opt_kv "checked_bags" (fun v -> `Int v) r.checked_bags;
        opt_kv "max_price" (fun v -> `Int v) r.max_price;
        opt_kv "departure_time_range" Time_range.to_json r.departure_time_range;
        opt_kv "return_time_range" Time_range.to_json r.return_time_range;
        opt_kv "market" (fun v -> `String v) r.market;
      ]

  type response = {
    origin : string;
    destination : string;
    dates : date list;
    observed_at : string option;
  }

  let date_of_json json : (date, string) result =
    let* fields = expect_assoc json in
    let* departure_date = req_field "departure_date" expect_string fields in
    let* return_date = opt_field "return_date" expect_string fields in
    let* price = opt_field "price" Price.of_json fields in
    let* status_str = req_field "status" expect_string fields in
    let* status = date_status_of_string status_str in
    Ok ({ departure_date; return_date; price; status } : date)

  let response_of_json json : (response, string) result =
    let* fields = expect_assoc json in
    let* origin = req_field "origin" expect_string fields in
    let* destination = req_field "destination" expect_string fields in
    let* dates = req_field "dates" (decode_list date_of_json) fields in
    let* observed_at = opt_field "observed_at" expect_string fields in
    Ok ({ origin; destination; dates; observed_at } : response)
end

module Booking_links = struct
  type provider_type = Airline | Third_party
  type specificity = Exact_flight | Search_results
  type leg_direction = Outbound | Inbound

  let provider_type_to_string = function
    | Airline -> "airline"
    | Third_party -> "third_party"

  let provider_type_of_string = function
    | "airline" -> Ok Airline
    | "third_party" -> Ok Third_party
    | other -> Error ("invalid provider_type: " ^ other)

  let specificity_to_string = function
    | Exact_flight -> "exact_flight"
    | Search_results -> "search_results"

  let specificity_of_string = function
    | "exact_flight" -> Ok Exact_flight
    | "search_results" -> Ok Search_results
    | other -> Error ("invalid specificity: " ^ other)

  let leg_direction_to_string = function
    | Outbound -> "outbound"
    | Inbound -> "inbound"

  let leg_direction_of_string = function
    | "outbound" -> Ok Outbound
    | "inbound" -> Ok Inbound
    | other -> Error ("invalid leg direction: " ^ other)

  type link = {
    provider_name : string;
    provider_type : provider_type option;
    specificity : specificity option;
    fare_name : string option;
    price : Price.t option;
    baggage_pricing : Baggage_pricing.t option;
    url : string;
  }

  type itinerary = {
    price : Price.t;
    outbound : Leg.t;
    inbound : Leg.t option;
    cabin_class : string option;
    bags : Baggage_allowance.t option;
    baggage_pricing : Baggage_pricing.t option;
    has_mixed_carriers : bool option;
  }

  type option_group = {
    legs : leg_direction list;
    links : link list;
  }

  type directional_response = {
    itinerary : itinerary;
    booking_options : option_group list;
  }

  type search_itinerary = {
    price : Price.t;
    legs : Leg.t list;
    cabin_class : string option;
    bags : Baggage_allowance.t option;
    baggage_pricing : Baggage_pricing.t option;
    has_mixed_carriers : bool option;
  }

  type search_option_group = {
    leg_indexes : int list;
    links : link list;
  }

  type multi_leg_response = {
    itinerary : search_itinerary;
    booking_options : search_option_group list;
  }

  type response =
    | Directional of directional_response
    | Multi_leg of multi_leg_response

  type request = {
    ignav_id : string option;
    origin : string option;
    destination : string option;
    departure_date : string option;
    outbound_carrier_code : string option;
    outbound_flight_number : string option;
    return_date : string option;
    inbound_carrier_code : string option;
    inbound_flight_number : string option;
    adults : int option;
    children : int option;
    infants_in_seat : int option;
    infants_on_lap : int option;
    market : string option;
    allow_third_party : bool option;
  }

  let by_id ?allow_third_party ~ignav_id () : request =
    {
      ignav_id = Some ignav_id;
      origin = None;
      destination = None;
      departure_date = None;
      outbound_carrier_code = None;
      outbound_flight_number = None;
      return_date = None;
      inbound_carrier_code = None;
      inbound_flight_number = None;
      adults = None;
      children = None;
      infants_in_seat = None;
      infants_on_lap = None;
      market = None;
      allow_third_party;
    }

  let manual ?return_date ?inbound_carrier_code ?inbound_flight_number ?adults
      ?children ?infants_in_seat ?infants_on_lap ?market ?allow_third_party
      ~origin ~destination ~departure_date ~outbound_carrier_code
      ~outbound_flight_number () : request =
    {
      ignav_id = None;
      origin = Some origin;
      destination = Some destination;
      departure_date = Some departure_date;
      outbound_carrier_code = Some outbound_carrier_code;
      outbound_flight_number = Some outbound_flight_number;
      return_date;
      inbound_carrier_code;
      inbound_flight_number;
      adults;
      children;
      infants_in_seat;
      infants_on_lap;
      market;
      allow_third_party;
    }

  let request_to_json (r : request) =
    assoc_of_parts
      [
        opt_kv "ignav_id" (fun v -> `String v) r.ignav_id;
        opt_kv "origin" (fun v -> `String v) r.origin;
        opt_kv "destination" (fun v -> `String v) r.destination;
        opt_kv "departure_date" (fun v -> `String v) r.departure_date;
        opt_kv "outbound_carrier_code"
          (fun v -> `String v)
          r.outbound_carrier_code;
        opt_kv "outbound_flight_number"
          (fun v -> `String v)
          r.outbound_flight_number;
        opt_kv "return_date" (fun v -> `String v) r.return_date;
        opt_kv "inbound_carrier_code"
          (fun v -> `String v)
          r.inbound_carrier_code;
        opt_kv "inbound_flight_number"
          (fun v -> `String v)
          r.inbound_flight_number;
        opt_kv "adults" (fun v -> `Int v) r.adults;
        opt_kv "children" (fun v -> `Int v) r.children;
        opt_kv "infants_in_seat" (fun v -> `Int v) r.infants_in_seat;
        opt_kv "infants_on_lap" (fun v -> `Int v) r.infants_on_lap;
        opt_kv "market" (fun v -> `String v) r.market;
        opt_kv "allow_third_party" (fun v -> `Bool v) r.allow_third_party;
      ]

  let link_of_json json : (link, string) result =
    let* fields = expect_assoc json in
    let* provider_name = req_field "provider_name" expect_string fields in
    let* provider_type =
      opt_field "provider_type"
        (fun j ->
          let* s = expect_string j in
          provider_type_of_string s)
        fields
    in
    let* specificity =
      opt_field "specificity"
        (fun j ->
          let* s = expect_string j in
          specificity_of_string s)
        fields
    in
    let* fare_name = opt_field "fare_name" expect_string fields in
    let* price = opt_field "price" Price.of_json fields in
    let* baggage_pricing =
      opt_field "baggage_pricing" Baggage_pricing.of_json fields
    in
    let* url = req_field "url" expect_string fields in
    Ok
      ({
         provider_name;
         provider_type;
         specificity;
         fare_name;
         price;
         baggage_pricing;
         url;
       }
        : link)

  let itinerary_of_fields fields : (itinerary, string) result =
    let* price = req_field "price" Price.of_json fields in
    let* outbound = req_field "outbound" Leg.of_json fields in
    let* inbound = opt_field "inbound" Leg.of_json fields in
    let* cabin_class = opt_field "cabin_class" expect_string fields in
    let* bags = opt_field "bags" Baggage_allowance.of_json fields in
    let* baggage_pricing =
      opt_field "baggage_pricing" Baggage_pricing.of_json fields
    in
    let* has_mixed_carriers = opt_field "has_mixed_carriers" expect_bool fields in
    Ok
      ({
         price;
         outbound;
         inbound;
         cabin_class;
         bags;
         baggage_pricing;
         has_mixed_carriers;
       }
        : itinerary)

  let search_itinerary_of_fields fields : (search_itinerary, string) result =
    let* price = req_field "price" Price.of_json fields in
    let* legs = req_field "legs" (decode_list Leg.of_json) fields in
    let* cabin_class = opt_field "cabin_class" expect_string fields in
    let* bags = opt_field "bags" Baggage_allowance.of_json fields in
    let* baggage_pricing =
      opt_field "baggage_pricing" Baggage_pricing.of_json fields
    in
    let* has_mixed_carriers = opt_field "has_mixed_carriers" expect_bool fields in
    Ok
      ({
         price;
         legs;
         cabin_class;
         bags;
         baggage_pricing;
         has_mixed_carriers;
       }
        : search_itinerary)

  let option_group_of_json json : (option_group, string) result =
    let* fields = expect_assoc json in
    let* legs =
      req_field "legs"
        (decode_list (fun j ->
             let* s = expect_string j in
             leg_direction_of_string s))
        fields
    in
    let* links = req_field "links" (decode_list link_of_json) fields in
    Ok ({ legs; links } : option_group)

  let search_option_group_of_json json : (search_option_group, string) result =
    let* fields = expect_assoc json in
    let* leg_indexes =
      req_field "leg_indexes" (decode_list expect_int) fields
    in
    let* links = req_field "links" (decode_list link_of_json) fields in
    Ok ({ leg_indexes; links } : search_option_group)

  let response_of_json json : (response, string) result =
    let* fields = expect_assoc json in
    let* itin_json = req_field "itinerary" (fun x -> Ok x) fields in
    let* itin_fields = expect_assoc itin_json in
    match List.assoc_opt "legs" itin_fields with
    | Some _ ->
        let* itinerary = search_itinerary_of_fields itin_fields in
        let* booking_options =
          req_field "booking_options"
            (decode_list search_option_group_of_json)
            fields
        in
        Ok (Multi_leg ({ itinerary; booking_options } : multi_leg_response))
    | None ->
        let* itinerary = itinerary_of_fields itin_fields in
        let* booking_options =
          req_field "booking_options" (decode_list option_group_of_json) fields
        in
        Ok
          (Directional ({ itinerary; booking_options } : directional_response))
end

module Error = struct
  type api_error = {
    status : int;
    error_type : string;
    code : string;
    message : string;
    field : string option;
  }

  type t =
    | Api_error of api_error
    | Http_error of { status : int; body : string }
    | Decode_error of string
    | Transport_error of string

  let parse_api_error ~status body =
    match Yojson.Safe.from_string body with
    | exception Yojson.Json_error _ -> Http_error { status; body }
    | json -> (
        let decoded =
          let* fields = expect_assoc json in
          let* err_json = req_field "error" (fun x -> Ok x) fields in
          let* err_fields = expect_assoc err_json in
          let* error_type = req_field "type" expect_string err_fields in
          let* code = req_field "code" expect_string err_fields in
          let* message = req_field "message" expect_string err_fields in
          let* field = opt_field "field" expect_string err_fields in
          Ok { status; error_type; code; message; field }
        in
        match decoded with
        | Ok err -> Api_error err
        | Error _ -> Http_error { status; body })

  let is_retryable = function
    | Api_error { status = 503; _ } -> true
    | Api_error { status = 424; code = "unable_to_complete_request"; _ } -> true
    | Api_error _ -> false
    | Http_error { status; _ } ->
        status = 502 || status = 503 || status = 504
    | Transport_error _ -> true
    | Decode_error _ -> false

  let to_string = function
    | Api_error e -> (
        match e.field with
        | Some field ->
            Printf.sprintf "Ignav API error %d (%s/%s, field=%s): %s" e.status
              e.error_type e.code field e.message
        | None ->
            Printf.sprintf "Ignav API error %d (%s/%s): %s" e.status
              e.error_type e.code e.message)
    | Http_error { status; body } ->
        Printf.sprintf "HTTP error %d: %s" status body
    | Decode_error msg -> "JSON decode error: " ^ msg
    | Transport_error msg -> "HTTP transport error: " ^ msg
end

module Http = struct
  type meth = GET | POST

  type request = {
    meth : meth;
    url : string;
    headers : (string * string) list;
    body : string option;
  }

  type response = {
    status : int;
    body : string;
  }

  let method_to_string = function GET -> "GET" | POST -> "POST"

  let is_unreserved = function
    | 'A' .. 'Z' | 'a' .. 'z' | '0' .. '9' | '-' | '.' | '_' | '~' -> true
    | _ -> false

  let percent_encode s =
    let buf = Buffer.create (String.length s) in
    String.iter
      (fun c ->
        if is_unreserved c then Buffer.add_char buf c
        else Buffer.add_string buf (Printf.sprintf "%%%02X" (Char.code c)))
      s;
    Buffer.contents buf

  let strip_trailing_slashes s =
    let rec loop i =
      if i > 0 && s.[i - 1] = '/' then loop (i - 1) else String.sub s 0 i
    in
    loop (String.length s)

  let build_url ?(base_url = default_base_url) ?(query = []) path =
    let base = strip_trailing_slashes base_url in
    let url = base ^ path in
    match query with
    | [] -> url
    | params ->
        let encoded =
          List.map
            (fun (k, v) -> percent_encode k ^ "=" ^ percent_encode v)
            params
        in
        url ^ "?" ^ String.concat "&" encoded
end

module Request = struct
  let auth_header = function
    | None -> []
    | Some key -> [ ("X-Api-Key", key) ]

  let post_json ?base_url ?api_key path json : Http.request =
    {
      meth = Http.POST;
      url = Http.build_url ?base_url path;
      headers =
        [ ("Accept", "application/json"); ("Content-Type", "application/json") ]
        @ auth_header api_key;
      body = Some (Yojson.Safe.to_string json);
    }

  let health ?base_url () : Http.request =
    {
      meth = Http.GET;
      url = Http.build_url ?base_url "/api/health";
      headers = [ ("Accept", "application/json") ];
      body = None;
    }

  let airports ?base_url ?api_key ?limit ~q () : Http.request =
    let query =
      ("q", q)
      ::
      (match limit with
      | None -> []
      | Some n -> [ ("limit", Int.to_string n) ])
    in
    {
      meth = Http.GET;
      url = Http.build_url ?base_url ~query "/api/airports";
      headers = [ ("Accept", "application/json") ] @ auth_header api_key;
      body = None;
    }

  let one_way ?base_url ?api_key req =
    post_json ?base_url ?api_key "/api/fares/one-way"
      (One_way.request_to_json req)

  let round_trip ?base_url ?api_key req =
    post_json ?base_url ?api_key "/api/fares/round-trip"
      (Round_trip.request_to_json req)

  let search ?base_url ?api_key req =
    post_json ?base_url ?api_key "/api/fares/search"
      (Search.request_to_json req)

  let cheapest_dates ?base_url ?api_key req =
    post_json ?base_url ?api_key "/api/fares/cheapest-dates"
      (Cheapest_dates.request_to_json req)

  let booking_links ?base_url ?api_key req =
    post_json ?base_url ?api_key "/api/fares/booking-links"
      (Booking_links.request_to_json req)
end

module type HTTP_CLIENT = sig
  type 'a io

  val return : 'a -> 'a io
  val bind : 'a io -> ('a -> 'b io) -> 'b io
  val send : Http.request -> (Http.response, string) result io
end

module Make (Client : HTTP_CLIENT) = struct
  type t = {
    base_url : string;
    api_key : string option;
  }

  let create ?(base_url = default_base_url) ?api_key () =
    { base_url = Http.strip_trailing_slashes base_url; api_key }

  let base_url client = client.base_url

  let execute decode http_req =
    Client.bind (Client.send http_req) (function
      | Error msg -> Client.return (Error (Error.Transport_error msg))
      | Ok resp ->
          if resp.status >= 200 && resp.status < 300 then
            match Yojson.Safe.from_string resp.body with
            | exception Yojson.Json_error msg ->
                Client.return (Error (Error.Decode_error msg))
            | json -> (
                match decode json with
                | Ok value -> Client.return (Ok value)
                | Error msg -> Client.return (Error (Error.Decode_error msg)))
          else
            Client.return
              (Error (Error.parse_api_error ~status:resp.status resp.body)))

  let health client =
    execute Health.response_of_json (Request.health ~base_url:client.base_url ())

  let airports client ?limit ~q () =
    execute Airport.list_of_json
      (Request.airports ~base_url:client.base_url ?api_key:client.api_key ?limit
         ~q ())

  let one_way client req =
    execute Fare_search_response.of_json
      (Request.one_way ~base_url:client.base_url ?api_key:client.api_key req)

  let round_trip client req =
    execute Fare_search_response.of_json
      (Request.round_trip ~base_url:client.base_url ?api_key:client.api_key req)

  let search client req =
    execute Search.response_of_json
      (Request.search ~base_url:client.base_url ?api_key:client.api_key req)

  let cheapest_dates client req =
    execute Cheapest_dates.response_of_json
      (Request.cheapest_dates ~base_url:client.base_url ?api_key:client.api_key
         req)

  let booking_links client req =
    execute Booking_links.response_of_json
      (Request.booking_links ~base_url:client.base_url ?api_key:client.api_key
         req)
end
