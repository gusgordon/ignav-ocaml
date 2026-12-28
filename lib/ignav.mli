(** OCaml client library for the {{:https://ignav.com} Ignav} flight prices and
    booking links REST API.

    {2 Overview}

    This library provides:
    - Strongly typed request builders and JSON codecs matching the Ignav OpenAPI
      contract for all 7 endpoints ([health], [airports], [one-way],
      [round-trip], [search], [cheapest-dates], and [booking-links]).
    - Pure URL and HTTP request builders in {!Request} for custom integrations.
    - Normalized API error envelope parsing and retry guidance in {!Error}.
    - A transport-agnostic client functor {!Make} parameterized over
      {!HTTP_CLIENT}, compatible with Cohttp, Eio, Lwt, Piaf, or synchronous
      test stubs with zero C-library build dependencies.

    See the {{:https://ignav.com/docs/api-reference} Ignav API reference} for
    endpoint details and authentication. *)

(** Default Ignav API origin (["https://ignav.com"]). *)
val default_base_url : string

(** Preferred cabin class for fare and calendar searches. *)
type cabin_class =
  | Economy
  | Premium_economy
  | Business
  | First

val cabin_class_to_string : cabin_class -> string
val cabin_class_of_string : string -> (cabin_class, string) result

(** Inclusive airport-local hour bounds (0 to 23). *)
module Time_range : sig
  type t = {
    earliest_hour : int option;
    latest_hour : int option;
    arrival_earliest_hour : int option;
    arrival_latest_hour : int option;
  }

  val make :
    ?earliest_hour:int ->
    ?latest_hour:int ->
    ?arrival_earliest_hour:int ->
    ?arrival_latest_hour:int ->
    unit ->
    t

  val to_json : t -> Yojson.Safe.t
  val of_json : Yojson.Safe.t -> (t, string) result
end

(** Inclusive departure date window (1 to 31 dates, [YYYY-MM-DD]). *)
module Departure_date_range : sig
  type t = {
    start : string;
    end_ : string;
  }

  val make : start:string -> end_:string -> t
  val to_json : t -> Yojson.Safe.t
  val of_json : Yojson.Safe.t -> (t, string) result
end

(** Whole-trip price quote and verification status. *)
module Price : sig
  type status = Verified | Unverified

  type t = {
    amount : float;
    currency : string;
    status : status;
  }

  val status_to_string : status -> string
  val status_of_string : string -> (status, string) result
  val to_json : t -> Yojson.Safe.t
  val of_json : Yojson.Safe.t -> (t, string) result
end

(** Reported baggage allowance per adult when available. *)
module Baggage_allowance : sig
  type t = {
    carry_on : int option;
    checked : int option;
  }

  val to_json : t -> Yojson.Safe.t
  val of_json : Yojson.Safe.t -> (t, string) result
end

(** Baggage fee pricing status for requested party bag totals. *)
module Baggage_pricing : sig
  type status = Estimated | Reported_included | Unknown

  type t = {
    carry_on_bags : int;
    checked_bags : int;
    status : status;
  }

  val status_to_string : status -> string
  val status_of_string : string -> (status, string) result
  val to_json : t -> Yojson.Safe.t
  val of_json : Yojson.Safe.t -> (t, string) result
end

(** Individual flight segment within a leg. *)
module Segment : sig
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

  val to_json : t -> Yojson.Safe.t
  val of_json : Yojson.Safe.t -> (t, string) result
end

(** Ordered list of flight segments making up one direction or journey leg. *)
module Leg : sig
  type t = {
    carrier : string option;
    duration_minutes : int option;
    segments : Segment.t list;
  }

  val to_json : t -> Yojson.Safe.t
  val of_json : Yojson.Safe.t -> (t, string) result
end

(** Liveness check response for [GET /api/health]. *)
module Health : sig
  type response = {
    ok : bool;
    release : string;
  }

  val response_to_json : response -> Yojson.Safe.t
  val response_of_json : Yojson.Safe.t -> (response, string) result
end

(** Airport IATA lookup result for [GET /api/airports]. *)
module Airport : sig
  type t = {
    code : string;
    name : string;
    city : string;
    country : string;
  }

  val to_json : t -> Yojson.Safe.t
  val of_json : Yojson.Safe.t -> (t, string) result
  val list_of_json : Yojson.Safe.t -> (t list, string) result
end

(** Itinerary returned by one-way and round-trip fare searches. *)
module Itinerary : sig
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

  val to_json : t -> Yojson.Safe.t
  val of_json : Yojson.Safe.t -> (t, string) result
end

(** Shared response shape for [POST /api/fares/one-way] and
    [POST /api/fares/round-trip]. *)
module Fare_search_response : sig
  type t = {
    origin : string;
    destination : string;
    departure_date : string;
    return_date : string option;
    itineraries : Itinerary.t list;
    observed_at : string option;
  }

  val to_json : t -> Yojson.Safe.t
  val of_json : Yojson.Safe.t -> (t, string) result
end

(** Request builder and encoder for [POST /api/fares/one-way]. *)
module One_way : sig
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

  val make :
    ?adults:int ->
    ?children:int ->
    ?infants_in_seat:int ->
    ?infants_on_lap:int ->
    ?cabin_class:cabin_class ->
    ?max_stops:int ->
    ?checked_bags:int ->
    ?carry_on_bags:int ->
    ?max_price:int ->
    ?departure_time_range:Time_range.t ->
    ?airlines_include:string list ->
    ?airlines_exclude:string list ->
    ?allow_mixed_carriers:bool ->
    ?allow_third_party:bool ->
    ?market:string ->
    origin:string ->
    destination:string ->
    departure_date:string ->
    unit ->
    request

  val request_to_json : request -> Yojson.Safe.t
end

(** Request builder and encoder for [POST /api/fares/round-trip]. *)
module Round_trip : sig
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

  val make :
    ?adults:int ->
    ?children:int ->
    ?infants_in_seat:int ->
    ?infants_on_lap:int ->
    ?cabin_class:cabin_class ->
    ?max_stops:int ->
    ?checked_bags:int ->
    ?carry_on_bags:int ->
    ?max_price:int ->
    ?departure_time_range:Time_range.t ->
    ?return_time_range:Time_range.t ->
    ?airlines_include:string list ->
    ?airlines_exclude:string list ->
    ?allow_mixed_carriers:bool ->
    ?allow_third_party:bool ->
    ?market:string ->
    origin:string ->
    destination:string ->
    departure_date:string ->
    return_date:string ->
    unit ->
    request

  val request_to_json : request -> Yojson.Safe.t
end

(** Flexible 1 to 4 leg fare search ([POST /api/fares/search]). *)
module Search : sig
  type leg_input = {
    origin : string;
    destination : string;
    departure_date : string;
    max_stops : int option;
    departure_time_range : Time_range.t option;
  }

  val make_leg_input :
    ?max_stops:int ->
    ?departure_time_range:Time_range.t ->
    origin:string ->
    destination:string ->
    departure_date:string ->
    unit ->
    leg_input

  val leg_input_to_json : leg_input -> Yojson.Safe.t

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

  val make :
    ?legs:leg_input list ->
    ?origin:string ->
    ?destination:string ->
    ?departure_date:string ->
    ?return_date:string ->
    ?max_stops:int ->
    ?departure_time_range:Time_range.t ->
    ?return_time_range:Time_range.t ->
    ?adults:int ->
    ?children:int ->
    ?infants_in_seat:int ->
    ?infants_on_lap:int ->
    ?cabin_class:cabin_class ->
    ?checked_bags:int ->
    ?carry_on_bags:int ->
    ?max_price:int ->
    ?airlines_include:string list ->
    ?airlines_exclude:string list ->
    ?allow_mixed_carriers:bool ->
    ?allow_third_party:bool ->
    ?market:string ->
    unit ->
    request

  val request_to_json : request -> Yojson.Safe.t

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

  val response_of_json : Yojson.Safe.t -> (response, string) result
end

(** Calendar fare comparison across up to 31 departure dates
    ([POST /api/fares/cheapest-dates]). *)
module Cheapest_dates : sig
  type date_status = Priced | No_price

  val date_status_to_string : date_status -> string
  val date_status_of_string : string -> (date_status, string) result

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

  val make :
    ?stay_days:int ->
    ?adults:int ->
    ?children:int ->
    ?infants_in_seat:int ->
    ?infants_on_lap:int ->
    ?cabin_class:cabin_class ->
    ?max_stops:int ->
    ?carry_on_bags:int ->
    ?checked_bags:int ->
    ?max_price:int ->
    ?departure_time_range:Time_range.t ->
    ?return_time_range:Time_range.t ->
    ?market:string ->
    origin:string ->
    destination:string ->
    departure_date_range:Departure_date_range.t ->
    unit ->
    request

  val request_to_json : request -> Yojson.Safe.t

  type response = {
    origin : string;
    destination : string;
    dates : date list;
    observed_at : string option;
  }

  val response_of_json : Yojson.Safe.t -> (response, string) result
end

(** Booking URL lookup ([POST /api/fares/booking-links]). *)
module Booking_links : sig
  type provider_type = Airline | Third_party
  type specificity = Exact_flight | Search_results
  type leg_direction = Outbound | Inbound

  val provider_type_to_string : provider_type -> string
  val provider_type_of_string : string -> (provider_type, string) result
  val specificity_to_string : specificity -> string
  val specificity_of_string : string -> (specificity, string) result
  val leg_direction_to_string : leg_direction -> string
  val leg_direction_of_string : string -> (leg_direction, string) result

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

  (** Union of one-way/round-trip responses and flexible multi-leg responses. *)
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

  (** Preferred lookup using an [ignav_id] returned by a fare search. *)
  val by_id : ?allow_third_party:bool -> ignav_id:string -> unit -> request

  (** Manual lookup by route, date, carrier code, and flight number. *)
  val manual :
    ?return_date:string ->
    ?inbound_carrier_code:string ->
    ?inbound_flight_number:string ->
    ?adults:int ->
    ?children:int ->
    ?infants_in_seat:int ->
    ?infants_on_lap:int ->
    ?market:string ->
    ?allow_third_party:bool ->
    origin:string ->
    destination:string ->
    departure_date:string ->
    outbound_carrier_code:string ->
    outbound_flight_number:string ->
    unit ->
    request

  val request_to_json : request -> Yojson.Safe.t
  val response_of_json : Yojson.Safe.t -> (response, string) result
end

(** Normalized Ignav API error envelope and client error types. *)
module Error : sig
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

  (** Parse a non-2xx HTTP response body into [Api_error] when it matches the
      Ignav error envelope, or [Http_error] otherwise. *)
  val parse_api_error : status:int -> string -> t

  (** Return [true] when retrying with backoff is appropriate per Ignav API
      semantics (e.g. HTTP 503, HTTP 424 [unable_to_complete_request], or
      transport failures). Returns [false] for 4xx client errors, 429
      [monthly_spend_limit_reached], and 424 [unsupported_search]. *)
  val is_retryable : t -> bool

  val to_string : t -> string
end

(** Minimal HTTP request and response representation plus URL helpers. *)
module Http : sig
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

  val method_to_string : meth -> string

  (** RFC 3986 percent-encoding for URL query components. *)
  val percent_encode : string -> string

  (** Join [base_url] (stripping trailing slashes), [path], and optional query
      parameters into a complete URL. *)
  val build_url :
    ?base_url:string -> ?query:(string * string) list -> string -> string
end

(** Pure builders producing {!Http.request} values for the supported endpoints. *)
module Request : sig
  val health : ?base_url:string -> unit -> Http.request

  val airports :
    ?base_url:string ->
    ?api_key:string ->
    ?limit:int ->
    q:string ->
    unit ->
    Http.request

  val one_way :
    ?base_url:string ->
    ?api_key:string ->
    One_way.request ->
    Http.request

  val round_trip :
    ?base_url:string ->
    ?api_key:string ->
    Round_trip.request ->
    Http.request

  val search :
    ?base_url:string ->
    ?api_key:string ->
    Search.request ->
    Http.request

  val cheapest_dates :
    ?base_url:string ->
    ?api_key:string ->
    Cheapest_dates.request ->
    Http.request

  val booking_links :
    ?base_url:string ->
    ?api_key:string ->
    Booking_links.request ->
    Http.request
end

(** Minimal transport interface required by {!Make}. *)
module type HTTP_CLIENT = sig
  type 'a io

  val return : 'a -> 'a io
  val bind : 'a io -> ('a -> 'b io) -> 'b io
  val send : Http.request -> (Http.response, string) result io
end

(** Functor constructing a high-level Ignav API client over any HTTP runtime. *)
module Make (Client : HTTP_CLIENT) : sig
  type t

  val create : ?base_url:string -> ?api_key:string -> unit -> t
  val base_url : t -> string

  val health : t -> (Health.response, Error.t) result Client.io

  val airports :
    t -> ?limit:int -> q:string -> unit -> (Airport.t list, Error.t) result Client.io

  val one_way :
    t -> One_way.request -> (Fare_search_response.t, Error.t) result Client.io

  val round_trip :
    t -> Round_trip.request -> (Fare_search_response.t, Error.t) result Client.io

  val search :
    t -> Search.request -> (Search.response, Error.t) result Client.io

  val cheapest_dates :
    t ->
    Cheapest_dates.request ->
    (Cheapest_dates.response, Error.t) result Client.io

  val booking_links :
    t ->
    Booking_links.request ->
    (Booking_links.response, Error.t) result Client.io
end
