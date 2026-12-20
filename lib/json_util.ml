let ( let* ) = Result.bind

let expect_assoc = function
  | `Assoc fields -> Ok fields
  | _ -> Error "expected JSON object"

let expect_list = function
  | `List items -> Ok items
  | _ -> Error "expected JSON array"

let expect_string = function
  | `String s -> Ok s
  | _ -> Error "expected JSON string"

let expect_int = function
  | `Int n -> Ok n
  | _ -> Error "expected JSON integer"

let expect_float = function
  | `Float f -> Ok f
  | `Int n -> Ok (Float.of_int n)
  | `Intlit s -> (
      match Float.of_string_opt s with
      | Some f -> Ok f
      | None -> Error ("expected JSON number, got " ^ s))
  | _ -> Error "expected JSON number"

let expect_bool = function
  | `Bool b -> Ok b
  | _ -> Error "expected JSON boolean"

let decode_list decoder json =
  let* items = expect_list json in
  let rec loop idx acc = function
    | [] -> Ok (List.rev acc)
    | x :: xs -> (
        match decoder x with
        | Ok v -> loop (idx + 1) (v :: acc) xs
        | Error msg ->
            Error (Printf.sprintf "element %d: %s" idx msg))
  in
  loop 0 [] items

let req_field name decoder fields =
  match List.assoc_opt name fields with
  | None -> Error (Printf.sprintf "missing required field '%s'" name)
  | Some v -> (
      match decoder v with
      | Ok x -> Ok x
      | Error msg -> Error (Printf.sprintf "field '%s': %s" name msg))

let opt_field name decoder fields =
  match List.assoc_opt name fields with
  | None | Some `Null -> Ok None
  | Some v -> (
      match decoder v with
      | Ok x -> Ok (Some x)
      | Error msg -> Error (Printf.sprintf "field '%s': %s" name msg))

let opt_kv name encoder = function
  | None -> []
  | Some v -> [ (name, encoder v) ]

let assoc_of_parts parts = `Assoc (List.concat parts)

let string_of_json_opt f = function
  | None -> `Null
  | Some v -> f v

let string_list_to_json xs = `List (List.map (fun s -> `String s) xs)
