open Gendarme
[%%target.Json Yojson.Safe.t]

module%encoder M = struct
  let rec marshal : type a. ?v:a -> a ty -> t = fun ?v ty -> match%marshaller ty () with
    | [%int] -> `Int [%v]
    | [%float] -> `Float [%v]
    | String -> `String (get ?v ty)
    | Bool -> `Bool (get ?v ty)
    | List a -> `List (get ?v ty |> List.map (fun v -> marshal ~v a))
    | Option a -> get ?v ty |> Option.fold ~none:`Null ~some:(fun v -> marshal ~v a)
    | [%tuple] -> `List [%v]
    | Object o -> `Assoc (assoc t ?v o |> List.map (fun (k, v) -> (k, unpack v)))
    | [%map] -> `Assoc [%v]

  let rec unmarshal : type a. ?v:t -> a ty -> a = fun ?v ty -> match%unmarshaller ty (), v with
    | [%int], Some (`Int i) -> i
    | [%int], Some (`Bool b) -> Bool.to_int b
    | [%float], Some (`Float f) -> f
    | [%float], Some (`Int i) -> Float.of_int i
    | [%float], Some (`Bool b) -> Bool.to_float b
    | String, Some (`String s) -> s
    | String, Some (`Int i) -> Int.to_string i
    | String, Some (`Float f) -> Float.to_string f
    | String, Some (`Bool b) -> Bool.to_string b
    | Bool, Some (`Bool b) -> b
    | List ty, Some (`List l) -> List.map (fun v -> unmarshal ~v ty) l
    | Option _, Some `Null -> None
    | Option ty, Some v -> Some (unmarshal ~v ty)
    | [%tuple], Some (`List [%v]) -> .
    | Object o, Some (`Assoc l) -> List.map (fun (k, v) -> (k, pack v)) l |> deassoc t o
    | [%map], Some (`Assoc [%v]) -> .
end

let encode ?v ty = marshal ?v ty |> Yojson.Safe.to_string
let decode ?v = unmarshal ?v:(Option.map Yojson.Safe.from_string v)
