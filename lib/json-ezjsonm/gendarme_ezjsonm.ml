open Gendarme
[%%target.Json Ezjsonm.value]

module%encoder M = struct
  let rec marshal : type a. ?v:a -> a ty -> t = fun ?v ty -> match%marshaller ty () with
    | [%int] -> `Float (Float.of_int [%v])
    | [%float] -> `Float [%v]
    | String -> `String (get ?v ty)
    | Bool -> `Bool (get ?v ty)
    | List a -> `A (get ?v ty |> List.map (fun v -> marshal ~v a))
    | Option a -> get ?v ty |> Option.fold ~none:`Null ~some:(fun v -> marshal ~v a)
    | [%tuple] -> `A [%v]
    | Object o -> `O (assoc t ?v o |> List.map (fun (k, v) -> (k, unpack v)))
    | [%map] -> `O [%v]

  let rec unmarshal : type a. ?v:t -> a ty -> a = fun ?v ty -> match%unmarshaller ty (), v with
    | [%int], Some (`Float f) -> Float.to_int f
    | [%int], Some (`Bool b) -> Bool.to_int b
    | [%float], Some (`Float f) -> f
    | [%float], Some (`Bool b) -> Bool.to_float b
    | String, Some (`String s) -> s
    | String, Some (`Float f) -> Float.to_string f
    | String, Some (`Bool b) -> Bool.to_string b
    | Bool, Some (`Bool b) -> b
    | List ty, Some (`A l) -> List.map (fun v -> unmarshal ~v ty) l
    | Option _, Some `Null -> None
    | Option ty, Some v -> Some (unmarshal ~v ty)
    | [%tuple], Some (`A [%v]) -> .
    | Object o, Some (`O l) -> List.map (fun (k, v) -> (k, pack v)) l |> deassoc t o
    | [%map], Some (`O [%v]) -> .
end

let encode ?v ty = marshal ?v ty |> Ezjsonm.value_to_string
let decode ?v = unmarshal ?v:(Option.map Ezjsonm.value_from_string v)
