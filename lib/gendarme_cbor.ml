open Gendarme
[%%target.Cbor CBOR.Simple.t]

module%encoder M = struct
  let rec marshal : type a. ?v:a -> a ty -> t = fun ?v ty -> match%marshaller ty () with
    | Int -> `Int (get ?v ty)
    | Float -> `Float (get ?v ty)
    | String -> `Text (get ?v ty)
    | Bool -> `Bool (get ?v ty)
    | List a -> `Array (get ?v ty |> List.map (fun v -> marshal ~v a))
    | Option a -> get ?v ty |> Option.fold ~none:`Null ~some:(fun v -> marshal ~v a)
    | Empty_list -> `Array []
    | [%tuple] -> `Array [%v]
    | Object o -> `Map (assoc t ?v o |> List.map (fun (k, v) -> (`Text k, unpack v)))
    | Map (a, b) -> `Map (get ?v ty |> List.map (fun (k, v) -> (marshal ~v:k a, marshal ~v b)))

  let rec unmarshal : type a. ?v:t -> a ty -> a = fun ?v ty -> match%unmarshaller ty (), v with
    | Int, Some (`Int i) -> i
    | Int, Some (`Bool b) -> Bool.to_int b
    | Float, Some (`Float f) -> f
    | Float, Some (`Int i) -> Float.of_int i
    | Float, Some (`Bool b) -> Bool.to_float b
    | String, Some (`Text s) -> s
    | String, Some (`Int i) -> Int.to_string i
    | String, Some (`Float f) -> Float.to_string f
    | String, Some (`Bool b) -> Bool.to_string b
    | Bool, Some (`Bool b) -> b
    | List ty, Some (`Array l) -> List.map (fun v -> unmarshal ~v ty) l
    | Empty_list, Some (`Array []) -> []
    | Option _, Some `Null -> None
    | Option ty, Some v -> Some (unmarshal ~v ty)
    | [%tuple], Some (`Array [%v]) -> .
    | Object o, Some (`Map l) -> List.map (fun (k, v) -> match k with
        | `Text s -> (s, pack v)
        | _ -> raise Unimplemented_case) l |> deassoc t o
    | Map (a, b), Some (`Map l) -> List.map (fun (k, v) -> (unmarshal ~v:k a, unmarshal ~v b)) l
end

let encode ?v ty = marshal ?v ty |> CBOR.Simple.encode
let decode ?v = unmarshal ?v:(Option.map CBOR.Simple.decode v)
