open Gendarme
[%%target.Sexp Sexplib.Type.t]

let format_pair (k, v) = Sexplib.Type.(List [Atom k; v])
let extract_pair = function
  | Sexplib.Type.List [Atom k; v] -> (k, v)
  | _ -> raise Type_error

module%encoder M = struct
  let rec marshal : type a. ?v:a -> a ty -> t = fun ?v ty -> match%marshaller ty () with
    | (Int | Int32 | Int64 | Uint32 | Uint64 | Float | Float32 | String | Bool) ->
        Atom (get ?v ty |> to_string ty)
    | List a -> List (get ?v ty |> List.map (fun v -> marshal ~v a))
    | Option a ->
        get ?v ty |> Option.fold ~none:(Sexplib.Type.List []) ~some:(fun v -> marshal ~v a)
    | [%tuple] -> List [%v]
    | Object o -> List (assoc t ?v o |> List.map (fun (k, v) -> (k, unpack v) |> format_pair))
    | [%map] -> List (List.map format_pair [%v])

  let rec unmarshal : type a. ?v:t -> a ty -> a = fun ?v ty -> match%unmarshaller ty (), v with
    | (Int | Int32 | Int64 | Uint32 | Uint64 | Float | Float32 | String | Bool),
      Some (Atom s) -> of_string ty s
    | List ty, Some (List l) -> List.map (fun v -> unmarshal ~v ty) l
    | Option _, Some (List []) -> None
    | Option ty, Some v -> Some (unmarshal ~v ty)
    | [%tuple], Some (List [%v]) -> .
    | Object o, Some (List l) ->
        List.map (fun l -> let (k, v) = extract_pair l in (k, pack v)) l |> deassoc t o
end

let encode ?v ty = marshal ?v ty |> Sexplib.Sexp.to_string
let decode ?v = unmarshal ?v:(Option.map Sexplib.Sexp.of_string v)
