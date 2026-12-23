open Gendarme
[%%target.Toml Otoml.t]

module%encoder M = struct
  let rec marshal : type a. ?v:a -> a ty -> t = fun ?v ty -> match%marshaller ty () with
    | [%int] -> TomlInteger [%v]
    | [%float] -> TomlFloat [%v]
    | String -> TomlString (get ?v ty)
    | Bool -> TomlBoolean (get ?v ty)
    | List a -> TomlArray (get ?v ty |> List.map (fun v -> marshal ~v a))
    | Option a -> TomlArray (get ?v ty |> Option.map (fun v -> marshal ~v a) |> Option.to_list)
    | [%tuple] -> TomlArray [%v]
    | Object o -> TomlTable (assoc t ?v o |> List.map (fun (k, v) -> (k, unpack v)))
    | [%map] -> TomlTable [%v]

  let rec unmarshal : type a. ?v:t -> a ty -> a = fun ?v ty -> match%unmarshaller ty (), v with
    | [%int], Some (TomlInteger i) -> i
    | [%int], Some (TomlBoolean b) -> Bool.to_int b
    | [%float], Some (TomlFloat f) -> f
    | [%float], Some (TomlInteger i) -> Float.of_int i
    | [%float], Some (TomlBoolean b) -> Bool.to_float b
    | String, Some (TomlString s) -> s
    | String, Some (TomlInteger i) -> Int.to_string i
    | String, Some (TomlFloat f) -> Float.to_string f
    | String, Some (TomlBoolean b) -> Bool.to_string b
    | Bool, Some (TomlBoolean b) -> b
    | List ty, Some (TomlArray l | TomlTableArray l) -> List.map (fun v -> unmarshal ~v ty) l
    | Option _, Some (TomlArray [] | TomlTableArray []) -> None
    | Option ty, Some (TomlArray [v] | TomlTableArray [v]) -> Some (unmarshal ~v ty)
    | [%tuple], Some (TomlArray [%v]) -> .
    | Object o, Some (TomlTable l | TomlInlineTable l) ->
        List.map (fun (k, v) -> (k, pack v)) l |> deassoc t o
    | [%map], Some (TomlTable [%v] | TomlInlineTable [%v]) -> .
end

(** Our marshaller handles values well, but TOML is table-based, so additional wrapping is
    necessary *)
let table_of_value = function
  | Otoml.TomlTable _ as t -> t
  | v -> Otoml.TomlTable [("__value", v)]

(** Reverse operation *)
let value_of_table = function
  | ("__value", v)::[] -> v
  | t -> Otoml.TomlTable t

let encode ?v ty = marshal ?v ty |> table_of_value |> Otoml.Printer.to_string ~indent_width:0 ~force_table_arrays:true
let decode ?v =
  unmarshal ?v:(Option.map (fun v -> Otoml.(Parser.from_string v |> get_table) |> value_of_table) v)
