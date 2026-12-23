(** This module tests the PPX with Alcotest *)

open Alcotest

(** For instrumentation purposes, we alias Yojson for the CSV encoder *)
module Gendarme_csv__json = Gendarme_csv__yojson

(** Because different implementations exist for some encoders, we handle them in a special way by
    abusing the type system. We need to do it here, else the extensible variant cannot be properly
    unified. *)
module type JSON = sig include Gendarme.S module Prelude : sig type Gendarme.encoder += Json end end
module type TOML = sig include Gendarme.S module Prelude : sig type Gendarme.encoder += Toml end end

(** JSON implementations *)
let json = [("Ezjsonm", (module Gendarme_ezjsonm : JSON)); ("Yojson", (module Gendarme_yojson))]

(** TOML implementations *)
let toml_otoml = (module Gendarme_otoml : TOML)
let toml_toml = (module Gendarme_to_ml : TOML)
let toml = [("OTOML", toml_otoml); ("toml", toml_toml)]

(** These compile-time checks allow for easier debugging *)
module _ = struct
  type t1 = int [@@marshal]
  let _ = (t1:int Gendarme.ty)
  type t2 = string [@@marshal]
  let _ = (t2:string Gendarme.ty)
  type t3 = t1 [@@marshal]
  let _ = (t3:int Gendarme.ty)
  type t4 = t2 list [@@marshal]
  let _ = (t4:string list Gendarme.ty)
  type t5 = t4 list [@@marshal]
  let _ = (t5:string list list Gendarme.ty)
  type t6 = int * t2 [@@marshal]
  let _ = (t6:(int * string) Gendarme.ty)
  type t7 = (t6 * t3) list * t5 [@@marshal]
  let _ = (t7:(((int * string) * int) list * string list list) Gendarme.ty)
  type _t = t7
  type t8 = int as 'a [@@marshal]
  let _ = (t8:t8 Gendarme.ty)
end

(** Modularize a test suite *)
let modularize (suite, kind, f) =
  List.map (fun (name, m) -> (suite ^ " (" ^ name ^ ")", kind, f m))

(** A few simple tests with CBOR *)
let test_simple_types_cbor () =
  check string "int>" "\024*" ([%encode.Cbor] ~v:42 Gendarme.int);
  check string "string>" "b42" ([%encode.Cbor] ~v:"42" Gendarme.string);
  check string "bool>" "\245" ([%encode.Cbor] ~v:true Gendarme.bool);
  [%encode.Cbor] ~v:[1.2; 3.4] Gendarme.(list float)
  |> check string "float list>" "\130\251?\243333333\251@\011333333";
  [%decode.Cbor] ~v:"\132\001\002\003\004" Gendarme.(list int)
  |> check (list int) "int list<" [1; 2; 3; 4];
  check string "empty list>" "\128" ([%encode.Cbor] ~v:[] Gendarme.(list int));
  check (list int) "empty list<" [] ([%decode.Cbor] ~v:"\128" Gendarme.(list int));
  let v = [%encode.Cbor] ~v:42 Gendarme.int in
  check (float 1e-8) "int>float" 42. ([%decode.Cbor] ~v Gendarme.float);
  check string "int option 1>" "\024*" ([%encode.Cbor] ~v:(Some 42) Gendarme.(option int));
  check string "int option 2>" "\246" ([%encode.Cbor] ~v:None Gendarme.(option int));
  check (option int) "int option 1<" (Some 42) ([%decode.Cbor] ~v:"\024*" Gendarme.(option int));
  check (option int) "int option 2<" None ([%decode.Cbor] ~v:"\246" Gendarme.(option int));
  [%encode.Cbor] ~v:(1, "b", 3) Gendarme.(triple int string int)
  |> check string "int * string * int>" "\131\001ab\003";
  [%decode.Cbor] ~v:"\131\001ab\003" Gendarme.(triple int string int)
  |> check (triple int string int) "int * string * int<" (1, "b", 3);
  [%encode.Cbor] ~v:[(42, "foo"); (123, "bar")] Gendarme.(pair int string |> list)
  |> check string "(int * string) list 1>" "\130\130\024*cfoo\130\024{cbar";
  [%decode.Cbor] ~v:"\130\130\024*cfoo\130\024{cbar" Gendarme.(pair int string |> list)
  |> check (pair int string |> list) "(int * string) list 1<" [(42, "foo"); (123, "bar")];
  [%encode.Cbor] ~v:[] Gendarme.(pair int string |> list)
  |> check string "(int * string) list 2>" "\128";
  [%decode.Cbor] ~v:"\128" Gendarme.(pair int string |> list)
  |> check (pair int string |> list) "(int * string) list 2<" []

(** A few simple tests with CSV<> *)
let test_simple_types_csv () =
  check string "int>" "42\n" ([%encode.Csv] ~v:42 Gendarme.int);
  check string "string>" "42\n" ([%encode.Csv] ~v:"42" Gendarme.string);
  check string "bool>" "true\n" ([%encode.Csv] ~v:true Gendarme.bool);
  check string "float list>" "1.2\n3.4\n" ([%encode.Csv] ~v:[1.2; 3.4] Gendarme.(list float));
  check (list int) "int list<" [1; 2; 3; 4] ([%decode.Csv] ~v:"1\n2\n3\n4" Gendarme.(list int));
  check string "empty list>" "" ([%encode.Csv] ~v:[] Gendarme.(list int));
  check (list int) "empty list<" [] ([%decode.Csv] ~v:"" Gendarme.(list int));
  let v = [%encode.Csv] ~v:42 Gendarme.int in
  check (float 1e-8) "int>float" 42. ([%decode.Csv] ~v Gendarme.float);
  check string "int option 1>" "42\n" ([%encode.Csv] ~v:(Some 42) Gendarme.(option int));
  check string "int option 2>" "" ([%encode.Csv] ~v:None Gendarme.(option int));
  check (option int) "int option 1<" (Some 42) ([%decode.Csv] ~v:"42" Gendarme.(option int));
  check (option int) "int option 2<" None ([%decode.Csv] ~v:"" Gendarme.(option int));
  [%encode.Csv] ~v:(1, "b", 3) Gendarme.(triple int string int)
  |> check string "int * string * int>" "1,b,3\n";
  [%decode.Csv] ~v:"1,b,3" Gendarme.(triple int string int)
  |> check (triple int string int) "int * string * int<" (1, "b", 3);
  [%encode.Csv] ~v:[(42, "foo"); (123, "bar")] Gendarme.(pair int string |> list)
  |> check string "(int * string) list 1>" "42,foo\n123,bar\n";
  [%decode.Csv] ~v:"42,foo\n123,bar" Gendarme.(pair int string |> list)
  |> check (pair int string |> list) "(int * string) list 1<" [(42, "foo"); (123, "bar")];
  check string "(int * string) list 2>" "" ([%encode.Csv] ~v:[] Gendarme.(pair int string |> list));
  [%decode.Csv] ~v:"" Gendarme.(pair int string |> list)
  |> check (pair int string |> list) "(int * string) list 2<" []

(** A few simple tests with CSV<JSON> *)
let test_simple_types_csv_json () =
  check string "int>" "42\n" ([%encode.Csv.Json] ~v:42 Gendarme.int);
  check string "string>" "42\n" ([%encode.Csv.Json] ~v:"42" Gendarme.string);
  check string "bool>" "true\n" ([%encode.Csv.Json] ~v:true Gendarme.bool);
  check string "float list>" "1.2\n3.4\n" ([%encode.Csv.Json] ~v:[1.2; 3.4] Gendarme.(list float));
  [%decode.Csv.Json] ~v:"1\n2\n3\n4" Gendarme.(list int)
  |> check (list int) "int list<" [1; 2; 3; 4];
  check string "empty list>" "" ([%encode.Csv.Json] ~v:[] Gendarme.(list int));
  check (list int) "empty list<" [] ([%decode.Csv.Json] ~v:"" Gendarme.(list int));
  let v = [%encode.Csv.Json] ~v:42 Gendarme.int in
  [%decode.Csv.Json] ~v Gendarme.float |> check (float 1e-8) "int>float" 42.;
  check string "int option 1>" "42\n" ([%encode.Csv.Json] ~v:(Some 42) Gendarme.(option int));
  check string "int option 2>" "" ([%encode.Csv.Json] ~v:None Gendarme.(option int));
  check (option int) "int option 1<" (Some 42) ([%decode.Csv.Json] ~v:"42" Gendarme.(option int));
  check (option int) "int option 2<" None ([%decode.Csv.Json] ~v:"" Gendarme.(option int));
  [%encode.Csv.Json] ~v:(1, "b", 3) Gendarme.(triple int string int)
  |> check string "int * string * int>" "1,b,3\n";
  [%decode.Csv.Json] ~v:"1,b,3" Gendarme.(triple int string int)
  |> check (triple int string int) "int * string * int<" (1, "b", 3);
  [%encode.Csv.Json] ~v:[(42, "foo"); (123, "bar")] Gendarme.(pair int string |> list)
  |> check string "(int * string) list 1>" "42,foo\n123,bar\n";
  [%decode.Csv.Json] ~v:"42,foo\n123,bar" Gendarme.(pair int string |> list)
  |> check (pair int string |> list) "(int * string) list 1<" [(42, "foo"); (123, "bar")];
  [%encode.Csv.Json] ~v:[] Gendarme.(pair int string |> list)
  |> check string "(int * string) list 2>" "";
  [%decode.Csv.Json] ~v:"" Gendarme.(pair int string |> list)
  |> check (pair int string |> list) "(int * string) list 2<" []

(** A few simple tests with CSV<YAML> *)
let test_simple_types_csv_yaml () =
  check string "int>" "42\n" ([%encode.Csv.Yaml] ~v:42 Gendarme.int);
  check string "string>" "42\n" ([%encode.Csv.Yaml] ~v:"42" Gendarme.string);
  check string "bool>" "true\n" ([%encode.Csv.Yaml] ~v:true Gendarme.bool);
  check string "float list>" "1.2\n3.4\n" ([%encode.Csv.Yaml] ~v:[1.2; 3.4] Gendarme.(list float));
  [%decode.Csv.Yaml] ~v:"1\n2\n3\n4" Gendarme.(list int)
  |> check (list int) "int list<" [1; 2; 3; 4];
  check string "empty list>" "" ([%encode.Csv.Yaml] ~v:[] Gendarme.(list int));
  check (list int) "empty list<" [] ([%decode.Csv.Yaml] ~v:"" Gendarme.(list int));
  let v = [%encode.Csv.Yaml] ~v:42 Gendarme.int in
  check (float 1e-8) "int>float" 42. ([%decode.Csv.Yaml] ~v Gendarme.float);
  check string "int option 1>" "42\n" ([%encode.Csv.Yaml] ~v:(Some 42) Gendarme.(option int));
  check string "int option 2>" "" ([%encode.Csv.Yaml] ~v:None Gendarme.(option int));
  check (option int) "int option 1<" (Some 42) ([%decode.Csv.Yaml] ~v:"42" Gendarme.(option int));
  check (option int) "int option 2<" None ([%decode.Csv.Yaml] ~v:"" Gendarme.(option int));
  [%encode.Csv.Yaml] ~v:(1, "b", 3) Gendarme.(triple int string int)
  |> check string "int * string * int>" "1,b,3\n";
  [%decode.Csv.Yaml] ~v:"1,b,3" Gendarme.(triple int string int)
  |> check (triple int string int) "int * string * int<" (1, "b", 3);
  [%encode.Csv.Yaml] ~v:[(42, "foo"); (123, "bar")] Gendarme.(pair int string |> list)
  |> check string "(int * string) list 1>" "42,foo\n123,bar\n";
  [%decode.Csv.Yaml] ~v:"42,foo\n123,bar" Gendarme.(pair int string |> list)
  |> check (pair int string |> list) "(int * string) list 1<" [(42, "foo"); (123, "bar")];
  [%encode.Csv.Yaml] ~v:[] Gendarme.(pair int string |> list)
  |> check string "(int * string) list 2>" "";
  [%decode.Csv.Yaml] ~v:"" Gendarme.(pair int string |> list)
  |> check (pair int string |> list) "(int * string) list 2<" []

(** A few simple tests with JSON *)
let test_simple_types_json (module Gendarme_json : JSON) () =
  check string "int>" "42" ([%encode.Json] ~v:42 Gendarme.int);
  check string "string>" "\"42\"" ([%encode.Json] ~v:"42" Gendarme.string);
  check string "bool>" "true" ([%encode.Json] ~v:true Gendarme.bool);
  check string "float list>" "[1.2,3.4]" ([%encode.Json] ~v:[1.2; 3.4] Gendarme.(list float));
  check (list int) "int list<" [1; 2; 3; 4] ([%decode.Json] ~v:"[1,2,3,4]" Gendarme.(list int));
  check string "empty list>" "[]" ([%encode.Json] ~v:[] Gendarme.(list int));
  check (list int) "empty list<" [] ([%decode.Json] ~v:"[]" Gendarme.(list int));
  let v = [%encode.Json] ~v:42 Gendarme.int in
  check (float 1e-8) "int>float" 42. ([%decode.Json] ~v Gendarme.float);
  check string "int option 1>" "42" ([%encode.Json] ~v:(Some 42) Gendarme.(option int));
  check string "int option 2>" "null" ([%encode.Json] ~v:None Gendarme.(option int));
  check (option int) "int option 1<" (Some 42) ([%decode.Json] ~v:"42" Gendarme.(option int));
  check (option int) "int option 2<" None ([%decode.Json] ~v:"null" Gendarme.(option int));
  [%encode.Json] ~v:(1, "b", 3) Gendarme.(triple int string int)
  |> check string "int * string * int>" "[1,\"b\",3]";
  [%decode.Json] ~v:"[1,\"b\",3]" Gendarme.(triple int string int)
  |> check (triple int string int) "int * string * int<" (1, "b", 3);
  [%encode.Json] ~v:[(42, "foo"); (123, "bar")] Gendarme.(pair int string |> list)
  |> check string "(int * string) list 1>" "[[42,\"foo\"],[123,\"bar\"]]";
  [%decode.Json] ~v:"[[42,\"foo\"],[123,\"bar\"]]" Gendarme.(pair int string |> list)
  |> check (pair int string |> list) "(int * string) list 1<" [(42, "foo"); (123, "bar")];
  [%encode.Json] ~v:[] Gendarme.(pair int string |> list)
  |> check string "(int * string) list 2>" "[]";
  [%decode.Json] ~v:"[]" Gendarme.(pair int string |> list)
  |> check (pair int string |> list) "(int * string) list 2<" []

(** A few simple tests with MessagePack *)
let test_simple_types_msgpack () =
  check string "int>" "*" ([%encode.Msgpack] ~v:42 Gendarme.int);
  check string "string>" "\16242" ([%encode.Msgpack] ~v:"42" Gendarme.string);
  check string "bool>" "\195" ([%encode.Msgpack] ~v:true Gendarme.bool);
  [%encode.Msgpack] ~v:[1.2; 3.4] Gendarme.(list float)
  |> check string "float list>" "\146\203?\243333333\203@\011333333";
  [%decode.Msgpack] ~v:"\148\001\002\003\004" Gendarme.(list int)
  |> check (list int) "int list<" [1; 2; 3; 4];
  check string "empty list>" "\144" ([%encode.Msgpack] ~v:[] Gendarme.(list int));
  check (list int) "empty list<" [] ([%decode.Msgpack] ~v:"\144" Gendarme.(list int));
  let v = [%encode.Msgpack] ~v:42 Gendarme.int in
  check (float 1e-8) "int>float" 42. ([%decode.Msgpack] ~v Gendarme.float);
  check string "int option 1>" "*" ([%encode.Msgpack] ~v:(Some 42) Gendarme.(option int));
  check string "int option 2>" "\192" ([%encode.Msgpack] ~v:None Gendarme.(option int));
  check (option int) "int option 1<" (Some 42) ([%decode.Msgpack] ~v:"*" Gendarme.(option int));
  check (option int) "int option 2<" None ([%decode.Msgpack] ~v:"\192" Gendarme.(option int));
  [%encode.Msgpack] ~v:(1, "b", 3) Gendarme.(triple int string int)
  |> check string "int * string * int>" "\147\001\161b\003";
  [%decode.Msgpack] ~v:"\147\001\161b\003" Gendarme.(triple int string int)
  |> check (triple int string int) "int * string * int<" (1, "b", 3);
  [%encode.Msgpack] ~v:[(42, "foo"); (123, "bar")] Gendarme.(pair int string |> list)
  |> check string "(int * string) list 1>" "\146\146*\163foo\146{\163bar";
  [%decode.Msgpack] ~v:"\146\146*\163foo\146{\163bar" Gendarme.(pair int string |> list)
  |> check (pair int string |> list) "(int * string) list 1<" [(42, "foo"); (123, "bar")];
  [%encode.Msgpack] ~v:[] Gendarme.(pair int string |> list)
  |> check string "(int * string) list 2>" "\144";
  [%decode.Msgpack] ~v:"\144" Gendarme.(pair int string |> list)
  |> check (pair int string |> list) "(int * string) list 2<" []

(** A few simple tests with S-Expressions *)
let test_simple_types_sexp () =
  check string "int>" "42" ([%encode.Sexp] ~v:42 Gendarme.int);
  check string "string>" "42" ([%encode.Sexp] ~v:"42" Gendarme.string);
  check string "bool>" "true" ([%encode.Sexp] ~v:true Gendarme.bool);
  check string "float list>" "(1.2 3.4)" ([%encode.Sexp] ~v:[1.2; 3.4] Gendarme.(list float));
  check (list int) "int list<" [1; 2; 3; 4] ([%decode.Sexp] ~v:"(1 2 3 4)" Gendarme.(list int));
  check string "empty list>" "()" ([%encode.Sexp] ~v:[] Gendarme.(list int));
  check (list int) "empty list<" [] ([%decode.Sexp] ~v:"()" Gendarme.(list int));
  let v = [%encode.Sexp] ~v:42 Gendarme.int in
  check (float 1e-8) "int>float" 42. ([%decode.Sexp] ~v Gendarme.float);
  check string "int option 1>" "42" ([%encode.Sexp] ~v:(Some 42) Gendarme.(option int));
  check string "int option 2>" "()" ([%encode.Sexp] ~v:None Gendarme.(option int));
  check (option int) "int option 1<" (Some 42) ([%decode.Sexp] ~v:"42" Gendarme.(option int));
  check (option int) "int option 2<" None ([%decode.Sexp] ~v:"()" Gendarme.(option int));
  [%encode.Sexp] ~v:(1, "b", 3) Gendarme.(triple int string int)
  |> check string "int * string * int>" "(1 b 3)";
  [%decode.Sexp] ~v:"(1 b 3)" Gendarme.(triple int string int)
  |> check (triple int string int) "int * string * int<" (1, "b", 3);
  [%encode.Sexp] ~v:[(42, "foo"); (123, "bar")] Gendarme.(pair int string |> list)
  |> check string "(int * string) list 1>" "((42 foo)(123 bar))";
  [%decode.Sexp] ~v:"((42 foo)(123 bar))" Gendarme.(pair int string |> list)
  |> check (pair int string |> list) "(int * string) list 1<" [(42, "foo"); (123, "bar")];
  [%encode.Sexp] ~v:[] Gendarme.(pair int string |> list)
  |> check string "(int * string) list 2>" "()";
  [%decode.Sexp] ~v:"()" Gendarme.(pair int string |> list)
  |> check (pair int string |> list) "(int * string) list 2<" []

(** A few simple tests with TOML *)
let test_simple_types_toml ((module Gendarme_toml : TOML) as m) () =
  check string "int>" "__value = 42\n" ([%encode.Toml] ~v:42 Gendarme.int);
  check string "string>" "__value = \"42\"\n" ([%encode.Toml] ~v:"42" Gendarme.string);
  check string "bool>" "__value = true\n" ([%encode.Toml] ~v:true Gendarme.bool);
  let v = if m == toml_toml then "__value = [1.2, 3.4]\n" else "__value = [1.20, 3.40]\n" in
  [%encode.Toml] ~v:[1.2; 3.4] Gendarme.(list float) |> check string "float list>" v;
  [%decode.Toml] ~v:"__value=[1,2,3,4]" Gendarme.(list int)
  |> check (list int) "int list<" [1; 2; 3; 4];
  check string "empty list>" "__value = []\n" ([%encode.Toml] ~v:[] Gendarme.(list int));
  check (list int) "empty list<" [] ([%decode.Toml] ~v:"__value=[]" Gendarme.(list int));
  let v = [%encode.Toml] ~v:42 Gendarme.int in
  check (float 1e-8) "int>float" 42. ([%decode.Toml] ~v Gendarme.float);
  [%encode.Toml] ~v:(Some 42) Gendarme.(option int)
  |> check string "int option 1>" "__value = [42]\n";
  check string "int option 2>" "__value = []\n" ([%encode.Toml] ~v:None Gendarme.(option int));
  [%decode.Toml] ~v:"__value = [42]" Gendarme.(option int)
  |> check (option int) "int option 1<" (Some 42);
  check (option int) "int option 2<" None ([%decode.Toml] ~v:"__value=[]" Gendarme.(option int));
  (* The tuple tests are unfortunately subject to the TOML module’s limitations *)
  let v = if m == toml_toml then "__value = [[1], [\"b\"], [3]]\n"
                            else "__value = [1, \"b\", 3]\n" in
  [%encode.Toml] ~v:(1, "b", 3) Gendarme.(triple int string int)
  |> check string "int * string * int>" v;
  [%decode.Toml] ~v Gendarme.(triple int string int)
  |> check (triple int string int) "int * string * int<" (1, "b", 3);
  let v = if m == toml_toml then "__value = [[[42], [\"foo\"]], [[123], [\"bar\"]]]\n"
                            else "__value = [[42, \"foo\"], [123, \"bar\"]]\n" in
  [%encode.Toml] ~v:[(42, "foo"); (123, "bar")] Gendarme.(pair int string |> list)
  |> check string "(int * string) list 1>" v;
  [%decode.Toml] ~v Gendarme.(pair int string |> list)
  |> check (pair int string |> list) "(int * string) list 1<" [(42, "foo"); (123, "bar")];
  [%encode.Toml] ~v:[] Gendarme.(pair int string |> list)
  |> check string "(int * string) list 2>" "__value = []\n";
  [%decode.Toml] ~v:"__value = []" Gendarme.(pair int string |> list)
  |> check (pair int string |> list) "(int * string) list 2<" []

(** A few simple tests with YAML *)
let test_simple_types_yaml () =
  check string "int>" "42\n" ([%encode.Yaml] ~v:42 Gendarme.int);
  check string "string>" "\"42\"\n" ([%encode.Yaml] ~v:"42" Gendarme.string);
  check string "bool>" "true\n" ([%encode.Yaml] ~v:true Gendarme.bool);
  check string "float list>" "- 1.2\n- 3.4\n" ([%encode.Yaml] ~v:[1.2; 3.4] Gendarme.(list float));
  check (list int) "int list<" [1; 2; 3; 4] ([%decode.Yaml] ~v:"[1,2,3,4]" Gendarme.(list int));
  check string "empty list>" "[]\n" ([%encode.Yaml] ~v:[] Gendarme.(list int));
  check (list int) "empty list<" [] ([%decode.Yaml] ~v:"[]" Gendarme.(list int));
  let v = [%encode.Yaml] ~v:42 Gendarme.int in
  check (float 1e-8) "int>float" 42. ([%decode.Yaml] ~v Gendarme.float);
  check string "int option 1>" "42\n" ([%encode.Yaml] ~v:(Some 42) Gendarme.(option int));
  check string "int option 2>" "\n" ([%encode.Yaml] ~v:None Gendarme.(option int));
  check (option int) "int option 1<" (Some 42) ([%decode.Yaml] ~v:"42" Gendarme.(option int));
  check (option int) "int option 2<" None ([%decode.Yaml] ~v:"null" Gendarme.(option int));
  [%encode.Yaml] ~v:(1, "b", 3) Gendarme.(triple int string int)
  |> check string "int * string * int>" "- 1\n- b\n- 3\n";
  [%decode.Yaml] ~v:"- 1\n- b\n- 3" Gendarme.(triple int string int)
  |> check (triple int string int) "int * string * int<" (1, "b", 3);
  [%encode.Yaml] ~v:[(42, "foo"); (123, "bar")] Gendarme.(pair int string |> list)
  |> check string "(int * string) list 1>" "- - 42\n  - foo\n- - 123\n  - bar\n";
  [%decode.Yaml] ~v:"- - 42\n  - foo\n- - 123\n  - bar" Gendarme.(pair int string |> list)
  |> check (pair int string |> list) "(int * string) list 1<" [(42, "foo"); (123, "bar")];
  [%encode.Yaml] ~v:[] Gendarme.(pair int string |> list)
  |> check string "(int * string) list 2>" "[]\n";
  [%decode.Yaml] ~v:"[]" Gendarme.(pair int string |> list)
  |> check (pair int string |> list) "(int * string) list 2<" []

(** A few number tests with CBOR *)
let test_numbers_cbor () =
  check string "int32 1>" "\024*" ([%encode.Cbor] ~v:42l Gendarme.int32);
  check string "int32 2>" " " ([%encode.Cbor] ~v:(-1l) Gendarme.int32);
  check string "int64 1>" "\024*" ([%encode.Cbor] ~v:42L Gendarme.int64);
  check string "int64 2>" " " ([%encode.Cbor] ~v:(-1L) Gendarme.int64);
  check string "uint32 1>" "\024*" ([%encode.Cbor] ~v:42l Gendarme.uint32);
  check string "uint32 2>" "\026\255\255\255\255" ([%encode.Cbor] ~v:(-1l) Gendarme.uint32);
  check string "uint64 1>" "\024*" ([%encode.Cbor] ~v:42L Gendarme.uint64);
  (* [uint64 2>] cannot be performed, as the underlying library has no uint64 support *)
  [%encode.Cbor] ~v:1095069860l Gendarme.float32
  |> check string "float32>" "\251@(\174\020\128\000\000\000";
  check string "int32 m>" "\161\001\024*" ([%encode.Cbor] ~v:[(1l, 42)] Gendarme.(map int32 int));
  check int32 "int32 1<" 42l ([%decode.Cbor] ~v:"\024*" Gendarme.int32);
  check int32 "int32 2<" (-1l) ([%decode.Cbor] ~v:" " Gendarme.int32);
  check int64 "int64 1<" 42L ([%decode.Cbor] ~v:"\024*" Gendarme.int64);
  check int64 "int64 2<" (-1L) ([%decode.Cbor] ~v:" " Gendarme.int64);
  check int32 "uint32 1<" 42l ([%decode.Cbor] ~v:"\024*" Gendarme.uint32);
  check int32 "uint32 2<" (-1l) ([%decode.Cbor] ~v:"\026\255\255\255\255" Gendarme.uint32);
  check int64 "uint64 1<" 42L ([%decode.Cbor] ~v:"\024*" Gendarme.uint64);
  (* [uint64 2<] cannot be performed, as the underlying library has no uint64 support *)
  [%decode.Cbor] ~v:"\251@(\174\020\128\000\000\000" Gendarme.float32
  |> check int32 "float32<" 1095069860l;
  [%decode.Cbor] ~v:"\161\001\024*" Gendarme.(map int32 int)
  |> check (list (pair int32 int)) "int32 m<" [(1l, 42)]

(** A few number tests with CSV<> *)
let test_numbers_csv () =
  check string "int32 1>" "42\n" ([%encode.Csv] ~v:42l Gendarme.int32);
  check string "int32 2>" "-1\n" ([%encode.Csv] ~v:(-1l) Gendarme.int32);
  check string "int64 1>" "42\n" ([%encode.Csv] ~v:42L Gendarme.int64);
  check string "int64 2>" "-1\n" ([%encode.Csv] ~v:(-1L) Gendarme.int64);
  check string "uint32 1>" "42\n" ([%encode.Csv] ~v:42l Gendarme.uint32);
  check string "uint32 2>" "4294967295\n" ([%encode.Csv] ~v:(-1l) Gendarme.uint32);
  check string "uint64 1>" "42\n" ([%encode.Csv] ~v:42L Gendarme.uint64);
  (* [uint64 2>] cannot be performed, as the underlying library has no uint64 support *)
  String.sub ([%encode.Csv] ~v:1095069860l Gendarme.float32) 0 5
  |> check string "float32>" "12.34";
  check string "int32 m>" "1\n42\n" ([%encode.Csv] ~v:[(1l, 42)] Gendarme.(map int32 int));
  check int32 "int32 1<" 42l ([%decode.Csv] ~v:"42" Gendarme.int32);
  check int32 "int32 2<" (-1l) ([%decode.Csv] ~v:"-1" Gendarme.int32);
  check int64 "int64 1<" 42L ([%decode.Csv] ~v:"42" Gendarme.int64);
  check int64 "int64 2<" (-1L) ([%decode.Csv] ~v:"-1" Gendarme.int64);
  check int32 "uint32 1<" 42l ([%decode.Csv] ~v:"42" Gendarme.uint32);
  check int32 "uint32 2<" (-1l) ([%decode.Csv] ~v:"4294967295" Gendarme.uint32);
  check int64 "uint64 1<" 42L ([%decode.Csv] ~v:"42" Gendarme.uint64);
  (* [uint64 2<] cannot be performed, as the underlying library has no uint64 support *)
  check int32 "float32<" 1095069860l ([%decode.Csv] ~v:"12.34" Gendarme.float32);
  [%decode.Csv] ~v:"1\n42" Gendarme.(map int32 int)
  |> check (list (pair int32 int)) "int32 m<" [(1l, 42)]

(** A few number tests with CSV<JSON> *)
let test_numbers_csv_json () =
  check string "int32 1>" "42\n" ([%encode.Csv.Json] ~v:42l Gendarme.int32);
  check string "int32 2>" "-1\n" ([%encode.Csv.Json] ~v:(-1l) Gendarme.int32);
  check string "int64 1>" "42\n" ([%encode.Csv.Json] ~v:42L Gendarme.int64);
  check string "int64 2>" "-1\n" ([%encode.Csv.Json] ~v:(-1L) Gendarme.int64);
  check string "uint32 1>" "42\n" ([%encode.Csv.Json] ~v:42l Gendarme.uint32);
  check string "uint32 2>" "4294967295\n" ([%encode.Csv.Json] ~v:(-1l) Gendarme.uint32);
  check string "uint64 1>" "42\n" ([%encode.Csv.Json] ~v:42L Gendarme.uint64);
  (* [uint64 2>] cannot be performed, as the underlying library has no uint64 support *)
  String.sub ([%encode.Csv.Json] ~v:1095069860l Gendarme.float32) 0 5
  |> check string "float32>" "12.34";
  check string "int32 m>" "1\n42\n" ([%encode.Csv.Json] ~v:[(1l, 42)] Gendarme.(map int32 int));
  check int32 "int32 1<" 42l ([%decode.Csv.Json] ~v:"42\n" Gendarme.int32);
  check int32 "int32 2<" (-1l) ([%decode.Csv.Json] ~v:"-1\n" Gendarme.int32);
  check int64 "int64 1<" 42L ([%decode.Csv.Json] ~v:"42\n" Gendarme.int64);
  check int64 "int64 2<" (-1L) ([%decode.Csv.Json] ~v:"-1\n" Gendarme.int64);
  check int32 "uint32 1<" 42l ([%decode.Csv.Json] ~v:"42\n" Gendarme.uint32);
  check int32 "uint32 2<" (-1l) ([%decode.Csv.Json] ~v:"4294967295\n" Gendarme.uint32);
  check int64 "uint64 1<" 42L ([%decode.Csv.Json] ~v:"42\n" Gendarme.uint64);
  (* [uint64 2<] cannot be performed, as the underlying library has no uint64 support *)
  check int32 "float32<" 1095069860l ([%decode.Csv.Json] ~v:"12.34" Gendarme.float32);
  [%decode.Csv.Json] ~v:"1\n42" Gendarme.(map int32 int)
  |> check (list (pair int32 int)) "int32 m<" [(1l, 42)]

(** A few number tests with JSON *)
let test_numbers_json (module Gendarme_json : JSON) () =
  check string "int32 1>" "42" ([%encode.Json] ~v:42l Gendarme.int32);
  check string "int32 2>" "-1" ([%encode.Json] ~v:(-1l) Gendarme.int32);
  check string "int64 1>" "42" ([%encode.Json] ~v:42L Gendarme.int64);
  check string "int64 2>" "-1" ([%encode.Json] ~v:(-1L) Gendarme.int64);
  check string "uint32 1>" "42" ([%encode.Json] ~v:42l Gendarme.uint32);
  check string "uint32 2>" "4294967295" ([%encode.Json] ~v:(-1l) Gendarme.uint32);
  check string "uint64 1>" "42" ([%encode.Json] ~v:42L Gendarme.uint64);
  (* [uint64 2>] cannot be performed, as the underlying library has no uint64 support *)
  String.sub ([%encode.Json] ~v:1095069860l Gendarme.float32) 0 5
  |> check string "float32>" "12.34";
  check string "int32 m>" "{\"1\":42}" ([%encode.Json] ~v:[(1l, 42)] Gendarme.(map int32 int));
  check int32 "int32 1<" 42l ([%decode.Json] ~v:"42" Gendarme.int32);
  check int32 "int32 2<" (-1l) ([%decode.Json] ~v:"-1" Gendarme.int32);
  check int64 "int64 1<" 42L ([%decode.Json] ~v:"42" Gendarme.int64);
  check int64 "int64 2<" (-1L) ([%decode.Json] ~v:"-1" Gendarme.int64);
  check int32 "uint32 1<" 42l ([%decode.Json] ~v:"42" Gendarme.uint32);
  check int32 "uint32 2<" (-1l) ([%decode.Json] ~v:"4294967295" Gendarme.uint32);
  check int64 "uint64 1<" 42L ([%decode.Json] ~v:"42" Gendarme.uint64);
  (* [uint64 2<] cannot be performed, as the underlying library has no uint64 support *)
  check int32 "float32<" 1095069860l ([%decode.Json] ~v:"12.34" Gendarme.float32);
  [%decode.Json] ~v:"{\"1\":42}" Gendarme.(map int32 int)
  |> check (list (pair int32 int)) "int32 m<" [(1l, 42)]

(** A few number tests with MessagePack *)
let test_numbers_msgpack () =
  check string "int32 1>" "\210\000\000\000*" ([%encode.Msgpack] ~v:42l Gendarme.int32);
  check string "int32 2>" "\210\255\255\255\255" ([%encode.Msgpack] ~v:(-1l) Gendarme.int32);
  [%encode.Msgpack] ~v:42L Gendarme.int64
  |> check string "int64 1>" "\211\000\000\000\000\000\000\000*";
  [%encode.Msgpack] ~v:(-1L) Gendarme.int64
  |> check string "int64 2>" "\211\255\255\255\255\255\255\255\255";
  check string "uint32 1>" "\206\000\000\000*" ([%encode.Msgpack] ~v:42l Gendarme.uint32);
  check string "uint32 2>" "\206\255\255\255\255" ([%encode.Msgpack] ~v:(-1l) Gendarme.uint32);
  [%encode.Msgpack] ~v:42L Gendarme.uint64
  |> check string "uint64 1>" "\207\000\000\000\000\000\000\000*";
  [%encode.Msgpack] ~v:(-1L) Gendarme.uint64
  |> check string "uint64 2>" "\207\255\255\255\255\255\255\255\255";
  check string "float32>" "\202AEp\164" ([%encode.Msgpack] ~v:1095069860l Gendarme.float32);
  [%encode.Msgpack] ~v:[(1l, 42)] Gendarme.(map int32 int)
  |> check string "int32 m>" "\129\210\000\000\000\001*";
  check int32 "int32 1<" 42l ([%decode.Msgpack] ~v:"\210\000\000\000*" Gendarme.int32);
  check int32 "int32 2<" (-1l) ([%decode.Msgpack] ~v:"\210\255\255\255\255" Gendarme.int32);
  [%decode.Msgpack] ~v:"\211\000\000\000\000\000\000\000*" Gendarme.int64
  |> check int64 "int64 1<" 42L;
  [%decode.Msgpack] ~v:"\211\255\255\255\255\255\255\255\255" Gendarme.int64
  |> check int64 "int64 2<" (-1L);
  check int32 "uint32 1<" 42l ([%decode.Msgpack] ~v:"\206\000\000\000*" Gendarme.uint32);
  check int32 "uint32 2<" (-1l) ([%decode.Msgpack] ~v:"\206\255\255\255\255" Gendarme.uint32);
  [%decode.Msgpack] ~v:"\207\000\000\000\000\000\000\000*" Gendarme.uint64
  |> check int64 "uint64 1<" 42L;
  [%decode.Msgpack] ~v:"\207\255\255\255\255\255\255\255\255" Gendarme.uint64
  |> check int64 "uint64 2<" (-1L);
  check int32 "float32<" 1095069860l ([%decode.Msgpack] ~v:"\202AEp\164" Gendarme.float32);
  [%decode.Msgpack] ~v:"\129\210\000\000\000\001*" Gendarme.(map int32 int)
  |> check (list (pair int32 int)) "int32 m<" [(1l, 42)]

(** A few number tests with S-Expressions *)
let test_numbers_sexp () =
  check string "int32 1>" "42" ([%encode.Sexp] ~v:42l Gendarme.int32);
  check string "int32 2>" "-1" ([%encode.Sexp] ~v:(-1l) Gendarme.int32);
  check string "int64 1>" "42" ([%encode.Sexp] ~v:42L Gendarme.int64);
  check string "int64 2>" "-1" ([%encode.Sexp] ~v:(-1L) Gendarme.int64);
  check string "uint32 1>" "42" ([%encode.Sexp] ~v:42l Gendarme.uint32);
  check string "uint32 2>" "4294967295" ([%encode.Sexp] ~v:(-1l) Gendarme.uint32);
  check string "uint64 1>" "42" ([%encode.Sexp] ~v:42L Gendarme.uint64);
  (* [uint64 2>] cannot be performed, as the underlying library has no uint64 support *)
  check string "float32>" "12.34" (String.sub ([%encode.Sexp] ~v:1095069860l Gendarme.float32) 0 5);
  check string "int32 m>" "((1 42))" ([%encode.Sexp] ~v:[(1l, 42)] Gendarme.(map int32 int));
  check int32 "int32 1<" 42l ([%decode.Sexp] ~v:"42" Gendarme.int32);
  check int32 "int32 2<" (-1l) ([%decode.Sexp] ~v:"-1" Gendarme.int32);
  check int64 "int64 1<" 42L ([%decode.Sexp] ~v:"42" Gendarme.int64);
  check int64 "int64 2<" (-1L) ([%decode.Sexp] ~v:"-1" Gendarme.int64);
  check int32 "uint32 1<" 42l ([%decode.Sexp] ~v:"42" Gendarme.uint32);
  check int32 "uint32 2<" (-1l) ([%decode.Sexp] ~v:"4294967295" Gendarme.uint32);
  check int64 "uint64 1<" 42L ([%decode.Sexp] ~v:"42" Gendarme.uint64);
  (* [uint64 2<] cannot be performed, as the underlying library has no uint64 support *)
  check int32 "float32<" 1095069860l ([%decode.Sexp] ~v:"12.34" Gendarme.float32);
  [%decode.Sexp] ~v:"((1 42))" Gendarme.(map int32 int)
  |> check (list (pair int32 int)) "int32 m<" [(1l, 42)]

(** A few number tests with TOML *)
let test_numbers_toml ((module Gendarme_toml : TOML) as m) () =
  check string "int32 1>" "__value = 42\n" ([%encode.Toml] ~v:42l Gendarme.int32);
  check string "int32 2>" "__value = -1\n" ([%encode.Toml] ~v:(-1l) Gendarme.int32);
  check string "int64 1>" "__value = 42\n" ([%encode.Toml] ~v:42L Gendarme.int64);
  check string "int64 2>" "__value = -1\n" ([%encode.Toml] ~v:(-1L) Gendarme.int64);
  check string "uint32 1>" "__value = 42\n" ([%encode.Toml] ~v:42l Gendarme.uint32);
  check string "uint32 2>" "__value = 4294967295\n" ([%encode.Toml] ~v:(-1l) Gendarme.uint32);
  check string "uint64 1>" "__value = 42\n" ([%encode.Toml] ~v:42L Gendarme.uint64);
  (* [uint64 2>] cannot be performed, as the underlying library has no uint64 support *)
  String.sub ([%encode.Toml] ~v:1095069860l Gendarme.float32) 0 15
  |> check string "float32>" "__value = 12.34";
  let v = if m == toml_toml then "1 = 42\n" else "\"1\" = 42\n" in
  check string "int32 m>" v ([%encode.Toml] ~v:[(1l, 42)] Gendarme.(map int32 int));
  check int32 "int32 1<" 42l ([%decode.Toml] ~v:"__value = 42" Gendarme.int32);
  check int32 "int32 2<" (-1l) ([%decode.Toml] ~v:"__value = -1" Gendarme.int32);
  check int64 "int64 1<" 42L ([%decode.Toml] ~v:"__value = 42" Gendarme.int64);
  check int64 "int64 2<" (-1L) ([%decode.Toml] ~v:"__value = -1" Gendarme.int64);
  check int32 "uint32 1<" 42l ([%decode.Toml] ~v:"__value = 42" Gendarme.uint32);
  check int32 "uint32 2<" (-1l) ([%decode.Toml] ~v:"__value = 4294967295" Gendarme.uint32);
  check int64 "uint64 1<" 42L ([%decode.Toml] ~v:"__value = 42" Gendarme.uint64);
  (* [uint64 2<] cannot be performed, as the underlying library has no uint64 support *)
  check int32 "float32<" 1095069860l ([%decode.Toml] ~v:"__value = 12.34" Gendarme.float32);
  (* An implementation bug in the Toml library prevents us to perform the [int32 m<] test *)
  if m != toml_toml then
    check (list (pair int32 int)) "int32 m<" [(1l, 42)] ([%decode.Toml] ~v Gendarme.(map int32 int))

(** A few number tests with YAML *)
let test_numbers_yaml () =
  check string "int32 1>" "42\n" ([%encode.Yaml] ~v:42l Gendarme.int32);
  check string "int32 2>" "-1\n" ([%encode.Yaml] ~v:(-1l) Gendarme.int32);
  check string "int64 1>" "42\n" ([%encode.Yaml] ~v:42L Gendarme.int64);
  check string "int64 2>" "-1\n" ([%encode.Yaml] ~v:(-1L) Gendarme.int64);
  check string "uint32 1>" "42\n" ([%encode.Yaml] ~v:42l Gendarme.uint32);
  check string "uint32 2>" "4294967295\n" ([%encode.Yaml] ~v:(-1l) Gendarme.uint32);
  check string "uint64 1>" "42\n" ([%encode.Yaml] ~v:42L Gendarme.uint64);
  (* [uint64 2>] cannot be performed, as the underlying library has no uint64 support *)
  String.sub ([%encode.Yaml] ~v:1095069860l Gendarme.float32) 0 5
  |> check string "float32>" "12.34" ;
  check string "int32 m>" "\"1\": 42\n" ([%encode.Yaml] ~v:[(1l, 42)] Gendarme.(map int32 int));
  check int32 "int32 1<" 42l ([%decode.Yaml] ~v:"42" Gendarme.int32);
  check int32 "int32 2<" (-1l) ([%decode.Yaml] ~v:"-1" Gendarme.int32);
  check int64 "int64 1<" 42L ([%decode.Yaml] ~v:"42" Gendarme.int64);
  check int64 "int64 2<" (-1L) ([%decode.Yaml] ~v:"-1" Gendarme.int64);
  check int32 "uint32 1<" 42l ([%decode.Yaml] ~v:"42" Gendarme.uint32);
  check int32 "uint32 2<" (-1l) ([%decode.Yaml] ~v:"4294967295" Gendarme.uint32);
  check int64 "uint64 1<" 42L ([%decode.Yaml] ~v:"42" Gendarme.uint64);
  (* [uint64 2>] cannot be performed, as the underlying library has no uint64 support *)
  check int32 "float32<" 1095069860l ([%decode.Yaml] ~v:"12.34" Gendarme.float32);
  [%decode.Yaml] ~v:"\"1\": 42" Gendarme.(map int32 int)
  |> check (list (pair int32 int)) "int32 m<" [(1l, 42)]

(** This module defines interesting cases to check record marshalling *)
module M1' (Gendarme_json : JSON) (Gendarme_toml : TOML) = struct
  include Gendarme_json.Prelude
  include Gendarme_toml.Prelude
  type t1 = { t1_foo: int [@cbor "foo"] [@csv "xxx"] [@csv.json "foo"] [@csv.yaml "bar"]
                          [@json "foo"] [@msgpack "foo"] [@sexp "foo"] [@yaml "foo"] [@toml "foo"] }
            [@@marshal]
  let v1 = { t1_foo = 42 }
  type t2 = { t2_foo: int [@cbor "foo"] [@csv "foo"] [@csv.json "foo"] [@json "foo"];
              t2_bar: float [@csv "bar"] [@csv.json "bar"] [@msgpack "bar"] [@yaml "bar"];
              t3_baz: string [@csv "baz"] [@csv.json "baz"] [@sexp "baz"] [@toml "baz"] }
            [@@marshal]
  let v2 = { t2_foo = 42; t2_bar = 1.1; t3_baz = "foo" }
  type t3 = { t3_foo: int [@cbor "foo"] [@csv "foo"] [@csv.json "foo"] [@json "foo"]
                          [@msgpack "foo"] [@sexp "foo"] [@yaml "foo"] [@toml "foo"];
              t3_bar: float [@cbor "bar"] [@csv "bar"] [@csv.json "bar"] [@json "bar"]
                            [@msgpack "bar"] [@sexp "bar"] [@yaml "bar"] [@toml "bar"] } [@@marshal]
  let v3 = { t3_foo = 42; t3_bar = 1.1 }
  type t4 = { t4_foo: int [@cbor "foo"] [@csv.json "foo"] [@json "foo"] [@msgpack "foo"]
                          [@sexp "foo"] [@yaml "foo"] [@toml "foo"];
              t4_bar: t1 [@cbor "bar"] [@csv.json "bar"] [@json "bar"] [@msgpack "bar"]
                         [@sexp "bar"] [@yaml "bar"] [@toml "bar"] } [@@marshal]
  let v4 = { t4_foo = 42; t4_bar = { t1_foo = 42 } }
  type t5 = { t5_foo: int [@cbor "foo"] [@csv "foo"] [@csv.json "foo"] [@json "foo"]
                          [@msgpack "foo"] [@sexp "foo"] [@yaml "foo"] [@toml "foo"];
              t5_bar: int * string [@cbor "bar"] [@csv "bar"] [@csv.json "bar"] [@json "bar"]
                                   [@msgpack "bar"] [@sexp "bar"] [@yaml "bar"] [@toml "bar"] }
            [@@marshal]
  let v5 = { t5_foo = 42; t5_bar = (1, "bar") }
  let v5' = { t5_foo = 123; t5_bar = (3, "baz") }
end

module M1 = M1' (Gendarme_yojson) (Gendarme_otoml)

(** A few record tests with CBOR *)
let test_records_cbor () =
  check string "t1>" "\161cfoo\024*" M1.([%encode.Cbor] ~v:v1 t1);
  check string "t2>" "\161cfoo\024*" M1.([%encode.Cbor] ~v:v2 t2);
  M1.([%encode.Cbor] ~v:v3 t3)
  |> check string "t3>" "\162cfoo\024*cbar\251?\241\153\153\153\153\153\154";
  M1.([%decode.Cbor] ~v:"\162cfoo\024*cbar\251?\241\153\153\153\153\153\154" t3 = v3)
  |> check bool "t3<" true;
  check string "t4>" "\162cfoo\024*cbar\161cfoo\024*" M1.([%encode.Cbor] ~v:v4 t4);
  check bool "t4<" true M1.([%decode.Cbor] ~v:"\162cfoo\024*cbar\161cfoo\024*" t4 = v4);
  check string "t5>" "\162cfoo\024*cbar\130\001cbar" M1.([%encode.Cbor] ~v:v5 t5);
  check bool "t5<" true M1.([%decode.Cbor] ~v:"\162cfoo\024*cbar\130\001cbar" t5 = v5);
  let cbor = "\130\162cfoo\024*cbar\130\001cbar\162cfoo\024{cbar\130\003cbaz" in
  check string "t5l>" cbor M1.([%encode.Cbor] ~v:[v5; v5'] (Gendarme.list t5));
  check bool "t5l<" true M1.([%decode.Cbor] ~v:cbor (Gendarme.list t5) = [v5; v5']);
  check string "t5l0>" "\128" M1.([%encode.Cbor] ~v:[] (Gendarme.list t5));
  check bool "t5l0<" true M1.([%decode.Cbor] ~v:"\128" (Gendarme.list t5) = [])

(** A few record tests with CSV<> *)
let test_records_csv () =
  check string "t1>" "xxx\n42\n" M1.([%encode.Csv] ~v:v1 t1);
  check string "t2>" "foo,bar,baz\n42,1.1,foo\n" M1.([%encode.Csv] ~v:v2 t2);
  check string "t3>" "foo,bar\n42,1.1\n" M1.([%encode.Csv] ~v:v3 t3);
  check bool "t3<" true M1.([%decode.Csv] ~v:"foo,bar\n42,1.1" t3 = v3);
  (* [t4] and [t5] tests are a type error in the modular CSV encoder, with the very specific
     exception of empty lists *)
  check string "t5l0>" "foo,bar\n" M1.([%encode.Csv] ~v:[] (Gendarme.list t5));
  check bool "t5l0<" true M1.([%decode.Csv] ~v:"foo,bar" (Gendarme.list t5) = [])

(** A few record tests with CSV<JSON> *)
let test_records_csv_json () =
  check string "t1>" "foo\n42\n" M1.([%encode.Csv.Json] ~v:v1 t1);
  (* Just to be extra sure, we make our last CSV<YAML> test here *)
  check string "t1>" "bar\n42\n" M1.([%encode.Csv.Yaml] ~v:v1 t1);
  check string "t2>" "foo,bar,baz\n42,1.1,foo\n" M1.([%encode.Csv.Json] ~v:v2 t2);
  check string "t3>" "foo,bar\n42,1.1\n" M1.([%encode.Csv.Json] ~v:v3 t3);
  check bool "t3<" true M1.([%decode.Csv.Json] ~v:"foo,bar\n42,1.1" t3 = v3);
  check string "t4>" "foo,bar\n42,\"{\"\"foo\"\":42}\"\n" M1.([%encode.Csv.Json] ~v:v4 t4);
  check bool "t4<" true M1.([%decode.Csv.Json] ~v:"foo,bar\n42,\"{\"\"foo\"\":42}\"" t4 = v4);
  check string "t5>" "foo,bar\n42,\"[1,\"\"bar\"\"]\"\n" M1.([%encode.Csv.Json] ~v:v5 t5);
  check bool "t5<" true M1.([%decode.Csv.Json] ~v:"foo,bar\n42,\"[1,\"\"bar\"\"]\"" t5 = v5);
  let csv = "foo,bar\n42,\"[1,\"\"bar\"\"]\"\n123,\"[3,\"\"baz\"\"]\"\n" in
  check string "t5l>" csv M1.([%encode.Csv.Json] ~v:[v5; v5'] (Gendarme.list t5));
  check bool "t5l<" true M1.([%decode.Csv.Json] ~v:csv (Gendarme.list t5) = [v5; v5']);
  check string "t5l0>" "foo,bar\n" M1.([%encode.Csv.Json] ~v:[] (Gendarme.list t5));
  check bool "t5l0<" true M1.([%decode.Csv.Json] ~v:"foo,bar" (Gendarme.list t5) = [])

(** A few record tests with JSON *)
let test_records_json (module Gendarme_json : JSON) () =
  let module M1 = M1' (Gendarme_json) (Gendarme_otoml) in
  check string "t1>" "{\"foo\":42}" M1.([%encode.Json] ~v:v1 t1);
  check string "t2>" "{\"foo\":42}" M1.([%encode.Json] ~v:v2 t2);
  check string "t3>" "{\"foo\":42,\"bar\":1.1}" M1.([%encode.Json] ~v:v3 t3);
  check bool "t3<" true M1.([%decode.Json] ~v:"{\"foo\":42,\"bar\":1.1}" t3 = v3);
  check string "t4>" "{\"foo\":42,\"bar\":{\"foo\":42}}" M1.([%encode.Json] ~v:v4 t4);
  check bool "t4<" true M1.([%decode.Json] ~v:"{\"foo\":42,\"bar\":{\"foo\":42}}" t4 = v4);
  check string "t5>" "{\"foo\":42,\"bar\":[1,\"bar\"]}" M1.([%encode.Json] ~v:v5 t5);
  check bool "t5<" true M1.([%decode.Json] ~v:"{\"foo\":42,\"bar\":[1,\"bar\"]}" t5 = v5);
  let json = "[{\"foo\":42,\"bar\":[1,\"bar\"]},{\"foo\":123,\"bar\":[3,\"baz\"]}]" in
  check string "t5l>" json M1.([%encode.Json] ~v:[v5; v5'] (Gendarme.list t5));
  check bool "t5l<" true M1.([%decode.Json] ~v:json (Gendarme.list t5) = [v5; v5']);
  check string "t5l0>" "[]" M1.([%encode.Json] ~v:[] (Gendarme.list t5));
  check bool "t5l0<" true M1.([%decode.Json] ~v:"[]" (Gendarme.list t5) = [])

(** A few record tests with MessagePack *)
let test_records_msgpack () =
  check string "t1>" "\129\163foo*" M1.([%encode.Msgpack] ~v:v1 t1);
  check string "t2>" "\129\163bar\203?\241\153\153\153\153\153\154" M1.([%encode.Msgpack] ~v:v2 t2);
  M1.([%encode.Msgpack] ~v:v3 t3)
  |> check string "t3>" "\130\163foo*\163bar\203?\241\153\153\153\153\153\154";
  M1.([%decode.Msgpack] ~v:"\130\163foo*\163bar\203?\241\153\153\153\153\153\154" t3 = v3)
  |> check bool "t3<" true;
  check string "t4>" "\130\163foo*\163bar\129\163foo*" M1.([%encode.Msgpack] ~v:v4 t4);
  check bool "t4<" true M1.([%decode.Msgpack] ~v:"\130\163foo*\163bar\129\163foo*" t4 = v4);
  check string "t5>" "\130\163foo*\163bar\146\001\163bar" M1.([%encode.Msgpack] ~v:v5 t5);
  check bool "t5<" true M1.([%decode.Msgpack] ~v:"\130\163foo*\163bar\146\001\163bar" t5 = v5);
  let mp = "\146\130\163foo*\163bar\146\001\163bar\130\163foo{\163bar\146\003\163baz" in
  check string "t5l>" mp M1.([%encode.Msgpack] ~v:[v5; v5'] (Gendarme.list t5));
  check bool "t5l<" true M1.([%decode.Msgpack] ~v:mp (Gendarme.list t5) = [v5; v5']);
  check string "t5l0>" "\144" M1.([%encode.Msgpack] ~v:[] (Gendarme.list t5));
  check bool "t5l0<" true M1.([%decode.Msgpack] ~v:"\144" (Gendarme.list t5) = [])

(** A few record tests with S-Expressions *)
let test_records_sexp () =
  check string "t1>" "((foo 42))" M1.([%encode.Sexp] ~v:v1 t1);
  check string "t2>" "((baz foo))" M1.([%encode.Sexp] ~v:v2 t2);
  check string "t3>" "((foo 42)(bar 1.1))" M1.([%encode.Sexp] ~v:v3 t3);
  check bool "t3<" true M1.([%decode.Sexp] ~v:"((foo 42)(bar 1.1))" t3 = v3);
  check string "t4>" "((foo 42)(bar((foo 42))))" M1.([%encode.Sexp] ~v:v4 t4);
  check bool "t4<" true M1.([%decode.Sexp] ~v:"((foo 42)(bar((foo 42))))" t4 = v4);
  check string "t5>" "((foo 42)(bar(1 bar)))" M1.([%encode.Sexp] ~v:v5 t5);
  check bool "t5<" true M1.([%decode.Sexp] ~v:"((foo 42)(bar(1 bar)))" t5 = v5);
  let sx = "(((foo 42)(bar(1 bar)))((foo 123)(bar(3 baz))))" in
  check string "t5l>" sx M1.([%encode.Sexp] ~v:[v5; v5'] (Gendarme.list t5));
  check bool "t5l<" true M1.([%decode.Sexp] ~v:sx (Gendarme.list t5) = [v5; v5']);
  check string "t5l0>" "()" M1.([%encode.Sexp] ~v:[] (Gendarme.list t5));
  check bool "t5l0<" true M1.([%decode.Sexp] ~v:"()" (Gendarme.list t5) = [])

(** A few record tests with TOML *)
let test_records_toml ((module Gendarme_toml : TOML) as m) () =
  let module M1 = M1' (Gendarme_yojson) (Gendarme_toml) in
  check string "t1>" "foo = 42\n" M1.([%encode.Toml] ~v:v1 t1);
  check string "t2>" "baz = \"foo\"\n" M1.([%encode.Toml] ~v:v2 t2);
  let v = if m == toml_toml then "bar = 1.1\nfoo = 42\n" else "foo = 42\nbar = 1.10\n" in
  check string "t3>" v M1.([%encode.Toml] ~v:v3 t3);
  check bool "t3<" true M1.([%decode.Toml] ~v:"foo=42\nbar=1.1" t3 = v3);
  let v = if m == toml_toml then "foo = 42\n[bar]\nfoo = 42\n"
                            else "foo = 42\n\n[bar]\nfoo = 42\n" in
  check string "t4>" v M1.([%encode.Toml] ~v:v4 t4);
  check bool "t4<" true M1.([%decode.Toml] ~v:"foo=42\n[bar]\nfoo=42" t4 = v4);
  let v = if m == toml_toml then "bar = [[1], [\"bar\"]]\nfoo = 42\n"
                            else "foo = 42\nbar = [1, \"bar\"]\n" in
  check string "t5>" v M1.([%encode.Toml] ~v:v5 t5);
  check bool "t5<" true M1.([%decode.Toml] ~v t5 = v5);
  let toml =
    if m == toml_toml
    then "[[__value]]\nbar = [[1], [\"bar\"]]\nfoo = 42\n\
          [[__value]]\nbar = [[3], [\"baz\"]]\nfoo = 123\n"
    else "\n[[__value]]\nfoo = 42\nbar = [1, \"bar\"]\n\n\
            [[__value]]\nfoo = 123\nbar = [3, \"baz\"]\n" in
  check string "t5l>" toml M1.([%encode.Toml] ~v:[v5; v5'] (Gendarme.list t5));
  check bool "t5l<" true M1.([%decode.Toml] ~v:toml (Gendarme.list t5) = [v5; v5']);
  check string "t5l0>" "__value = []\n" M1.([%encode.Toml] ~v:[] (Gendarme.list t5));
  check bool "t5l0<" true M1.([%decode.Toml] ~v:"__value = []" (Gendarme.list t5) = [])

(** A few record tests with YAML *)
let test_records_yaml () =
  check string "t1>" "foo: 42\n" M1.([%encode.Yaml] ~v:v1 t1);
  check string "t2>" "bar: 1.1\n" M1.([%encode.Yaml] ~v:v2 t2);
  check string "t3>" "foo: 42\nbar: 1.1\n" M1.([%encode.Yaml] ~v:v3 t3);
  check bool "t3<" true M1.([%decode.Yaml] ~v:"{\"foo\":42,\"bar\":1.1}" t3 = v3);
  check string "t4>" "foo: 42\nbar:\n  foo: 42\n" M1.([%encode.Yaml] ~v:v4 t4);
  check bool "t4<" true M1.([%decode.Yaml] ~v:"{\"foo\":42,\"bar\":{\"foo\":42}}" t4 = v4);
  check string "t5>" "foo: 42\nbar:\n- 1\n- bar\n" M1.([%encode.Yaml] ~v:v5 t5);
  check bool "t5<" true M1.([%decode.Yaml] ~v:"{\"foo\":42,\"bar\":[1,\"bar\"]}" t5 = v5);
  let yaml = "- foo: 42\n  bar:\n  - 1\n  - bar\n- foo: 123\n  bar:\n  - 3\n  - baz\n" in
  check string "t5l>" yaml M1.([%encode.Yaml] ~v:[v5; v5'] (Gendarme.list t5));
  check bool "t5l<" true M1.([%decode.Yaml] ~v:yaml (Gendarme.list t5) = [v5; v5']);
  check string "t5l0>" "[]\n" M1.([%encode.Yaml] ~v:[] (Gendarme.list t5));
  check bool "t5l0<" true M1.([%decode.Yaml] ~v:"[]" (Gendarme.list t5) = [])

(** This module defines interesting cases to check variant marshalling *)
module M2' (Gendarme_json : JSON) (Gendarme_toml : TOML) = struct
  include Gendarme_json.Prelude
  include Gendarme_toml.Prelude
  module M1 = M1' (Gendarme_json) (Gendarme_toml)
  type t1 = Foo1 | Bar1 [@@marshal]
  let v1 = Foo1
  let v1' = Bar1
  type t2 = Foo2 | Bar2 of int * string [@@marshal]
  let v2 = Foo2
  let v2' = Bar2 (42, "bar")
  type t3 = Foo3 of t3 list | Bar3 of M1.t5 [@@marshal]
  let v3 = Foo3 [Foo3 []]
  let v3' = Bar3 { t5_foo = 42; t5_bar = (12, "foo") }
  type t4 = { foo4: t2 [@cbor] [@csv] [@csv.json] [@json] [@msgpack] [@sexp] [@yaml] [@toml]
                       [@default Foo2] } [@@marshal]
  let v4 = { foo4 = Foo2 }
  let v4' = { foo4 = Bar2 (2, "foo") }
  type t5 = Foo5 of M1.t1 | Bar5 of M1.t3 [@@marshal]
  let v5 = Foo5 { t1_foo = 1 }
  let v5' = Bar5 { t3_foo = 2; t3_bar = 3.1 }
end

module M2 = M2' (Gendarme_yojson) (Gendarme_otoml)

(** A few variant tests with CBOR *)
let test_variants_cbor () =
  check string "t1 1>" "dFoo1" M2.([%encode.Cbor] ~v:v1 t1);
  check string "t1 2>" "dBar1" M2.([%encode.Cbor] ~v:v1' t1);
  check bool "t1 1<" true M2.([%decode.Cbor] ~v:"dFoo1" t1 = v1);
  check bool "t1 2<" true M2.([%decode.Cbor] ~v:"dBar1" t1 = v1');
  check string "t2 1>" "dFoo2" M2.([%encode.Cbor] ~v:v2 t2);
  check string "t2 2>" "\131dBar2\024*cbar" M2.([%encode.Cbor] ~v:v2' t2);
  check bool "t2 1<" true M2.([%decode.Cbor] ~v:"dFoo2" t2 = v2);
  check bool "t2 2<" true M2.([%decode.Cbor] ~v:"\131dBar2\024*cbar" t2 = v2');
  check string "t3 1>" "\130dFoo3\129\130dFoo3\128" M2.([%encode.Cbor] ~v:v3 t3);
  check string "t3 2>" "\130dBar3\162cfoo\024*cbar\130\012cfoo" M2.([%encode.Cbor] ~v:v3' t3);
  check bool "t3 1<" true M2.([%decode.Cbor] ~v:"\130dFoo3\129\130dFoo3\128" t3 = v3);
  check bool "t3 2<" true M2.([%decode.Cbor] ~v:"\130dBar3\162cfoo\024*cbar\130\012cfoo" t3 = v3');
  check string "t4 1>" "\161dfoo4dFoo2" M2.([%encode.Cbor] ~v:v4 t4);
  check string "t4 2>" "\161dfoo4\131dBar2\002cfoo" M2.([%encode.Cbor] ~v:v4' t4);
  check bool "t4 1<" true M2.([%decode.Cbor] ~v:"\161dfoo4dFoo2" t4 = v4);
  check bool "t4 2<" true M2.([%decode.Cbor] ~v:"\161dfoo4\131dBar2\002cfoo" t4 = v4');
  check string "t5 1>" "\130dFoo5\161cfoo\001" M2.([%encode.Cbor] ~v:v5 t5);
  M2.([%encode.Cbor] ~v:v5' t5)
  |> check string "t5 2>" "\130dBar5\162cfoo\002cbar\251@\b\204\204\204\204\204\205";
  check bool "t5 1<" true M2.([%decode.Cbor] ~v:"\130dFoo5\161cfoo\001" t5 = v5);
  M2.([%decode.Cbor] ~v:"\130dBar5\162cfoo\002cbar\251@\b\204\204\204\204\204\205" t5 = v5')
  |> check bool "t5 2<" true

(** A few variant tests with CSV<> *)
let test_variants_csv () =
  check string "t1 1>" "Foo1\n" M2.([%encode.Csv] ~v:v1 t1);
  check string "t1 2>" "Bar1\n" M2.([%encode.Csv] ~v:v1' t1);
  check bool "t1 1<" true M2.([%decode.Csv] ~v:"Foo1" t1 = v1);
  check bool "t1 2<" true M2.([%decode.Csv] ~v:"Bar1" t1 = v1');
  check string "t2 1>" "Foo2\n" M2.([%encode.Csv] ~v:v2 t2);
  check string "t2 2>" "Bar2,42,bar\n" M2.([%encode.Csv] ~v:v2' t2);
  check bool "t2 1<" true M2.([%decode.Csv] ~v:"Foo2" t2 = v2);
  check bool "t2 2<" true M2.([%decode.Csv] ~v:"Bar2,42,bar" t2 = v2');
  (* [t3] tests are a type error in the modular CSV encoder *)
  check string "t4 1>" "foo4\nFoo2\n" M2.([%encode.Csv] ~v:v4 t4);
  check bool "t4 1<" true M2.([%decode.Csv] ~v:"foo4\nFoo2" t4 = v4)
  (* [t4 2] tests are a type error in the modular CSV encoder *)
  (* [t5] tests are a type error in the modular CSV encoder *)

(** A few variant tests with CSV<JSON> *)
let test_variants_csv_json () =
  check string "t1 1>" "Foo1\n" M2.([%encode.Csv.Json] ~v:v1 t1);
  check string "t1 2>" "Bar1\n" M2.([%encode.Csv.Json] ~v:v1' t1);
  check bool "t1 1<" true M2.([%decode.Csv.Json] ~v:"Foo1" t1 = v1);
  check bool "t1 2<" true M2.([%decode.Csv.Json] ~v:"Bar1" t1 = v1');
  check string "t2 1>" "Foo2\n" M2.([%encode.Csv.Json] ~v:v2 t2);
  check string "t2 2>" "Bar2,42,bar\n" M2.([%encode.Csv.Json] ~v:v2' t2);
  check bool "t2 1<" true M2.([%decode.Csv.Json] ~v:"Foo2" t2 = v2);
  check bool "t2 2<" true M2.([%decode.Csv.Json] ~v:"Bar2,42,bar" t2 = v2');
  check string "t3 1>" "Foo3,\"[[\"\"Foo3\"\",[]]]\"\n" M2.([%encode.Csv.Json] ~v:v3 t3);
  M2.([%encode.Csv.Json] ~v:v3' t3)
  |> check string "t3 2>" "Bar3,\"{\"\"foo\"\":42,\"\"bar\"\":[12,\"\"foo\"\"]}\"\n";
  check bool "t3 1<" true M2.([%decode.Csv.Json] ~v:"Foo3,\"[[\"\"Foo3\"\",[]]]\"" t3 = v3);
  M2.([%decode.Csv.Json] ~v:"Bar3,\"{\"\"foo\"\":42,\"\"bar\"\":[12,\"\"foo\"\"]}\"" t3 = v3')
  |> check bool "t3 2<" true;
  check string "t4 1>" "foo4\nFoo2\n" M2.([%encode.Csv.Json] ~v:v4 t4);
  check string "t4 2>" "foo4\n\"[\"\"Bar2\"\",2,\"\"foo\"\"]\"\n" M2.([%encode.Csv.Json] ~v:v4' t4);
  check bool "t4 1<" true M2.([%decode.Csv.Json] ~v:"foo4\nFoo2" t4 = v4);
  M2.([%decode.Csv.Json] ~v:"foo4\n\"[\"\"Bar2\"\",2,\"\"foo\"\"]\"" t4 = v4')
  |> check bool "t4 2<" true;
  check string "t5 1>" "Foo5,\"{\"\"foo\"\":1}\"\n" M2.([%encode.Csv.Json] ~v:v5 t5);
  M2.([%encode.Csv.Json] ~v:v5' t5)
  |> check string "t5 2>" "Bar5,\"{\"\"foo\"\":2,\"\"bar\"\":3.1}\"\n";
  check bool "t5 1<" true M2.([%decode.Csv.Json] ~v:"Foo5,\"{\"\"foo\"\":1}\"" t5 = v5);
  M2.([%decode.Csv.Json] ~v:"Bar5,\"{\"\"foo\"\":2,\"\"bar\"\":3.1}\"" t5 = v5')
  |> check bool "t5 2<" true

(** A few variant tests with JSON *)
let test_variants_json (module Gendarme_json : JSON) () =
  let module M2 = M2' (Gendarme_json) (Gendarme_otoml) in
  check string "t1 1>" "\"Foo1\"" M2.([%encode.Json] ~v:v1 t1);
  check string "t1 2>" "\"Bar1\"" M2.([%encode.Json] ~v:v1' t1);
  check bool "t1 1<" true M2.([%decode.Json] ~v:"\"Foo1\"" t1 = v1);
  check bool "t1 2<" true M2.([%decode.Json] ~v:"\"Bar1\"" t1 = v1');
  check string "t2 1>" "\"Foo2\"" M2.([%encode.Json] ~v:v2 t2);
  check string "t2 2>" "[\"Bar2\",42,\"bar\"]" M2.([%encode.Json] ~v:v2' t2);
  check bool "t2 1<" true M2.([%decode.Json] ~v:"\"Foo2\"" t2 = v2);
  check bool "t2 2<" true M2.([%decode.Json] ~v:"[\"Bar2\",42,\"bar\"]" t2 = v2');
  check string "t3 1>" "[\"Foo3\",[[\"Foo3\",[]]]]" M2.([%encode.Json] ~v:v3 t3);
  check string "t3 2>" "[\"Bar3\",{\"foo\":42,\"bar\":[12,\"foo\"]}]" M2.([%encode.Json] ~v:v3' t3);
  check bool "t3 1<" true M2.([%decode.Json] ~v:"[\"Foo3\",[[\"Foo3\",[]]]]" t3 = v3);
  M2.([%decode.Json] ~v:"[\"Bar3\",{\"foo\":42,\"bar\":[12,\"foo\"]}]" t3 = v3')
  |> check bool "t3 2<" true;
  check string "t4 1>" "{\"foo4\":\"Foo2\"}" M2.([%encode.Json] ~v:v4 t4);
  check string "t4 2>" "{\"foo4\":[\"Bar2\",2,\"foo\"]}" M2.([%encode.Json] ~v:v4' t4);
  check bool "t4 1<" true M2.([%decode.Json] ~v:"{\"foo4\":\"Foo2\"}" t4 = v4);
  check bool "t4 2<" true M2.([%decode.Json] ~v:"{\"foo4\":[\"Bar2\",2,\"foo\"]}" t4 = v4');
  check string "t5 1>" "[\"Foo5\",{\"foo\":1}]" M2.([%encode.Json] ~v:v5 t5);
  check string "t5 2>" "[\"Bar5\",{\"foo\":2,\"bar\":3.1}]" M2.([%encode.Json] ~v:v5' t5);
  check bool "t5 1<" true M2.([%decode.Json] ~v:"[\"Foo5\",{\"foo\":1}]" t5 = v5);
  check bool "t5 2<" true M2.([%decode.Json] ~v:"[\"Bar5\",{\"foo\":2,\"bar\":3.1}]" t5 = v5')

(** A few variant tests with MessagePack *)
let test_variants_msgpack () =
  check string "t1 1>" "\164Foo1" M2.([%encode.Msgpack] ~v:v1 t1);
  check string "t1 2>" "\164Bar1" M2.([%encode.Msgpack] ~v:v1' t1);
  check bool "t1 1<" true M2.([%decode.Msgpack] ~v:"\164Foo1" t1 = v1);
  check bool "t1 2<" true M2.([%decode.Msgpack] ~v:"\164Bar1" t1 = v1');
  check string "t2 1>" "\164Foo2" M2.([%encode.Msgpack] ~v:v2 t2);
  check string "t2 2>" "\147\164Bar2*\163bar" M2.([%encode.Msgpack] ~v:v2' t2);
  check bool "t2 1<" true M2.([%decode.Msgpack] ~v:"\164Foo2" t2 = v2);
  check bool "t2 2<" true M2.([%decode.Msgpack] ~v:"\147\164Bar2*\163bar" t2 = v2');
  check string "t3 1>" "\146\164Foo3\145\146\164Foo3\144" M2.([%encode.Msgpack] ~v:v3 t3);
  M2.([%encode.Msgpack] ~v:v3' t3)
  |> check string "t3 2>" "\146\164Bar3\130\163foo*\163bar\146\012\163foo";
  check bool "t3 1<" true M2.([%decode.Msgpack] ~v:"\146\164Foo3\145\146\164Foo3\144" t3 = v3);
  M2.([%decode.Msgpack] ~v:"\146\164Bar3\130\163foo*\163bar\146\012\163foo" t3 = v3')
  |> check bool "t3 2<" true;
  check string "t4 1>" "\129\164foo4\164Foo2" M2.([%encode.Msgpack] ~v:v4 t4);
  check string "t4 2>" "\129\164foo4\147\164Bar2\002\163foo" M2.([%encode.Msgpack] ~v:v4' t4);
  check bool "t4 1<" true M2.([%decode.Msgpack] ~v:"\129\164foo4\164Foo2" t4 = v4);
  check bool "t4 2<" true M2.([%decode.Msgpack] ~v:"\129\164foo4\147\164Bar2\002\163foo" t4 = v4');
  check string "t5 1>" "\146\164Foo5\129\163foo\001" M2.([%encode.Msgpack] ~v:v5 t5);
  M2.([%encode.Msgpack] ~v:v5' t5)
  |> check string "t5 2>" "\146\164Bar5\130\163foo\002\163bar\203@\b\204\204\204\204\204\205";
  check bool "t5 1<" true M2.([%decode.Msgpack] ~v:"\146\164Foo5\129\163foo\001" t5 = v5);
  M2.([%decode.Msgpack] ~v:"\146\164Bar5\130\163foo\002\163bar\203@\b\204\204\204\204\204\205" t5
      = v5') |> check bool "t5 2<" true

(** A few variant tests with S-Expressions *)
let test_variants_sexp () =
  check string "t1 1>" "Foo1" M2.([%encode.Sexp] ~v:v1 t1);
  check string "t1 2>" "Bar1" M2.([%encode.Sexp] ~v:v1' t1);
  check bool "t1 1<" true M2.([%decode.Sexp] ~v:"Foo1" t1 = v1);
  check bool "t1 2<" true M2.([%decode.Sexp] ~v:"Bar1" t1 = v1');
  check string "t2 1>" "Foo2" M2.([%encode.Sexp] ~v:v2 t2);
  check string "t2 2>" "(Bar2 42 bar)" M2.([%encode.Sexp] ~v:v2' t2);
  check bool "t2 1<" true M2.([%decode.Sexp] ~v:"Foo2" t2 = v2);
  check bool "t2 2<" true M2.([%decode.Sexp] ~v:"(Bar2 42 bar)" t2 = v2');
  check string "t3 1>" "(Foo3((Foo3())))" M2.([%encode.Sexp] ~v:v3 t3);
  check string "t3 2>" "(Bar3((foo 42)(bar(12 foo))))" M2.([%encode.Sexp] ~v:v3' t3);
  check bool "t3 1<" true M2.([%decode.Sexp] ~v:"(Foo3((Foo3())))" t3 = v3);
  check bool "t3 2<" true (M2.([%decode.Sexp] ~v:"(Bar3((foo 42)(bar(12 foo))))" t3 = v3'));
  check string "t4 1>" "((foo4 Foo2))" M2.([%encode.Sexp] ~v:v4 t4);
  check string "t4 2>" "((foo4(Bar2 2 foo)))" M2.([%encode.Sexp] ~v:v4' t4);
  check bool "t4 1<" true M2.([%decode.Sexp] ~v:"((foo4 Foo2))" t4 = v4);
  check bool "t4 2<" true M2.([%decode.Sexp] ~v:"((foo4(Bar2 2 foo)))" t4 = v4');
  check string "t5 1>" "(Foo5((foo 1)))" M2.([%encode.Sexp] ~v:v5 t5);
  check string "t5 2>" "(Bar5((foo 2)(bar 3.1)))" M2.([%encode.Sexp] ~v:v5' t5);
  check bool "t5 1<" true M2.([%decode.Sexp] ~v:"(Foo5((foo 1)))" t5 = v5);
  check bool "t5 2<" true M2.([%decode.Sexp] ~v:"(Bar5((foo 2)(bar 3.1)))" t5 = v5')

(** A few variant tests with TOML *)
let test_variants_toml ((module Gendarme_toml : TOML) as m) () =
  let module M2 = M2' (Gendarme_yojson) (Gendarme_toml) in
  check string "t1 1>" "__value = \"Foo1\"\n" M2.([%encode.Toml] ~v:v1 t1);
  check string "t1 2>" "__value = \"Bar1\"\n" M2.([%encode.Toml] ~v:v1' t1);
  check bool "t1 1<" true M2.([%decode.Toml] ~v:"__value=\"Foo1\"" t1 = v1);
  check bool "t1 2<" true M2.([%decode.Toml] ~v:"__value=\"Bar1\"" t1 = v1');
  check string "t2 1>" "__value = \"Foo2\"\n" M2.([%encode.Toml] ~v:v2 t2);
  let v = if m == toml_toml then "__value = [[\"Bar2\"], [42], [\"bar\"]]\n"
                            else "__value = [\"Bar2\", 42, \"bar\"]\n" in
  check string "t2 2>" v M2.([%encode.Toml] ~v:v2' t2);
  check bool "t2 1<" true M2.([%decode.Toml] ~v:"__value=\"Foo2\"" t2 = v2);
  check bool "t2 2<" true M2.([%decode.Toml] ~v t2 = v2');
  let v = if m == toml_toml then "__value = [[\"Foo3\"], [[[[\"Foo3\"], [[]]]]]]\n"
                            else "__value = [\"Foo3\", [[\"Foo3\", []]]]\n" in
  check string "t3 1>" v M2.([%encode.Toml] ~v:v3 t3);
  check bool "t3 1<" true M2.([%decode.Toml] ~v t3 = v3);
  (* An implementation bug in the Toml library prevents us to perform the [t3 2] tests *)
  if m != toml_toml then begin
    let v = "__value = [\"Bar3\", {foo = 42, bar = [12, \"foo\"]}]\n" in
    check string "t3 2>" v M2.([%encode.Toml] ~v:v3' t3);
    check bool "t3 2<" true M2.([%decode.Toml] ~v t3 = v3')
  end;
  let v = if m == toml_otoml then "\"foo4\" = \"Foo2\"\n" else "foo4 = \"Foo2\"\n" in
  check string "t4 1>" v M2.([%encode.Toml] ~v:v4 t4);
  let v = if m == toml_toml then "foo4 = [[\"Bar2\"], [2], [\"foo\"]]\n"
                            else "\"foo4\" = [\"Bar2\", 2, \"foo\"]\n" in
  check string "t4 2>" v M2.([%encode.Toml] ~v:v4' t4);
  check bool "t4 1<" true M2.([%decode.Toml] ~v:"foo4=\"Foo2\"" t4 = v4);
  check bool "t4 2<" true M2.([%decode.Toml] ~v t4 = v4');
  (* An implementation bug in the Toml library prevents us to perform the [t5] tests *)
  if m != toml_toml then begin
    check string "t5 1>" "__value = [\"Foo5\", {foo = 1}]\n" M2.([%encode.Toml] ~v:v5 t5);
    M2.([%encode.Toml] ~v:v5' t5)
    |> check string "t5 2>" "__value = [\"Bar5\", {foo = 2, bar = 3.10}]\n";
    check bool "t5 1<" true M2.([%decode.Toml] ~v:"__value=[\"Foo5\",{foo=1}]" t5 = v5);
    check bool "t5 2<" true M2.([%decode.Toml] ~v:"__value=[\"Bar5\",{foo=2,bar=3.1}]" t5 = v5')
  end

(** A few variant tests with YAML *)
let test_variants_yaml () =
  check string "t1 1>" "Foo1\n" M2.([%encode.Yaml] ~v:v1 t1);
  check string "t1 2>" "Bar1\n" M2.([%encode.Yaml] ~v:v1' t1);
  check bool "t1 1<" true M2.([%decode.Yaml] ~v:"Foo1\n" t1 = v1);
  check bool "t1 2<" true M2.([%decode.Yaml] ~v:"Bar1\n" t1 = v1');
  check string "t2 1>" "Foo2\n" M2.([%encode.Yaml] ~v:v2 t2);
  check string "t2 2>" "- Bar2\n- 42\n- bar\n" M2.([%encode.Yaml] ~v:v2' t2);
  check bool "t2 1<" true M2.([%decode.Yaml] ~v:"Foo2\n" t2 = v2);
  check bool "t2 2<" true M2.([%decode.Yaml] ~v:"[\"Bar2\",42,\"bar\"]" t2 = v2');
  check string "t3 1>" "- Foo3\n- - - Foo3\n    - []\n" M2.([%encode.Yaml] ~v:v3 t3);
  check string "t3 2>" "- Bar3\n- foo: 42\n  bar:\n  - 12\n  - foo\n" M2.([%encode.Yaml] ~v:v3' t3);
  check bool "t3 1<" true M2.([%decode.Yaml] ~v:"[\"Foo3\",[[\"Foo3\",[]]]]" t3 = v3);
  M2.([%decode.Yaml] ~v:"[\"Bar3\",{\"foo\":42,\"bar\":[12,\"foo\"]}]" t3 = v3')
  |> check bool "t3 2<" true;
  check string "t4 1>" "foo4: Foo2\n" M2.([%encode.Yaml] ~v:v4 t4);
  check string "t4 2>" "foo4:\n- Bar2\n- 2\n- foo\n" M2.([%encode.Yaml] ~v:v4' t4);
  check bool "t4 1<" true M2.([%decode.Yaml] ~v:"{\"foo4\":\"Foo2\"}" t4 = v4);
  check bool "t4 2<" true M2.([%decode.Yaml] ~v:"{\"foo4\":[\"Bar2\",2,\"foo\"]}" t4 = v4');
  check string "t5 1>" "- Foo5\n- foo: 1\n" M2.([%encode.Yaml] ~v:v5 t5);
  check string "t5 2>" "- Bar5\n- foo: 2\n  bar: 3.1\n" M2.([%encode.Yaml] ~v:v5' t5);
  check bool "t5 1<" true M2.([%decode.Yaml] ~v:"- Foo5\n- foo: 1\n" t5 = v5);
  check bool "t5 2<" true M2.([%decode.Yaml] ~v:"- Bar5\n- foo: 2\n  bar: 3.1\n" t5 = v5')

(** This module defines interesting cases to check proxies *)
module M3 = struct
  type t1 = int Seq.t [@@marshal] [@@warning "-34"]
  let v1 = Seq.(cons 5 empty |> cons 4 |> cons 3 |> cons 2 |> cons 1)
  type t2 = (string, int) Hashtbl.t [@@marshal] [@@warning "-34"]
  let s2 = Seq.(cons ("foo", 42) empty |> cons ("bar", 12))
  let s2' = Seq.(cons ("bar", 12) empty |> cons ("foo", 42))
  let v2 = Hashtbl.of_seq s2
  (* Most marshallers don’t really have an equivalent for non-string-keyed maps. Still, we try our
     best to coerce where it feels safe. *)
  type t3 = (float, int) Hashtbl.t [@@marshal] [@@warning "-34"]
  let s3 = Seq.(cons (1.1, 42) empty |> cons (2.5, 12))
  let s3' = Seq.(cons (2.5, 12) empty |> cons (1.1, 42))
  let v3 = Hashtbl.of_seq s3
  type t4 = (int * int, int) Hashtbl.t [@@marshal] [@@warning "-34"]
  let s4 = Seq.(cons ((1, 2), 3) empty |> cons ((4, 5), 6))
  let s4' = Seq.(cons ((4, 5), 6) empty |> cons ((1, 2), 3))
  let v4 = Hashtbl.of_seq s4
end

(** Check whether two seqs are equal *)
let seq_eq s s' = List.for_all2 (=) (List.of_seq s) (List.of_seq s')

(** A few proxy tests with CBOR *)
let test_proxies_cbor () =
  check string "t1>" "\133\001\002\003\004\005" M3.([%encode.Cbor] ~v:v1 t1);
  check bool "t1<" true M3.([%decode.Cbor] ~v:"\133\001\002\003\004\005" t1 |> seq_eq v1);
  (* The Hashtbl iteration order is unspecified, so we check the two combinations *)
  let cbor = "\162cfoo\024*cbar\012" in
  let cbor' = "\162cbar\012cfoo\024*" in
  check bool "t2>" true M3.(let s = [%encode.Cbor] ~v:v2 t2 in s = cbor || s = cbor');
  let s = M3.([%decode.Cbor] ~v:cbor t2 |> Hashtbl.to_seq) in
  check bool "t2<" true (seq_eq s M3.s2 || seq_eq s M3.s2');
  let cbor = "\162\251?\241\153\153\153\153\153\154\024*\251@\004\000\000\000\000\000\000\012" in
  let cbor' = "\162\251@\004\000\000\000\000\000\000\012\251?\241\153\153\153\153\153\154\024*" in
  check bool "t3>" true M3.(let s = [%encode.Cbor] ~v:v3 t3 in s = cbor || s = cbor');
  let s = M3.([%decode.Cbor] ~v:cbor t3 |> Hashtbl.to_seq) in
  check bool "t3<" true (seq_eq s M3.s3 || seq_eq s M3.s3');
  let cbor = "\162\130\001\002\003\130\004\005\006" in
  let cbor' = "\162\130\004\005\006\130\001\002\003" in
  check bool "t4>" true M3.(let s = [%encode.Cbor] ~v:v4 t4 in s = cbor || s = cbor');
  let s = M3.([%decode.Cbor] ~v:cbor t4 |> Hashtbl.to_seq) in
  check bool "t4<" true (seq_eq s M3.s4 || seq_eq s M3.s4')

(** A few proxy tests with CSV<> *)
let test_proxies_csv () =
  check string "t1>" "1\n2\n3\n4\n5\n" M3.([%encode.Csv] ~v:v1 t1);
  check bool "t1<" true M3.([%decode.Csv] ~v:"1\n2\n3\n4\n5" t1 |> seq_eq v1);
  (* The Hashtbl iteration order is unspecified, so we check the two combinations *)
  let csv = "foo,bar\n42,12\n" in
  let csv' = "bar,foo\n12,42\n" in
  check bool "t2>" true M3.(let s = [%encode.Csv] ~v:v2 t2 in s = csv || s = csv');
  let s = M3.([%decode.Csv] ~v:csv t2 |> Hashtbl.to_seq) in
  check bool "t2<" true (seq_eq s M3.s2 || seq_eq s M3.s2');
  let csv = "1.1,2.5\n42,12\n" in
  let csv' = "2.5,1.1\n12,42\n" in
  check bool "t3>" true M3.(let s = [%encode.Csv] ~v:v3 t3 in s = csv || s = csv');
  let s = M3.([%decode.Csv] ~v:csv t3 |> Hashtbl.to_seq) in
  check bool "t3<" true (seq_eq s M3.s3 || seq_eq s M3.s3')
  (* [t4] tests are a type error in the modular CSV encoder *)

(** A few proxy tests with CSV<JSON> *)
let test_proxies_csv_json () =
  check string "t1>" "1\n2\n3\n4\n5\n" M3.([%encode.Csv.Json] ~v:v1 t1);
  check bool "t1<" true M3.([%decode.Csv.Json] ~v:"1\n2\n3\n4\n5" t1 |> seq_eq v1);
  (* The Hashtbl iteration order is unspecified, so we check the two combinations *)
  let csv = "foo,bar\n42,12\n" in
  let csv' = "bar,foo\n12,42\n" in
  check bool "t2>" true M3.(let s = [%encode.Csv.Json] ~v:v2 t2 in s = csv || s = csv');
  let s = M3.([%decode.Csv.Json] ~v:csv t2 |> Hashtbl.to_seq) in
  check bool "t2<" true (seq_eq s M3.s2 || seq_eq s M3.s2');
  let csv = "1.1,2.5\n42,12\n" in
  let csv' = "2.5,1.1\n12,42\n" in
  check bool "t3>" true M3.(let s = [%encode.Csv.Json] ~v:v3 t3 in s = csv || s = csv');
  let s = M3.([%decode.Csv.Json] ~v:csv t3 |> Hashtbl.to_seq) in
  check bool "t3<" true (seq_eq s M3.s3 || seq_eq s M3.s3');
  let csv = "\"[1,2]\",\"[4,5]\"\n3,6\n" in
  let csv' = "\"[4,5]\",\"[1,2]\"\n6,3\n" in
  check bool "t4>" true M3.(let s = [%encode.Csv.Json] ~v:v4 t4 in s = csv || s = csv');
  let s = M3.([%decode.Csv.Json] ~v:csv t4 |> Hashtbl.to_seq) in
  check bool "t4<" true (seq_eq s M3.s4 || seq_eq s M3.s4')

(** A few proxy tests with JSON *)
let test_proxies_json (module Gendarme_json : JSON) () =
  check string "t1>" "[1,2,3,4,5]" M3.([%encode.Json] ~v:v1 t1);
  check bool "t1<" true M3.([%decode.Json] ~v:"[1,2,3,4,5]" t1 |> seq_eq v1);
  (* The Hashtbl iteration order is unspecified, so we check the two combinations *)
  let json = "{\"foo\":42,\"bar\":12}" in
  let json' = "{\"bar\":12,\"foo\":42}" in
  check bool "t2>" true M3.(let s = [%encode.Json] ~v:v2 t2 in s = json || s = json');
  let s = M3.([%decode.Json] ~v:json t2 |> Hashtbl.to_seq) in
  check bool "t2<" true (seq_eq s M3.s2 || seq_eq s M3.s2');
  let json = "{\"1.1\":42,\"2.5\":12}" in
  let json' = "{\"2.5\":12,\"1.1\":42}" in
  check bool "t3>" true M3.(let s = [%encode.Json] ~v:v3 t3 in s = json || s = json');
  let s = M3.([%decode.Json] ~v:json t3 |> Hashtbl.to_seq) in
  check bool "t3<" true (seq_eq s M3.s3 || seq_eq s M3.s3');
  let json = "[[[1,2],3],[[4,5],6]]" in
  let json' = "[[[4,5],6],[[1,2],3]]" in
  check bool "t4>" true M3.(let s = [%encode.Json] ~v:v4 t4 in s = json || s = json');
  let s = M3.([%decode.Json] ~v:json t4 |> Hashtbl.to_seq) in
  check bool "t4<" true (seq_eq s M3.s4 || seq_eq s M3.s4')

(** A few proxy tests with MessagePack *)
let test_proxies_msgpack () =
  check string "t1>" "\149\001\002\003\004\005" M3.([%encode.Msgpack] ~v:v1 t1);
  check bool "t1<" true M3.([%decode.Msgpack] ~v:"\149\001\002\003\004\005" t1 |> seq_eq v1);
  (* The Hashtbl iteration order is unspecified, so we check the two combinations *)
  let mp = "\130\163foo*\163bar\012" in
  let mp' = "\130\163bar\012\163foo*" in
  check bool "t2>" true M3.(let s = [%encode.Msgpack] ~v:v2 t2 in s = mp || s = mp');
  let s = M3.([%decode.Msgpack] ~v:mp t2 |> Hashtbl.to_seq) in
  check bool "t2<" true (seq_eq s M3.s2 || seq_eq s M3.s2');
  let mp = "\130\203?\241\153\153\153\153\153\154*\203@\004\000\000\000\000\000\000\012" in
  let mp' = "\130\203@\004\000\000\000\000\000\000\012\203?\241\153\153\153\153\153\154*" in
  check bool "t3>" true M3.(let s = [%encode.Msgpack] ~v:v3 t3 in s = mp || s = mp');
  let s = M3.([%decode.Msgpack] ~v:mp t3 |> Hashtbl.to_seq) in
  check bool "t3<" true (seq_eq s M3.s3 || seq_eq s M3.s3');
  let mp  = "\130\146\001\002\003\146\004\005\006" in
  let mp' = "\130\146\004\005\006\146\001\002\003" in
  check bool "t4>" true M3.(let s = [%encode.Msgpack] ~v:v4 t4 in s = mp || s = mp');
  let s = M3.([%decode.Msgpack] ~v:mp t4 |> Hashtbl.to_seq) in
  check bool "t4<" true (seq_eq s M3.s4 || seq_eq s M3.s4')

(** A few proxy tests with S-Expressions *)
let test_proxies_sexp () =
  check string "t1>" "(1 2 3 4 5)" M3.([%encode.Sexp] ~v:v1 t1);
  check bool "t1<" true M3.([%decode.Sexp] ~v:"(1 2 3 4 5)" t1 |> seq_eq v1);
  (* The Hashtbl iteration order is unspecified, so we check the two combinations *)
  let sx = "((foo 42)(bar 12))" in
  let sx' = "((bar 12)(foo 42))" in
  check bool "t2>" true M3.(let s = [%encode.Sexp] ~v:v2 t2 in s = sx || s = sx');
  let s = M3.([%decode.Sexp] ~v:sx t2 |> Hashtbl.to_seq) in
  check bool "t2<" true (seq_eq s M3.s2 || seq_eq s M3.s2');
  let sx = "((1.1 42)(2.5 12))" in
  let sx' = "((2.5 12)(1.1 42))" in
  check bool "t3>" true M3.(let s = [%encode.Sexp] ~v:v3 t3 in s = sx || s = sx');
  let s = M3.([%decode.Sexp] ~v:sx t3 |> Hashtbl.to_seq) in
  check bool "t3<" true (seq_eq s M3.s3 || seq_eq s M3.s3');
  let sx = "(((1 2)3)((4 5)6))" in
  let sx' = "(((4 5)6)((1 2)3))" in
  check bool "t4>" true M3.(let s = [%encode.Sexp] ~v:v4 t4 in s = sx || s = sx');
  let s = M3.([%decode.Sexp] ~v:sx t4 |> Hashtbl.to_seq) in
  check bool "t4<" true (seq_eq s M3.s4 || seq_eq s M3.s4')

(** A few proxy tests with TOML *)
let test_proxies_toml ((module Gendarme_toml : TOML) as m) () =
  check string "t1>" "__value = [1, 2, 3, 4, 5]\n" M3.([%encode.Toml] ~v:v1 t1);
  check bool "t1<" true M3.([%decode.Toml] ~v:"__value=[1,2,3,4,5]" t1 |> seq_eq v1);
  (* The Hashtbl iteration order is unspecified, so we check the two combinations *)
  let toml = "foo = 42\nbar = 12\n" in
  let toml' = "bar = 12\nfoo = 42\n" in
  check bool "t2>" true M3.(let s = [%encode.Toml] ~v:v2 t2 in s = toml || s = toml');
  let s = M3.([%decode.Toml] ~v:toml t2 |> Hashtbl.to_seq) in
  check bool "t2<" true (seq_eq s M3.s2 || seq_eq s M3.s2');
  let toml = "\"1.1\" = 42\n\"2.5\" = 12\n" in
  let toml' = "\"2.5\" = 12\n\"1.1\" = 42\n" in
  check bool "t3>" true M3.(let s = [%encode.Toml] ~v:v3 t3 in s = toml || s = toml');
  (* An implementation bug in the Toml library prevents us to perform the [t3<] and [t4] tests *)
  if m != toml_toml then begin
    let s = M3.([%decode.Toml] ~v:toml t3 |> Hashtbl.to_seq) in
    check bool "t3<" true (seq_eq s M3.s3 || seq_eq s M3.s3');
    let toml = "__value = [[[1, 2], 3], [[4, 5], 6]]\n" in
    let toml' = "__value = [[[4, 5], 6], [[1, 2], 3]]\n" in
    check bool "t4>" true M3.(let s = [%encode.Toml] ~v:v4 t4 in s = toml || s = toml');
    let s = M3.([%decode.Toml] ~v:toml t4 |> Hashtbl.to_seq) in
    check bool "t4<" true (seq_eq s M3.s4 || seq_eq s M3.s4')
  end

(** A few proxy tests with YAML *)
let test_proxies_yaml () =
  check string "t1>" "- 1\n- 2\n- 3\n- 4\n- 5\n" M3.([%encode.Yaml] ~v:v1 t1);
  check bool "t1<" true M3.([%decode.Yaml] ~v:"[1,2,3,4,5]" t1 |> seq_eq v1);
  (* The Hashtbl iteration order is unspecified, so we check the two combinations *)
  let yaml = "foo: 42\nbar: 12\n" in
  let yaml' = "bar: 12\nfoo: 42\n" in
  check bool "t2>" true M3.(let s = [%encode.Yaml] ~v:v2 t2 in s = yaml || s = yaml');
  let s = M3.([%decode.Yaml] ~v:yaml t2 |> Hashtbl.to_seq) in
  check bool "t2<" true (seq_eq s M3.s2 || seq_eq s M3.s2');
  let yaml = "\"1.1\": 42\n\"2.5\": 12\n" in
  let yaml' = "\"2.5\": 12\n\"1.1\": 42\n" in
  check bool "t3>" true M3.(let s = [%encode.Yaml] ~v:v3 t3 in s = yaml || s = yaml');
  let s = M3.([%decode.Yaml] ~v:yaml t3 |> Hashtbl.to_seq) in
  check bool "t3<" true (seq_eq s M3.s3 || seq_eq s M3.s3');
  let yaml = "- - - 1\n    - 2\n  - 3\n- - - 4\n    - 5\n  - 6\n" in
  let yaml' = "- - - 4\n    - 5\n  - 6\n- - - 1\n    - 2\n  - 3\n" in
  check bool "t4>" true M3.(let s = [%encode.Yaml] ~v:v4 t4 in s = yaml || s = yaml');
  let s = M3.([%decode.Yaml] ~v:yaml t4 |> Hashtbl.to_seq) in
  check bool "t4<" true (seq_eq s M3.s4 || seq_eq s M3.s4')

(** This is a hack to have the tests pass on OCaml < 5.1 *)
module HashableInt = struct
  include Gendarme.Int
  let hash i = i
end

(** This module defines interesting cases to check wrapped modules marshalling *)
module M4 = struct
  let s = Seq.(cons (3, 5) empty |> cons (1, 2))
  let s' = Seq.(cons (1, 2) empty |> cons (3, 5))
  module M1 = Gendarme.Map.Make (Gendarme.Int)
  let v1 = M1.of_seq s
  module M2 = Gendarme.Hashtbl.Make (HashableInt)
  let v2 = M2.of_seq s
  module M3 = Gendarme.Set.Make (Gendarme.Int)
  let v3 = M3.of_list [1; 2; 3; 5; 8]
end

(** A few wrapper tests with CBOR *)
let test_wrappers_cbor () =
  let cbor = "\162\001\002\003\005" in
  check string "M1.t>" cbor M4.(M1.t Gendarme.int |> [%encode.Cbor] ~v:v1);
  check bool "M1.t<" true M4.(M1.t Gendarme.int |> [%decode.Cbor] ~v:cbor |> M1.to_seq |> seq_eq s);
  (* The Hashtbl iteration order is unspecified, so we check the two combinations *)
  let cbor' = "\162\003\005\001\002" in
  let s = M4.(M2.t Gendarme.int |> [%encode.Cbor] ~v:v2) in
  check bool "M2.t>" true (s = cbor || s = cbor');
  let s = M4.(M2.t Gendarme.int |> [%decode.Cbor] ~v:cbor |> M2.to_seq) in
  check bool "M2.t<" true (seq_eq s M4.s || seq_eq s M4.s');
  check string "M3.t>" "\133\001\002\003\005\b" M4.([%encode.Cbor] ~v:v3 M3.t);
  check bool "M3.t<" true M4.([%decode.Cbor] ~v:"\133\001\002\003\005\b" M3.t |> M3.equal v3)

(** A few wrapper tests with CSV<> *)
let test_wrappers_csv () =
  let csv = "1,3\n2,5\n" in
  check string "M1.t>" csv M4.(M1.t Gendarme.int |> [%encode.Csv] ~v:v1);
  M4.(M1.t Gendarme.int |> [%decode.Csv] ~v:csv |> M1.to_seq |> seq_eq s)
  |> check bool "M1.t<" true;
  (* The Hashtbl iteration order is unspecified, so we check the two combinations *)
  let csv' = "3,1\n5,2\n" in
  let s = M4.(M2.t Gendarme.int |> [%encode.Csv] ~v:v2) in
  check bool "M2.t>" true (s = csv || s = csv');
  let s = M4.(M2.t Gendarme.int |> [%decode.Csv] ~v:csv |> M2.to_seq) in
  check bool "M2.t<" true (seq_eq s M4.s || seq_eq s M4.s');
  check string "M3.t>" "1\n2\n3\n5\n8\n" M4.([%encode.Csv] ~v:v3 M3.t);
  check bool "M3.t<" true M4.([%decode.Csv] ~v:"1\n2\n3\n5\n8" M3.t |> M3.equal v3)

(** A few wrapper tests with CSV<JSON> *)
let test_wrappers_csv_json () =
  let csv = "1,3\n2,5\n" in
  check string "M1.t>" csv M4.(M1.t Gendarme.int |> [%encode.Csv.Json] ~v:v1);
  M4.(M1.t Gendarme.int |> [%decode.Csv.Json] ~v:csv |> M1.to_seq |> seq_eq s)
  |> check bool "M1.t<" true;
  (* The Hashtbl iteration order is unspecified, so we check the two combinations *)
  let csv' = "3,1\n5,2\n" in
  let s = M4.(M2.t Gendarme.int |> [%encode.Csv.Json] ~v:v2) in
  check bool "M2.t>" true (s = csv || s = csv');
  let s = M4.(M2.t Gendarme.int |> [%decode.Csv.Json] ~v:csv |> M2.to_seq) in
  check bool "M2.t<" true (seq_eq s M4.s || seq_eq s M4.s');
  check string "M3.t>" "1\n2\n3\n5\n8\n" M4.([%encode.Csv.Json] ~v:v3 M3.t);
  check bool "M3.t<" true M4.([%decode.Csv.Json] ~v:"1\n2\n3\n5\n8" M3.t |> M3.equal v3)

(** A few wrapper tests with JSON *)
let test_wrappers_json (module Gendarme_json : JSON) () =
  let json = "{\"1\":2,\"3\":5}" in
  check string "M1.t>" json M4.(M1.t Gendarme.int |> [%encode.Json] ~v:v1);
  check bool "M1.t<" true M4.(M1.t Gendarme.int |> [%decode.Json] ~v:json |> M1.to_seq |> seq_eq s);
  (* The Hashtbl iteration order is unspecified, so we check the two combinations *)
  let json' = "{\"3\":5,\"1\":2}" in
  let s = M4.(M2.t Gendarme.int |> [%encode.Json] ~v:v2) in
  check bool "M2.t>" true (s = json || s = json');
  let s = M4.(M2.t Gendarme.int |> [%decode.Json] ~v:json |> M2.to_seq) in
  check bool "M2.t<" true (seq_eq s M4.s || seq_eq s M4.s');
  check string "M3.t>" "[1,2,3,5,8]" M4.([%encode.Json] ~v:v3 M3.t);
  check bool "M3.t<" true M4.([%decode.Json] ~v:"[1,2,3,5,8]" M3.t |> M3.equal v3)

(** A few wrapper tests with MessagePack *)
let test_wrappers_msgpack () =
  let mp = "\130\001\002\003\005" in
  check string "M1.t>" mp M4.(M1.t Gendarme.int |> [%encode.Msgpack] ~v:v1);
  check bool "M1.t<" true M4.(M1.t Gendarme.int |> [%decode.Msgpack] ~v:mp |> M1.to_seq |> seq_eq s);
  (* The Hashtbl iteration order is unspecified, so we check the two combinations *)
  let mp' = "\130\003\005\001\002" in
  let s = M4.(M2.t Gendarme.int |> [%encode.Msgpack] ~v:v2) in
  check bool "M2.t>" true (s = mp || s = mp');
  let s = M4.(M2.t Gendarme.int |> [%decode.Msgpack] ~v:mp |> M2.to_seq) in
  check bool "M2.t<" true (seq_eq s M4.s || seq_eq s M4.s');
  check string "M3.t>" "\149\001\002\003\005\b" M4.([%encode.Msgpack] ~v:v3 M3.t);
  check bool "M3.t<" true M4.([%decode.Msgpack] ~v:"\149\001\002\003\005\b" M3.t |> M3.equal v3)

(** A few wrapper tests with S-Expressions *)
let test_wrappers_sexp () =
  let sx = "((1 2)(3 5))" in
  check string "M1.t>" sx M4.(M1.t Gendarme.int |> [%encode.Sexp] ~v:v1);
  check bool "M1.t<" true M4.(M1.t Gendarme.int |> [%decode.Sexp] ~v:sx |> M1.to_seq |> seq_eq s);
  (* The Hashtbl iteration order is unspecified, so we check the two combinations *)
  let sx' = "((3 5)(1 2))" in
  let s = M4.(M2.t Gendarme.int |> [%encode.Sexp] ~v:v2) in
  check bool "M2.t>" true (s = sx || s = sx');
  let s = M4.(M2.t Gendarme.int |> [%decode.Sexp] ~v:sx |> M2.to_seq) in
  check bool "M2.t<" true (seq_eq s M4.s || seq_eq s M4.s');
  check string "M3.t>" "(1 2 3 5 8)" M4.([%encode.Sexp] ~v:v3 M3.t);
  check bool "M3.t<" true M4.([%decode.Sexp] ~v:"(1 2 3 5 8)" M3.t |> M3.equal v3)

(** A few wrapper tests with TOML *)
let test_wrappers_toml ((module Gendarme_toml : TOML) as m) () =
  let toml = if m == toml_otoml then "\"1\" = 2\n\"3\" = 5\n" else "1 = 2\n3 = 5\n" in
  check string "M1.t>" toml M4.(M1.t Gendarme.int |> [%encode.Toml] ~v:v1);
  (* An implementation bug in the Toml library prevents us to perform the [M1.t<] test *)
  if m != toml_toml then
    M4.(M1.t Gendarme.int |> [%decode.Toml] ~v:toml |> M1.to_seq |> seq_eq s)
    |> check bool "M1.t<" true;
  (* The Hashtbl iteration order is unspecified, so we check the two combinations *)
  let toml' = "3 = 5\n1 = 2\n" in
  let s = M4.(M2.t Gendarme.int |> [%encode.Toml] ~v:v2) in
  check bool "M2.t>" true (s = toml || s = toml');
  (* An implementation bug in the Toml library prevents us to perform the [M2.t<] test *)
  if m != toml_toml then
    let s = M4.(M2.t Gendarme.int |> [%decode.Toml] ~v:toml |> M2.to_seq) in
    check bool "M2.t<" true (seq_eq s M4.s || seq_eq s M4.s');
  check string "M3.t>" "__value = [1, 2, 3, 5, 8]\n" M4.([%encode.Toml] ~v:v3 M3.t);
  check bool "M3.t<" true M4.([%decode.Toml] ~v:"__value=[1,2,3,5,8]" M3.t |> M3.equal v3)

(** A few wrapper tests with YAML *)
let test_wrappers_yaml () =
  let yaml = "\"1\": 2\n\"3\": 5\n" in
  check string "M1.t>" yaml M4.(M1.t Gendarme.int |> [%encode.Yaml] ~v:v1);
  check bool "M1.t<" true M4.(M1.t Gendarme.int |> [%decode.Yaml] ~v:yaml |> M1.to_seq |> seq_eq s);
  (* The Hashtbl iteration order is unspecified, so we check the two combinations *)
  let yaml' = "\"3\": 5\n\"1\": 2\n" in
  let s = M4.(M2.t Gendarme.int |> [%encode.Yaml] ~v:v2) in
  check bool "M2.t>" true (s = yaml || s = yaml');
  let s = M4.(M2.t Gendarme.int |> [%decode.Yaml] ~v:yaml |> M2.to_seq) in
  check bool "M2.t<" true (seq_eq s M4.s || seq_eq s M4.s');
  check string "M3.t>" "- 1\n- 2\n- 3\n- 5\n- 8\n" M4.([%encode.Yaml] ~v:v3 M3.t);
  check bool "M3.t<" true M4.([%decode.Yaml] ~v:"[1,2,3,5,8]" M3.t |> M3.equal v3)

(** This module defines interesting cases to check polymorphic variant marshalling *)
module M5' (Gendarme_json : JSON) (Gendarme_toml : TOML) = struct
  include Gendarme_json.Prelude
  include Gendarme_toml.Prelude
  module M1 = M1' (Gendarme_json) (Gendarme_toml)
  type t1 = [`Foo | `Bar of int] [@@marshal]
  let v1 = `Foo
  let v1' = `Bar 42
  type t2 = [`foo | `bar of int * string] [@@marshal]
  let v2 = `foo
  let v2' = `bar (42, "bar")
  type t3 = [`Foo of t3 list | `Bar of M1.t5] [@@marshal]
  let v3 = `Foo [`Foo []]
  let v3' = `Bar { M1.t5_foo = 42; t5_bar = (12, "foo") }
  type 'a t4 = [t1 | `Baz of 'a] [@@marshal]
  let v4 = `Baz 1
  let v4' = `Baz "test"
  type t5 = [t2 | string t4 | `Qux] [@@marshal]
  let v5 = `Qux
  type t6 = [t1 as 'a | `Baz of 'a] [@@marshal]
  let v6 = `Baz `Foo
  type t7 = [([`Foo | `Bar] as 'a) | `Baz of 'a | 'a | 'a] [@@marshal]
  type t8 = [`Foo of ([`Bar | `Baz] as 'a) | 'a] [@@marshal]
  let v8 = `Foo `Bar
  let v8' = `Bar
  type t9 = [[[`Foo] | `Bar] | `Baz] [@@marshal]
  let v9 = `Baz
  type t10 = [`Foo | `Bar of t10'] [@@marshal] and t10' = [`Baz of t10] [@@marshal]
end

module M5 = M5' (Gendarme_yojson) (Gendarme_otoml)

(** A few polymorphic variant tests with CBOR *)
let test_polymorphic_variants_cbor () =
  check string "t1 1>" "cFoo" M5.([%encode.Cbor] ~v:v1 t1);
  check string "t1 2>" "\130cBar\024*" M5.([%encode.Cbor] ~v:v1' t1);
  check bool "t1 1<" true M5.([%decode.Cbor] ~v:"cFoo" t1 = v1);
  check bool "t1 2<" true M5.([%decode.Cbor] ~v:"\130cBar\024*" t1 = v1');
  check string "t2 1>" "cfoo" M5.([%encode.Cbor] ~v:v2 t2);
  check string "t2 2>" "\131cbar\024*cbar" M5.([%encode.Cbor] ~v:v2' t2);
  check bool "t2 1<" true M5.([%decode.Cbor] ~v:"cfoo" t2 = v2);
  check bool "t2 2<" true M5.([%decode.Cbor] ~v:"\131cbar\024*cbar" t2 = v2');
  check string "t3 1>" "\130cFoo\129\130cFoo\128" M5.([%encode.Cbor] ~v:v3 t3);
  check string "t3 2>" "\130cBar\162cfoo\024*cbar\130\012cfoo" M5.([%encode.Cbor] ~v:v3' t3);
  check bool "t3 1<" true M5.([%decode.Cbor] ~v:"\130cFoo\129\130cFoo\128" t3 = v3);
  check bool "t3 2<" true M5.([%decode.Cbor] ~v:"\130cBar\162cfoo\024*cbar\130\012cfoo" t3 = v3');
  check string "t4 1>" "cFoo" M5.([%encode.Cbor] ~v:v1 (t4 Gendarme.int));
  check string "t4 2>" "\130cBar\024*" M5.([%encode.Cbor] ~v:v1' (t4 Gendarme.int));
  check string "t4 3>" "\130cBaz\001" M5.([%encode.Cbor] ~v:v4 (t4 Gendarme.int));
  check string "t4 4>" "\130cBazdtest" M5.([%encode.Cbor] ~v:v4' (t4 Gendarme.string));
  check bool "t4 1<" true M5.([%decode.Cbor] ~v:"cFoo" (t4 Gendarme.int) = v1);
  check bool "t4 2<" true M5.([%decode.Cbor] ~v:"\130cBar\024*" (t4 Gendarme.int) = v1');
  check bool "t4 3<" true M5.([%decode.Cbor] ~v:"\130cBaz\001" (t4 Gendarme.int) = v4);
  check bool "t4 4<" true M5.([%decode.Cbor] ~v:"\130cBazdtest" (t4 Gendarme.string) = v4');
  check string "t5 1>" "cFoo" M5.([%encode.Cbor] ~v:v1 t5);
  check string "t5 2>" "cfoo" M5.([%encode.Cbor] ~v:v2 t5);
  check string "t5 3>" "\130cBazdtest" M5.([%encode.Cbor] ~v:v4' t5);
  check string "t5 4>" "cQux" M5.([%encode.Cbor] ~v:v5 t5);
  check bool "t5 1<" true M5.([%decode.Cbor] ~v:"cFoo" t5 = v1);
  check bool "t5 2<" true M5.([%decode.Cbor] ~v:"cfoo" t5 = v2);
  check bool "t5 3<" true M5.([%decode.Cbor] ~v:"\130cBazdtest" t5 = v4');
  check bool "t5 4<" true M5.([%decode.Cbor] ~v:"cQux" t5 = v5);
  check string "t6 1>" "cFoo" M5.([%encode.Cbor] ~v:v1 t6);
  check string "t6 2>" "\130cBazcFoo" M5.([%encode.Cbor] ~v:v6 t6);
  check bool "t6 1<" true M5.([%decode.Cbor] ~v:"cFoo" t6 = v1);
  check bool "t6 2<" true M5.([%decode.Cbor] ~v:"\130cBazcFoo" t6 = v6);
  check string "t7 1>" "cFoo" M5.([%encode.Cbor] ~v:v1 t7);
  check string "t7 2>" "\130cBazcFoo" M5.([%encode.Cbor] ~v:v6 t7);
  check bool "t7 1<" true M5.([%decode.Cbor] ~v:"cFoo" t7 = v1);
  check bool "t7 2<" true M5.([%decode.Cbor] ~v:"\130cBazcFoo" t7 = v6);
  check string "t8 1>" "\130cFoocBar" M5.([%encode.Cbor] ~v:v8 t8);
  check string "t8 2>" "cBar" M5.([%encode.Cbor] ~v:v8' t8);
  check bool "t8 1<" true M5.([%decode.Cbor] ~v:"\130cFoocBar" t8 = v8);
  check bool "t8 2<" true M5.([%decode.Cbor] ~v:"cBar" t8 = v8');
  check string "t9 1>" "cFoo" M5.([%encode.Cbor] ~v:v1 t9);
  check string "t9 2>" "cBar" M5.([%encode.Cbor] ~v:v8' t9);
  check string "t9 3>" "cBaz" M5.([%encode.Cbor] ~v:v9 t9);
  check bool "t9 1<" true M5.([%decode.Cbor] ~v:"cFoo" t9 = v1);
  check bool "t9 2<" true M5.([%decode.Cbor] ~v:"cBar" t9 = v8');
  check bool "t9 3<" true M5.([%decode.Cbor] ~v:"cBaz" t9 = v9);
  check string "t10 1>" "cFoo" M5.([%encode.Cbor] ~v:v1 t10);
  check string "t10 2>" "\130cBazcFoo" M5.([%encode.Cbor] ~v:v6 t10');
  check bool "t10 1<" true M5.([%decode.Cbor] ~v:"cFoo" t10 = v1);
  check bool "t10 2<" true M5.([%decode.Cbor] ~v:"\130cBazcFoo" t10' = v6)

(** A few polymorphic variant tests with CSV<> *)
let test_polymorphic_variants_csv () =
  check string "t1 1>" "Foo\n" M5.([%encode.Csv] ~v:v1 t1);
  check string "t1 2>" "Bar,42\n" M5.([%encode.Csv] ~v:v1' t1);
  check bool "t1 1<" true M5.([%decode.Csv] ~v:"Foo" t1 = v1);
  check bool "t1 2<" true M5.([%decode.Csv] ~v:"Bar,42" t1 = v1');
  check string "t2 1>" "foo\n" M5.([%encode.Csv] ~v:v2 t2);
  check string "t2 2>" "bar,42,bar\n" M5.([%encode.Csv] ~v:v2' t2);
  check bool "t2 1<" true M5.([%decode.Csv] ~v:"foo" t2 = v2);
  check bool "t2 2<" true M5.([%decode.Csv] ~v:"bar,42,bar" t2 = v2');
  (* [t3] tests are a type error in the modular CSV encoder *)
  check string "t4 1>" "Foo\n" M5.([%encode.Csv] ~v:v1 (t4 Gendarme.int));
  check string "t4 2>" "Bar,42\n" M5.([%encode.Csv] ~v:v1' (t4 Gendarme.int));
  check string "t4 3>" "Baz,1\n" M5.([%encode.Csv] ~v:v4 (t4 Gendarme.int));
  check string "t4 4>" "Baz,test\n" M5.([%encode.Csv] ~v:v4' (t4 Gendarme.string));
  check bool "t4 1<" true M5.([%decode.Csv] ~v:"Foo" (t4 Gendarme.int) = v1);
  check bool "t4 2<" true M5.([%decode.Csv] ~v:"Bar,42" (t4 Gendarme.int) = v1');
  check bool "t4 3<" true M5.([%decode.Csv] ~v:"Baz,1" (t4 Gendarme.int) = v4);
  check bool "t4 4<" true M5.([%decode.Csv] ~v:"Baz,test" (t4 Gendarme.string) = v4');
  check string "t5 1>" "Foo\n" M5.([%encode.Csv] ~v:v1 t5);
  check string "t5 2>" "foo\n" M5.([%encode.Csv] ~v:v2 t5);
  check string "t5 3>" "Baz,test\n" M5.([%encode.Csv] ~v:v4' t5);
  check string "t5 4>" "Qux\n" M5.([%encode.Csv] ~v:v5 t5);
  check bool "t5 1<" true M5.([%decode.Csv] ~v:"Foo" t5 = v1);
  check bool "t5 2<" true M5.([%decode.Csv] ~v:"foo" t5 = v2);
  check bool "t5 3<" true M5.([%decode.Csv] ~v:"Baz,test" t5 = v4');
  check bool "t5 4<" true M5.([%decode.Csv] ~v:"Qux" t5 = v5);
  check string "t6 1>" "Foo\n" M5.([%encode.Csv] ~v:v1 t6);
  check string "t6 2>" "Baz,Foo\n" M5.([%encode.Csv] ~v:v6 t6);
  check bool "t6 1<" true M5.([%decode.Csv] ~v:"Foo" t6 = v1);
  check bool "t6 2<" true M5.([%decode.Csv] ~v:"Baz,Foo" t6 = v6);
  check string "t7 1>" "Foo\n" M5.([%encode.Csv] ~v:v1 t7);
  check string "t7 2>" "Baz,Foo\n" M5.([%encode.Csv] ~v:v6 t7);
  check bool "t7 1<" true M5.([%decode.Csv] ~v:"Foo" t7 = v1);
  check bool "t7 2<" true M5.([%decode.Csv] ~v:"Baz,Foo" t7 = v6);
  check string "t8 1>" "Foo,Bar\n" M5.([%encode.Csv] ~v:v8 t8);
  check string "t8 2>" "Bar\n" M5.([%encode.Csv] ~v:v8' t8);
  check bool "t8 1<" true M5.([%decode.Csv] ~v:"Foo,Bar" t8 = v8);
  check bool "t8 2<" true M5.([%decode.Csv] ~v:"Bar" t8 = v8');
  check string "t9 1>" "Foo\n" M5.([%encode.Csv] ~v:v1 t9);
  check string "t9 2>" "Bar\n" M5.([%encode.Csv] ~v:v8' t9);
  check string "t9 3>" "Baz\n" M5.([%encode.Csv] ~v:v9 t9);
  check bool "t9 1<" true M5.([%decode.Csv] ~v:"Foo" t9 = v1);
  check bool "t9 2<" true M5.([%decode.Csv] ~v:"Bar" t9 = v8');
  check bool "t9 3<" true M5.([%decode.Csv] ~v:"Baz" t9 = v9);
  check string "t10 1>" "Foo\n" M5.([%encode.Csv] ~v:v1 t10);
  check string "t10 2>" "Baz,Foo\n" M5.([%encode.Csv] ~v:v6 t10');
  check bool "t10 1<" true M5.([%decode.Csv] ~v:"Foo" t10 = v1);
  check bool "t10 2<" true M5.([%decode.Csv] ~v:"Baz,Foo" t10' = v6)

(** A few polymorphic variant tests with CSV<JSON> *)
let test_polymorphic_variants_csv_json () =
  check string "t1 1>" "Foo\n" M5.([%encode.Csv.Json] ~v:v1 t1);
  check string "t1 2>" "Bar,42\n" M5.([%encode.Csv.Json] ~v:v1' t1);
  check bool "t1 1<" true M5.([%decode.Csv.Json] ~v:"Foo" t1 = v1);
  check bool "t1 2<" true M5.([%decode.Csv.Json] ~v:"Bar,42" t1 = v1');
  check string "t2 1>" "foo\n" M5.([%encode.Csv.Json] ~v:v2 t2);
  check string "t2 2>" "bar,42,bar\n" M5.([%encode.Csv.Json] ~v:v2' t2);
  check bool "t2 1<" true M5.([%decode.Csv.Json] ~v:"foo" t2 = v2);
  check bool "t2 2<" true M5.([%decode.Csv.Json] ~v:"bar,42,bar" t2 = v2');
  check string "t3 1>" "Foo,\"[[\"\"Foo\"\",[]]]\"\n" M5.([%encode.Csv.Json] ~v:v3 t3);
  M5.([%encode.Csv.Json] ~v:v3' t3)
  |> check string "t3 2>" "Bar,\"{\"\"foo\"\":42,\"\"bar\"\":[12,\"\"foo\"\"]}\"\n";
  check bool "t3 1<" true M5.([%decode.Csv.Json] ~v:"Foo,\"[[\"\"Foo\"\",[]]]\"" t3 = v3);
  M5.([%decode.Csv.Json] ~v:"Bar,\"{\"\"foo\"\":42,\"\"bar\"\":[12,\"\"foo\"\"]}\"" t3 = v3')
  |> check bool "t3 2<" true;
  check string "t4 1>" "Foo\n" M5.([%encode.Csv.Json] ~v:v1 (t4 Gendarme.int));
  check string "t4 2>" "Bar,42\n" M5.([%encode.Csv.Json] ~v:v1' (t4 Gendarme.int));
  check string "t4 3>" "Baz,1\n" M5.([%encode.Csv.Json] ~v:v4 (t4 Gendarme.int));
  check string "t4 4>" "Baz,test\n" M5.([%encode.Csv.Json] ~v:v4' (t4 Gendarme.string));
  check bool "t4 1<" true M5.([%decode.Csv.Json] ~v:"Foo" (t4 Gendarme.int) = v1);
  check bool "t4 2<" true M5.([%decode.Csv.Json] ~v:"Bar,42" (t4 Gendarme.int) = v1');
  check bool "t4 3<" true M5.([%decode.Csv.Json] ~v:"Baz,1" (t4 Gendarme.int) = v4);
  check bool "t4 4<" true M5.([%decode.Csv.Json] ~v:"Baz,test" (t4 Gendarme.string) = v4');
  check string "t5 1>" "Foo\n" M5.([%encode.Csv.Json] ~v:v1 t5);
  check string "t5 2>" "foo\n" M5.([%encode.Csv.Json] ~v:v2 t5);
  check string "t5 3>" "Baz,test\n" M5.([%encode.Csv.Json] ~v:v4' t5);
  check string "t5 4>" "Qux\n" M5.([%encode.Csv.Json] ~v:v5 t5);
  check bool "t5 1<" true M5.([%decode.Csv.Json] ~v:"Foo" t5 = v1);
  check bool "t5 2<" true M5.([%decode.Csv.Json] ~v:"foo" t5 = v2);
  check bool "t5 3<" true M5.([%decode.Csv.Json] ~v:"Baz,test" t5 = v4');
  check bool "t5 4<" true M5.([%decode.Csv.Json] ~v:"Qux" t5 = v5);
  check string "t6 1>" "Foo\n" M5.([%encode.Csv.Json] ~v:v1 t6);
  check string "t6 2>" "Baz,Foo\n" M5.([%encode.Csv.Json] ~v:v6 t6);
  check bool "t6 1<" true M5.([%decode.Csv.Json] ~v:"Foo" t6 = v1);
  check bool "t6 2<" true M5.([%decode.Csv.Json] ~v:"Baz,Foo" t6 = v6);
  check string "t7 1>" "Foo\n" M5.([%encode.Csv.Json] ~v:v1 t7);
  check string "t7 2>" "Baz,Foo\n" M5.([%encode.Csv.Json] ~v:v6 t7);
  check bool "t7 1<" true M5.([%decode.Csv.Json] ~v:"Foo" t7 = v1);
  check bool "t7 2<" true M5.([%decode.Csv.Json] ~v:"Baz,Foo" t7 = v6);
  check string "t8 1>" "Foo,Bar\n" M5.([%encode.Csv.Json] ~v:v8 t8);
  check string "t8 2>" "Bar\n" M5.([%encode.Csv.Json] ~v:v8' t8);
  check bool "t8 1<" true M5.([%decode.Csv.Json] ~v:"Foo,Bar" t8 = v8);
  check bool "t8 2<" true M5.([%decode.Csv.Json] ~v:"Bar" t8 = v8');
  check string "t9 1>" "Foo\n" M5.([%encode.Csv.Json] ~v:v1 t9);
  check string "t9 2>" "Bar\n" M5.([%encode.Csv.Json] ~v:v8' t9);
  check string "t9 3>" "Baz\n" M5.([%encode.Csv.Json] ~v:v9 t9);
  check bool "t9 1<" true M5.([%decode.Csv.Json] ~v:"Foo" t9 = v1);
  check bool "t9 2<" true M5.([%decode.Csv.Json] ~v:"Bar" t9 = v8');
  check bool "t9 3<" true M5.([%decode.Csv.Json] ~v:"Baz" t9 = v9);
  check string "t10 1>" "Foo\n" M5.([%encode.Csv.Json] ~v:v1 t10);
  check string "t10 2>" "Baz,Foo\n" M5.([%encode.Csv.Json] ~v:v6 t10');
  check bool "t10 1<" true M5.([%decode.Csv.Json] ~v:"Foo" t10 = v1);
  check bool "t10 2<" true M5.([%decode.Csv.Json] ~v:"Baz,Foo" t10' = v6)

(** A few polymorphic variant tests with JSON *)
let test_polymorphic_variants_json (module Gendarme_json : JSON) () =
  let module M5 = M5' (Gendarme_json) (Gendarme_otoml) in
  check string "t1 1>" "\"Foo\"" M5.([%encode.Json] ~v:v1 t1);
  check string "t1 2>" "[\"Bar\",42]" M5.([%encode.Json] ~v:v1' t1);
  check bool "t1 1<" true M5.([%decode.Json] ~v:"\"Foo\"" t1 = v1);
  check bool "t1 2<" true M5.([%decode.Json] ~v:"[\"Bar\",42]" t1 = v1');
  check string "t2 1>" "\"foo\"" M5.([%encode.Json] ~v:v2 t2);
  check string "t2 2>" "[\"bar\",42,\"bar\"]" M5.([%encode.Json] ~v:v2' t2);
  check bool "t2 1<" true M5.([%decode.Json] ~v:"\"foo\"" t2 = v2);
  check bool "t2 2<" true M5.([%decode.Json] ~v:"[\"bar\",42,\"bar\"]" t2 = v2');
  check string "t3 1>" "[\"Foo\",[[\"Foo\",[]]]]" M5.([%encode.Json] ~v:v3 t3);
  check string "t3 2>" "[\"Bar\",{\"foo\":42,\"bar\":[12,\"foo\"]}]" M5.([%encode.Json] ~v:v3' t3);
  check bool "t3 1<" true M5.([%decode.Json] ~v:"[\"Foo\",[[\"Foo\",[]]]]" t3 = v3);
  M5.([%decode.Json] ~v:"[\"Bar\",{\"foo\":42,\"bar\":[12,\"foo\"]}]" t3 = v3')
  |> check bool "t3 2<" true;
  check string "t4 1>" "\"Foo\"" M5.([%encode.Json] ~v:v1 (t4 Gendarme.int));
  check string "t4 2>" "[\"Bar\",42]" M5.([%encode.Json] ~v:v1' (t4 Gendarme.int));
  check string "t4 3>" "[\"Baz\",1]" M5.([%encode.Json] ~v:v4 (t4 Gendarme.int));
  check string "t4 4>" "[\"Baz\",\"test\"]" M5.([%encode.Json] ~v:v4' (t4 Gendarme.string));
  check bool "t4 1<" true M5.([%decode.Json] ~v:"\"Foo\"" (t4 Gendarme.int) = v1);
  check bool "t4 2<" true M5.([%decode.Json] ~v:"[\"Bar\",42]" (t4 Gendarme.int) = v1');
  check bool "t4 3<" true M5.([%decode.Json] ~v:"[\"Baz\",1]" (t4 Gendarme.int) = v4);
  check bool "t4 4<" true M5.([%decode.Json] ~v:"[\"Baz\",\"test\"]" (t4 Gendarme.string) = v4');
  check string "t5 1>" "\"Foo\"" M5.([%encode.Json] ~v:v1 t5);
  check string "t5 2>" "\"foo\"" M5.([%encode.Json] ~v:v2 t5);
  check string "t5 3>" "[\"Baz\",\"test\"]" M5.([%encode.Json] ~v:v4' t5);
  check string "t5 4>" "\"Qux\"" M5.([%encode.Json] ~v:v5 t5);
  check bool "t5 1<" true M5.([%decode.Json] ~v:"\"Foo\"" t5 = v1);
  check bool "t5 2<" true M5.([%decode.Json] ~v:"\"foo\"" t5 = v2);
  check bool "t5 3<" true M5.([%decode.Json] ~v:"[\"Baz\",\"test\"]" t5 = v4');
  check bool "t5 4<" true M5.([%decode.Json] ~v:"\"Qux\"" t5 = v5);
  check string "t6 1>" "\"Foo\"" M5.([%encode.Json] ~v:v1 t6);
  check string "t6 2>" "[\"Baz\",\"Foo\"]" M5.([%encode.Json] ~v:v6 t6);
  check bool "t6 1<" true M5.([%decode.Json] ~v:"\"Foo\"" t6 = v1);
  check bool "t6 2<" true M5.([%decode.Json] ~v:"[\"Baz\",\"Foo\"]" t6 = v6);
  check string "t7 1>" "\"Foo\"" M5.([%encode.Json] ~v:v1 t7);
  check string "t7 2>" "[\"Baz\",\"Foo\"]" M5.([%encode.Json] ~v:v6 t7);
  check bool "t7 1<" true M5.([%decode.Json] ~v:"\"Foo\"" t7 = v1);
  check bool "t7 2<" true M5.([%decode.Json] ~v:"[\"Baz\",\"Foo\"]" t7 = v6);
  check string "t8 1>" "[\"Foo\",\"Bar\"]" M5.([%encode.Json] ~v:v8 t8);
  check string "t8 2>" "\"Bar\"" M5.([%encode.Json] ~v:v8' t8);
  check bool "t8 1<" true M5.([%decode.Json] ~v:"[\"Foo\",\"Bar\"]" t8 = v8);
  check bool "t8 2<" true M5.([%decode.Json] ~v:"\"Bar\"" t8 = v8');
  check string "t9 1>" "\"Foo\"" M5.([%encode.Json] ~v:v1 t9);
  check string "t9 2>" "\"Bar\"" M5.([%encode.Json] ~v:v8' t9);
  check string "t9 3>" "\"Baz\"" M5.([%encode.Json] ~v:v9 t9);
  check bool "t9 1<" true M5.([%decode.Json] ~v:"\"Foo\"" t9 = v1);
  check bool "t9 2<" true M5.([%decode.Json] ~v:"\"Bar\"" t9 = v8');
  check bool "t9 3<" true M5.([%decode.Json] ~v:"\"Baz\"" t9 = v9);
  check string "t10 1>" "\"Foo\"" M5.([%encode.Json] ~v:v1 t10);
  check string "t10 2>" "[\"Baz\",\"Foo\"]" M5.([%encode.Json] ~v:v6 t10');
  check bool "t10 1<" true M5.([%decode.Json] ~v:"\"Foo\"" t10 = v1);
  check bool "t10 2<" true M5.([%decode.Json] ~v:"[\"Baz\",\"Foo\"]" t10' = v6)

(** A few polymorphic variant tests with MessagePack *)
let test_polymorphic_variants_msgpack () =
  check string "t1 1>" "\163Foo" M5.([%encode.Msgpack] ~v:v1 t1);
  check string "t1 2>" "\146\163Bar*" M5.([%encode.Msgpack] ~v:v1' t1);
  check bool "t1 1<" true M5.([%decode.Msgpack] ~v:"\163Foo" t1 = v1);
  check bool "t1 2<" true M5.([%decode.Msgpack] ~v:"\146\163Bar*" t1 = v1');
  check string "t2 1>" "\163foo" M5.([%encode.Msgpack] ~v:v2 t2);
  check string "t2 2>" "\147\163bar*\163bar" M5.([%encode.Msgpack] ~v:v2' t2);
  check bool "t2 1<" true M5.([%decode.Msgpack] ~v:"\163foo" t2 = v2);
  check bool "t2 2<" true M5.([%decode.Msgpack] ~v:"\147\163bar*\163bar" t2 = v2');
  check string "t3 1>" "\146\163Foo\145\146\163Foo\144" M5.([%encode.Msgpack] ~v:v3 t3);
  M5.([%encode.Msgpack] ~v:v3' t3)
  |> check string "t3 2>" "\146\163Bar\130\163foo*\163bar\146\012\163foo";
  check bool "t3 1<" true M5.([%decode.Msgpack] ~v:"\146\163Foo\145\146\163Foo\144" t3 = v3);
  M5.([%decode.Msgpack] ~v:"\146\163Bar\130\163foo*\163bar\146\012\163foo" t3 = v3')
  |> check bool "t3 2<" true;
  check string "t4 1>" "\163Foo" M5.([%encode.Msgpack] ~v:v1 (t4 Gendarme.int));
  check string "t4 2>" "\146\163Bar*" M5.([%encode.Msgpack] ~v:v1' (t4 Gendarme.int));
  check string "t4 3>" "\146\163Baz\001" M5.([%encode.Msgpack] ~v:v4 (t4 Gendarme.int));
  check string "t4 4>" "\146\163Baz\164test" M5.([%encode.Msgpack] ~v:v4' (t4 Gendarme.string));
  check bool "t4 1<" true M5.([%decode.Msgpack] ~v:"\163Foo" (t4 Gendarme.int) = v1);
  check bool "t4 2<" true M5.([%decode.Msgpack] ~v:"\146\163Bar*" (t4 Gendarme.int) = v1');
  check bool "t4 3<" true M5.([%decode.Msgpack] ~v:"\146\163Baz\001" (t4 Gendarme.int) = v4);
  M5.([%decode.Msgpack] ~v:"\146\163Baz\164test" (t4 Gendarme.string) = v4')
  |> check bool "t4 4<" true;
  check string "t5 1>" "\163Foo" M5.([%encode.Msgpack] ~v:v1 t5);
  check string "t5 2>" "\163foo" M5.([%encode.Msgpack] ~v:v2 t5);
  check string "t5 3>" "\146\163Baz\164test" M5.([%encode.Msgpack] ~v:v4' t5);
  check string "t5 4>" "\163Qux" M5.([%encode.Msgpack] ~v:v5 t5);
  check bool "t5 1<" true M5.([%decode.Msgpack] ~v:"\163Foo" t5 = v1);
  check bool "t5 2<" true M5.([%decode.Msgpack] ~v:"\163foo" t5 = v2);
  check bool "t5 3<" true M5.([%decode.Msgpack] ~v:"\146\163Baz\164test" t5 = v4');
  check bool "t5 4<" true M5.([%decode.Msgpack] ~v:"\163Qux" t5 = v5);
  check string "t6 1>" "\163Foo" M5.([%encode.Msgpack] ~v:v1 t6);
  check string "t6 2>" "\146\163Baz\163Foo" M5.([%encode.Msgpack] ~v:v6 t6);
  check bool "t6 1<" true M5.([%decode.Msgpack] ~v:"\163Foo" t6 = v1);
  check bool "t6 2<" true M5.([%decode.Msgpack] ~v:"\146\163Baz\163Foo" t6 = v6);
  check string "t7 1>" "\163Foo" M5.([%encode.Msgpack] ~v:v1 t7);
  check string "t7 2>" "\146\163Baz\163Foo" M5.([%encode.Msgpack] ~v:v6 t7);
  check bool "t7 1<" true M5.([%decode.Msgpack] ~v:"\163Foo" t7 = v1);
  check bool "t7 2<" true M5.([%decode.Msgpack] ~v:"\146\163Baz\163Foo" t7 = v6);
  check string "t8 1>" "\146\163Foo\163Bar" M5.([%encode.Msgpack] ~v:v8 t8);
  check string "t8 2>" "\163Bar" M5.([%encode.Msgpack] ~v:v8' t8);
  check bool "t8 1<" true M5.([%decode.Msgpack] ~v:"\146\163Foo\163Bar" t8 = v8);
  check bool "t8 2<" true M5.([%decode.Msgpack] ~v:"\163Bar" t8 = v8');
  check string "t9 1>" "\163Foo" M5.([%encode.Msgpack] ~v:v1 t9);
  check string "t9 2>" "\163Bar" M5.([%encode.Msgpack] ~v:v8' t9);
  check string "t9 3>" "\163Baz" M5.([%encode.Msgpack] ~v:v9 t9);
  check bool "t9 1<" true M5.([%decode.Msgpack] ~v:"\163Foo" t9 = v1);
  check bool "t9 2<" true M5.([%decode.Msgpack] ~v:"\163Bar" t9 = v8');
  check bool "t9 3<" true M5.([%decode.Msgpack] ~v:"\163Baz" t9 = v9);
  check string "t10 1>" "\163Foo" M5.([%encode.Msgpack] ~v:v1 t10);
  check string "t10 2>" "\146\163Baz\163Foo" M5.([%encode.Msgpack] ~v:v6 t10');
  check bool "t10 1<" true M5.([%decode.Msgpack] ~v:"\163Foo" t10 = v1);
  check bool "t10 2<" true M5.([%decode.Msgpack] ~v:"\146\163Baz\163Foo" t10' = v6)

(** A few polymorphic variant tests with S-Expressions *)
let test_polymorphic_variants_sexp () =
  check string "t1 1>" "Foo" M5.([%encode.Sexp] ~v:v1 t1);
  check string "t1 2>" "(Bar 42)" M5.([%encode.Sexp] ~v:v1' t1);
  check bool "t1 1<" true M5.([%decode.Sexp] ~v:"Foo" t1 = v1);
  check bool "t1 2<" true M5.([%decode.Sexp] ~v:"(Bar 42)" t1 = v1');
  check string "t2 1>" "foo" M5.([%encode.Sexp] ~v:v2 t2);
  check string "t2 2>" "(bar 42 bar)" M5.([%encode.Sexp] ~v:v2' t2);
  check bool "t2 1<" true M5.([%decode.Sexp] ~v:"foo" t2 = v2);
  check bool "t2 2<" true M5.([%decode.Sexp] ~v:"(bar 42 bar)" t2 = v2');
  check string "t3 1>" "(Foo((Foo())))" M5.([%encode.Sexp] ~v:v3 t3);
  check string "t3 2>" "(Bar((foo 42)(bar(12 foo))))" M5.([%encode.Sexp] ~v:v3' t3);
  check bool "t3 1<" true M5.([%decode.Sexp] ~v:"(Foo((Foo())))" t3 = v3);
  check bool "t3 2<" true M5.([%decode.Sexp] ~v:"(Bar((foo 42)(bar(12 foo))))" t3 = v3');
  check string "t4 1>" "Foo" M5.([%encode.Sexp] ~v:v1 (t4 Gendarme.int));
  check string "t4 2>" "(Bar 42)" M5.([%encode.Sexp] ~v:v1' (t4 Gendarme.int));
  check string "t4 3>" "(Baz 1)" M5.([%encode.Sexp] ~v:v4 (t4 Gendarme.int));
  check string "t4 4>" "(Baz test)" M5.([%encode.Sexp] ~v:v4' (t4 Gendarme.string));
  check bool "t4 1<" true M5.([%decode.Sexp] ~v:"Foo" (t4 Gendarme.int) = v1);
  check bool "t4 2<" true M5.([%decode.Sexp] ~v:"(Bar 42)" (t4 Gendarme.int) = v1');
  check bool "t4 3<" true M5.([%decode.Sexp] ~v:"(Baz 1)" (t4 Gendarme.int) = v4);
  check bool "t4 4<" true M5.([%decode.Sexp] ~v:"(Baz test)" (t4 Gendarme.string) = v4');
  check string "t5 1>" "Foo" M5.([%encode.Sexp] ~v:v1 t5);
  check string "t5 2>" "foo" M5.([%encode.Sexp] ~v:v2 t5);
  check string "t5 3>" "(Baz test)" M5.([%encode.Sexp] ~v:v4' t5);
  check string "t5 4>" "Qux" M5.([%encode.Sexp] ~v:v5 t5);
  check bool "t5 1<" true M5.([%decode.Sexp] ~v:"Foo" t5 = v1);
  check bool "t5 2<" true M5.([%decode.Sexp] ~v:"foo" t5 = v2);
  check bool "t5 3<" true M5.([%decode.Sexp] ~v:"(Baz test)" t5 = v4');
  check bool "t5 4<" true M5.([%decode.Sexp] ~v:"Qux" t5 = v5);
  check string "t6 1>" "Foo" M5.([%encode.Sexp] ~v:v1 t6);
  check string "t6 2>" "(Baz Foo)" M5.([%encode.Sexp] ~v:v6 t6);
  check bool "t6 1<" true M5.([%decode.Sexp] ~v:"Foo" t6 = v1);
  check bool "t6 2<" true M5.([%decode.Sexp] ~v:"(Baz Foo)" t6 = v6);
  check string "t7 1>" "Foo" M5.([%encode.Sexp] ~v:v1 t7);
  check string "t7 2>" "(Baz Foo)" M5.([%encode.Sexp] ~v:v6 t7);
  check bool "t7 1<" true M5.([%decode.Sexp] ~v:"Foo" t7 = v1);
  check bool "t7 2<" true M5.([%decode.Sexp] ~v:"(Baz Foo)" t7 = v6);
  check string "t8 1>" "(Foo Bar)" M5.([%encode.Sexp] ~v:v8 t8);
  check string "t8 2>" "Bar" M5.([%encode.Sexp] ~v:v8' t8);
  check bool "t8 1<" true M5.([%decode.Sexp] ~v:"(Foo Bar)" t8 = v8);
  check bool "t8 2<" true M5.([%decode.Sexp] ~v:"Bar" t8 = v8');
  check string "t9 1>" "Foo" M5.([%encode.Sexp] ~v:v1 t9);
  check string "t9 2>" "Bar" M5.([%encode.Sexp] ~v:v8' t9);
  check string "t9 3>" "Baz" M5.([%encode.Sexp] ~v:v9 t9);
  check bool "t9 1<" true M5.([%decode.Sexp] ~v:"Foo" t9 = v1);
  check bool "t9 2<" true M5.([%decode.Sexp] ~v:"Bar" t9 = v8');
  check bool "t9 3<" true M5.([%decode.Sexp] ~v:"Baz" t9 = v9);
  check string "t10 1>" "Foo" M5.([%encode.Sexp] ~v:v1 t10);
  check string "t10 2>" "(Baz Foo)" M5.([%encode.Sexp] ~v:v6 t10');
  check bool "t10 1<" true M5.([%decode.Sexp] ~v:"Foo" t10 = v1);
  check bool "t10 2<" true M5.([%decode.Sexp] ~v:"(Baz Foo)" t10' = v6)

(** A few polymorphic variant tests with TOML *)
let test_polymorphic_variants_toml ((module Gendarme_toml : TOML) as m) () =
  let module M5 = M5' (Gendarme_yojson) (Gendarme_toml) in
  check string "t1 1>" "__value = \"Foo\"\n" M5.([%encode.Toml] ~v:v1 t1);
  let v = if m == toml_toml then "__value = [[\"Bar\"], [42]]\n"
                            else "__value = [\"Bar\", 42]\n" in
  check string "t1 2>" v M5.([%encode.Toml] ~v:v1' t1);
  check bool "t1 1<" true M5.([%decode.Toml] ~v:"__value = \"Foo\"\n" t1 = v1);
  check bool "t1 2<" true M5.([%decode.Toml] ~v t1 = v1');
  check string "t2 1>" "__value = \"foo\"\n" M5.([%encode.Toml] ~v:v2 t2);
  let v = if m == toml_toml then "__value = [[\"bar\"], [42], [\"bar\"]]\n"
                            else "__value = [\"bar\", 42, \"bar\"]\n" in
  check string "t2 2>" v M5.([%encode.Toml] ~v:v2' t2);
  check bool "t2 1<" true M5.([%decode.Toml] ~v:"__value = \"foo\"\n" t2 = v2);
  check bool "t2 2<" true M5.([%decode.Toml] ~v t2 = v2');
  let v = if m == toml_toml then "__value = [[\"Foo\"], [[[[\"Foo\"], [[]]]]]]\n"
                            else "__value = [\"Foo\", [[\"Foo\", []]]]\n" in
  check string "t3 1>" v M5.([%encode.Toml] ~v:v3 t3);
  check bool "t3 1<" true M5.([%decode.Toml] ~v t3 = v3);
  (* An implementation bug in the Toml library prevents us to perform the [t3 2] tests *)
  if m != toml_toml then begin
    check string "t3 2>" "__value = [\"Bar\", {foo = 42, bar = [12, \"foo\"]}]\n" M5.([%encode.Toml] ~v:v3' t3);
    M5.([%decode.Toml] ~v:"__value = [\"Bar\", {foo = 42, bar = [12, \"foo\"]}]\n" t3 = v3')
    |> check bool "t3 2<" true
  end;
  check string "t4 1>" "__value = \"Foo\"\n" M5.([%encode.Toml] ~v:v1 (t4 Gendarme.int));
  let v = if m == toml_toml then "__value = [[\"Bar\"], [42]]\n" else "__value = [\"Bar\", 42]\n" in
  let v' = if m == toml_toml then "__value = [[\"Baz\"], [1]]\n" else "__value = [\"Baz\", 1]\n" in
  let v'' = if m == toml_toml then "__value = [[\"Baz\"], [\"test\"]]\n"
                              else "__value = [\"Baz\", \"test\"]\n" in
  check string "t4 2>" v M5.([%encode.Toml] ~v:v1' (t4 Gendarme.int));
  check string "t4 3>" v' M5.([%encode.Toml] ~v:v4 (t4 Gendarme.int));
  check string "t4 4>" v'' M5.([%encode.Toml] ~v:v4' (t4 Gendarme.string));
  check bool "t4 1<" true M5.([%decode.Toml] ~v:"__value = \"Foo\"\n" (t4 Gendarme.int) = v1);
  check bool "t4 2<" true M5.([%decode.Toml] ~v (t4 Gendarme.int) = v1');
  check bool "t4 3<" true M5.([%decode.Toml] ~v:v' (t4 Gendarme.int) = v4);
  check bool "t4 4<" true M5.([%decode.Toml] ~v:v'' (t4 Gendarme.string) = v4');
  check string "t5 1>" "__value = \"Foo\"\n" M5.([%encode.Toml] ~v:v1 t5);
  check string "t5 2>" "__value = \"foo\"\n" M5.([%encode.Toml] ~v:v2 t5);
  let v = if m == toml_toml then "__value = [[\"Baz\"], [\"test\"]]\n"
                            else "__value = [\"Baz\", \"test\"]\n" in
  check string "t5 3>" v M5.([%encode.Toml] ~v:v4' t5);
  check string "t5 4>" "__value = \"Qux\"\n" M5.([%encode.Toml] ~v:v5 t5);
  check bool "t5 1<" true M5.([%decode.Toml] ~v:"__value = \"Foo\"\n" t5 = v1);
  check bool "t5 2<" true M5.([%decode.Toml] ~v:"__value = \"foo\"\n" t5 = v2);
  check bool "t5 3<" true M5.([%decode.Toml] ~v t5 = v4');
  check bool "t5 4<" true M5.([%decode.Toml] ~v:"__value = \"Qux\"\n" t5 = v5);
  check string "t6 1>" "__value = \"Foo\"\n" M5.([%encode.Toml] ~v:v1 t6);
  (* An implementation bug in the Toml library prevents us to perform the [t6 1<] and [t6 2]
     tests *)
  if m != toml_toml then begin
    check bool "t6 1<" true M5.([%decode.Toml] ~v:"__value = \"Foo\"\n" t6 = v1);
    check string "t6 2>" "__value = [\"Baz\", \"Foo\"]\n" M5.([%encode.Toml] ~v:v6 t6);
    check bool "t6 2<" true M5.([%decode.Toml] ~v:"__value = [\"Baz\", \"Foo\"]\n" t6 = v6)
  end;
  check string "t7 1>" "__value = \"Foo\"\n" M5.([%encode.Toml] ~v:v1 t7);
  (* An implementation bug in the Toml library prevents us to perform the [t7 1<], [t7 2] and [t8 1]
     tests *)
  if m != toml_toml then begin
    check bool "t7 1<" true M5.([%decode.Toml] ~v:"__value = \"Foo\"\n" t7 = v1);
    check string "t7 2>" "__value = [\"Baz\", \"Foo\"]\n" M5.([%encode.Toml] ~v:v6 t7);
    check bool "t7 2<" true M5.([%decode.Toml] ~v:"__value = [\"Baz\", \"Foo\"]\n" t7 = v6);
    check string "t8 1>" "__value = [\"Foo\", \"Bar\"]\n" M5.([%encode.Toml] ~v:v8 t8);
    check bool "t8 1<" true M5.([%decode.Toml] ~v:"__value = [\"Foo\", \"Bar\"]" t8 = v8)
  end;
  check string "t8 2>" "__value = \"Bar\"\n" M5.([%encode.Toml] ~v:v8' t8);
  check bool "t8 2<" true M5.([%decode.Toml] ~v:"__value = \"Bar\"\n" t8 = v8');
  check string "t9 1>" "__value = \"Foo\"\n" M5.([%encode.Toml] ~v:v1 t9);
  check string "t9 2>" "__value = \"Bar\"\n" M5.([%encode.Toml] ~v:v8' t9);
  check string "t9 3>" "__value = \"Baz\"\n" M5.([%encode.Toml] ~v:v9 t9);
  check bool "t9 1<" true M5.([%decode.Toml] ~v:"__value = \"Foo\"\n" t9 = v1);
  check bool "t9 2<" true M5.([%decode.Toml] ~v:"__value = \"Bar\"\n" t9 = v8');
  check bool "t9 3<" true M5.([%decode.Toml] ~v:"__value = \"Baz\"\n" t9 = v9);
  check string "t10 1>" "__value = \"Foo\"\n" M5.([%encode.Toml] ~v:v1 t10);
  check bool "t10 1<" true M5.([%decode.Toml] ~v:"__value = \"Foo\"\n" t10 = v1);
  (* An implementation bug in the Toml library prevents us to perform the [t10] tests *)
  if m != toml_toml then begin
    check string "t10 2>" "__value = [\"Baz\", \"Foo\"]\n" M5.([%encode.Toml] ~v:v6 t10');
    check bool "t10 2<" true M5.([%decode.Toml] ~v:"__value = [\"Baz\", \"Foo\"]\n" t10' = v6)
  end

(** A few polymorphic variant tests with YAML *)
let test_polymorphic_variants_yaml () =
  check string "t1 1>" "Foo\n" M5.([%encode.Yaml] ~v:v1 t1);
  check string "t1 2>" "- Bar\n- 42\n" M5.([%encode.Yaml] ~v:v1' t1);
  check bool "t1 1<" true M5.([%decode.Yaml] ~v:"Foo" t1 = v1);
  check bool "t1 2<" true M5.([%decode.Yaml] ~v:"- Bar\n- 42" t1 = v1');
  check string "t2 1>" "foo\n" M5.([%encode.Yaml] ~v:v2 t2);
  check string "t2 2>" "- bar\n- 42\n- bar\n" M5.([%encode.Yaml] ~v:v2' t2);
  check bool "t2 1<" true M5.([%decode.Yaml] ~v:"foo" t2 = v2);
  check bool "t2 2<" true M5.([%decode.Yaml] ~v:"[\"bar\",42,\"bar\"]" t2 = v2');
  check string "t3 1>" "- Foo\n- - - Foo\n    - []\n" M5.([%encode.Yaml] ~v:v3 t3);
  check string "t3 2>" "- Bar\n- foo: 42\n  bar:\n  - 12\n  - foo\n" M5.([%encode.Yaml] ~v:v3' t3);
  check bool "t3 1<" true M5.([%decode.Yaml] ~v:"[\"Foo\",[[\"Foo\",[]]]]" t3 = v3);
  M5.([%decode.Yaml] ~v:"[\"Bar\",{\"foo\":42,\"bar\":[12,\"foo\"]}]" t3 = v3')
  |> check bool "t3 2<" true;
  check string "t4 1>" "Foo\n" M5.([%encode.Yaml] ~v:v1 (t4 Gendarme.int));
  check string "t4 2>" "- Bar\n- 42\n" M5.([%encode.Yaml] ~v:v1' (t4 Gendarme.int));
  check string "t4 3>" "- Baz\n- 1\n" M5.([%encode.Yaml] ~v:v4 (t4 Gendarme.int));
  check string "t4 4>" "- Baz\n- test\n" M5.([%encode.Yaml] ~v:v4' (t4 Gendarme.string));
  check bool "t4 1<" true M5.([%decode.Yaml] ~v:"Foo" (t4 Gendarme.int) = v1);
  check bool "t4 2<" true M5.([%decode.Yaml] ~v:"- Bar\n- 42" (t4 Gendarme.int) = v1');
  check bool "t4 3<" true M5.([%decode.Yaml] ~v:"- Baz\n- 1" (t4 Gendarme.int) = v4);
  check bool "t4 4<" true M5.([%decode.Yaml] ~v:"- Baz\n- test" (t4 Gendarme.string) = v4');
  check string "t5 1>" "Foo\n" M5.([%encode.Yaml] ~v:v1 t5);
  check string "t5 2>" "foo\n" M5.([%encode.Yaml] ~v:v2 t5);
  check string "t5 3>" "- Baz\n- test\n" M5.([%encode.Yaml] ~v:v4' t5);
  check string "t5 4>" "Qux\n" M5.([%encode.Yaml] ~v:v5 t5);
  check bool "t5 1<" true M5.([%decode.Yaml] ~v:"Foo" t5 = v1);
  check bool "t5 2<" true M5.([%decode.Yaml] ~v:"foo" t5 = v2);
  check bool "t5 3<" true M5.([%decode.Yaml] ~v:"- Baz\n- test" t5 = v4');
  check bool "t5 4<" true M5.([%decode.Yaml] ~v:"Qux" t5 = v5);
  check string "t6 1>" "Foo\n" M5.([%encode.Yaml] ~v:v1 t6);
  check string "t6 2>" "- Baz\n- Foo\n" M5.([%encode.Yaml] ~v:v6 t6);
  check bool "t6 1<" true M5.([%decode.Yaml] ~v:"Foo" t6 = v1);
  check bool "t6 2<" true M5.([%decode.Yaml] ~v:"- Baz\n- Foo" t6 = v6);
  check string "t7 1>" "Foo\n" M5.([%encode.Yaml] ~v:v1 t7);
  check string "t7 2>" "- Baz\n- Foo\n" M5.([%encode.Yaml] ~v:v6 t7);
  check bool "t7 1<" true M5.([%decode.Yaml] ~v:"Foo" t7 = v1);
  check bool "t7 2<" true M5.([%decode.Yaml] ~v:"- Baz\n- Foo" t7 = v6);
  check string "t8 1>" "- Foo\n- Bar\n" M5.([%encode.Yaml] ~v:v8 t8);
  check string "t8 2>" "Bar\n" M5.([%encode.Yaml] ~v:v8' t8);
  check bool "t8 1<" true M5.([%decode.Yaml] ~v:"- Foo\n- Bar" t8 = v8);
  check bool "t8 2<" true M5.([%decode.Yaml] ~v:"Bar" t8 = v8');
  check string "t9 1>" "Foo\n" M5.([%encode.Yaml] ~v:v1 t9);
  check string "t9 2>" "Bar\n" M5.([%encode.Yaml] ~v:v8' t9);
  check string "t9 3>" "Baz\n" M5.([%encode.Yaml] ~v:v9 t9);
  check bool "t9 1<" true M5.([%decode.Yaml] ~v:"Foo" t9 = v1);
  check bool "t9 2<" true M5.([%decode.Yaml] ~v:"Bar" t9 = v8');
  check bool "t9 3<" true M5.([%decode.Yaml] ~v:"Baz" t9 = v9);
  check string "t10 1>" "Foo\n" M5.([%encode.Yaml] ~v:v1 t10);
  check string "t10 2>" "- Baz\n- Foo\n" M5.([%encode.Yaml] ~v:v6 t10');
  check bool "t10 1<" true M5.([%decode.Yaml] ~v:"Foo" t10 = v1);
  check bool "t10 2<" true M5.([%decode.Yaml] ~v:"- Baz\n- Foo" t10' = v6)

(** Test optional field name feature *)
let test_no_field_name () =
  let module Gendarme_json = Gendarme_yojson in
  let module M = struct
    include Gendarme_json.Prelude
    type t = { foo: int [@json]; bar: string [@json] } [@@marshal]
    let v = { foo = 42; bar = "foo" }
  end in
  check string "t>" "{\"foo\":42,\"bar\":\"foo\"}" M.([%encode.Json] ~v t);
  check bool "t<" true M.([%decode.Json] ~v:"{\"foo\":42,\"bar\":\"foo\"}" t = v)

(** Test default value feature *)
let test_default_values () =
  let module Gendarme_json = Gendarme_yojson in
  let module M = struct
    include Gendarme_json.Prelude
    type t = { t_foo: int [@json "foo"] [@default 42]; t_bar: string [@json "bar"] } [@@marshal]
  end in
  check bool "t<" true M.([%decode.Json] ~v:"{\"bar\":\"foo\"}" t = { t_foo = 42; t_bar = "foo" })

(** Test safe mode feature *)
let test_safe_mode () =
  let module Gendarme_json = Gendarme_yojson in
  let module M = struct
    include Gendarme_json.Prelude
    type t1 = { t1_foo: int [@json "foo"] [@default 42];
                t1_bar: string [@marshal.json "bar"] } [@@marshal]
    type t1' = { t1'_foo: int [@json "foo"] [@default 42];
                 t1'_bar: string [@marshal.json "bar"] } [@@marshal { safe = false }]
    type t2 = { t2_foo: int [@json "foo"] [@default 42];
                t2_bar: string [@marshal.json "bar"] } [@@marshal.safe] [@@warning "-69"]
    type t2' = { t2'_foo: int [@json "foo"] [@default 42];
                 t2'_bar: string [@marshal.json "bar"] } [@@marshal safe] [@@warning "-69"]
    type t2'' = { t2''_foo: int [@json "foo"] [@default 42];
                  t2''_bar: string [@marshal.json "bar"] } [@@marshal { safe }] [@@warning "-69"]
    type t2''' = { t2'''_foo: int [@json "foo"] [@default 42];
                   t2'''_bar: string [@marshal.json "bar"] }
                 [@@marshal { safe = true }] [@@warning "-69"]
    type t3 = { t3_foo: int [@marshal.json "foo"] [@marshal.default 42];
                t3_bar: string [@marshal.json "bar"] } [@@marshal.safe]
    let v1 = { t1_foo = 42; t1_bar = "foo" }
    let v1' = { t1'_foo = 42; t1'_bar = "foo" }
    let v2 = { t2_foo = 0; t2_bar = "foo" }
    let v2' = { t2'_foo = 0; t2'_bar = "foo" }
    let v2'' = { t2''_foo = 0; t2''_bar = "foo" }
    let v2''' = { t2'''_foo = 0; t2'''_bar = "foo" }
    let v3 = { t3_foo = 42; t3_bar = "foo" }
  end in
  check bool "t1<" true M.([%decode.Json] ~v:"{\"bar\":\"foo\"}" t1 = v1);
  check bool "t1'<" true M.([%decode.Json] ~v:"{\"bar\":\"foo\"}" t1' = v1');
  (* Safe mode ignores unprefixed attributes *)
  check bool "t2<" true M.([%decode.Json] ~v:"{\"bar\":\"foo\"}" t2 = v2);
  check bool "t2'<" true M.([%decode.Json] ~v:"{\"bar\":\"foo\"}" t2' = v2');
  check bool "t2''<" true M.([%decode.Json] ~v:"{\"bar\":\"foo\"}" t2'' = v2'');
  check bool "t2'''<" true M.([%decode.Json] ~v:"{\"bar\":\"foo\"}" t2''' = v2''');
  check bool "t3<" true M.([%decode.Json] ~v:"{\"bar\":\"foo\"}" t3 = v3)

(** Test default value omission feature *)
let test_omit_default () =
  let module Gendarme_json = Gendarme_yojson in
  let module M = struct
    include Gendarme_json.Prelude
    type t1 = { t1_foo: int [@json "foo"] [@default 42];
                t1_bar: string [@json "bar"] } [@@marshal { omit_default }]
    let v1 = { t1_foo = 42; t1_bar = "foo" }
    let v1' = { t1_foo = 42; t1_bar = "" }
    let v1'' = { t1_foo = 0; t1_bar = "foo" }
    type t2 = { t2_foo: int [@json "foo"] [@default 42] [@omit_default true];
                t2_bar: string [@json "bar"] } [@@marshal]
    let v2 = { t2_foo = 42; t2_bar = "foo" }
    let v2' = { t2_foo = 42; t2_bar = "" }
    let v2'' = { t2_foo = 0; t2_bar = "foo" }
    type t3 = { t3_foo: int [@json "foo"] [@yaml omit_default] [@default 42] [@omit_default];
                t3_bar: string [@json "bar"; { omit_default }] [@yaml "bar"] } [@@marshal]
    let v3 = { t3_foo = 42; t3_bar = "foo" }
    let v3' = { t3_foo = 42; t3_bar = "" }
    let v3'' = { t3_foo = 0; t3_bar = "foo" }
    type t4 = { t4_foo: int [@json "foo"] [@yaml { omit_default = true }] [@default 42];
                t4_bar: string [@json "bar"] [@yaml "bar"; { omit_default = false }] }
              [@@marshal omit_default]
    let v4 = { t4_foo = 42; t4_bar = "foo" }
    let v4' = { t4_foo = 42; t4_bar = "" }
    let v4'' = { t4_foo = 0; t4_bar = "foo" }
  end in
  check bool "t1 1<" true M.([%decode.Json] ~v:"{\"bar\":\"foo\"}" t1 = v1);
  check string "t1 1>" "{\"bar\":\"foo\"}" M.([%encode.Json] ~v:v1 t1);
  check bool "t1 2<" true M.([%decode.Json] ~v:"{}" t1 = v1');
  check string "t1 2>" "{}" M.([%encode.Json] ~v:v1' t1);
  check bool "t1 3<" true M.([%decode.Json] ~v:"{\"foo\":0,\"bar\":\"foo\"}" t1 = v1'');
  check string "t1 3>" "{\"foo\":0,\"bar\":\"foo\"}" M.([%encode.Json] ~v:v1'' t1);
  check bool "t2 1<" true M.([%decode.Json] ~v:"{\"bar\":\"foo\"}" t2 = v2);
  check string "t2 1>" "{\"bar\":\"foo\"}" M.([%encode.Json] ~v:v2 t2);
  check bool "t2 2<" true M.([%decode.Json] ~v:"{\"bar\":\"\"}" t2 = v2');
  check string "t2 2>" "{\"bar\":\"\"}" M.([%encode.Json] ~v:v2' t2 );
  check bool "t2 3<" true M.([%decode.Json] ~v:"{\"foo\":0,\"bar\":\"foo\"}" t2 = v2'');
  check string "t2 3>" "{\"foo\":0,\"bar\":\"foo\"}" M.([%encode.Json] ~v:v2'' t2);
  check bool "t3 1j<" true M.([%decode.Json] ~v:"{\"bar\":\"foo\"}" t3 = v3);
  check string "t3 1j>" "{\"bar\":\"foo\"}" M.([%encode.Json] ~v:v3 t3);
  check bool "t3 2j<" true M.([%decode.Json] ~v:"{}" t3 = v3');
  check string "t3 2j>" "{}" M.([%encode.Json] ~v:v3' t3);
  check bool "t3 3j<" true M.([%decode.Json] ~v:"{\"foo\":0,\"bar\":\"foo\"}" t3 = v3'');
  check string "t3 3j>" "{\"foo\":0,\"bar\":\"foo\"}" M.([%encode.Json] ~v:v3'' t3);
  check bool "t3 1y<" true M.([%decode.Yaml] ~v:"bar: foo" t3 = v3);
  check string "t3 1y>" "bar: foo\n" M.([%encode.Yaml] ~v:v3 t3);
  check bool "t3 2y<" true M.([%decode.Yaml] ~v:"bar: \"\"" t3 = v3');
  check string "t3 2y>" "bar: \"\"\n" M.([%encode.Yaml] ~v:v3' t3);
  check bool "t3 3y<" true M.([%decode.Yaml] ~v:"t3_foo: 0\nbar: foo" t3 = v3'');
  check string "t3 3y>" "t3_foo: 0\nbar: foo\n" M.([%encode.Yaml] ~v:v3'' t3);
  check bool "t4 1j<" true M.([%decode.Json] ~v:"{\"bar\":\"foo\"}" t4 = v4);
  check string "t4 1j>" "{\"bar\":\"foo\"}" M.([%encode.Json] ~v:v4 t4);
  check bool "t4 2j<" true M.([%decode.Json] ~v:"{}" t4 = v4');
  check string "t4 2j>" "{}" M.([%encode.Json] ~v:v4' t4);
  check bool "t4 3j<" true M.([%decode.Json] ~v:"{\"foo\":0,\"bar\":\"foo\"}" t4 = v4'');
  check string "t4 3j>" "{\"foo\":0,\"bar\":\"foo\"}" M.([%encode.Json] ~v:v4'' t4);
  check bool "t4 1y<" true M.([%decode.Yaml] ~v:"bar: foo" t4 = v4);
  check string "t4 1y>" "bar: foo\n" M.([%encode.Yaml] ~v:v4 t4);
  check bool "t4 2y<" true M.([%decode.Yaml] ~v:"bar: \"\"" t4 = v4');
  check string "t4 2y>" "bar: \"\"\n" M.([%encode.Yaml] ~v:v4' t4);
  check bool "t4 3y<" true M.([%decode.Yaml] ~v:"t4_foo: 0\nbar: foo" t4 = v4'');
  check string "t4 3y>" "t4_foo: 0\nbar: foo\n" M.([%encode.Yaml] ~v:v4'' t4)

(** Test automatic tagging feature *)
let test_tag () =
  let module Gendarme_json = Gendarme_yojson in
  let module M = struct
    include Gendarme_json.Prelude
    type t1 = { t1_foo: int; t1_bar: string } [@@marshal { tag = [json; yaml; csv.json] }]
    let v1 = { t1_foo = 42; t1_bar = "foo" }
    type t2 = { t2_foo: int [@marshal.tag json]; t2_bar: string [@marshal.tag json; yaml] }
              [@@marshal.safe]
    let v2 = { t2_foo = 42; t2_bar = "foo" }
    let v2' = { t2_foo = 0; t2_bar = "foo" }
  end in
  check bool "t1 j<" true M.([%decode.Json] ~v:"{\"t1_foo\":42,\"t1_bar\":\"foo\"}" t1 = v1);
  check string "t1 j>" "{\"t1_foo\":42,\"t1_bar\":\"foo\"}" M.([%encode.Json] ~v:v1 t1);
  check bool "t1 y<" true M.([%decode.Yaml] ~v:"t1_foo: 42\nt1_bar: foo" t1 = v1);
  check string "t1 y>" "t1_foo: 42\nt1_bar: foo\n" M.([%encode.Yaml] ~v:v1 t1);
  check bool "t1 c<" true M.([%decode.Csv.Json] ~v:"t1_foo,t1_bar\n42,foo" t1 = v1);
  check string "t1 c>" "t1_foo,t1_bar\n42,foo\n" M.([%encode.Csv.Json] ~v:v1 t1);
  check bool "t2 j<" true M.([%decode.Json] ~v:"{\"t2_foo\":42,\"t2_bar\":\"foo\"}" t2 = v2);
  check string "t2 j>" "{\"t2_foo\":42,\"t2_bar\":\"foo\"}" M.([%encode.Json] ~v:v2 t2);
  check bool "t2 y<" true M.([%decode.Yaml] ~v:"t2_bar: foo" t2 = v2');
  check string "t2 y>" "t2_bar: foo\n" M.([%encode.Yaml] ~v:v2 t2)

(** Test automatic tag naming feature *)
let test_tag_name () =
  let module Gendarme_json = Gendarme_yojson in
  let module M = struct
    include Gendarme_json.Prelude
    type t1 = { t1_foo: int [@json] [@yaml] [@tag_name "foo"]; t1_bar: string [@json "bar"] }
              [@@marshal]
    let v1 = { t1_foo = 42; t1_bar = "foo" }
    let v1' = { t1_foo = 42; t1_bar = "" }
    type t2 = { t2_foo: int [@tag json; yaml] [@tag_name "foo"];
                t2_bar: string [@json { tag_name = "bar" }] } [@@marshal]
    let v2 = { t2_foo = 42; t2_bar = "foo" }
    let v2' = { t2_foo = 42; t2_bar = "" }
    type t3 = { t3_foo: int [@json "xxx"] [@yaml] [@tag_name "foo"]; t3_bar: string [@json "bar"] }
              [@@marshal]
    let v3 = { t3_foo = 42; t3_bar = "foo" }
    let v3' = { t3_foo = 42; t3_bar = "" }
  end in
  check bool "t1 j<" true M.([%decode.Json] ~v:"{\"foo\":42,\"bar\":\"foo\"}" t1 = v1);
  check string "t1 j>" "{\"foo\":42,\"bar\":\"foo\"}" M.([%encode.Json] ~v:v1 t1);
  check bool "t1 y<" true M.([%decode.Yaml] ~v:"foo: 42" t1 = v1');
  check string "t1 y>" "foo: 42\n" M.([%encode.Yaml] ~v:v1 t1);
  check bool "t2 j<" true M.([%decode.Json] ~v:"{\"foo\":42,\"bar\":\"foo\"}" t2 = v2);
  check string "t2 j>" "{\"foo\":42,\"bar\":\"foo\"}" M.([%encode.Json] ~v:v2 t2);
  check bool "t2 y<" true M.([%decode.Yaml] ~v:"foo: 42" t2 = v2');
  check string "t2 y>" "foo: 42\n" M.([%encode.Yaml] ~v:v2 t2);
  check bool "t3 j<" true M.([%decode.Json] ~v:"{\"xxx\":42,\"bar\":\"foo\"}" t3 = v3);
  check string "t3 j>" "{\"xxx\":42,\"bar\":\"foo\"}" M.([%encode.Json] ~v:v3 t3);
  check bool "t3 y<" true M.([%decode.Yaml] ~v:"foo: 42" t3 = v3');
  check string "t3 y>" "foo: 42\n" M.([%encode.Yaml] ~v:v3 t3)

(** Test type variables support *)
let test_type_variables () =
  let module Gendarme_json = Gendarme_yojson in
  let module M = struct
    include Gendarme_json.Prelude
    type 'a t1 = 'a list [@@marshal]
    let (v1 : int t1) = [1; 2; 3]
    type ('a, _, 'b) t2 = 'a * 'b [@@marshal]
    let (v2 : (int, bool, string) t2) = (1, "a")
    let v1' = [(1, "a")]
    type 'x t3 = Foo of 'x [@@marshal]
    let v3 = Foo "x"
  end in
  check bool "t1(i) j<" true M.([%decode.Json] ~v:"[1,2,3]" (t1 Gendarme.int) = v1);
  check string "t1(i) j>" "[1,2,3]" M.([%encode.Json] ~v:v1 (t1 Gendarme.int));
  let t2ibs = Gendarme.(M.t2 int bool string) in
  check bool "t2(ibs) j<" true M.([%decode.Json] ~v:"[1,\"a\"]" t2ibs = v2);
  check string "t2(ibs) j>" "[1,\"a\"]" M.([%encode.Json] ~v:v2 t2ibs);
  check bool "t1(t2(ibs)) j<" true M.([%decode.Json] ~v:"[[1,\"a\"]]" (t1 t2ibs) = v1');
  check string "t1(t2(ibs)) j>" "[[1,\"a\"]]" M.([%encode.Json] ~v:v1' (t1 t2ibs));
  check bool "t3(s) j<" true M.([%decode.Json] ~v:"[\"Foo\",\"x\"]" (t3 Gendarme.string) = v3);
  check string "t3(s) j>" "[\"Foo\",\"x\"]" M.([%encode.Json] ~v:v3 (t3 Gendarme.string))

(** Test variant tagging *)
let test_variant_tag_name () =
  let module Gendarme_json = Gendarme_yojson in
  let module M = struct
    include Gendarme_json.Prelude
    type t1 = Foo of int [@tag_name "Bar"] | Bar of string [@tag_name "Foo"]
            | Baz of int * string [@@marshal]
    let v1 = Foo 42
    let v1' = Bar "baz"
    let v1'' = Baz (42, "foo")
    type t2 = [`Foo of int [@tag_name "Bar"] | `Bar of string [@tag_name "Foo"]
              | `Baz of int * string] [@@marshal]
    let v2 = `Foo 42
    let v2' = `Bar "baz"
    let v2'' = `Baz (42, "foo")
  end in
  check bool "t1 1<" true M.([%decode.Json] ~v:"[\"Bar\",42]" t1 = v1);
  check bool "t1 2<" true M.([%decode.Json] ~v:"[\"Foo\",\"baz\"]" t1 = v1');
  check bool "t1 3<" true M.([%decode.Json] ~v:"[\"Baz\",42,\"foo\"]" t1 = v1'');
  check string "t1 1>" "[\"Bar\",42]" M.([%encode.Json] ~v:v1 t1);
  check string "t1 2>" "[\"Foo\",\"baz\"]" M.([%encode.Json] ~v:v1' t1);
  check string "t1 3>" "[\"Baz\",42,\"foo\"]" M.([%encode.Json] ~v:v1'' t1);
  check bool "t2 1<" true M.([%decode.Json] ~v:"[\"Bar\",42]" t2 = v2);
  check bool "t2 2<" true M.([%decode.Json] ~v:"[\"Foo\",\"baz\"]" t2 = v2');
  check bool "t2 3<" true M.([%decode.Json] ~v:"[\"Baz\",42,\"foo\"]" t2 = v2'');
  check string "t2 1>" "[\"Bar\",42]" M.([%encode.Json] ~v:v2 t2);
  check string "t2 2>" "[\"Foo\",\"baz\"]" M.([%encode.Json] ~v:v2' t2);
  check string "t2 3>" "[\"Baz\",42,\"foo\"]" M.([%encode.Json] ~v:v2'' t2)

(** Test variant morphing *)
let test_variant_format () =
  let module Gendarme_json = Gendarme_yojson in
  let module M = struct
    include Gendarme_json.Prelude
    type t1 = Foo1 | Bar1 of int | Baz1 of int * string [@@marshal { format = flat }]
    let v1 = Foo1
    let v1' = Bar1 42
    let v1'' = Baz1 (12, "baz")
    type t2 = Foo2 | Bar2 of int | Baz2 of int * string [@@marshal { format = nested }]
    let v2 = Foo2
    let v2' = Bar2 42
    let v2'' = Baz2 (12, "baz")
    type t3 = Foo3 of int | Bar3 of int * string [@@marshal { format = unboxed }]
    let v3 = Foo3 42
    let v3' = Bar3 (12, "baz")
    type t4 = [`Foo4 | `Bar4 of int | `Baz4 of int * string] [@@marshal { format = flat }]
    let v4 = `Foo4
    let v4' = `Bar4 42
    let v4'' = `Baz4 (12, "baz")
    type t5 = [`Foo5 | `Bar5 of int | `Baz5 of int * string] [@@marshal { format = nested }]
    let v5 = `Foo5
    let v5' = `Bar5 42
    let v5'' = `Baz5 (12, "baz")
    type t6 = [`Foo6 of int | `Bar6 of int * string] [@@marshal { format = unboxed }]
    let v6 = `Foo6 42
    let v6' = `Bar6 (12, "baz")
    type t7 = Foo7 of int | Bar7 of int [@@marshal { format = unboxed } ]
    let v7 = Foo7 42
    let v7' = Bar7 42
  end in
  check bool "t1 1<" true M.([%decode.Json] ~v:"\"Foo1\"" t1 = v1);
  check bool "t1 2<" true M.([%decode.Json] ~v:"[\"Bar1\",42]" t1 = v1');
  check bool "t1 3<" true M.([%decode.Json] ~v:"[\"Baz1\",12,\"baz\"]" t1 = v1'');
  check string "t1 1>" "\"Foo1\"" M.([%encode.Json] ~v:v1 t1);
  check string "t1 2>" "[\"Bar1\",42]" M.([%encode.Json] ~v:v1' t1);
  check string "t1 3>" "[\"Baz1\",12,\"baz\"]" M.([%encode.Json] ~v:v1'' t1);
  check bool "t2 1<" true M.([%decode.Json] ~v:"\"Foo2\"" t2 = v2);
  check bool "t2 2<" true M.([%decode.Json] ~v:"[\"Bar2\",42]" t2 = v2');
  check bool "t2 3<" true M.([%decode.Json] ~v:"[\"Baz2\",[12,\"baz\"]]" t2 = v2'');
  check string "t2 1>" "\"Foo2\"" M.([%encode.Json] ~v:v2 t2);
  check string "t2 2>" "[\"Bar2\",42]" M.([%encode.Json] ~v:v2' t2);
  check string "t2 3>" "[\"Baz2\",[12,\"baz\"]]" M.([%encode.Json] ~v:v2'' t2);
  check bool "t3 1<" true M.([%decode.Json] ~v:"42" t3 = v3);
  check bool "t3 2<" true M.([%decode.Json] ~v:"[12,\"baz\"]" t3 = v3');
  check string "t3 1>" "42" M.([%encode.Json] ~v:v3 t3);
  check string "t3 2>" "[12,\"baz\"]" M.([%encode.Json] ~v:v3' t3);
  check bool "t4 1<" true M.([%decode.Json] ~v:"\"Foo4\"" t4 = v4);
  check bool "t4 2<" true M.([%decode.Json] ~v:"[\"Bar4\",42]" t4 = v4');
  check bool "t4 3<" true M.([%decode.Json] ~v:"[\"Baz4\",12,\"baz\"]" t4 = v4'');
  check string "t4 1>" "\"Foo4\"" M.([%encode.Json] ~v:v4 t4);
  check string "t4 2>" "[\"Bar4\",42]" M.([%encode.Json] ~v:v4' t4);
  check string "t4 3>" "[\"Baz4\",12,\"baz\"]" M.([%encode.Json] ~v:v4'' t4);
  check bool "t5 1<" true M.([%decode.Json] ~v:"\"Foo5\"" t5 = v5);
  check bool "t5 2<" true M.([%decode.Json] ~v:"[\"Bar5\",42]" t5 = v5');
  check bool "t5 3<" true M.([%decode.Json] ~v:"[\"Baz5\",[12,\"baz\"]]" t5 = v5'');
  check string "t5 1>" "\"Foo5\"" M.([%encode.Json] ~v:v5 t5);
  check string "t5 2>" "[\"Bar5\",42]" M.([%encode.Json] ~v:v5' t5);
  check string "t5 3>" "[\"Baz5\",[12,\"baz\"]]" M.([%encode.Json] ~v:v5'' t5);
  check bool "t6 1<" true M.([%decode.Json] ~v:"42" t6 = v6);
  check bool "t6 2<" true M.([%decode.Json] ~v:"[12,\"baz\"]" t6 = v6');
  check string "t6 1>" "42" M.([%encode.Json] ~v:v6 t6);
  check string "t6 2>" "[12,\"baz\"]" M.([%encode.Json] ~v:v6' t6);
  check bool "t7 1<" true M.([%decode.Json] ~v:"42" t7 = v7);
  (* [t7 2] cannot be performed, as there is an inherent ambiguity in the boxing of values *)
  check string "t7 1>" "42" M.([%encode.Json] ~v:v7 t7);
  check string "t7 2>" "42" M.([%encode.Json] ~v:v7' t7)

(** Transcoding tests between JSON and YAML *)
let test_transcode_json_yaml () =
  let module Gendarme_json = Gendarme_yojson in
  let module M = struct
    include Gendarme_json.Prelude
    (** Recursive type *)
    type t = { t_foo: int list [@json "foo"] [@yaml "foo"];
               t_bar: t list [@json "bar"] [@yaml "bar"] } [@@marshal]
  end in
  let json = "{\"foo\":[42,12],\"bar\":[{\"foo\":[12],\"bar\":[]}]}" in
  let yaml = "foo:\n- 42\n- 12\nbar:\n- foo:\n  - 12\n  bar: []\n" in
  check string "JSON->JSON" json ([%transcode Json => Json] ~v:json M.t);
  check string "JSON->YAML" yaml ([%transcode Json => Yaml] ~v:json M.t);
  check string "JSON<-YAML" json ([%transcode Json <= Yaml] ~v:yaml M.t);
  check string "YAML<-YAML" yaml ([%transcode Yaml <= Yaml] ~v:yaml M.t);
  [%transcode Csv.Json => Csv.Json] ~v:"1,2,3" Gendarme.(tuple3 int int int)
  |> check string "CSV<JSON>->CSV<JSON>" "1,2,3\n";
  [%remarshal Json => Yaml] ~v:(Yojson.Safe.from_string json) M.t |> Yaml.to_string_exn
  |> check string "JSON>YAML" yaml

(** Test exceptions raised by [Gendarme] *)
let test_exceptions () =
  let module Gendarme_json = Gendarme_yojson in
  let module M = struct
    include Gendarme_json.Prelude
    type _ Gendarme.t += Foo
    type t1 = { t1_foo: int [@json "foo"]; t1_bar: string [@json "bar"] }
              [@@marshal disallow_unknown_fields]
    type t1' = { t1_foo: int [@json "foo"]; t1_bar: string [@json "bar"] } [@@marshal]
    type t2 = Foo [@@marshal]
    type t3 = { t3_foo: t2 [@json "foo"] } [@@marshal]
    type t4 = Bar of t1 [@@marshal]
  end in
  (fun () -> Gendarme.default ~v:0 (fun () -> M.Foo) () |> ignore)
  |> check_raises "unimplemented_case" Gendarme.Unimplemented_case;
  (fun () -> [%encode.Json] ~v:0 (fun () -> M.Foo) |> ignore)
  |> check_raises "unimplemented_case" Gendarme.Unimplemented_case;
  (fun () -> [%decode.Json] ~v:"{\"baz\": 0}" M.t1 |> ignore)
  |> check_raises "unknown_field" (Gendarme.Unknown_field "baz");
  check unit "unknown_field" () ([%decode.Json] ~v:"{\"baz\": 0}" M.t1' |> ignore);
  (fun () -> [%decode.Json] ~v:"\"0\"" Gendarme.int |> ignore)
  |> check_raises "type_error" Gendarme.Type_error;
  (fun () -> [%decode.Json] ~v:"\"Bar\"" M.t2 |> ignore)
  |> check_raises "type_error" Gendarme.Type_error;
  (fun () -> [%decode.Json] ~v:"[\"Bar\",{\"xxx\":\"yyy\"}]" M.t4 |> ignore)
  |> check_raises "type_error" Gendarme.Type_error;
  (fun () -> [%decode.Json] ~v:"{\"foo\": \"Foo\"}" M.t3 |> ignore)
  |> check_raises "unknown_alt_default" Gendarme.Unknown_alt_default

(** Run the test suite *)
let () =
  run "ppx_marshal" [
    ("simple types",
      ("test_simple_types_cbor", `Quick, test_simple_types_cbor)::
      ("test_simple_types_csv", `Quick, test_simple_types_csv)::
      ("test_simple_types_csv_json", `Quick, test_simple_types_csv_json)::
      ("test_simple_types_csv_yaml", `Quick, test_simple_types_csv_yaml)::
      modularize ("test_simple_types_json", `Quick, test_simple_types_json) json @
      ("test_simple_types_msgpack", `Quick, test_simple_types_msgpack)::
      ("test_simple_types_sexp", `Quick, test_simple_types_sexp)::
      modularize ("test_simple_types_toml", `Quick, test_simple_types_toml) toml @
      [("test_simple_types_yaml", `Quick, test_simple_types_yaml)]);
    ("numbers",
      ("test_numbers_cbor", `Quick, test_numbers_cbor)::
      ("test_numbers_csv", `Quick, test_numbers_csv)::
      ("test_numbers_csv_json", `Quick, test_numbers_csv_json)::
      modularize ("test_numbers_json", `Quick, test_numbers_json) json @
      ("test_numbers_msgpack", `Quick, test_numbers_msgpack)::
      ("test_numbers_sexp", `Quick, test_numbers_sexp)::
      modularize ("test_numbers_toml", `Quick, test_numbers_toml) toml @
      [("test_numbers_yaml", `Quick, test_numbers_yaml)]);
    ("records",
      ("test_records_cbor", `Quick, test_records_cbor)::
      ("test_records_csv", `Quick, test_records_csv)::
      ("test_records_csv_json", `Quick, test_records_csv_json)::
      modularize ("test_records_json", `Quick, test_records_json) json @
      ("test_records_msgpack", `Quick, test_records_msgpack)::
      ("test_records_sexp", `Quick, test_records_sexp)::
      modularize ("test_records_toml", `Quick, test_records_toml) toml @
      [("test_records_yaml", `Quick, test_records_yaml)]);
    ("variants",
      ("test_variants_cbor", `Quick, test_variants_cbor)::
      ("test_variants_csv", `Quick, test_variants_csv)::
      ("test_variants_csv_json", `Quick, test_variants_csv_json)::
      modularize ("test_variants_json", `Quick, test_variants_json) json @
      ("test_variants_msgpack", `Quick, test_variants_msgpack)::
      ("test_variants_sexp", `Quick, test_variants_sexp)::
      modularize ("test_variants_toml", `Quick, test_variants_toml) toml @
      [("test_variants_yaml", `Quick, test_variants_yaml)]);
    ("proxies",
      ("test_proxies_cbor", `Quick, test_proxies_cbor)::
      ("test_proxies_csv", `Quick, test_proxies_csv)::
      ("test_proxies_csv_json", `Quick, test_proxies_csv_json)::
      modularize ("test_proxies_json", `Quick, test_proxies_json) json @
      ("test_proxies_msgpack", `Quick, test_proxies_msgpack)::
      ("test_proxies_sexp", `Quick, test_proxies_sexp)::
      modularize ("test_proxies_toml", `Quick, test_proxies_toml) toml @
      [("test_proxies_yaml", `Quick, test_proxies_yaml)]);
    ("wrappers",
      ("test_wrappers_cbor", `Quick, test_wrappers_cbor)::
      ("test_wrappers_csv", `Quick, test_wrappers_csv)::
      ("test_wrappers_csv_json", `Quick, test_wrappers_csv_json)::
      modularize ("test_wrappers_json", `Quick, test_wrappers_json) json @
      ("test_wrappers_msgpack", `Quick, test_wrappers_msgpack)::
      ("test_wrappers_sexp", `Quick, test_wrappers_sexp)::
      modularize ("test_wrappers_toml", `Quick, test_wrappers_toml) toml @
      [("test_wrappers_yaml", `Quick, test_wrappers_yaml)]);
    ("polymorphic variants",
      ("test_polymorphic_variants_cbor", `Quick, test_polymorphic_variants_cbor)::
      ("test_polymorphic_variants_csv", `Quick, test_polymorphic_variants_csv)::
      ("test_polymorphic_variants_csv_json", `Quick, test_polymorphic_variants_csv_json)::
      modularize ("test_polymorphic_variants_json", `Quick, test_polymorphic_variants_json) json @
      ("test_polymorphic_variants_msgpack", `Quick, test_polymorphic_variants_msgpack)::
      ("test_polymorphic_variants_sexp", `Quick, test_polymorphic_variants_sexp)::
      modularize ("test_polymorphic_variants_toml", `Quick, test_polymorphic_variants_toml) toml @
      [("test_polymorphic_variants_yaml", `Quick, test_polymorphic_variants_yaml)]);
    ("features", [
      ("test_no_field_name", `Quick, test_no_field_name);
      ("test_default_values", `Quick, test_default_values);
      ("test_safe_mode", `Quick, test_safe_mode);
      ("test_omit_default", `Quick, test_omit_default);
      ("test_tag", `Quick, test_tag);
      ("test_tag_name", `Quick, test_tag_name);
      ("test_type_variables", `Quick, test_type_variables);
      ("test_variant_tag_name", `Quick, test_variant_tag_name);
      ("test_variant_format", `Quick, test_variant_format);
    ]);
    ("misc", [
      ("test_transcode_json_yaml", `Quick, test_transcode_json_yaml);
      ("test_exceptions", `Quick, test_exceptions)
    ])
  ]
