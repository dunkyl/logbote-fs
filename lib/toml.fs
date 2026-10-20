module Toml

open System
open FSharp.Reflection

open Tomlyn.Model

type MissingRequiredKey (name, ty) =
    inherit exn()
    member val name: string = name
    member val ty: Type = ty

module Util =
    let construct_list_of_t (t: Type) (items: obj list) =
        let list_t = typedefof<_ list>.MakeGenericType [| t |]
        let list_t_cons item list = Activator.CreateInstance(list_t, [| item; list |])
        let empty_list_t = (list_t.GetProperty "Empty").GetValue null
        List.foldBack list_t_cons items empty_list_t
    let construct_map (ty: Type) items =
        let entry_type = FSharpType.MakeTupleType ty.GenericTypeArguments
        let entries = 
            items >>= fun item -> FSharpValue.MakeTuple([|fst item; snd item|], entry_type)
            |> construct_list_of_t entry_type
        Activator.CreateInstance(ty, [|entries|])

let is_generic_of<'m> (ty: Type) =
    ty.IsGenericType && ty.GetGenericTypeDefinition() = typedefof<'m>

let implements_interface<'i> (ty: Type) =
    not(isNull (ty.GetInterface typeof<'i>.Name))

let implements_interface_def<'i> (ty: Type) =
    ty.GetInterfaces() |> Seq.exists is_generic_of<'i>

let primitive_types = Set.ofList [
    // in toml:
    typeof<bool>.FullName
    typeof<int64>.FullName
    typeof<double>.FullName
    typeof<string>.FullName
    typeof<DateTime>.FullName

    // trivially convertable:
    // typeof<uint>.FullName
    typeof<uint64>.FullName
    typeof<int>.FullName
]

let rec is_probably_constructable_from (ty: Type) (node: obj) =
    if primitive_types.Contains ty.FullName then
        node.GetType() = ty
        ||  match node with
            | :? int64 ->
                ty = typeof<int> || ty = typeof<uint64>
            | _ -> false
        
    else
        match node with
        | :? TomlTable as table when FSharpType.IsRecord ty ->
            FSharpType.GetRecordFields ty |> Seq.forall (fun f -> table.ContainsKey f.Name)
        | _ ->
            failwith "todo"

let rec from_toml_obj_ty (ty: Type) (node: obj) =
    if primitive_types.Contains ty.FullName then
        if ty = node.GetType() then
            node
        else
            match node with
            | :? string as s when ty = typeof<int64> -> Int64.Parse s
            | :? string as s when ty = typeof<uint64> -> UInt64.Parse s
            | :? int64 as i when ty = typeof<uint64> -> uint64 i
            | :? int64 as i when ty = typeof<int> -> int i
            | _ -> failwith $"todo: primitive {ty} from {node}: {node.GetType()}"
    else
        if FSharpType.IsRecord ty then
            let table = node :?> TomlTable
            FSharpValue.MakeRecord(ty, [|
                for field in FSharpType.GetRecordFields ty do
                    if not(table.ContainsKey field.Name) then
                        if is_generic_of<obj option> field.PropertyType then
                            let none_case = FSharpType.GetUnionCases field.PropertyType |> Seq.find (fun c -> c.Name = "None")
                            FSharpValue.MakeUnion(none_case, [||])
                        else
                            raise (MissingRequiredKey(field.Name, field.PropertyType))
                    else
                        from_toml_obj_ty field.PropertyType table[field.Name]
            |])
        else if is_generic_of<obj option> ty then
            if isNull node then
                let none_case = FSharpType.GetUnionCases ty |> Seq.find (fun c -> c.Name = "None")
                FSharpValue.MakeUnion(none_case, [||])
            else
                let some_case = FSharpType.GetUnionCases ty |> Seq.find (fun c -> c.Name = "Some")
                let inner_ty = ty.GenericTypeArguments[0]
                let v = from_toml_obj_ty inner_ty node
                FSharpValue.MakeUnion(some_case, [|v|])
        else if FSharpType.IsUnion ty then
            let cases = FSharpType.GetUnionCases ty

            let try_as_case (node: obj) (case: UnionCaseInfo) =
                if case.GetFields().Length = 0 then
                    match node with
                    | :? string as s when s = case.Name.ToLowerInvariant() -> Some (case, [||])
                    | _ -> None
                else if case.GetFields().Length = 1 then
                    let inner_ty = case.GetFields().[0].PropertyType
                    if is_probably_constructable_from inner_ty node then
                        let v = from_toml_obj_ty inner_ty node
                        Some (case, [|v|])
                    else
                        None
                else
                    failwith "todo"

            match Seq.tryPick (try_as_case node) cases with
            | Some (case, args) ->
                FSharpValue.MakeUnion(case, args)
            | _ -> failwith $"could not find matching case for {ty} from {node}"
        else if is_generic_of<Map<int, obj>> ty then
            let table = node :?> TomlTable
            let key_ty, val_ty = ty.GenericTypeArguments |> take2
            let entries = [
                for KeyValue(k, v) in table do
                    from_toml_obj_ty key_ty k, from_toml_obj_ty val_ty v
            ]
            Util.construct_map ty entries
        else if ty.IsArray then
            let arr = node :?> TomlArray
            let val_ty = ty.GetElementType()
            let xs = [| for x in arr do from_toml_obj_ty val_ty x |]
            let res = Array.CreateInstance(val_ty, xs.Length)
            for i, x in Seq.indexed xs do
                res.SetValue(x, i)
            res
        else
            failwith $"todo {ty} from {node}"

let from_toml_obj<'t> (node: TomlObject) =
    from_toml_obj_ty typeof<'t> node :?> 't



let rec schema_for (ty: Type): System.Collections.Generic.Dictionary<string, obj> =
    if ty = typeof<string> then
        mutable_map ["type", "string"]
    else if ty = typeof<bool> then
        mutable_map ["type", "boolean"]
    #nowarn "3536"
    else if implements_interface_def<System.Numerics.INumber<int>> ty then
        mutable_map ["type", "number"]
    else if implements_interface<Discord.IEntity<uint64>> ty then
        let nice_name = ty.Name.Replace("Socket", "")
        mutable_map ["type", "number"; "description", $"{nice_name} ID"]
    else if FSharpType.IsRecord ty then
        let properties =
            [
                for field in FSharpType.GetRecordFields ty do
                    let is_optional = is_generic_of<obj option> field.PropertyType
                    if is_optional then
                        false, field.Name, schema_for (field.PropertyType.GetGenericArguments()[0])
                    else
                        true, field.Name, schema_for field.PropertyType
            ]
        let required_names = properties |> filter take_first >>= take_second
        mutable_map [
            "type", "object"
            "properties", Map.ofList (properties >>= skip_first)
            "required", required_names
        ]
    else if FSharpType.IsUnion ty then
        let cases = FSharpType.GetUnionCases ty
        let fieldless_cases = cases |> filter (fun c -> c.GetFields().Length = 0)
        let single_field_cases = cases |> filter (fun c -> c.GetFields().Length = 1)
        let many_field_cases = cases |> filter (fun c -> c.GetFields().Length > 1)
        if many_field_cases.Length > 0 then failwith "todo many fields"
        mutable_map [
            "anyOf", [
                mutable_map [
                    "enum", fieldless_cases >>= _.Name.ToLowerInvariant() :> obj
                ]
                for case in single_field_cases do
                    schema_for (case.GetFields().[0].PropertyType)
            ]
        ]
    else if is_generic_of<Map<int, obj>> ty then
        let key_ty, val_ty = ty.GetGenericArguments() |> take2
        let key_pattern =
            if implements_interface_def<System.Numerics.INumber<int>> key_ty then
                "^(0x)?[0-9]+$"
            else if key_ty = typeof<string> then
                ".*"
            else
                failwith "todo"
        mutable_map [
            "type", "object"
            "patternProperties", mutable_map [
                key_pattern, schema_for val_ty
            ]
        ]
    else if is_generic_of<obj list> ty then
        mutable_map [
            "type", "array"
            "items", schema_for (ty.GetGenericArguments()[0])
        ]
    else if ty.IsArray then
        mutable_map [
            "type", "array"
            "items", schema_for (ty.GetElementType())
        ]
    else
        failwith $"todo {ty}"
