[<AutoOpen>]
module mml

open System.Threading.Tasks

type _Map =
    static member inline Map (x: _ option, f) = Option.map f x
    static member inline Map (x: _ array, f) = Array.map f x
    static member inline Map (x: _ list, f) = List.map f x
    static member inline Map (x: _ seq, f) = Seq.map f x
    static member inline Map (x: _ Task, f) = task { let! x = x in return f x }
let inline map<
    'x, 'y, ^xs, 'ys when (^xs or _Map): (static member Map: ^xs * ('x -> 'y) -> ^ys)
    > ([<InlineIfLambda>] f) x =
    ((^xs or _Map): (static member Map: ^xs * ('x -> 'y)  -> ^ys) (x, f))
let inline (>>=) lhs rhs = map rhs lhs

type _Rev =
    static member inline Rev (x: _ array) = Array.rev x
    static member inline Rev (x: _ list) = List.rev x
    static member inline Rev (x: _ seq) = Seq.rev x
let inline rev<
    ^xs when (^xs or _Rev): (static member Rev: ^xs -> ^xs)
    > x =
    ((^xs or _Rev): (static member Rev: ^xs -> ^xs) x)

type _Flat =
    static member inline Flat (x: _ seq) = Seq.concat x
    static member inline Flat (x: _ array) = Array.concat x
let inline flat<
    ^rs, ^xs when (^xs or _Flat): (static member Flat: ^xs -> ^rs)
    > x =
    ((^xs or _Flat): (static member Flat: ^xs -> ^rs) x)

type _Filter =
    static member inline Filter (x: _ array, f) = Array.filter f x
    static member inline Filter (x: _ list, f) = List.filter f x
    static member inline Filter (x: _ seq, f) = Seq.filter f x
    // static member inline Filter (x: Task<_ array>, f) = task {
    //     return 
    // }
let inline filter<
    'x, 'y, ^xs when (^xs or _Filter): (static member Filter: ^xs * ('x -> 'y) -> ^xs)
    > ([<InlineIfLambda>] f) x =
    ((^xs or _Filter): (static member Filter: ^xs * ('x -> 'y) -> ^xs) (x, f))

type _IntoOption =
    static member inline IntoOption (x: 'x option) = x
    static member inline IntoOption (x: Result<'x, 'e>) = match x with Ok x -> Some x | _ -> None
let inline into_option<
    ^x, ^y when (^x or _IntoOption): (static member IntoOption: ^x -> ^y option)
    > (x: ^x) =
    ((^x or _IntoOption): (static member IntoOption: ^x -> ^y option) x)

type _OrElse =
    static member inline OrElse (value: 'a option, alt: 'a) = Option.defaultValue alt value 
    static member inline OrElse (value: 'a option, alt: 'a option) = Option.orElse alt value 
    // static member inline OrElse (value: 'a option, alt: Result<'a, 'e>) =
    //     match value with
    //     | Some a -> Ok a
    //     | None -> alt
    static member inline OrElse (value: Result<'a, 'ea>, alt: 'a) = Result.defaultValue alt value
    static member inline OrElse (value: Result<'a, 'ea>, alt: Result<'a, 'eb>) =
        match value, alt with
        | Ok a, _ -> Ok a
        | _, Ok b -> Ok b
        | Error e, Error eb -> Error (e, eb)
let inline or_else<
    ^a, ^b, ^c when (^a or ^b or _OrElse): (static member OrElse: ^a * ^b -> ^c)
    > (value: ^a) (alt: ^b) =
    ((^a or ^b or _OrElse): (static member OrElse: ^a * ^b -> ^c) (value, alt))
let inline (|?) lhs rhs = or_else lhs rhs

// this or expect?
type _UnwrapOrRaise =
    static member inline UnwrapOrRaise (value: 'a option, e: exn) = Option.defaultWith (fun () -> raise e) value 
    static member inline UnwrapOrRaise (value: Result<'a, 'ea>, e: exn) = Result.defaultWith (fun _ -> raise e) value 
let inline unwrap_or_raise<
    ^a, ^c when (^a or _UnwrapOrRaise): (static member UnwrapOrRaise: ^a * exn -> ^c)
    > (value: ^a) (e: exn) =
    ((^a or _UnwrapOrRaise): (static member UnwrapOrRaise: ^a * exn -> ^c) (value, e))
let inline (|?!) lhs rhs = unwrap_or_raise lhs rhs

type Option<'a> with
    member this.expect message: 'a =
        match this with
        | Some v -> v
        | None -> failwith message

type _Fold =
    static member inline Fold (x: _ array, init, f) = Array.fold f init x
    static member inline Fold (x: _ list, init, f) = List.fold f init x
    static member inline Fold (x: _ seq, init, f) = Seq.fold f init x
let inline fold<
    'x, 'state, ^xs when (^xs or _Fold): (static member Fold: ^xs * 'state * ('state -> 'x -> 'state) -> 'state)
    > ([<InlineIfLambda>] f) init xs =
    ((^xs or _Fold): (static member Fold: ^xs * 'state * ('state -> 'x -> 'state) -> 'state) (xs, init, f))

let split2 (p: string) (s: string) =
    let xs = s.Split(p, 2)
    xs[0], xs[1]

type _Take1st =
    static member inline Take1st (x: _ seq) = x |> Seq.head 
    static member inline Take1st ((x, _)) = x
    static member inline Take1st ((x, _, _)) = x
    static member inline Take1st ((x, _, _, _)) = x
let inline take_first<
    'x, ^xs when (^xs or _Take1st): (static member Take1st: ^xs -> 'x)
    > xs =
    ((^xs or _Take1st): (static member Take1st: ^xs -> 'x) xs)

type _Skip1st =
    static member inline Skip1st (x: _ seq) = x |> Seq.skip 1 
    static member inline Skip1st ((_, x, y)) = (x, y)
    static member inline Skip1st ((_, x, y, z)) = (x, y, z)
    static member inline Skip1st ((_, x, y, z, w)) = (x, y, z, w)
let inline skip_first<
    'x, ^xs when (^xs or _Skip1st): (static member Skip1st: ^xs -> 'x)
    > xs =
    ((^xs or _Skip1st): (static member Skip1st: _ -> _) xs)

type _Take2nd =
    static member inline Take2nd (x: _ seq) = x |> Seq.skip 1 |> Seq.head 
    static member inline Take2nd ((_, x)) = x
    static member inline Take2nd ((_, x, _)) = x
    static member inline Take2nd ((_, x, _, _)) = x
let inline take_second<
    'x, ^xs when (^xs or _Take2nd): (static member Take2nd: ^xs -> 'x)
    > xs =
    ((^xs or _Take2nd): (static member Take2nd: _ -> _) xs)
    
let inline take2 xs = xs |> Seq.pairwise |> Seq.head

let mutable_map (xs: (('k * 'v) seq)) = 
    System.Collections.Generic.Dictionary(xs >>= System.Collections.Generic.KeyValuePair)

let null_as_option x =
    if isNull x then None else Some x

[<AutoOpen>]
module IO =
    let try_read_file path =
        if System.IO.File.Exists path then
            Some (System.IO.File.ReadAllText path)
        else
            None

[<AutoOpen>]
module ActivePatterns =
    open System.Text.RegularExpressions
    // bind another variable in a pattern, such as to match two cases with different numbers of fields
    let (|AndLet|) value input = (value, input)

    let (|Matches|_|) (re: Regex) input =
        let m = re.Match input
        if m.Success then
            Some (m.Groups >>= _.Value |> skip_first |> List.ofSeq)
        else
            None
