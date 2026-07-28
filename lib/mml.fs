[<AutoOpen>]
module mml

type _Map =
    static member inline Map (x: _ option, f) = Option.map f x
    static member inline Map (x: _ array, f) = Array.map f x
    static member inline Map (x: _ list, f) = List.map f x
    static member inline Map (x: _ seq, f) = Seq.map f x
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
    static member inline OrElse (a: 'a, b: 'a option) = Option.defaultValue a b
    // TODO: are these others lhs/rhs flipped??
    static member inline OrElse (a: 'a option, b: 'a option) = Option.orElse a b
    static member inline OrElse (a: 'a option, b: Result<'a, 'e>) =
        match a with
        | Some a -> Ok a
        | None -> b
    static member inline OrElse (a: Result<'a, 'ea>, b: Result<'a, 'eb>) =
        match a, b with
        | Ok a, _ -> Ok a
        | _, Ok b -> Ok b
        | Error e, Error eb -> Error (e, eb)
let inline or_else<
    ^a, ^b, ^c when (^a or ^b or _OrElse): (static member OrElse: ^a * ^b -> ^c)
    > (a: ^a) (b: ^b) =
    ((^a or ^b or _OrElse): (static member OrElse: ^a * ^b -> ^c) (a, b))
let inline (|?) lhs rhs = or_else rhs lhs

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