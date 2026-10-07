module Pawprint

let EPOCH = 1767225600000UL // jan 1 2026
let TIME_BITS = 41
let SECTION_A_BITS = 6
let SECTION_B_BITS = 17

let ALPHABET = "0123456789abcdefghjkmnpqrstvwxyz"

let ALPHABET_INV = [| // ascii -> digit value; 255 means not in alphabet
    for input_char in 0..255 do
        let input_char = '0' + char input_char
        Seq.tryFindIndex (fun c -> System.Char.ToLowerInvariant c = input_char) ALPHABET |? 255
        |> byte
|]

type Pawprint = Pawprint of uint64 with
    override this.ToString (): string = 
        let (Pawprint data) = this
        System.String [| // grab each digit's 5 bits
            for i = 12 downto 0 do
                ALPHABET[data >>> i * 5 &&& 0b11111UL |> int]
        |]
        
    member this.as_datetime () =
        let (Pawprint data) = this
        let time_4ms = data >>> 64 - TIME_BITS
        let time_1ms = time_4ms * 4UL
        let time_unix = time_1ms + EPOCH
        System.DateTimeOffset.FromUnixTimeMilliseconds(int64 time_unix)

let from_v7 (uuid: System.Guid) =
    // UUIDv7 non-const fields
    let bytes = uuid.ToByteArray true
    let unix_ts_ms = 
        [  for i in 0..5 do uint64 bytes[5-i] <<< 8*i ]
        |> fold (|||) 0UL
    let rand_a_counter = 
        uint64 bytes[7]
        ||| (uint64 bytes[6] &&& 0b00001111UL <<< 8)
    let rand_b =
        [  for i in 0..6 do uint64 bytes[15-i] <<< 8*i ]
        |> fold (|||) 0UL
        ||| (uint64 bytes[8] &&& 0b00111111UL <<< 56)
        
    // my fields
    let paw_ms = unix_ts_ms - EPOCH
    let paw_a = rand_a_counter &&& ~~~(System.UInt64.MaxValue <<< SECTION_A_BITS)
    let paw_b = rand_b &&& ~~~(System.UInt64.MaxValue <<< SECTION_B_BITS)

    paw_ms / 4UL <<< 64 - TIME_BITS
    ||| (paw_a <<< 64 - TIME_BITS - SECTION_A_BITS)
    ||| paw_b
    |> Pawprint

let pawprint () =
    from_v7 (System.Guid.CreateVersion7())

let parse (str: string) =
    if str.Length > 13 then // too big
        None
    else
    let digit_values_ = 
        str.ToCharArray()
        >>= fun x -> ALPHABET_INV[int (x - '0')]
    if Seq.exists (fun x -> x = 255uy) digit_values_ then // non-digits
        None
    else
    let digit_values: byte array = Array.zeroCreate 13
    digit_values_.CopyTo(digit_values, 13 - digit_values_.Length)
    if digit_values[0] > 15uy then // max is fzzzzzzzzzzzz
        None
    else

    [
        for i in 0..12 do
            uint64 digit_values[(12 - i)] <<< i * 5
    ]
    |> fold (|||) 0UL
    |> Pawprint 
    |> Some
