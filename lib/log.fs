module Log

open System
open System.Threading.Tasks

type Tag =
| Lgbt
| Info
| Errr
| Warn
| Feat
| Cmnd
| Dsrd
| Wskt

let fg_rgb r g b =
    $"\x1b[38;2;{r};{g};{b}m"
let bg_rgb r g b =
    $"\x1b[48;2;{r};{g};{b}m"
let fg_reset = "\x1b[39m"

let fg = {|
    rst = "\x1b[39m"
    bk = "\x1b[30m"
    rd = "\x1b[31m"
    gn = "\x1b[32m"
    yl = "\x1b[33m"
    bl = "\x1b[34m"
    mg = "\x1b[35m"
    cn = "\x1b[36m"
    gy = "\x1b[37m"
    lt = {|
        gy = "\x1b[90m"
        rd = "\x1b[91m"
        gn = "\x1b[92m"
        yl = "\x1b[93m"
        bl = "\x1b[94m"
        mg = "\x1b[95m"
        cn = "\x1b[96m"
        wt = "\x1b[97m"
    |}
|}


let st = {|
    rst = "\x1b[49m\x1b[0m"
    uln = "\x1b[4m"
    bld = "\x1b[1m"
|}

let fg_8b x = $"\x1b[38;5;{x}m"

let fg_orange = fg_8b 99

let log_mailbox = new MailboxProcessor<(Tag * string)>(
    fun mailbox -> async {
        let mutable last_timestamp = ""
        let mutable last_date = DateTime.Now.Date
        while true do
            let! tag, msg = mailbox.Receive()
            let now = DateTime.Now
            if now.Date <> last_date then
                last_date <- now.Date
                let line = String.replicate 60 "-"
                let datestamp = $"%02d{now.Month}/%02d{now.Day}"
                printfn $"%8s{datestamp} ------ {line}"
            let stamp =
                // $"%02d{now.Month}/%02d{now.Day} %02d{now.Hour}:%02d{now.Minute}:%02d{now.Second}"
                $"%02d{now.Hour}h%02d{now.Minute}:%02d{now.Second}"
            let stamp =
                if stamp = last_timestamp then
                    // 12:24:06
                      "        "
                else
                    last_timestamp <- stamp
                    stamp
            let lines = msg.Split '\n'
            let level_stamp =
                match tag with
                | Lgbt -> $"{fg.lt.bl}[LGBT]{fg.rst}"
                | Info -> $"{fg.lt.wt}[INFO]{fg.bk}"
                | Errr -> $"{fg.rd}[ERRR]{fg.rst}"
                | Feat -> $"{fg_8b 177}[FEAT]{fg.rst}"
                | Warn -> $"{fg.lt.yl}[WARN]{fg.rst}"
                | Cmnd -> $"{fg_8b 208}[CMND]{fg.rst}"
                | Dsrd -> $"{fg_8b 63}[DSRD]{fg.rst}"
                | Wskt -> $"{fg.lt.cn}[WSKT]{fg.rst}"
            printfn $"{stamp} {level_stamp} {lines[0]}"
            for line in lines[1..] do
                printfn $"              {fg.bk}|{fg.rst} {line}"
            printf $"{fg.rst}"
    })
log_mailbox.Start()

let mutable last_log_time = DateTime.Now
let log tag (msg: string) =
    log_mailbox.Post (tag, msg)

// let log_ level msg = log level msg; Task.CompletedTask

let log_nest level tag (msg: string) =
    let indent line = String.replicate level "  " + line
    log tag (msg.Split '\n' >>= indent |> String.concat "\n")
