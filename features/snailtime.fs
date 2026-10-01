module Features.SnailTime

open System

open Discord.WebSocket

type Punishment =
| Timeout of minutes: int64
| Ban

type SnailTimeConfig = {
    memelord_role: uint64 // SocketRole
    snail_time_channel: uint64 // SocketTextChannel
    snail_time_name: string
    levels: Map<int64, Punishment> // warn count:
}
