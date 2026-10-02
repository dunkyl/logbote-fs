namespace Formats

open System
open Discord.WebSocket

type Formats =

    // static member Inline(user: SocketGuildUser) =
    //     $"`{user.Username}` ({user.Mention})"
    static member Inline(user: SocketUser) =
        $"`{user.Username}` ({user.Mention})"

    static member DateRelative(date: DateTimeOffset) =
        $"<t:{date.ToUnixTimeSeconds()}:f>"
        
    static member Date(date: DateTimeOffset) =
        $"<t:{date.ToUnixTimeSeconds()}:D>"
