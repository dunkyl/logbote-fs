namespace Formats

open System
open Discord
open Discord.WebSocket

type Formats =

    // static member Inline(user: SocketGuildUser) =
    //     $"`{user.Username}` ({user.Mention})"
    static member Inline(user: IUser) =
        $"`{user.Username}` ({user.Mention})"

    static member DateRelative(date: DateTimeOffset) =
        $"<t:{date.ToUnixTimeSeconds()}:f>"
        
    static member Date(date: DateTimeOffset) =
        $"<t:{date.ToUnixTimeSeconds()}:D>"

    static member Minutes(minutes: int) =
        if minutes = 60 then
            "1 hour"
        else if minutes = 1 then
            $"1 minute"
        else if minutes % 60 = 0 then
            $"{minutes/60} hours"
        else
            $"{minutes} minutes"
