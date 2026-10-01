namespace Formats

open Discord.WebSocket

type Formats =

    static member Inline(user: SocketGuildUser) =
        $"`{user.Username}` ({user.Mention})"