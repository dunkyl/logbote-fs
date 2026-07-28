module Bot

open Discord
open Discord.WebSocket


type GuildCfg = {
    short_name: string
}

// provides database, a thin discord wrapper, and where they get used together
type Bote(client: DiscordSocketClient) =
    member this.guild_cfg  (guild: SocketGuild): GuildCfg option = failwith "todo"
    member this.service<'t>(): 't = failwith "todo"
    member this.get_warnings (user: SocketUser): obj list = failwith "todo"