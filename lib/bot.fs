module Bot

open System.Threading.Tasks

open Discord
open Discord.WebSocket

type GuildConfig = {
    name: string
    can_netban: bool
    staff_roles: int64 array
}

type BotConfig = Map<uint64, GuildConfig>

// provides database, a thin discord wrapper, and where they get used together
type Bote(client: DiscordSocketClient, config: BotConfig) =
    member this.try_guild_cfg (guild: SocketGuild): GuildConfig option =
        if config.ContainsKey guild.Id then
            Some config[guild.Id]
        else None
    // member this.try_guild_cfg (guild: SocketGuild): GuildConfig option = failwith "todo"
    // member this.service<'t>(): 't = failwith "todo"
    member this.get_warnings (user: SocketUser): Task<obj list> = failwith "todo"
    member this.get_channel (id: uint64): SocketTextChannel = client.GetChannel id :?> _

    member this.send channel text = task {
        let channel = this.get_channel channel
        let! _ = channel.SendMessageAsync(
            text,
            allowedMentions = AllowedMentions.None
        )
        ()
    }
