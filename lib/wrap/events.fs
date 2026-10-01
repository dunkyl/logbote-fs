module Wrap.Events

open System.Threading.Tasks

open Discord.WebSocket


type BanMetadata =
| Regular of SocketGuildUser
| Netban of SocketGuildUser
| Ageban of SocketGuildUser

type IHasGuild = 
    abstract member guild: uint64

type IPairWithHandler<'fn0, 'r> =
    abstract member adapt_handler: ('fn0 -> 'r) -> ('r)

type Join = Join of SocketGuildUser with // dispatched 
    interface IPairWithHandler<SocketGuildUser, Task> with 
        member this.adapt_handler handler = let (Join user) = this in handler user
    interface IHasGuild with member this.guild = let (Join arg) = this in arg.Guild.Id
        
type Leave = Leave of SocketGuildUser
type Kick = Kick of SocketGuildUser * SocketGuildUser
type Ban = Ban of SocketGuildUser * string * BanMetadata
type Unban = Ban of SocketGuildUser * BanMetadata

type UsernameChange = UsernameChange of SocketGuildUser * old_username: string // dispatched

type ChannelTextMessage = ChannelTextMessage of SocketTextChannel * SocketMessage with // dispatched
    interface IHasGuild with member this.guild = let (ChannelTextMessage (a, _)) = this in a.Guild.Id
// type GuildCommandInvoked = GuildCommandInvoked of SocketSlashCommand with // dispatched 
//     interface IHasGuild with member this.guild =
//                                     let (GuildCommandInvoked arg) = this
//                                     arg.GuildId.Value
