module Wrap.Events

open System.Threading.Tasks

open Discord.WebSocket

type BanMetadata =
| RegularBan
| Netban of SocketGuildUser
| Ageban of SocketGuildUser

type IDiscordEvent = interface end

type GuildReady = GuildReady with interface IDiscordEvent

type Join = Join of SocketGuildUser with interface IDiscordEvent
type Leave = Leave of SocketUser with interface IDiscordEvent
type Kick = Kick of SocketGuildUser * SocketGuildUser
type Ban = Ban of SocketUser * string * BanMetadata with interface IDiscordEvent
type Unban = Ban of SocketGuildUser * BanMetadata

type UsernameChange = UsernameChange of SocketGuildUser * old_username: string with interface IDiscordEvent

type ChannelTextMessage = ChannelTextMessage of SocketTextChannel * SocketMessage  with interface IDiscordEvent
