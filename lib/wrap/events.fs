module Wrap.Events

open System.Threading.Tasks

open Discord
open Discord.WebSocket

type BanMetadata =
| RegularBan
| Netban of SocketGuildUser
| Ageban of SocketGuildUser

// marks events sent by LGBT to features
type IDiscordEvent = interface end

type GuildReady = GuildReady with interface IDiscordEvent

type Join = Join of SocketGuildUser with interface IDiscordEvent
type Leave = Leave of SocketUser with interface IDiscordEvent
type Kick = Kick of SocketGuildUser * SocketGuildUser
type Ban = Ban of SocketUser * string * BanMetadata with interface IDiscordEvent
type Unban = Ban of SocketGuildUser * BanMetadata

type UsernameChange = UsernameChange of SocketGuildUser * old_username: string with interface IDiscordEvent

type ChannelTextMessage = ChannelTextMessage of SocketTextChannel * SocketMessage  with interface IDiscordEvent

type MessageDeleted = MessageDeleted of IMessage  with interface IDiscordEvent
type MessageEdited = MessageEdited of string * SocketMessage  with interface IDiscordEvent
