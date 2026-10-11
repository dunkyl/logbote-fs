module Wrap.Events

open System.Threading.Tasks

open Discord
open Discord.WebSocket

type BanMetadata =
| RegularBan
| Netban of SocketUser

// marks events sent by LGBT to features
type IDiscordEvent = interface end

type GuildReady = GuildReady with interface IDiscordEvent

type Join = Join of SocketGuildUser 
    with interface IDiscordEvent
type Leave = Leave of SocketUser 
    with interface IDiscordEvent
type Kick = Kick of SocketUser * SocketUser
    with interface IDiscordEvent
type Ban = Ban of SocketUser * string * BanMetadata
    with interface IDiscordEvent
type Unban = Unban of SocketUser
    with interface IDiscordEvent

type UsernameChange = UsernameChange of string * SocketGuildUser
    with interface IDiscordEvent

type ChannelTextMessage = ChannelTextMessage of SocketTextChannel * SocketMessage
    with interface IDiscordEvent
type MessageDeleted = MessageDeleted of IMessage
    with interface IDiscordEvent
type MessageEdited = MessageEdited of string * SocketMessage
    with interface IDiscordEvent
