module Events

open Discord.WebSocket

type BanMetadata =
| Regular of SocketGuildUser
| Netban of SocketGuildUser
| Ageban of SocketGuildUser

type Join = Join of SocketGuildUser
type Leave = Leave of SocketGuildUser
type Kick = Kick of SocketGuildUser * SocketGuildUser
type Ban = Ban of SocketGuildUser * string * BanMetadata
type Unban = Ban of SocketGuildUser * BanMetadata

type UsernameChange = UsernameChange of SocketGuildUser * string