module Features.Joinlog

open Formats

open System
open System.Threading.Tasks
open System.Collections.Generic
open Discord
open Discord.WebSocket

open Wrap.Events
open Feature
open Bot
    
type JoinlogConfig = {
    join_channel: uint64
    message_channel: uint64
}

let joinlog = feature<JoinlogConfig> "Joinlog" "Reports for user joins, leaves, and updates" {
    GatewayIntents.GuildMembers
    
    fun ctx (Join user) -> task {
        let msg = $"✅ {Formats.Inline user} joined."
        
        let! warnings = ctx.bot.get_warnings user
    
        let advisories = [
            match user.MutualGuilds |> List.ofSeq with
            | [] -> failwith "todo: joined, but no shared guilds"
            | [_] -> "🔰 Does not share any other servers."
            | a::b::rest ->
                let other = if user.Guild = a then b else a
                let name = ctx.bot.try_guild_cfg other >>= _.name |? other.Name
                if rest.Length > 0 then
                    $"💱 From {name} and {rest.Length} others"
                else
                    $"💱 From {name}"
    
            match warnings with
            | [] -> ()
            | _ ->
                failwith "todo"
        ]
        let channel = ctx.bot.get_channel ctx.cfg.join_channel
        let! _ = channel.SendMessageAsync(
            msg::advisories |> String.concat "\n> ",
            allowedMentions = AllowedMentions.None
        )
        ()
    }
        
    fun { bot = bot; cfg = cfg } (UsernameChange(user, old)) ->
        bot.send cfg.join_channel $"🔄 `{old}` ▷ {Formats.Inline user}."

    !/  "fetch" 
        "List the warnings, bans, and other info for a user" {
        Arg.user "user" "User to fetch warnings and info for"
        fun ctx user -> task {
            do! ctx.invocation.RespondAsync(
                "todo",
                ephemeral = true,
                allowedMentions = AllowedMentions.None
            )
        }
    }
}
