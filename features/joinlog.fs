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

// let (--/) a (x: GuildEventContext<'c> -> 'a -> 'b) = x

let on_event<'t, 'b, 'c> (x: GuildEventContext<'c> -> 't -> 'b) = x

let mutual_server_advisory guild (user: SocketUser) (bot: Bote) =
    match user.MutualGuilds |> List.ofSeq with
    | [] -> "🚷 Does not share *any* servers."
    | [_] -> "🔰 Does not share any other servers."
    | a::b::rest ->
        let other = if guild = a then b else a
        let name = bot.nice_guild_name other
        if rest.Length > 0 then
            $"💱 From {name} and {rest.Length} others"
        else
            $"💱 From {name}"

let joinlog = feature<JoinlogConfig> "Joinlog" "Reports for user joins, leaves, and updates" {
    GatewayIntents.GuildMembers

    on_event( fun ctx (Join user) -> task {
        let msg = $"✅ {Formats.Inline user} joined."

        let! report = ctx.bot.fetch_user_report user
        
        let advisories = [
            if user.CreatedAt > DateTimeOffset.Now - TimeSpan.FromDays 7 then
                $"🔰 Created on {Formats.DateRelative user.CreatedAt}"

            mutual_server_advisory user.Guild user ctx.bot

            if report.is_netbanned then
                match report.netban_reason with
                | Some reason -> $"🌐🖨 Netbanned for {reason}"
                | None -> $"🌐🖨 Netbanned for ?"
            if report.is_agebanned then
                $"🚼🖨 Agebanned"
                
            for guild_report in report.guilds do
                let distinct_ban = guild_report.is_banned && not guild_report.is_netban && not guild_report.is_ageban
                match 
                    guild_report.warning_level > 0,
                    distinct_ban
                    with
                | true, true ->
                    $"🖨 Banned and {guild_report.warning_level} warnings in {guild_report.short_name}"
                | false, true ->
                    $"🖨 Banned in {guild_report.short_name}"
                | true, false ->
                    $"⚠️ {guild_report.warning_level} warnings in {guild_report.short_name}"
                | false, false ->
                    ()
                
        ]
        let channel = ctx.bot.get_channel ctx.cfg.join_channel
        let! _ = channel.SendMessageAsync(
            msg::advisories |> String.concat "\n> ",
            allowedMentions = AllowedMentions.None
        )
        ()
    })
        
    fun { bot = bot; cfg = cfg } (UsernameChange(user, old)) ->
        bot.send cfg.join_channel $"🔄 `{old}` ▷ {Formats.Inline user}."

    !/  "fetch" 
        "List the warnings, bans, and other info for a user" {
        Arg.user "user" "User to fetch warnings and info for"
        fun ctx user -> task {

            let! report = ctx.bot.fetch_user_report user

            let msg = [
                $"ℹ {Formats.Inline user}:"
                if user.CreatedAt > DateTimeOffset.Now - TimeSpan.FromDays 7 then
                    $"> 🔰 Created {Formats.DateRelative user.CreatedAt }"
                else
                    $"> 🕒 Created {Formats.Date user.CreatedAt }"

                "> " + mutual_server_advisory ctx.guild user ctx.bot

                if report.is_netbanned then
                    match report.netban_reason with
                    | Some reason -> $"> 🌐🖨 Netbanned for {reason}"
                    | None -> $"> 🌐🖨 Netbanned for ?"
                if report.is_agebanned then
                    $"> 🚼🖨 Agebanned"

                for guild_report in report.guilds do
                    let distinct_ban = guild_report.is_banned && not guild_report.is_netban && not guild_report.is_ageban
                    if guild_report.warnings.Count > 0 && distinct_ban then
                        $"**{guild_report.short_name}** - {guild_report.warning_level} and banned."
                    else if guild_report.warnings.Count > 0 then
                        $"**{guild_report.short_name}** - {guild_report.warning_level}."
                    else
                        $"**{guild_report.short_name}** - banned."
                    for warn in guild_report.warnings do
                        let symbol = 
                            match warn.level with
                            | x when x < 0 -> "❇"
                            | 0 -> "ℹ"
                            | _ -> "⚠"
                        let reason = if warn.is_expired then $"EXPIRED {warn.reason}" else warn.reason
                        $"> {symbol} {Formats.Date warn.date} {warn.level} {reason}"

                    if distinct_ban then
                        match guild_report.ban_reason with
                        | Some reason -> $"> 🖨 {reason}"
                        | None -> $"> 🖨 (no reason provided)"
            ]
            
            do! ctx.invocation.RespondAsync(
                msg |> String.concat "\n",
                ephemeral = true,
                allowedMentions = AllowedMentions.None
            )
        }
    }
    
}
