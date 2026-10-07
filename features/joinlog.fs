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

let mutual_guild_advisory (bot: Bote) this_guild (user: SocketUser) list_all  =
    match user.MutualGuilds |> List.ofSeq with
    | [] -> "🚷 Does not share *any* servers."
    | [_] -> "🔰 Only shares this server."
    | many ->
        let rest = List.filter ((<>) this_guild) many
        let rest_names = rest >>= bot.nice_guild_name
        if list_all then
            let rest_names = rest_names  |> String.concat ", "
            $"💱 Also in {rest_names}"
        else 
            $"💱 Also in {rest_names[0]} and {rest_names.Length - 1}"

let fetch_common (ctx: GuildCmdContext<_>) user = task {
    let! report = ctx.bot.fetch_user_report user

    let msg = [
        $"ℹ {Formats.Inline user}:"
        if user.CreatedAt > DateTimeOffset.Now - TimeSpan.FromDays 7 then
            $"> 🔰 Created {Formats.DateRelative user.CreatedAt }"
        else
            $"> 🕒 Created {Formats.Date user.CreatedAt }"

        "> " + mutual_guild_advisory ctx.bot ctx.guild user true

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

let joinlog = 
    feature<JoinlogConfig> 
        "Joinlog" 
        "Reports for user joins, leaves, and updates" {
    GatewayIntents.GuildMembers // for joins and leaves

    fun ctx (Join user) -> task {
        let msg = $"✅ {Formats.Inline user} joined."

        let! report = ctx.bot.fetch_user_report user
        
        let advisories = [
            if user.CreatedAt > DateTimeOffset.Now - TimeSpan.FromDays 7 then
                $"🔰 Created on {Formats.DateRelative user.CreatedAt}"

            mutual_guild_advisory ctx.bot user.Guild user false
                    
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
        let channel = ctx.bot.get_text_channel ctx.cfg.join_channel
        let! _ = channel.SendMessageAsync(
            msg::advisories |> String.concat "\n> ",
            allowedMentions = AllowedMentions.None
        )
        ()
    }
        
    fun { bot = bot; cfg = cfg } (UsernameChange(user, old)) ->
        bot.send cfg.join_channel $"🔄 `{old}` ▷ {Formats.Inline user}."

    cmd("fetch", "List the warnings, bans, and other info for a user")
        .arg(Arg.user "user" "User to fetch warnings and info for")
        .fn(fun ctx user -> task {
            do! fetch_common ctx user
        })
        
    cmd("fetch_nonmember", "List the warnings, bans, and other info for a user")
        .arg(Arg.text "user" "User to fetch warnings and info for" 2 32)
        .fn(fun ctx user_str -> task {
            let user = ctx.bot.parse_user user_str
            do! fetch_common ctx user
        })
    
}
