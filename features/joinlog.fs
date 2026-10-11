module Features.Joinlog

open Formats

open System
open Discord
open Discord.WebSocket

open Wrap.Events
open Feature
open Logbote
    
type JoinlogConfig = {
    channel: uint64 // text channel
}

let mutual_guild_advisory (bot: LGBT) this_guild (user: IUser) list_all  =
    let mutual =
        match user with
        | :? SocketUser as u -> u.MutualGuilds |> List.ofSeq
        | _ -> []
    match mutual with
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

let fetch_common (ctx: GuildCmdContext<_>) (user: IUser) = task {
    let! report = ctx.bot.fetch_user_report user

    let msg = String.concat "\n" [
        $"ℹ\ufe0f {Formats.Username user}:"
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
                    | x when x < 0 -> "❇\ufe0f"
                    | 0 -> "ℹ\ufe0f"
                    | _ -> "⚠\ufe0f"
                let reason = if warn.is_expired then $"EXPIRED {warn.reason}" else warn.reason
                $"> {symbol} {Formats.Date warn.date} {warn.level} {reason}"

            if distinct_ban then
                match guild_report.ban_reason with
                | Some reason -> $"> 🖨 {reason}"
                | None -> $"> 🖨 (no reason provided)"
    ]
    
    do! ctx.public_1st msg
}

let joinlog = 
    feature<JoinlogConfig> 
        "Joinlog" 
        "Reports for user joins, leaves, and updates" {
    GatewayIntents.GuildMembers // for joins and leaves
    GatewayIntents.GuildBans

    fun ctx (Join user) -> task {
        let! report = ctx.bot.fetch_user_report user
        
        let log = String.concat "\n> " [
            $"✅ {Formats.Username user} joined."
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
        do! ctx.bot.send_long(ctx.cfg.channel, log)
    }
        
    fun { bot = bot; cfg = cfg } (UsernameChange(old, user)) ->
        bot.send(cfg.channel, $"🔄 `{old}` ▷ {Formats.Username user}.")
        
    fun { bot = bot; cfg = cfg } (Ban(user, _, meta)) ->
        match meta with
        | RegularBan ->
            bot.send(cfg.channel, $"🖨 {Formats.Username user} was banned.")
        | Netban _ ->
            bot.send(cfg.channel, $"🌐🖨 {Formats.Username user} was netbanned.")
            
    fun { bot = bot; cfg = cfg } (Kick(user, mod_)) ->
        bot.send(cfg.channel, $"❌ {Formats.Username user} was kicked by {mod_.Mention}.")
        
    fun { bot = bot; cfg = cfg } (Leave user) ->
        bot.send(cfg.channel, $"🟥 {Formats.Username user} left.")
        
    fun { bot = bot; cfg = cfg; guild = guild } (Unban user) -> task {
        do! bot.send(cfg.channel, $"🈚 {Formats.Username user} was unbanned.")
        do! bot.ws_broadcast (
            {|
                action = "unban"
                user = user.Id
                guild = guild.Id
                reason = "" // TODO unban reasons aren't given
            |}
            |> System.Text.Json.JsonSerializer.Serialize
        )
    }

    cmd("fetch", "List the warnings, bans, and other info for a user")
        .required_permission(GuildPermission.BanMembers)
        .arg(Arg.user "user" "User to fetch warnings and info for")
        .fn(fun ctx user -> task {
            do! fetch_common ctx user
        })
        
    cmd("fetch_nonmember", "List the warnings, bans, and other info for a user")
        .required_permission(GuildPermission.BanMembers)
        .arg(Arg.text "user" "User to fetch warnings and info for" 2 32)
        .fn(fun ctx user_str -> task {
            let! user = ctx.bot.parse_user user_str
            do! fetch_common ctx user
        })
    
}
