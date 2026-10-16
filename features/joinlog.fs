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

            ctx.bot.mutual_guild_advisory user.Guild user false
                    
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


}
