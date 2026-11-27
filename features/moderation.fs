module Features.Moderation

open Formats

open System
open System.Threading
open System.Threading.Tasks
open System.Collections.Generic

open Discord
open Discord.WebSocket

open Wrap.Events
open Feature
open Logbote
open Log

type Punishment =
| Snailtime of minutes: int
| Ban

type ModerationConfig = {
    memelord_role: uint64 // role
    snail_time_channel: uint64 // text channel
    snail_time_name: string
    levels: Map<int64, Punishment> // warn count: (<minutes> or "ban")
    appeal_link: string option
}

let snail_message lang mention is_returning reason length =
    
    match lang with
    | None
    | Some "en" ->
        let length_str = Formats.Minutes length
        if is_returning then
            $"Welcome back, {mention}...\n"
            + $"As punishment for `{reason}`, you were sent to this channel.\n"
        else
            $"{mention}, as punishment for `{reason}`, you have been sent to this channel.\n"
        + $"To be let out, **respond in this channel** and wait {length_str}.\n"
        + "If you continue to break rules in here, you will be banned immediately.\n"
        + "If you leave the server during this timeframe, you will have to restart when you return."
    | Some "es" ->
        let length_str =
            if length = 60 then
                "1 hora"
            else if length > 60 then
                $"{length/60} horas"
            else
                $"{length} minutos"
        if is_returning then
            $"Ansiabamos tu regreso, {mention}...\n"
            + $"Como castigo por {reason}, fuiste enviado a este canal.\n"
        else
            $"{mention}, como castigo por `{reason}`, has sido enviado a este canal.\n"
        + $"Para salir, **responde en este canal** y espera por {length_str}.\n"
        + "Si continúas incumpliendo las reglas del servidor, serás baneado de manera inmediata."
        + "Si decides salir del servidor durante este periodo de tiempo, tendrás que comenzar tu castigo desde cero una vez decidas regresar."
    | _ -> failwith $"unimpl lang {lang}"


let release_tasks = Dictionary<(uint64 * uint64), (CancellationTokenSource * Task)>()

let release_memelord (bot: LGBT) (channel: uint64) (role_id) (guild_id) (user_id) = task {
    do! bot.db_remove_memelord guild_id user_id
    match! bot.get_member_async guild_id user_id with
    | None ->
        log Warn $"Failed release of {user_id} in {guild_id}: not found"
    | Some user ->
        if user.RoleIds |> Seq.contains role_id then
            do! user.RemoveRoleAsync role_id
            do! bot.send(channel, $"Released {Formats.Username user}")
        else
            log Warn $"During release of {user}: didn't have role"
            try
                do! user.RemoveRoleAsync role_id
            with
            | _ -> ()
            do! bot.send(channel, $"Released {Formats.Username user}")
}

let start_release_task (bot: LGBT) channel (role_id) (guild_id) (user_id) (release_at: DateTimeOffset) =
    let cancel = new CancellationTokenSource()
    release_tasks.Add(
        (guild_id, user_id),
        (cancel, task {
            log Info $"Start memelord session:\n{(guild_id, user_id)} ending at {release_at.ToLocalTime()}"
            do! Task.Delay(release_at - DateTimeOffset.Now, cancel.Token)
            log Info $"End memelord session:\n{(guild_id, user_id)}"
            do! release_memelord bot channel role_id guild_id user_id
            let _ = release_tasks.Remove((guild_id, user_id))
            ()
        })
    )

let jail_member skip_role (ctx: GenericContext<ModerationConfig>) (user: SocketGuildUser) is_returning reason (len: int) = task {
    if not skip_role then
        do! user.AddRoleAsync ctx.cfg.memelord_role
    let msg = snail_message ctx.guild_cfg.lang user.Mention is_returning reason len
    do! ctx.bot.send(ctx.cfg.snail_time_channel, msg, ping=true)
    if not (isNull user.VoiceChannel) then
        do! user.ModifyAsync (fun u -> u.Channel <- Optional.Create null)
    // let release_at = DateTimeOffset.Now + TimeSpan.FromMinutes(int64 len)
    // start_release_task ctx.bot ctx.cfg.snail_time_channel ctx.cfg.memelord_role ctx.guild.Id user.Id release_at
    // TODO: suspended flairs?
}

let apply_punishment (ctx: GuildCmdContext<_>) (user: SocketGuildUser) (punishment) reason = task {
    let has_memelord = user.Roles |> Seq.exists (fun r -> r.Id = ctx.cfg.memelord_role)

    match punishment with
    | Snailtime minutes when has_memelord ->
        match! ctx.bot.db_get_memelord ctx.guild user with
        | Some session -> // already in jail
            if session.release_at.IsSome then
                if release_tasks.ContainsKey ((ctx.guild.Id, user.Id)) then
                    let _, (cancel, _) = release_tasks.Remove((ctx.guild.Id, user.Id))
                    cancel.Cancel()
                else
                    log Warn $"No memelord release task for waiting memelord:\n{session}"
            // reset/restart their session with new info
            do! ctx.bot.db_remove_memelord ctx.guild.Id user.Id
            do! ctx.bot.db_create_memelord ctx.guild user minutes reason 
            do! jail_member true (ctx.as_generic()) user false reason minutes
            
        | None ->
            failwith $"Jailing member who had memelord role for no reason??\n{ctx}"
    | Snailtime minutes ->
        do! ctx.bot.db_create_memelord ctx.guild user minutes reason 
        do! jail_member false (ctx.as_generic()) user false reason minutes
    | Ban ->
        let! _ = user.SendMessageAsync(
            String.concat "\n" [
                $"You have been banned from **{ctx.guild}** with the following reason:"
                $"> Accumulation of warnings"
                $"> Last warning before ban: {reason}"
                "(Do not reply to this DM, it isn't read)"
                match ctx.cfg.appeal_link with 
                | None -> ()
                | Some link ->
                    $"After taking some time to reflect on your actions, appeal your ban here: <{link}>"
            ]
        )
        do! user.BanAsync(reason = "Accumulation of warnings.")
}

let confirm_new_level (ctx: GuildCmdContext<_>) (user: IUser) (severity) = task {
    let! warns = ctx.bot.user_warnings_for_guild ctx.guild user
    let new_level = warns.level + severity
    
    if new_level < 0 then
        let buttons, wait_result = ctx.bot.wait_buttons [
            "Cancel", ButtonStyle.Primary, false
            "Continue", ButtonStyle.Danger, true
        ]
        do! ctx.public_followup(
            $"That would put their warning level below 0, at {new_level}. Are you sure you want to continue?",
            components = buttons
        )
        
        let! should_continue = wait_result
        if not should_continue then
            raise (CancelledCommandError())

    return new_level
}

let warn_common (ctx: GuildCmdContext<_>) (user: IUser) severity reason = task {

    do! ctx.invocation.DeferAsync( ephemeral = false )
    
    let! new_level = confirm_new_level ctx user severity
    do! ctx.bot.db_create_warning ctx.guild ctx.invocation.User user severity reason

    let punishment =
        ctx.cfg.levels
        |> Map.toSeq
        |> Seq.rev
        |> Seq.tryFind (fun (threshold, _) -> threshold <= new_level)
        >>= snd

    let pun_str =
        match punishment with
        | None ->
            $"⚠\ufe0f No punishment"
        | Some (Snailtime minutes) ->
            $"⚠\ufe0f {ctx.cfg.snail_time_name} for {Formats.Minutes minutes}"
        | Some Ban -> 
            "🖨️ Ban!"
        + if severity <= 0 then " (not applied)" else ""
    do! ctx.public_followup $"{Formats.Username user}: {new_level} - {pun_str}"

    return punishment
}


let fetch_common (ctx: GuildCmdContext<_>) (user: IUser) = task {
    let! report = ctx.bot.fetch_user_report user

    let msg = String.concat "\n" [
        $"ℹ\ufe0f {Formats.Username user}:"
        if user.CreatedAt > DateTimeOffset.Now - TimeSpan.FromDays 7 then
            $"> 🔰 Created {Formats.DateRelative user.CreatedAt }"
        else
            $"> 🕒 Created {Formats.Date user.CreatedAt }"

        "> " + ctx.bot.mutual_guild_advisory ctx.guild user true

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
        
let moderation = 
    feature<ModerationConfig> 
        "Moderation" 
        "Keep track of infractions by users, and apply configured punishments." {
    // GatewayIntents.GuildMembers // for joins and leaves
    GatewayIntents.GuildMessages // (not content) for starting memelord timers

    // at startup, release anyone left behind and start release tasks
    fun ctx (GuildReady) -> task {
        let! memelords = ctx.bot.db_get_guild_memelords ctx.guild
        log_nest 2 Info $"{memelords.Length} memelord sessions in {ctx.bot.nice_guild_name ctx.guild}"
        for memelord in memelords do
            match memelord.release_at with
            | Some time when time < DateTimeOffset.Now -> // finished
                log_nest 1 Info $"Memelord finish since last run:\n{memelord}"
                do! release_memelord ctx.bot ctx.cfg.snail_time_channel ctx.cfg.memelord_role memelord.guild_id memelord.user_id
            | Some time  -> // left before end?
                let! member_ = ctx.bot.get_member_async ctx.guild.Id memelord.user_id
                if member_.IsNone then
                    log_nest 1 Info $"Memelord left since last run:\n{memelord}"
                    do! ctx.bot.db_reset_memelord_to_pending ctx.guild memelord.user_id
                else
                    start_release_task ctx.bot ctx.cfg.snail_time_channel ctx.cfg.memelord_role memelord.guild_id memelord.user_id time
            | _ -> () // pending memelords
    }

    // when memelords rejoin, continue jail
    fun ctx (Join user) -> task {
        match! ctx.bot.db_get_memelord ctx.guild user with
        | Some memelord ->
            do! jail_member false (ctx.as_generic()) user true memelord.reason memelord.length
        | None -> ()
    }

    // when memelords leave, stop their timer
    fun ctx (Leave user) -> task {
        match! ctx.bot.db_get_memelord ctx.guild user with
        | Some memelord when memelord.release_at.IsNone -> // pending memelord
            () // no action needed (will get re-jailed on join)
        | Some memelord when memelord.release_at.IsSome -> // left early
            do! ctx.bot.db_reset_memelord_to_pending ctx.guild user.Id
            if release_tasks.ContainsKey ((ctx.guild.Id, user.Id)) then
                let _, (cancel, _) = release_tasks.Remove((ctx.guild.Id, user.Id))
                cancel.Cancel()
            else
                log Warn $"No memelord release task for waiting memelord:\n{memelord}"
        | _ -> ()
    }

    // when memelords send a message in snailtime, start their timer
    fun ctx (ChannelTextMessage (channel, msg)) -> task {
        if channel.Id = ctx.cfg.snail_time_channel then
            match! ctx.bot.db_get_memelord ctx.guild msg.Author with
            | Some memelord when memelord.release_at.IsNone ->  // pending memelord
                do! ctx.bot.db_start_memelord memelord
                let release_at = DateTimeOffset.Now + TimeSpan.FromMinutes(int64 memelord.length)
                start_release_task ctx.bot ctx.cfg.snail_time_channel ctx.cfg.memelord_role memelord.guild_id memelord.user_id release_at
            | _ -> ()
       
    }

    fun ctx (Wrap.Events.Ban (user, _, _)) -> task {
        match! ctx.bot.db_get_memelord ctx.guild user with
        | None -> ()
        | Some _ -> // remove pending or waiting entry/task
            do! ctx.bot.db_remove_memelord ctx.guild.Id user.Id
            if release_tasks.ContainsKey ((ctx.guild.Id, user.Id)) then
                let _, (cancel, _) = release_tasks.Remove((ctx.guild.Id, user.Id))
                cancel.Cancel()
    }
    
    cmd("warn", "Log a warning and apply the configured punishment.")
        .required_permission(GuildPermission.BanMembers)
        .arg(Arg.user "user" "User to warn")
        .arg(Arg.int_option "severity" "Amount to inrease warn level (default 1)" -10 10)
        .arg(Arg.text "reason" "Reason for warning" 3 300)
        .fn(fun ctx user severity reason -> task {
            let severity = int (severity |? 1L)

            match user with
            | :? SocketGuildUser as user ->
                match! warn_common ctx user severity reason with
                | Some punishment when severity > 0 ->
                    do! apply_punishment ctx user punishment reason
                | _ ->
                    ()
            | _ ->
                raise (UserCommandError "Failed to find member. Are they in the server?")
        })

    cmd("warn_nonmember", "Log a warning for users outside the server.")
        .required_permission(GuildPermission.BanMembers)
        .arg(Arg.text "user" "User to warn (ID or username)" 2 32)
        .arg(Arg.int_option "severity" "Amount to inrease warn level (default 1)" -10 10)
        .arg(Arg.text "reason" "Reason for warning" 3 300)
        .fn(fun ctx user_str severity reason -> task {
            let severity = int (severity |? 1L)
            let! user = ctx.bot.parse_user user_str

            let! _ = warn_common ctx user severity reason
            ()
        })

    cmd("revoke_warn", "Remove a previous warning completely.")
        .required_permission(GuildPermission.BanMembers)
        .arg(Arg.user "user" "User to remove a warning from")
        .fn(fun ctx user -> task {
            let! warns = ctx.bot.user_warnings_for_guild ctx.guild user
            let warns = warns.warns
            // make dropdowns
            let cmpt, itxn_task = 
                ctx.bot.waitable_itxn(fun id builder ->
                    builder.WithActionRow [|
                        SelectMenuBuilder($"{id}-0").WithOptions (List [
                            for i, w in Seq.indexed warns do
                                SelectMenuOptionBuilder($"{w.level} - {w.reason}", $"{i}")
                        ]) :> IMessageComponentBuilder
                    |]
                )
            let! _ = ctx.public_1st(
                "Select a warning to remove",
                components = cmpt
            )
            let! _, cmpt_result = itxn_task

            let warning = warns[cmpt_result.Data.Values |> Seq.head |> Int32.Parse]

            do! ctx.bot.db_delete_warning warning.id

            do! ctx.public_followup "✅ Warning removed."
            
        })

    cmd("ban_and_notify", "Ban a user and DM them the reason")
        .required_permission(GuildPermission.BanMembers)
        .arg(Arg.user "user" "User to ban")
        .arg(Arg.text "reason" "Reason for ban" 3 512)
        .fn(fun ctx user reason -> task {
            let mutable ok = false
            do! ctx.invocation.DeferAsync()
            try
                let! _ = user.SendMessageAsync(
                    String.concat "\n" [
                        $"You have been banned from **{ctx.guild}** with the following reason:"
                        $"> {reason}"
                        "(Do not reply to this DM, it isn't read)"
                        match ctx.cfg.appeal_link with 
                        | None -> ()
                        | Some link ->
                            $"After taking some time to reflect on your actions, appeal your ban here: <{link}>"
                    ]
                )
                ok <- true
            with
            | :? Discord.Net.HttpException -> ()
            do! ctx.guild.AddBanAsync(user, reason = reason)

            if ok then
                do! ctx.public_followup $"✅ Banned {Formats.Username user} and told their reason."
            else
                do! ctx.public_followup $"🈲 Banned {Formats.Username user}, but couldn't DM this user the reason."
        })
        
    cmd("ban_nonmember", "Ban a user who maybe isn't in the server")
        .required_permission(GuildPermission.BanMembers)
        .arg(Arg.text "user" "User to ban (ID or username)" 2 32)
        .arg(Arg.text "reason" "Reason for ban" 3 512)
        .fn(fun ctx user_str reason -> task {
            let! user = ctx.bot.parse_user user_str
                    
            do! ctx.guild.AddBanAsync(user, reason = reason)
        })

    cmd("unban_and_reinvite", "Unban a user and try to invite them back")
        .required_permission(GuildPermission.BanMembers)
        .arg(Arg.text "user" "User to ban (ID or username)" 2 32)
        .fn(fun ctx user_str -> task {
            let! user = ctx.bot.parse_user user_str

            let mutual = 
                match user with
                | :? SocketUser as u -> u.MutualGuilds.Count
                | _ -> 0

            try
                let! _ = ctx.guild.RemoveBanAsync user.Id
                ()
            with
            | :? Discord.Net.HttpException as e ->
                match Option.ofNullable e.DiscordCode with
                | Some DiscordErrorCode.UnknownBan -> 
                    do! ctx.public_1st $"❌ {Formats.Username user}: wasn't banned?"
                | _ -> 
                    do! ctx.public_1st $"❌ failed to unnban {Formats.Username user}."
                return ()

            let! sent_invite = task {
                if mutual > 0 then
                    try
                        let first_nonthread =
                            ctx.guild.TextChannels
                            |> Seq.filter (function | :? SocketThreadChannel -> false | _ -> true)
                            |> Seq.head
                        let! invite = first_nonthread.CreateInviteAsync(
                            maxAge = 24*60*6,
                            maxUses = 1,
                            isUnique = true
                        )
                        let! _ = user.SendMessageAsync(
                            String.concat "\n" [
                                $"You have been unbanned from **{ctx.guild}**"
                                $"If you want to rejoin, you can! {invite.Url}"
                            ]
                        )
                        return true
                    with
                    | :? Discord.Net.HttpException -> return false
                else return false
            }

            if sent_invite then
                do! ctx.public_1st $"✅ Unbanned {Formats.Username user} and re-invited them."
            else
                do! ctx.public_1st $"🈲 Unbanned {Formats.Username user}, but couldn't DM this user an invite."
        })

    cmd("netban", "Ban a user from every Logbote server!! Use sparingly, on raiders or exceptional cases.")
        .required_permission(GuildPermission.BanMembers)
        .require_cfg(fun guild_cfg _ -> guild_cfg.can_netban)
        .arg(Arg.user "user" "User to ban everywhere")
        .arg(Arg.text "reason" "Reason for ban" 3 512)
        .fn(fun ctx user reason -> task {
            if not ctx.guild_cfg.can_netban then
                failwith "not allowed (desync'd commands?)"
            do! ctx.invocation.DeferAsync()

            let initial_shared = 
                match user with
                | :? SocketGuildUser as user ->
                    user.MutualGuilds.Count
                | _ ->
                    0
            let mutable ok = 0
            for guild in ctx.bot.configured_guilds() do
                try
                    do! guild.AddBanAsync(user, reason = $"NetBan - {reason}")
                    ok <- ok + 1
                with
                | :? Discord.Net.HttpException as e ->
                    do! ctx.public_followup $"❌ Failed ban on {ctx.bot.nice_guild_name guild}"
                do! ctx.bot.handle_guild_event(
                    guild, 
                    Wrap.Events.Ban(user, reason, Wrap.Events.BanMetadata.Netban ctx.invocation.User)
                )

            do! ctx.public_followup $"🌐🖨 {Formats.Username user} was banned on {ok} servers ({initial_shared} shared)."
            
            do! ctx.bot.ws_broadcast (
                {|
                    action = "netban"
                    user = user.Id
                    guild = ctx.guild.Id
                    reason = reason
                |}
                |> System.Text.Json.JsonSerializer.Serialize
            )
        })
            
        
    cmd("unnetban", "unban a user from every server they were netbanned from")
        .required_permission(GuildPermission.BanMembers)
        .require_cfg(fun guild_cfg _ -> guild_cfg.can_netban)
        .arg(Arg.text "user" "User to unban everywhere (ID or username)" 3 32)
        .arg(Arg.text "reason" "Reason for ban" 3 512)
        .fn(fun ctx user_str reason -> task {
            let! user = ctx.bot.parse_user user_str
            if not ctx.guild_cfg.can_netban then
                failwith "not allowed (desync'd commands?)"
            do! ctx.invocation.DeferAsync()

            let mutable ok = 0
            let mutable net = 0
            let mutable non_net = ResizeArray()
            for guild in ctx.bot.configured_guilds() do
                match! guild.GetBanAsync user.Id with
                | null -> ()
                | ban ->
                    let reason = ban.Reason |> null_as_option |? ""
                    let is_netban = Logbote.RE_NETBAN.IsMatch reason || reason.EndsWith "BanNet network ban"
                    if is_netban then
                        net <- net + 1
                        try
                            do! guild.RemoveBanAsync(user, options = RequestOptions(AuditLogReason = $"Undo NetBan - {reason}"))
                            ok <- ok + 1
                        with
                        | :? Discord.Net.HttpException as e ->
                            do! ctx.public_followup $"❌ Failed unban on {ctx.bot.nice_guild_name guild}"
                    else
                        non_net.Add (ctx.bot.nice_guild_name guild)

            let msg = 
                if net = 0 then
                    $"❌ {Formats.Username user} wasn't netbanned anywhere??"
                else 
                    $"🌐🈚 {Formats.Username user} was unbanned from {ok} servers." 
                +
                if non_net.Count = 0 then
                    ""
                else 
                    "\n(but is still normal banned in: " + String.concat ", " non_net + ")"
            do! ctx.public_followup msg
            
            do! ctx.bot.ws_broadcast (
                {|
                    action = "unnetban"
                    user = user.Id
                    guild = ctx.guild.Id
                    reason = reason
                |}
                |> System.Text.Json.JsonSerializer.Serialize
            )
            
        })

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
    
    // TODO: ageban?
}
