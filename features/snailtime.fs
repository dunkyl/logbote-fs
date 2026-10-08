module Features.SnailTime

open Formats

open System
open System.Text.RegularExpressions
open System.Threading
open System.Threading.Tasks

open Discord
open Discord.WebSocket

open Wrap.Events
open Feature
open Bot

type Punishment =
| Snailtime of minutes: int
| Ban

type SnailTimeConfig = {
    memelord_role: uint64 // role
    snail_time_channel: uint64 // text channel
    snail_time_name: string
    levels: Map<int64, Punishment> // warn count: (<minutes> or "ban")
}

let snail_message lang mention is_returning reason length =
    
    match lang with
    | "en" ->
        let length_str = Formats.Minutes length
        if is_returning then
            $"Welcome back, {mention}...\n"
            + $"As punishment for `{reason}`, you were sent to this channel.\n"
        else
            $"{mention}, as punishment for `{reason}`, you have been sent to this channel.\n"
        + $"To be let out, **respond in this channel** and wait {length_str}.\n"
        + "If you continue to break rules in here, you will be banned immediately.\n"
        + "If you leave the server during this timeframe, you will have to restart when you return."
    | "es" ->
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


let release_tasks = System.Collections.Generic.Dictionary<(uint64 * uint64), (CancellationTokenSource * Task)>()

let release_memelord (bot: Bote) (role_id) (guild_id) (user_id) = task {
    do! bot.db_remove_memelord guild_id user_id
    let guild = bot.get_guild guild_id
    match guild.GetUser user_id with
    | null -> ()
    | user ->
        if user.Roles |> Seq.exists (fun r -> r.Id = role_id) then
            do! user.RemoveRoleAsync role_id
}

let start_release_task (bot: Bote) (role_id) (guild_id) (user_id) release_at =
    let cancel = new CancellationTokenSource()
    release_tasks.Add(
        (guild_id, user_id),
        (cancel, task {
            Log.log Log.Info $"Start memelord session:\n{(guild_id, user_id)}"
            do! Task.Delay(release_at - DateTimeOffset.Now, cancel.Token)
            Log.log Log.Info $"End memelord session:\n{(guild_id, user_id)}"
            do! release_memelord bot role_id guild_id user_id
            let _ = release_tasks.Remove((guild_id, user_id))
            ()
        })
    )

let jail_member skip_role (ctx: GenericContext<SnailTimeConfig>) (user: SocketGuildUser) is_returning reason (len: int) = task {
    if not skip_role then
        do! user.AddRoleAsync ctx.cfg.memelord_role
    let msg = snail_message ctx.guild_cfg.lang user.Mention is_returning reason len
    do! ctx.bot.send(ctx.cfg.snail_time_channel, msg, ping=true)
    if not (isNull user.VoiceChannel) then
        do! user.ModifyAsync (fun u -> u.Channel <- Optional.Create null)
    let release_at = DateTimeOffset.Now + TimeSpan.FromMinutes(int64 len)
    start_release_task ctx.bot ctx.cfg.memelord_role ctx.guild.Id user.Id release_at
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
                    Log.log Log.Warn $"No memelord release task for waiting memelord:\n{session}"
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
        do! user.BanAsync(reason = "Accumulation of warnings.")
}

let confirm_new_level (ctx: GuildCmdContext<_>) (user) (severity) = task {
    let! warns = ctx.bot.user_warnings_for_guild ctx.guild user
    let new_level = warns.level + severity
    
    if new_level < 0 then
        let buttons, wait_result = ctx.bot.wait_buttons [
            "Cancel", ButtonStyle.Primary, false
            "Continue", ButtonStyle.Danger, true
        ]
        let! _ = ctx.invocation.FollowupAsync(
            $"That would put their warning level below 0, at {new_level}. Are you sure you want to conintue?",
            components = buttons,
            ephemeral = true,
            allowedMentions = AllowedMentions.None
        )
        
        let! should_continue = wait_result
        if not should_continue then
            raise (CancelledCommandError())

    return new_level
}

let warn_common (ctx: GuildCmdContext<_>) user severity reason = task {
    let! new_level = confirm_new_level ctx user severity
    do! ctx.bot.db_create_warning ctx.guild ctx.invocation.User user severity reason

    let _, punishment =
        ctx.cfg.levels
        |> Map.toSeq
        |> filter (fun (threshold, _) -> threshold < new_level)
        |> Seq.maxBy fst
    let pun_str =
        match punishment with
        | Snailtime minutes ->
            $"⚠ {ctx.cfg.snail_time_name} for {Formats.Minutes minutes}"
        | Ban -> 
            "🖨️ Ban!"
    do! ctx.ephemeral_reply $"{Formats.Inline user}: {new_level} - {pun_str}"

    return punishment
}

        
let snailtime = 
    feature<SnailTimeConfig> 
        "Snailtime" 
        "Keep track of infractions by users, and apply configured punishments." {
    GatewayIntents.GuildMembers // for joins and leaves
    GatewayIntents.GuildMessages // (not content) for starting memelord timers

    fun ctx (GuildReady) -> task {
        let! memelords = ctx.bot.db_get_guild_memelords ctx.guild

        for memelord in memelords do
            match memelord.release_at with
            | Some time when time < DateTimeOffset.Now -> // finished
                Log.log Log.Info $"Memelord finish since last run:\n{memelord}"
                do! release_memelord ctx.bot ctx.cfg.memelord_role memelord.guild_id memelord.user_id
            | Some _ when isNull (ctx.guild.GetUser memelord.user_id) -> // left before end?
                Log.log Log.Info $"Memelord left since last run:\n{memelord}"
                do! ctx.bot.db_reset_memelord_to_pending ctx.guild memelord.user_id
            | Some time -> // still during punishment
                Log.log Log.Info $"Continuing memelord session:\n{memelord}"
                start_release_task ctx.bot ctx.cfg.memelord_role memelord.guild_id memelord.user_id time
            | _ -> () // pending memelords
    }
    
    fun ctx (Join user) -> task {
        match! ctx.bot.db_get_memelord ctx.guild user with
        | Some memelord ->
            do! jail_member false (ctx.as_generic()) user true memelord.reason memelord.length
        | None -> ()
    }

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
                Log.log Log.Warn $"No memelord release task for waiting memelord:\n{memelord}"
        | _ -> ()
    }

    fun ctx (ChannelTextMessage (channel, msg)) -> task {
        if channel.Id = ctx.cfg.snail_time_channel then
            match! ctx.bot.db_get_memelord ctx.guild msg.Author with
            | Some memelord when memelord.release_at.IsNone ->  // pending memelord
                do! ctx.bot.db_start_memelord memelord
                let release_at = DateTimeOffset.Now + TimeSpan.FromMinutes(int64 memelord.length)
                start_release_task ctx.bot ctx.cfg.memelord_role memelord.guild_id memelord.user_id release_at
            | _ -> ()
       
    }

    fun ctx (Wrap.Events.Ban (user, reason, meta)) -> task {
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
            
            do! ctx.invocation.DeferAsync( ephemeral = true )

            let! punishment = warn_common ctx user severity reason
            
            do! apply_punishment ctx user punishment reason
        })

    cmd("warn_nonmember", "Log a warning for users outside the server.")
        .required_permission(GuildPermission.BanMembers)
        .arg(Arg.text "user" "User to warn (ID or username)" 2 32)
        .arg(Arg.int_option "severity" "Amount to inrease warn level (default 1)" -10 10)
        .arg(Arg.text "reason" "Reason for warning" 3 300)
        .fn(fun ctx user_str severity reason -> task {
            let severity = int (severity |? 1L)
            let user = ctx.bot.parse_user user_str
                    
            do! ctx.invocation.DeferAsync( ephemeral = true )

            let! _ = warn_common ctx user severity reason
            ()
        })

    cmd("ban_nonmember", "Ban a user who maybe isn't in the server")
        .required_permission(GuildPermission.BanMembers)
        .arg(Arg.text "user" "User to ban (ID or username)" 2 32)
        .arg(Arg.text "reason" "Reason for ban" 3 512)
        .fn(fun ctx user_str reason -> task {
            let user = ctx.bot.parse_user user_str
                    
            do! ctx.guild.AddBanAsync(user, reason = reason)
        })
    // TODO: netban
    // TODO: unnetban
    // TODO: ageban
    // TODO: unageban
    // TODO: unban_and_reinvite
}
