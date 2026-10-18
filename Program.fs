open System.Threading.Tasks
open System.Text.Json
open System
open Discord
open Discord.WebSocket

open Log

type HelpPermLevel = 
| Mods
| Anyone

type GuildConfig_ = GuildConfig_ of Logbote.GuildConfig
// TODO: merge schema with GuildConfig
type ConfigSchema = Map<uint64, {|
    name: string
    can_netban: bool
    lang: string option
    warning_expiration_days: int64 option
    joinlog: Features.Joinlog.JoinlogConfig option
    messagelog: Features.Messagelog.MessagelogConfig option
    moderation: Features.Moderation.ModerationConfig option
|}>

let expect_config_file path =
    if IO.File.Exists path then
        path
    else
        printfn $"No '{path}' found; see README"
        exit 1

task {
    let startup_timer = System.Diagnostics.Stopwatch.StartNew() 
    let col = [fg_8b 220; fg_8b 148; fg_8b 80; fg_8b 111; fg_8b 141; fg_8b 177; fg_8b 213; fg.bl; fg.lt.wt]
    printfn $".. .. .. .. .. .. .. .. .. .. .. .. .. .. .. .. .. .. .. .. .. .."
    printfn $": {col[0]} ▐▙ {col[1]}      {col[2]}      {col[3]}▗▖   {col[4]}     {col[5]}     {col[6]}        {col[7]}         {col[8]}              {fg.rst}:"
    printfn $": {col[0]} ▐█ {col[1]} ▟███▙{col[2]} ▗██▙█{col[3]}▐█   {col[4]}▗▄▄▄▖{col[5]}     {col[6]} ▟█▀█▙  {col[7]}  ▗█████▛{col[8]}   ▗▖   ▟     {fg.rst}:"
    printfn $": {col[0]}  █▍{col[1]} █▌ ▐█{col[2]} █▛ ▐█{col[3]}▐█   {col[4]}█▛▀▜█{col[5]}  ▗█ {col[6]} █▙▄▟▛  {col[7]}  ██     {col[8]} ▗▄▟▙▟▛▜▛▀▀   {fg.rst}:"
    printfn $": {col[0]}  █▍{col[1]} ▜███▛{col[2]} ▜████{col[3]}▐█▟██{col[4]}█▙▄▟█{col[5]}▟████▛{col[6]}█▌     {col[7]}  ██▅▅▅  {col[8]}  ▐█   █▘     {fg.rst}:"
    printfn $": {col[0]} ▐█▁▁▁▁▟▙{col[1]}{col[2]}▗▄▁  ▐▊{col[3]}▐█▌ ▐█{col[4]}▀▀▀ {col[5]} ▗█▘  {col[6]}▜███▛  {col[7]}  ▐█     {col[8]}▄▄█▙▄█▀█▀▀    {fg.rst}:"
    printfn $": {col[0]} ▟██████▘{col[1]}{col[2]}▝▜████▘{col[3]}▟████▛{col[4]}    {col[5]} ▝███▘{col[6]}       {col[7]}  ▐▛     {col[8]}  ▛   ▝▘      {fg.rst}:"
    printfn $":. .. .. .. .. .. .. .. .. .. .. .. .. .. .. .. .. .. .. .. .. .:"

    let features: Feature.IGuildFeature list = [
        // Features.Joinlog.joinlog
        Features.Moderation.moderation
        // Features.Messagelog.messagelog
    ]

    let help_data = [
        for feature in features do {|
            name = feature.name
            desc = feature.desc
            commands = [
                for cmd in feature.commands do {|
                    name = cmd.info.name
                    desc = cmd.info.description
                    perms = match cmd.info.default_required_guild_permissions with
                            | Some GuildPermission.BanMembers -> Mods
                            | Some x -> failwith $"todo cmd perm interpretation of {x}"
                            | None -> Anyone
                    args = cmd.info.options
                |}
            ]
        |}
    ]
    let help_data_json = FSharp.Json.Json.serialize help_data
    let old_help_data_json = try_read_file "help.json" |? ""
    if help_data_json <> old_help_data_json then
        log Lgbt "New help written"
        IO.File.WriteAllText("help.json", help_data_json)

    let schema = Toml.schema_for typeof<ConfigSchema>
    schema.Add("$schema", "https://json-schema.org/draft/2020-12/schema")
    schema.Add("x-tombi-toml-version", "v1.0.0")
    schema.Add("title", "config")
    let schema_json = JsonSerializer.Serialize(schema, JsonSerializerOptions(WriteIndented = true, IndentSize = 4))
    let old_schema_json = try_read_file "config-schema.json" |? ""
    if schema_json <> old_schema_json then
        log Lgbt "New schema written"
        IO.File.WriteAllText("config-schema.json", schema_json)

    let intents = [
        GatewayIntents.Guilds
        GatewayIntents.DirectMessages
        yield! features >>= _.required_intents
    ]
    for intent in intents do
        log Info $"Using intent: {intent}"

    use client = new DiscordSocketClient(DiscordSocketConfig(
        GatewayIntents = (intents |> fold (|||) GatewayIntents.None),
        // AlwaysDownloadUsers = true,
        MessageCacheSize = 10_000
    ))
    
    let config_toml: Tomlyn.Model.TomlTable = 
        "config.toml"
        |> expect_config_file
        |> IO.File.ReadAllText
        |> Tomlyn.TomlSerializer.Deserialize

    let config: Logbote.BotConfig = Toml.from_toml_obj config_toml 

    let db_conn = 
        "./auth/db.txt"
        |> expect_config_file
        |> IO.File.ReadAllText
        |> _.Trim()
    try 
        use db = Npgsql.NpgsqlDataSource.Create db_conn
        let! conn = db.OpenConnectionAsync()
        log Info $"Database OK {conn.ServerVersion}"
        do! conn.CloseAsync()
    with
    | :? Npgsql.NpgsqlException as e ->
        // possible: psql is starting up after server restart (just wait and continue)
        log Errr $"Database poke fail:\n{e}"
        do! Task.Delay (TimeSpan.FromSeconds 15.)

    let api_keys =
        "auth/api.txt"
        |> expect_config_file
        |> IO.File.ReadAllLines
    
    let logbote = Logbote.LGBT(client, config, db_conn, api_keys)

    let already_setup_guilds = System.Collections.Generic.HashSet()

    let mutable is_reconnecting_nicely = false

    // Gateway/system events
    client.add_Log (fun msg -> 
        let str = $"{msg.Source}: {msg.Message}"
        match msg.Source, msg.Message, msg.Severity, msg.Exception with
        | "Gateway", _, _, :? GatewayReconnectException ->
            is_reconnecting_nicely <- true
            Task.CompletedTask
        | "Gateway", _, LogSeverity.Warning, :? System.Net.WebSockets.WebSocketException 
        | "Gateway", (
            "Ready" | "Connected" | "Connecting" | "Disconnected" | "Disconnecting"
            ), _, _ ->
            // reported in other handlers
            Task.CompletedTask
        | "Gateway", _, LogSeverity.Error, (:? System.Net.WebSockets.WebSocketException as e) ->
            let info = [ for k in e.Data.Keys do $"{k}: {e.Data[k]}" ]
            log_ Errr $"{e.Message} {e.ErrorCode}\n{info}\n{e.InnerException}\n{e.HelpLink}"
        | _, _, LogSeverity.Info, null -> // gateway info usually
            log_ Info str
        | _, _, LogSeverity.Warning, null -> 
            log_ Warn str
        | _, _, LogSeverity.Error, null -> 
            log_ Errr str
        | _, _, _, null -> // non-exception other??
            log_ Info $"{str} (other severity {msg.Severity})"
        | _, _, _, exn ->
            log_ Errr $"{str} ({msg.Severity})\n{exn}"
    )
    
    client.add_GuildAvailable
        (fun guild ->
            if is_reconnecting_nicely then
                Task.CompletedTask
            else if config.ContainsKey guild.Id then
                log Lgbt $"{fg.gn}+ Guild:{fg.rst} {logbote.nice_guild_name guild}"
                if already_setup_guilds.Add guild.Id then
                    task {
                        do! Feature.setup_guild logbote features guild (config_toml[$"{guild.Id}"] :?> Tomlyn.Model.TomlTable)
                        do! logbote.handle_guild_event (guild, Wrap.Events.GuildReady)
                    }
                else
                    Task.CompletedTask
            else
                log Lgbt $"{fg.yl}+ Guild:{fg.rst} {guild} (NOT CONFIGURED)"
                Task.CompletedTask
            )
    client.add_GuildUnavailable
        (fun guild -> 
            if not is_reconnecting_nicely then
                log_ Evnt $"{fg.rd}@.@ Guild unavailable:{fg.rst} {guild}"
            else
                Task.CompletedTask
        )
    client.add_Connected
        (fun () -> 
            if not is_reconnecting_nicely then
                log_ Lgbt $"{fg.gn}^_^ Connected!{fg.rst}"
            else
                is_reconnecting_nicely <- false
                log_ Lgbt $"{fg.gn}^_^ Reconnected!{fg.rst}"
        )
    client.add_Disconnected
        (fun exn -> 
            match exn with
            | :? System.Net.WebSockets.WebSocketException ->
                log_ Errr $"{fg.rd}>_< Disconnected:{fg.rst}"
            | :? Discord.WebSocket.GatewayReconnectException ->
                log_ Errr $"{fg.yl}>_> Need to reconnect...:{fg.rst}"
            | _ ->
                log_ Errr $"{fg.rd}>_< Disconnected:{fg.rst}\n{exn}")
    client.add_Ready
        (fun () -> log_ Lgbt $"{fg.gn}\o/ Ready!{fg.rst} - {startup_timer.ElapsedMilliseconds}ms")


    // message events
    client.add_MessageReceived
        (fun message ->
            match message.Channel with
            | :? SocketDMChannel ->
                if message.Author.Id <> client.CurrentUser.Id then
                    log_ Evnt $"Got DM:\n{message.Author}\n{message.Content}"
                else
                    Task.CompletedTask
            | :? SocketTextChannel as c ->
                logbote.handle_guild_event (c.Guild, Wrap.Events.ChannelTextMessage (c, message))
            | _ ->
                failwith $"TODO messag from channel type: {message.Channel}"
            
        )
    client.add_MessageDeleted
        (fun message _ ->
            if message.HasValue then
                let message2 = message.Value
                match message2.Channel with
                | :? SocketDMChannel ->
                    log_ Evnt $"Deleted DM:\n{message2.Author}\n{message2.Content}"
                | :? SocketTextChannel as c ->
                    logbote.handle_guild_event (c.Guild, Wrap.Events.MessageDeleted (message2))
                | _ ->
                    failwith $"TODO deleted messag from channel type: {message2.Channel}"
            else
                // log_ Info $"Deleted uncached message"
                Task.CompletedTask
        )
    client.add_MessageUpdated
        (fun old_message message _ ->
            if old_message.HasValue then
                let old = old_message.Value.Content
                if old <> message.Content then
                    match message.Channel with
                    | :? SocketDMChannel ->
                        log_ Evnt $"Edited DM:\n{message.Author}\n{old}\n{message.Content}"
                    | :? SocketTextChannel as c ->
                        logbote.handle_guild_event (c.Guild, Wrap.Events.MessageEdited (old, message))
                    | _ ->
                        failwith $"TODO messag edit from channel type: {message.Channel}"
                else
                    // e.g. new thread created "edits" og message
                    Task.CompletedTask
            else
                // log_ Info $"edited uncached message"
                Task.CompletedTask
        )

    // guild events
    client.add_UserJoined
        (fun user ->
            // log Evnt $"[+] Member: {user}"
            logbote.handle_guild_event (user.Guild, Wrap.Events.Join user)
        )
    client.add_GuildMemberUpdated
        (fun old_user user -> task {
            if old_user.HasValue then
                if old_user.Value.Username <> user.Username then
                    // log Evnt $"Username change: {user}"
                    do! logbote.handle_guild_event (user.Guild, Wrap.Events.UsernameChange (old_user.Value.Username, user))
        })
    let recent_bans = ResizeArray()
    client.add_UserBanned
        (fun user guild -> task {
            recent_bans.Add (guild.Id, user.Id)
            if recent_bans.Count > 10 then
                recent_bans.RemoveAt 0
            log Evnt $"[🖨️] Ban: {guild} {user}"
            let! ban = guild.GetBanAsync user.Id
            if (ban.Reason |> null_as_option |? "").StartsWith "NetBan - " then
                () // reported by /netban
            else
            do! logbote.handle_guild_event (guild, Wrap.Events.Ban(user, ban.Reason, Wrap.Events.BanMetadata.RegularBan))
        })
    client.add_UserUnbanned
        (fun user guild -> task {
            log Evnt $"[🈚] Unban: {guild} {user}"
            do! logbote.handle_guild_event (guild, Wrap.Events.Unban user)
        })
    let recent_kicks = ResizeArray()
    client.add_AuditLogCreated
        (fun audit guild -> 
            match audit.Data with
            | :? SocketKickAuditLogData as data ->
                log Evnt $"Audit kick: {guild} {data.Target}"
                recent_kicks.Add(guild.Id, data.Target.Id, audit.User)
                if recent_kicks.Count > 10 then
                    recent_kicks.RemoveAt 0
            | _ -> ()
            Task.CompletedTask
        )
    client.add_UserLeft
        (fun guild user ->
            let _ = task {
                // log Evnt $"[-] Member: {guild} {user}"
                do! Task.Delay (TimeSpan.FromSeconds 1L)
                if recent_bans.Contains (guild.Id, user.Id) then
                    let _ = recent_bans.Remove (guild.Id, user.Id)
                    ()
                else 
                    match Seq.tryFind (fun (g, u, _) -> guild.Id = g && user.Id = u) recent_kicks with
                    | Some (_, _, mod_) ->
                        let _ = recent_kicks.Remove (guild.Id, user.Id, mod_)
                        do! logbote.handle_guild_event (guild, Wrap.Events.Kick(user, mod_))
                    | _ ->
                        do! logbote.handle_guild_event (guild, Wrap.Events.Leave user)
            }
            Task.CompletedTask
        )

    // app events
    // client.add_ApplicationCommandCreated
    //     (fun cmd -> log_ Evnt $"{fg.gn}Command created:{fg.rst} /{cmd.Name}")
    // client.add_ApplicationCommandUpdated
    //     (fun cmd -> log_ Evnt $"{fg.gn}Command updated:{fg.rst} /{cmd.Name}")
    // client.add_ApplicationCommandUpdated
    //     (fun cmd -> log_ Evnt $"{fg.rd}Command deleted:{fg.rst} /{cmd.Name}")
    client.add_SlashCommandExecuted
        (fun cmd_inv -> task {
            let _ = logbote.handle_command cmd_inv
            ()
        })
    // client.add_AutocompleteExecuted
    //     (fun autocomplete ->
    //         log Cmnd $"{fg.lt.cn}Autocomplete:{fg.rst} {autocomplete}"
    //         Task.CompletedTask
    //         )
    // client.add_ModalSubmitted
    //     (fun modal ->
    //         log Cmnd $"{fg.gn}Modal:{fg.rst} {modal}"
    //         Task.CompletedTask
    //         )
    // client.add_ButtonExecuted
    //     (fun btn ->
    //         log Cmnd $"{fg.gn}Button:{fg.rst} {btn}"
    //         Task.CompletedTask
    //         )
    client.add_InteractionCreated
        (fun itxn ->
            match itxn with
            | :? SocketMessageComponent as cmpt ->
                task {
                    log Cmnd $"{fg.gn}Compnent interaction:{fg.rst} {cmpt}\n{cmpt.Data.CustomId}"
                    logbote.handle_component_interaction cmpt
                }
            | :? SocketSlashCommand -> Task.CompletedTask
            | _ ->
                log Cmnd $"{fg.gn}Iteraction?:{fg.rst} {itxn}"
                Task.CompletedTask
            )
        
    do! client.LoginAsync(TokenType.Bot, (IO.File.ReadAllLines (expect_config_file "./auth/token.txt"))[0])

    log Lgbt $"Starup done in {startup_timer.ElapsedMilliseconds}ms"
    
    do! client.StartAsync()

    do! Task.Delay -1
}
|> _.Wait()
