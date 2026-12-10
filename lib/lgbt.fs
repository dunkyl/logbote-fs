module Logbote

open System
open System.Text.RegularExpressions
open System.Threading.Tasks
open System.Collections.Generic
open Microsoft.AspNetCore.Http

open Discord
open Discord.WebSocket

open Log

type CancelledCommandError () = inherit exn()
type UserCommandError (msg: string) = inherit exn(msg) with member val msg = msg

type GuildConfig = {
    name: string
    can_netban: bool
    lang: string option
    warning_expiration_days: int64 option
}

type BotConfig = Map<uint64, GuildConfig>

type DbMemelord = {
    guild_id: uint64
    user_id: uint64
    length: int
    reason: string
    release_at: DateTimeOffset option
} with
    static member from_row (row: obj array) = {
        guild_id = uint64 (row[0] :?> int64)
        user_id = uint64 (row[1] :?> int64)
        length = row[2] :?> int
        reason = row[3] :?> string
        release_at = (
            match row[4] with
            | :? System.DBNull -> None
            | _ -> Some ( DateTimeOffset(row[4] :?> DateTime, TimeSpan.Zero) )
        )
    }

type DbWarning = {
    id: int
    guild_id: uint64
    level: int
    user_id: uint64
    mod_id: uint64
    reason: string
    time: DateTimeOffset
}

let RE_ID = Regex("(\d{8,})", RegexOptions.Compiled)
let RE_USER_MENTION = Regex("<@(\d{8,})>", RegexOptions.Compiled)
let RE_ROLE_MENTION = Regex("<@&(\d{8,})>", RegexOptions.Compiled)
let RE_USERNAME = Regex("([a-z0-9._]{2,32})", RegexOptions.Compiled)
let RE_NETBAN = Regex("net ?ban(?: - (.*))?", RegexOptions.IgnoreCase ||| RegexOptions.Compiled)

let npgsql (db: Npgsql.NpgsqlDataSource) (q: string) (parameters: obj seq) =
    let cmd = db.CreateCommand q
    for v in parameters do
        let _ = cmd.Parameters.AddWithValue v
        ()
    cmd

let read_rows (reader: Data.Common.DbDataReader) = task {
    let result = ResizeArray ()
    while! reader.ReadAsync() do 
        let row = ResizeArray()
        for i in 0..reader.FieldCount-1 do
            row.Add (reader.GetValue i)
        result.Add (row.ToArray())
    return result.ToArray()
}
    
// combo interface dor Discord, the database, and api
type LGBT(client: DiscordSocketClient, config: BotConfig, connectionString: string, keys: string array) as this =

    let db = Npgsql.NpgsqlDataSource.Create connectionString

    let http = new Net.Http.HttpClient()

    let event_handlers = Dictionary<uint64, (obj -> Task) ResizeArray>()
    let command_fns = Dictionary<uint64, Dictionary<string, (SocketSlashCommand -> Task)>>()
    let wait_handlers = Dictionary<Pawprint.Pawprint, (int * SocketMessageComponent) -> Unit>()
    
    let api = Api.Api(keys, 10041)

    do
        api.add_endpoint("/fetch_report", fun ctx -> task {
            
            if not(ctx.Request.Query.ContainsKey "user_id") then
                return! Results.BadRequest().ExecuteAsync ctx
            else
            let ok, user_id = UInt64.TryParse (ctx.Request.Query["user_id"])
            if not ok then
                return! Results.BadRequest().ExecuteAsync ctx
            else
            let! user = this.get_user user_id
            let! report = this.fetch_user_report user
            return! Results.Json(report).ExecuteAsync ctx
        })
    

    member this.ws_broadcast msg =
        api.broadcast msg 

    member this.http_get (url: string) = task {
        let! response = http.GetAsync url
        if response.IsSuccessStatusCode then
            return Ok response
        else
            return Error response
    }

    
    member this.add_guild_handler guild_id handler =
        if not (event_handlers.ContainsKey guild_id) then
            event_handlers.Add(guild_id, ResizeArray())
        event_handlers[guild_id].Add handler 
    member this.handle_guild_event (guild: SocketGuild, event: obj) =
        if event_handlers.ContainsKey guild.Id then
            Task.WhenAll (event_handlers[guild.Id] >>= (|>) event)
        else
            Task.CompletedTask

    member this.add_command_handler guild_id name handler =
        if not (command_fns.ContainsKey guild_id) then
            command_fns.Add(guild_id, Dictionary())
        command_fns[guild_id].Add(name, handler)
    member this.handle_command (cmd_inv: SocketSlashCommand): Task =
        if cmd_inv.GuildId.HasValue then
            if command_fns.ContainsKey cmd_inv.GuildId.Value then
                let guild_commands = command_fns[cmd_inv.GuildId.Value]
                if guild_commands.ContainsKey cmd_inv.CommandName then
                    let command = guild_commands[cmd_inv.CommandName]
                    task {
                        try
                            let watch = System.Diagnostics.Stopwatch.StartNew();
                            do! command cmd_inv
                            let elapsed = watch.ElapsedMilliseconds
                            log Cmnd $"/{cmd_inv.CommandName} in {elapsed}ms"
                        with
                        | :? CancelledCommandError ->
                            log Cmnd $"/{cmd_inv.CommandName} cancelled"
                            let! _ = cmd_inv.FollowupAsync(
                                "❌ Cancelled.",
                                ephemeral = true,
                                allowedMentions = AllowedMentions.None
                            )
                            ()
                        | :? UserCommandError as e ->
                            log Cmnd $"/{cmd_inv.CommandName} user error"
                            if cmd_inv.HasResponded then
                                let! _ = cmd_inv.FollowupAsync(
                                    $"❌ Error: {e.msg}",
                                    ephemeral = true,
                                    allowedMentions = AllowedMentions.None
                                )
                                ()
                            else
                                let! _ = cmd_inv.RespondAsync(
                                    $"❌ Error: {e.msg}",
                                    ephemeral = true,
                                    allowedMentions = AllowedMentions.None
                                )
                                ()
                            ()
                        | e ->
                            let opts = cmd_inv.Data.Options |> List.ofSeq |> List.map (fun a -> a.Value.ToString())
                            let info = cmd_inv.GuildId.Value, cmd_inv.User.Username, opts
                            log Errr $"/{cmd_inv.CommandName} error\n{info}\n{e}"
                            if cmd_inv.HasResponded then
                                let! _ = cmd_inv.FollowupAsync(
                                    "❌ Error running command. <@243147633021943818> has been notified.",
                                    ephemeral = false,
                                    allowedMentions = AllowedMentions.All
                                )
                                ()
                            else
                                let! _ = cmd_inv.RespondAsync(
                                    "❌ Error running command. <@243147633021943818> has been notified.",
                                    ephemeral = false,
                                    allowedMentions = AllowedMentions.All
                                )
                                ()
                    }
                else
                    log Errr $"Command issued without configured handler ${cmd_inv}"
                    Task.CompletedTask
            else
                log Errr $"Command issued without configured guild ${cmd_inv}"
                Task.CompletedTask
        else
            log Errr $"Command issued without guild ${cmd_inv}"
            Task.CompletedTask

    
    member this.add_wait_handler id handler = wait_handlers.Add(id, handler)
    member this.try_wait_handle id index (cmpt: SocketMessageComponent) =
        if wait_handlers.ContainsKey id then
            let h = wait_handlers[id]
            let _ = wait_handlers.Remove id
            h (index, cmpt)
            let _ = cmpt.DeferAsync()
            ()
        else
            log Warn $"Orphan wait handler {id}"
            
    member this.handle_component_interaction (cmpt: SocketMessageComponent) =
        let id, index = cmpt.Data.CustomId |> split2 "-"
        let id = (Pawprint.parse id).Value
        let index = Int32.Parse index
        this.try_wait_handle id index cmpt

    member this.nice_guild_name (guild: SocketGuild): string =
        this.try_guild_cfg guild >>= _.name |? guild.Name
    member this.try_guild_cfg (guild_id: uint64): GuildConfig option =
        if config.ContainsKey guild_id then
            Some config[guild_id]
        else None
    member this.try_guild_cfg (guild: SocketGuild): GuildConfig option =
        this.try_guild_cfg (guild.Id)

    member this.get_text_channel (id: uint64): SocketTextChannel = 
        let c: SocketChannel =
            client.GetChannel id 
            |> null_as_option
            |?! exn $"Channel with ID {id} not found"
        c :?> SocketTextChannel
    member this.get_guild (id: uint64): SocketGuild option = 
        client.GetGuild id
        |> null_as_option
    member this.get_user (id: uint64): Task<IUser> = task {
        match client.GetUser id with
        | null ->
            let! u = client.GetUserAsync id
            return null_as_option u |?! exn $"User with ID {id} not found"
        | user -> return user
    }
        
    member this.try_find_user_named (username: string) =
        client.Guilds
        >>= _.Users
        |> Seq.concat
        |> Seq.tryFind (fun u -> u.Username = username)

    member this.parse_user user_str: Task<IUser> = task {
        match user_str with
        | Matches RE_ID [id]
        | Matches RE_USER_MENTION [id] ->
            let id = UInt64.Parse id
            return! this.get_user id
        | Matches RE_USERNAME [username] ->
            return this.try_find_user_named username
            |?! UserCommandError $"Failed to find any user with username {username}"
            :> _
        | _ ->
            return raise(UserCommandError "For user: expected a mention, ID, or username")
    }

    member this.guilds () = client.Guilds |> List.ofSeq
    member this.configured_guilds () =
        this.guilds()
        |> filter (fun g -> config.ContainsKey g.Id)

    member this.db_create_warning (guild: SocketGuild) (mod_: SocketUser) (user: IUser) (level: int) (reason: string): Task<unit> = task {
        let db_date = DateTime.UtcNow
        use query =
            npgsql db
                "INSERT INTO warnings (user_id, mod_id, guild_id, level, reason, time)
                               VALUES ($1,      $2,     $3,       $4,    $5,     $6  )"
                [int64 user.Id; int64 mod_.Id; int64 guild.Id; level; reason; db_date]
        let! _ = query.ExecuteNonQueryAsync()
        ()
    }

    member this.db_delete_warning (id: int): Task = task {
        use query = 
            npgsql db
                "DELETE FROM warnings WHERE id = $1"
                [id]
        let! _ = query.ExecuteNonQueryAsync()
        ()
    }
    

    member this.db_get_warnings (user: IUser): Task<DbWarning array> = task {
        let timer = System.Diagnostics.Stopwatch.StartNew()
        use query = 
            npgsql db
                "SELECT * FROM warnings WHERE user_id = ($1) ORDER BY time"
                [int64 user.Id]
        use! reader = query.ExecuteReaderAsync()
        let! rows = read_rows reader
        return [|
            for row in rows do 
                let id = row[0] :?> int
                let mutable db_date = row[6] :?> DateTime
                // account for "OOPS_DATE"
                if db_date.Year = 2020 && db_date.Month = 7 && db_date.Day = 26 then
                    let delta = (db_date - DateTime(2020, 7, 26)).TotalSeconds / 8186.0
                    let estimate_elapsed = delta * float id
                    db_date <- db_date + TimeSpan.FromSeconds estimate_elapsed
                let db_date_utc = DateTimeOffset(db_date, TimeSpan.Zero)
                { // reader.GetName ... etc instead of index?
                    id = id
                    guild_id = uint64 (row[1] :?> int64)
                    level = row[2] :?> int
                    user_id = uint64 (row[3] :?> int64)
                    mod_id = uint64 (row[4] :?> int64)
                    reason = row[5] :?> string
                    time = db_date_utc
                }
        |]
    }

    member this.db_create_memelord (guild: SocketGuild) (user: SocketUser) (length: int) (reason: string) = task {
        use query = 
            npgsql db
                "INSERT INTO memelords (guild_id, user_id, length, reason) 
                                VALUES ($1,       $2,      $3,     $4    )"
                [int64 guild.Id; int64 user.Id; length; reason]
        let! _ = query.ExecuteNonQueryAsync()
        ()
    }
    member this.db_get_memelord (guild: SocketGuild) (user: IUser) = task {
        use query = 
            npgsql db "SELECT * FROM memelords WHERE guild_id = $1 AND user_id = $2"
                [int64 guild.Id; int64 user.Id]
        use! reader = query.ExecuteReaderAsync()
        match! read_rows reader with
        | [||] -> return None
        | [|row|] -> return Some (DbMemelord.from_row row)
        | _ -> return failwith "non unique memelord session"
    }
    member this.db_get_guild_memelords (guild: SocketGuild) = task {
        use query = 
            npgsql db "SELECT * FROM memelords WHERE guild_id = $1"
                [int64 guild.Id]
        use! reader = query.ExecuteReaderAsync()
        let! rows = read_rows reader
        return rows >>= DbMemelord.from_row
    }
    member this.db_start_memelord (memelord: DbMemelord) = task {
        use query = 
            npgsql db
                "UPDATE memelords SET release_at = $1 WHERE guild_id = $2 AND user_id = $3"
                [
                    DateTime.UtcNow + TimeSpan.FromMinutes (int64 memelord.length)
                    int64 memelord.guild_id
                    int64 memelord.user_id
                ]
        let! _ = query.ExecuteNonQueryAsync()
        ()
    }
    member this.db_reset_memelord_to_pending (guild: SocketGuild) (user_id: uint64) = task {
        use query = 
            npgsql db
                "UPDATE memelords SET release_at = $1 WHERE guild_id = $2 AND user_id = $3"
                [System.DBNull.Value; int64 guild.Id; int64 user_id]
        let! _ = query.ExecuteNonQueryAsync()
        ()
    }

    member this.get_member_async  (guild_id: uint64) (user_id: uint64) = task {
        match this.get_guild guild_id with
        | None -> return None
        | Some guild ->
            match guild.GetUser user_id with
            | null ->
                let! member_ = (guild  :> IGuild).GetUserAsync user_id
                return member_ |> null_as_option
            | user ->
                return Some user
    }

    member this.db_remove_memelord (guild_id: uint64) (user_id: uint64) = task {
        use query = 
            npgsql db
                "DELETE FROM memelords WHERE guild_id = $1 AND user_id = $2"
                [int64 guild_id; int64 user_id]
        let! _ = query.ExecuteNonQueryAsync()
        ()
    }
    
    

    // returns only guilds were at least one warning is present, though it may be expired.
    member this.user_warnings_by_guild (user: IUser) = task { 
        let! warns = this.db_get_warnings user
        return [
            for guild_id, warns in warns |> Seq.groupBy _.guild_id do
                match this.get_guild guild_id with
                | None -> ()
                | Some guild -> 
                    guild, {| 
                        level = this.sum_guild_warning_level(guild, warns)
                        warns = warns
                    |}
        ]
    }

    member this.user_warnings_for_guild (guild: SocketGuild) (user: IUser) = task { 
        let! warns = this.db_get_warnings user >>= filter (fun w -> w.guild_id = guild.Id)
        return {| 
            level = this.sum_guild_warning_level(guild, warns)
            warns = warns
        |}
    }

    member this.bans_by_guild (user: IUser) = task {
        let! bans =
            this.guilds()
            // |> filter (fun guild -> not (Seq.contains guild user.MutualGuilds))
            >>= fun guild -> task { 
                let! ban = guild.GetBanAsync user 
                return guild, ban
            }
            |> Task.WhenAll
        return bans
        |> filter (fun (_, ban) -> not(isNull ban))
    }
    
    member this.fetch_user_report (user: IUser) = task {
        let! bans = this.bans_by_guild user
        let! warnings = this.user_warnings_by_guild user
        let bans_by_guild_id = Map.ofList [ for k, v in bans do k.Id, v ]
        let warnings_by_guild_id = Map.ofList [ for k, v in warnings do k.Id, v ]

        let guild_reports = ResizeArray ()
        let mutable is_netbanned = false
        let mutable netban_reason = None
        let mutable is_agebanned = false

        for guild in this.guilds() do
            let guild_ban = Map.tryFind guild.Id bans_by_guild_id
            let guild_warnings = Map.tryFind guild.Id warnings_by_guild_id |? {| level = 0; warns = [] |}

            let warning_reports = ResizeArray ()
            for w in guild_warnings.warns do
                warning_reports.Add {|
                    is_expired = this.is_warning_expired guild w
                    level = w.level
                    date = w.time
                    reason = w.reason
                |}

            let mutable is_netban = false
            let mutable is_ageban = false

            let ban_reason =
                match guild_ban with
                | None -> None
                | Some ban ->
                    let reason = ban.Reason |> null_as_option |? ""
                    match reason with
                    | Matches RE_NETBAN [reason] ->
                        is_netban <- true
                        is_netbanned <- true
                        netban_reason <- Some reason
                    | "Under 13" ->
                        is_ageban <- true
                        is_agebanned <- true
                    | _ -> ()
                    ban.Reason |> null_as_option

            if guild_ban.IsSome || warning_reports.Count > 0 then
                guild_reports.Add {|
                    id = guild.Id
                    name = guild.Name
                    short_name = this.nice_guild_name guild
                    is_banned = guild_ban.IsSome
                    is_netban = is_netban
                    is_ageban = is_ageban
                    ban_reason = ban_reason
                    warning_level = guild_warnings.level
                    warnings = warning_reports
                |}
        
        return {|
            is_netbanned = is_netbanned
            netban_reason = netban_reason
            is_agebanned = is_agebanned
            guilds = guild_reports
        |}
    }

    member private this.is_warning_expired (guild: SocketGuild) warn =
        match this.try_guild_cfg guild with
        | Some { warning_expiration_days = Some days } ->
            warn.time < DateTimeOffset.Now - TimeSpan.FromDays (int days)
        | Some { warning_expiration_days = None } ->
            false
        | _ ->
            true

    member private this.sum_guild_warning_level (guild: SocketGuild, warns) =
        warns
        |> Seq.fold (fun level warn -> 
            if not (this.is_warning_expired guild warn) then
                max 0 (level + warn.level)
            else 
                level
            ) 0 
            
    member this.send(channel: IMessageChannel, text: string, ?ping) = task {
        let ping = ping |? false
        let! _ = channel.SendMessageAsync(
            text,
            allowedMentions = if ping then AllowedMentions.All else AllowedMentions.None
        )
        ()
    }
    member this.send(channel: uint64, text: string, ?ping) =
        let channel = this.get_text_channel channel
        this.send(channel, text, ?ping=ping)

    member this.send_long(channel: uint64, text: string, ?ping) =
        let texts =
            if text.Length < 2000 then
                [text]
            else
                text.Split '\n'
                |> Seq.fold (
                    fun (s: string list) line ->
                        match s with
                        | prev::others when prev.Length + line.Length < 1999 ->
                            prev + "\n" + line::others
                        | [] as prevs 
                        | prevs when line.Length < 2000 ->
                            line::prevs
                        | [] as prevs
                        | prevs ->
                            let xs =
                                (line 
                                    |> Seq.chunkBySize 1998
                                    >>= System.String
                                    
                                    |> List.ofSeq)
                            let xs2 =
                                if line.StartsWith("> ") then
                                    [
                                        xs[0]
                                        for x in xs |> Seq.skip 1 do "> " + x 
                                    ]
                                else xs
                                |> List.rev
                            List.append xs2 prevs
                ) []
                |> Seq.rev
                |> List.ofSeq
        let channel = this.get_text_channel channel
        task {
            for text in texts do
                do! this.send(channel, text, ?ping=ping)
        }

    member this.waitable_itxn (fn: Pawprint.Pawprint -> ComponentBuilderV2 -> ComponentBuilderV2) =
        let interaction_id = Pawprint.pawprint()
        let cmpt = (fn interaction_id (ComponentBuilderV2())).Build()
        let flag = new System.Threading.SemaphoreSlim(0, 1)
        let mutable result = None
        this.add_wait_handler interaction_id (fun (index, cmpt) ->
            let _ = flag.Release()
            result <- Some(index, cmpt)
        )
        cmpt, task {
            do! flag.WaitAsync()
            return result.Value
        }

    member this.wait_buttons (buttons: _ list) =
        let cmpt, index_task = 
            fun id builder ->
                builder.WithActionRow [
                    for index, (name, style, _val)  in buttons |> Seq.indexed do
                        ButtonBuilder(name, $"{id}-{index}", style = style)
                        :> IMessageComponentBuilder
                ]
            |> this.waitable_itxn
        cmpt, index_task >>= fun (i, _) -> let _, _, v = buttons[i] in v


    member this.mutual_guild_advisory this_guild (user: IUser) list_all  =
        let mutual =
            match user with
            | :? SocketUser as u -> u.MutualGuilds |> List.ofSeq
            | _ -> []
        match mutual with
        | [] -> "(couldn't cheaply check shared servers without member intent)"
        // | [] -> "🚷 Does not share *any* servers."
        | [_] -> "🔰 Only shares this server."
        | many ->
            let rest = List.filter ((<>) this_guild) many
            let rest_names = rest >>= this.nice_guild_name
            if list_all then
                let rest_names = rest_names  |> String.concat ", "
                $"💱 Also in {rest_names}"
            else 
                $"💱 Also in {rest_names[0]} and {rest_names.Length - 1}"
