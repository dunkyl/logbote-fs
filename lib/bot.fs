module Bot

open System
open System.Threading.Tasks

open Discord
open Discord.WebSocket

type GuildConfig = {
    name: string
    can_netban: bool
    staff_roles: int64 array
    warning_expiration_days: int option
}

type BotConfig = Map<uint64, GuildConfig>

type DbWarning = {
    id: int64
    guild: uint64
    level: int
    user: uint64
    indictor: uint64
    reason: string
    time: DateTime
}

// provides database, a thin discord wrapper, and where they get used together
type Bote(client: DiscordSocketClient, config: BotConfig, connectionString: string) =

    let db = Npgsql.NpgsqlDataSource.Create connectionString

    member this.nice_guild_name (guild: SocketGuild): string =
        this.try_guild_cfg guild >>= _.name |? guild.Name
    member this.try_guild_cfg (guild_id: uint64): GuildConfig option =
        if config.ContainsKey guild_id then
            Some config[guild_id]
        else None
    member this.try_guild_cfg (guild: SocketGuild): GuildConfig option =
        this.try_guild_cfg (guild.Id)
    // member this.try_guild_cfg (guild: SocketGuild): GuildConfig option = failwith "todo"
    // member this.service<'t>(): 't = failwith "todo"
    member this.get_channel (id: uint64): SocketTextChannel = client.GetChannel id :?> _
    member this.get_guild (id: uint64): SocketGuild = client.GetGuild id

    member this.guilds () = client.Guilds |> List.ofSeq
    
    member this.get_warnings (user: SocketUser): Task<DbWarning array> = task {
        use query = db.CreateCommand "SELECT * FROM warnings WHERE user = ($1) ORDER BY time"
        let _ = query.Parameters.AddWithValue user.Id
        let! reader = query.ExecuteReaderAsync()
        let result = ResizeArray ()
        while! reader.ReadAsync() do 
            let id = reader.GetInt64 0
            let mutable db_date = reader.GetDateTime 6
            // account for "OOPS_DATE"
            if db_date.Year = 2020 && db_date.Month = 7 && db_date.Day = 26 then
                let delta = (db_date - DateTime(2020, 7, 26)).TotalSeconds / 8186.0
                let estimate_elapsed = delta * float id
                db_date <- db_date + TimeSpan.FromSeconds estimate_elapsed
            result.Add { // reader.GetName ... etc instead of index?
                id = id
                guild = uint64 (reader.GetInt64 1)
                level = reader.GetInt32 2
                user = uint64 (reader.GetInt64 3)
                indictor = uint64 (reader.GetInt64 4)
                reason = reader.GetString 5
                time = db_date
            }
        return result.ToArray()
    }

    // returns only guilds were at least one warning is present, though it may be expired.
    member this.user_warnings_by_guild (user: SocketUser) = task { 
        let! warns = this.get_warnings user
        return [
            for guild_id, warns in warns |> Seq.groupBy _.guild do
                let guild = this.get_guild guild_id
                guild, {| 
                    level = this.sum_guild_warning_level(guild, warns)
                    warns = warns
                |}
        ]
    }

    member this.bans_by_guild (user: SocketUser) = task {
        let shared = user.MutualGuilds |> List.ofSeq
        let! all = Task.WhenAll [
            for guild in this.guilds() do
                if Seq.contains guild shared then
                    ()
                else
                    task { 
                        let! ban = guild.GetBanAsync user 
                        if isNull ban then 
                            return None
                        else 
                            return Some (guild, ban) 
                    }
        ]
        return Seq.choose id all
    }

    member this.fetch_user_report (user: SocketUser) = task {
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
                    date = w.time // TODO: isoformat?
                    reason = w.reason
                |}

            let mutable is_netban = false
            let mutable is_ageban = false
            match guild_ban with
            | None -> ()
            | Some ban ->
                if ban.Reason.ToLowerInvariant().Replace(" ", "").Contains "netban" then
                    is_netban <- true
                    is_netbanned <- true
                    netban_reason <- Some( ban.Reason.Split("an ", 1).[1].[3..] )
                else if ban.Reason = "Under 13" then
                    is_ageban <- true
                    is_agebanned <- true

            if guild_ban.IsSome || warning_reports.Count > 0 then
                guild_reports.Add {|
                    id = guild.Id
                    name = guild.Name
                    short_name = this.nice_guild_name guild
                    is_banned = guild_ban.IsSome
                    is_netban = is_netban
                    is_ageban = is_ageban
                    ban_reason = guild_ban >>= _.Reason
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
        | None ->
            Log.log Log.Warn $"Warning expiry for unconfigured guild: {guild}"
            true
        | Some cfg ->
            let is_expired date =
                match cfg.warning_expiration_days with
                | Some days ->
                    date > DateTime.Now - TimeSpan.FromDays days
                | None -> false
            is_expired warn.time

    member private this.sum_guild_warning_level (guild: SocketGuild, warns) =
        warns
        |> Seq.fold (fun level warn -> 
            if this.is_warning_expired guild warn then
                max 0 (level + warn.level)
            else 
                level
            ) 0 
            

    member this.send channel text = task {
        let channel = this.get_channel channel
        let! _ = channel.SendMessageAsync(
            text,
            allowedMentions = AllowedMentions.None
        )
        ()
    }
