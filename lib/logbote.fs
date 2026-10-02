namespace Logbote

open System
open System.Threading.Tasks
open System.Collections.Generic
open Discord
open Discord.WebSocket

open Wrap.Apps
open Wrap.Events

open Bot
open Log
open Feature

// wraps Bote, manages its interactions with features
type LGBT(client: DiscordSocketClient, features: IGuildFeature list, config, connectionString: string) =
    do
        let x = 1
        ()

    member val bote = Bote(client, config, connectionString)

    // member val features = ResizeArray()
    // member val unfiltered_handlers: (obj -> unit) ResizeArray = ResizeArray()
    // member val type_handlers = Dictionary<Type, (obj -> unit) ResizeArray>()
    member val guild_handlers = Dictionary<uint64, (obj -> Task) ResizeArray>()
    member val commands = ResizeArray()
    // member val commands_by_guild = Dictionary<uint64, Feature.GuildCommand ResizeArray>()
    member val command_handlers_by_guild_by_name = Dictionary<uint64, Dictionary<string, (SocketSlashCommand -> Task)>>()

    member this.add_feature_inst (feature: IGuildFeature) (guild: SocketGuild) (cfg: obj) =

        // forward relevant events
        this.add_guild_handler guild.Id (fun event ->
            feature.handle_event this.bote guild cfg event
        )

        for command in feature.commands do
            this.add_command_handler guild.Id command.info.name (fun cmd_inv ->
                command.handler this.bote guild cfg cmd_inv
            )

        // update registered command with discord, if changed
        let path = $"cache/{guild.Id}_commands.json"
        let _ = IO.Directory.CreateDirectory (IO.Path.GetDirectoryName path)
        let existing_cmds: Wrap.Apps.Slash.Command list =
            FSharp.Json.Json.deserialize (try_read_file path |? "[]")
        task {
            // let! online_commands = guild.GetApplicationCommandsAsync()
            let new_commands = feature.commands >>= _.info
            let mutable dirty = false
            for existing in existing_cmds do
                match new_commands |> Seq.tryFind (fun c -> c.name = existing.name) with
                | None ->
                    log_nest 2 Cmnd $"Command to remove: {existing.name}"
                    dirty <- true
                    // let x = online_commands |> Seq.find (fun c -> c.Name = existing.name)
                    // do! x.DeleteAsync()
                | Some same when same <> existing ->
                    log_nest 2 Cmnd $"Command to update: {existing.name}"
                    dirty <- true
                    // let x = online_commands |> Seq.find (fun c -> c.Name = existing.name)
                | Some _ ->
                    log_nest 2 Cmnd $"Command to keep: {existing.name}"
            for new_cmd in new_commands do
                match existing_cmds |> Seq.tryFind (fun c -> c.name = new_cmd.name) with
                | None ->
                    log_nest 2 Cmnd $"Command to add: {new_cmd.name}"
                    dirty <- true
                | _ -> ()
            // ...
            if dirty then
                log_nest 2 Cmnd $"Uploading new commands"
                let! _ = guild.BulkOverwriteApplicationCommandAsync([|
                    for cmd in new_commands do
                        cmd.into_properties()
                |])
                ()
            IO.File.WriteAllText(path, FSharp.Json.Json.serialize new_commands)
            log_nest 2 Cmnd $"Done"
        }

    // member val feature_instances = Dictionary<uint64, Feature.GuildFeature> []

    // member this.add_feature (feature: Feature.GuildFeature) =
        // let feature = feature this.bote
        // this.features.Add feature
        // for handler in feature.event_handlers do
        //     Log.log Log.Feat $"Handler: {handler.event_type}"
        //     this.add_event_handler handler.event_type handler.handler
        // for command in feature.commands do
        //     Log.log Log.Feat $"Command: {command.name}"

    // member this.add_event_handler (handler: obj -> unit) =
    //     this.unfiltered_handlers.Add handler 
        
    // member this.add_type_event_handler (ty: Type) (handler: obj -> unit) =
    //     if not (this.type_handlers.ContainsKey ty) then
    //         this.type_handlers.Add(ty, ResizeArray())
    //     this.type_handlers[ty].Add handler 
    member this.add_guild_handler guild_id handler =
        if not (this.guild_handlers.ContainsKey guild_id) then
            this.guild_handlers.Add(guild_id, ResizeArray())
        this.guild_handlers[guild_id].Add handler 
        
    member this.add_command_handler guild_id name handler =
        if not (this.command_handlers_by_guild_by_name.ContainsKey guild_id) then
            this.command_handlers_by_guild_by_name.Add(guild_id, Dictionary())
        this.command_handlers_by_guild_by_name[guild_id].Add(name, handler)
        
    // member this.add_slash_command (cmd: Slash.Command) =
    //     this.commands.Add cmd

    // member this.ensure_slash_up_to_date () =
    //     failwith "todo"

    member this.handle_event (event: obj) =
        match event with
        | :? IHasGuild as has_guild -> 
            Task.WhenAll (this.guild_handlers[has_guild.guild] >>= (|>) event)
        | _ ->
            log_ Warn $"TODO event without guild: {event}"

    member this.handle_command (cmd_inv: SocketSlashCommand) =
        if cmd_inv.GuildId.HasValue then
            if this.command_handlers_by_guild_by_name.ContainsKey cmd_inv.GuildId.Value then
                let guild_commands = this.command_handlers_by_guild_by_name[cmd_inv.GuildId.Value]
                if guild_commands.ContainsKey cmd_inv.CommandName then
                    let command = guild_commands[cmd_inv.CommandName]
                    command cmd_inv
                else
                    log Errr $"Command issued without configured handler ${cmd_inv}"
                    Task.CompletedTask
            else
                log Errr $"Command issued without configured guild ${cmd_inv}"
                Task.CompletedTask
        else
            log Warn $"TODO command outside of guild ${cmd_inv}"
            Task.CompletedTask
