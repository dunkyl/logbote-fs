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

// wraps Bote, layer with features
type LGBT(client: DiscordSocketClient, features: IGuildFeature list, config, connectionString: string) =
    inherit Bote(client, config, connectionString)

    
    let command_fns = Dictionary<uint64, Dictionary<string, (SocketSlashCommand -> Task)>>()

    member this.setup_guild (guild: SocketGuild) (feats_config: Tomlyn.Model.TomlTable) = task {
        let enabled_commands = ResizeArray()
        for feature in features do
            if feats_config.ContainsKey (feature.name.ToLowerInvariant()) then
                let feat_cfg =
                    try
                        feats_config[feature.name.ToLowerInvariant()]
                        |> Toml.from_toml_obj_ty feature.config_type
                    with
                    | :? Toml.MissingRequiredKey as e ->
                        Log.log Log.Errr (
                            $"Configuration for {feature.name}"
                            + $"Missing key '{e.name}' of type {e.ty}"
                        )
                        raise e
                log_nest 1 Feat $"{fg.gn}Feature configured:{fg.rst} {feature.name}" // :\n{feat_cfg}
                // forward relevant events
                this.add_guild_handler guild.Id (fun event ->
                    feature.handle_event this guild feat_cfg event
                )
                for command in feature.commands do
                    this.add_command_handler guild.Id command.info.name (fun cmd_inv ->
                        command.handler this guild feat_cfg cmd_inv
                    )
                    enabled_commands.Add command
        // update registered command with discord, if changed
        let path = $"cache/{guild.Id}_commands.json"
        let _ = IO.Directory.CreateDirectory (IO.Path.GetDirectoryName path)
        let existing_cmds: Wrap.Apps.Slash.Command list =
            FSharp.Json.Json.deserialize (try_read_file path |? "[]")
        let new_commands = enabled_commands >>= _.info |> Array.ofSeq
        let mutable dirty = false
        for existing in existing_cmds do
            match new_commands |> Seq.tryFind (fun c -> c.name = existing.name) with
            | None ->
                log_nest 2 Cmnd $"Command to remove: {existing.name}"
                dirty <- true
            | Some same when same <> existing ->
                log_nest 1 Cmnd $"Command to update: {existing.name}"
                dirty <- true
            | Some _ ->
                log_nest 1 Cmnd $"Command to keep: {existing.name}"
        for new_cmd in new_commands do
            match existing_cmds |> Seq.tryFind (fun c -> c.name = new_cmd.name) with
            | None ->
                log_nest 1 Cmnd $"Command to add: {new_cmd.name}"
                dirty <- true
            | _ -> ()
        if dirty then
            log_nest 1 Cmnd $"Uploading new commands..."
            let! _ = guild.BulkOverwriteApplicationCommandAsync([|
                for cmd in new_commands do
                    cmd.into_properties()
            |])
            IO.File.WriteAllText(path, FSharp.Json.Json.serialize new_commands)
            log_nest 2 Cmnd $"Done"
    }
    
    member this.add_command_handler guild_id name handler =
        if not (command_fns.ContainsKey guild_id) then
            command_fns.Add(guild_id, Dictionary())
        command_fns[guild_id].Add(name, handler)

    
    member this.handle_component_interaction (cmpt: SocketMessageComponent) =
        let id, index = cmpt.Data.CustomId |> split2 "-"
        let id = (Pawprint.parse id).Value
        let index = Int32.Parse index
        this.try_wait_handle id index cmpt

    member this.handle_command (cmd_inv: SocketSlashCommand): Task =
        if cmd_inv.GuildId.HasValue then
            if command_fns.ContainsKey cmd_inv.GuildId.Value then
                let guild_commands = command_fns[cmd_inv.GuildId.Value]
                if guild_commands.ContainsKey cmd_inv.CommandName then
                    let command = guild_commands[cmd_inv.CommandName]
                    task {
                        try
                            // TODO: benchmark
                            do! command cmd_inv
                        with
                        | :? CancelledCommandError ->
                            Log.log Log.Warn $"command cancelled\n{cmd_inv.CommandName}"
                            let! _ = cmd_inv.FollowupAsync(
                                "❌ Cancelled.",
                                ephemeral = true,
                                allowedMentions = AllowedMentions.None
                            )
                            ()
                        | e ->
                            Log.log Log.Errr $"error running command\n{e}"
                            let! _ = cmd_inv.FollowupAsync(
                                "❌ Error running command. @dunkyl has been notified.",
                                ephemeral = true,
                                allowedMentions = AllowedMentions.None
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
