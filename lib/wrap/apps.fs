module Wrap.Apps

open Discord
open Discord.WebSocket

module Slash =
    type CommandOptionKind =
    | Bool
    | Int of min: int * max: int // choices?
    | Number of min: float * max: float // choices?
    | Str of min_len: int * max_len: int // choices?
    | Attachment
    | Channel of ChannelType list
    | Mentionable
    | Role
    | User
    | Subcommand of CommandOption list // except subcommands/groups!
    | SubcommandGroup of CommandOption list // except groups!
    
    and CommandOption = {
        name: string
        desc: string
        required: bool
        is_first: bool 
        is_autocompletable: bool
        kind: CommandOptionKind
    } with
        member this.into_properties (): SlashCommandOptionBuilder =
            let mutable builder =
                SlashCommandOptionBuilder()
                    .WithName(this.name)
                    .WithDescription(this.desc)
                    .WithRequired(this.required)
                    .WithDefault(this.is_first)
                    .WithAutocomplete(this.is_autocompletable)
            match this.kind with
            | User -> builder <- builder.WithType ApplicationCommandOptionType.User           
            | Bool -> builder <- builder.WithType ApplicationCommandOptionType.Boolean  
            | Mentionable -> builder <- builder.WithType ApplicationCommandOptionType.Mentionable  
            | Attachment -> builder <- builder.WithType ApplicationCommandOptionType.Attachment  
            | Role -> builder <- builder.WithType ApplicationCommandOptionType.Role  
            | Int(min, max) ->
                builder <- builder
                    .WithType(ApplicationCommandOptionType.Integer)
                    .WithMinValue(min)
                    .WithMaxValue(max)
            | Number(min, max) ->
                builder <- builder
                    .WithType(ApplicationCommandOptionType.Number)
                    .WithMinValue(min)
                    .WithMaxValue(max)
            | Str(min_len, max_len) ->
                builder <- builder
                    .WithType(ApplicationCommandOptionType.String)
                    .WithMinLength(min_len)
                    .WithMaxLength(max_len)
            | Channel types ->
                builder <- builder.WithType ApplicationCommandOptionType.Channel
                for ty in types do
                    builder <- builder.AddChannelType ty
            | Subcommand subcommands ->
                builder <- builder.WithType ApplicationCommandOptionType.SubCommand
                for subcommand in subcommands do
                    builder <- builder.AddOption (subcommand.into_properties())
            | SubcommandGroup subcommands ->
                builder <- builder.WithType ApplicationCommandOptionType.SubCommandGroup
                for subcommand in subcommands do
                    builder <- builder.AddOption (subcommand.into_properties())
            builder
            
    type Command = {
        in_dms: bool
        in_guild: bool
        in_private_channel: bool
        is_nsfw: bool
        name: string
        is_permissible_by_default: bool option
        default_required_guild_permissions: GuildPermission option
        description: string
        options: CommandOption list
    }  with
        member this.into_properties (): ApplicationCommandProperties =
            let mutable builder =
                SlashCommandBuilder()
                    .WithName(this.name)
                    .WithDescription(this.description)
                    .WithContextTypes([|
                        if this.in_dms then InteractionContextType.BotDm
                        if this.in_guild then InteractionContextType.Guild
                        if this.in_private_channel then InteractionContextType.PrivateChannel
                    |])
                    .WithDefaultMemberPermissions(Option.toNullable this.default_required_guild_permissions)
                    .WithDefaultPermission(this.is_permissible_by_default |? false)
                    .WithNsfw(this.is_nsfw)
            for option in this.options do
                builder <- builder.AddOption( option.into_properties() )
            builder.Build()

    type ITypedCommandOption<'output> =
        abstract member into_cmd_option: unit -> CommandOption
        abstract member from_cmd_inv: SocketSlashCommand -> 'output

    type RequiredUserCommandOption(name, desc) =
        interface ITypedCommandOption<SocketGuildUser> with
            member this.into_cmd_option (): CommandOption = {
                name = name
                desc = desc
                required = true
                is_first = false
                is_autocompletable = false
                kind = User
            }
            member this.from_cmd_inv cmd_inv =
                let opt = cmd_inv.Data.Options |> Seq.find (fun o -> o.Name = name)
                opt.Value :?> _

    type RequiredIntegerCommandOption(name, desc, min, max) =
        interface ITypedCommandOption<int64> with
            member this.into_cmd_option (): CommandOption = {
                name = name
                desc = desc
                required = true
                is_first = false
                is_autocompletable = false
                kind = Int (min, max)
            }
            member this.from_cmd_inv cmd_inv =
                let opt = cmd_inv.Data.Options |> Seq.find (fun o -> o.Name = name)
                opt.Value :?> _
    type RequiredTextCommandOption(name, desc, min, max) =
        interface ITypedCommandOption<string> with
            member this.into_cmd_option (): CommandOption = {
                name = name
                desc = desc
                required = true
                is_first = false
                is_autocompletable = false
                kind = Str(min, max)
            }
            member this.from_cmd_inv cmd_inv =
                let opt = cmd_inv.Data.Options |> Seq.find (fun o -> o.Name = name)
                opt.Value :?> _

    type OptionalIntegerCommandOption(name, desc, min, max) =
        interface ITypedCommandOption<int64 option> with
            member this.into_cmd_option (): CommandOption = {
                name = name
                desc = desc
                required = false
                is_first = false
                is_autocompletable = false
                kind = Int (min, max)
            }
            member this.from_cmd_inv cmd_inv =
                let opt = cmd_inv.Data.Options |> Seq.find (fun o -> o.Name = name)
                if isNull opt.Value then
                    None
                else
                    Some(opt.Value :?> _)
        
    // type TypedCommandOption<'output> (into_cmd_option) =
    //     member this.into_cmd_option(): CommandOption = into_cmd_option()
