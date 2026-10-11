module Feature

open System
open System.Threading.Tasks
open System.Collections.Generic

open Discord
open Discord.WebSocket

open Bot

type CancelledCommandError () = inherit exn()

type GenericContext<'config> = {
    guild: SocketGuild
    cfg: 'config
    guild_cfg: GuildConfig
    bot: Bote
}

type GuildCmdContext<'config> = {
    guild: SocketGuild
    cfg: 'config
    guild_cfg: GuildConfig
    bot: Bote
    invocation: SocketSlashCommand
} with
    // member this.ephemeral_reply(text: string) = task {
    //     let! _ = this.invocation.FollowupAsync(
    //         text,
    //         ephemeral = true,
    //         allowedMentions = AllowedMentions.None
    //     )
    //     ()
    // }
    member this.public_followup(text: string) = task {
        let! _ = this.invocation.FollowupAsync(
            text,
            allowedMentions = AllowedMentions.None
        )
        ()
    }
    member this.public_1st(text: string, ?components) = task {
        let! _ = this.invocation.RespondAsync(
            text,
            ?components=components,
            allowedMentions = AllowedMentions.None
        )
        ()
    }
    member this.as_generic(): GenericContext<'config> = {
        guild = this.guild
        cfg = this.cfg
        guild_cfg = this.guild_cfg
        bot = this.bot
    }

type GuildEventContext<'config> = {
    guild: SocketGuild
    cfg: 'config
    guild_cfg: GuildConfig
    bot: Bote
} with
   member this.as_generic(): GenericContext<'config> = {
       guild = this.guild
       cfg = this.cfg
       guild_cfg = this.guild_cfg
       bot = this.bot
   }

        
// type EvtCtx<'config> = EvtCtx of GuildEventContext<'config>
// type CmdCtx<'config> = CmdCtx of GuildCmdContext<'config>

type NormalizedArgsHandler<'c, 'r> = (GuildEventContext<'c> -> obj -> 'r)
type NormalizedHandler<'c> = NormalizedArgsHandler<'c, Task>

type HandlerNormalizer =
    static member normalize_args (f: NormalizedArgsHandler<'c, 'r>): NormalizedArgsHandler<'c, 'r> =
        f
    static member normalize_return (f: NormalizedArgsHandler<'c, unit>): NormalizedHandler<'c> =
        fun a b -> 
            f a b
            Task.CompletedTask
    static member normalize_return (f: NormalizedHandler<'c>): NormalizedHandler<'c> =
        f
    static member normalize_return (f: NormalizedArgsHandler<'c, Task<'a>>): NormalizedHandler<'c> =
        fun ctx evt -> task {
            let! res = f ctx evt
            failwith $"todo: normalize task return type {res.GetType()}"
        }

type IGuildCommand =
    abstract member info: Wrap.Apps.Slash.Command
    abstract member handler: (Bote -> SocketGuild -> obj -> SocketSlashCommand -> Task)
    abstract member autocompleters: (IGuildCommand -> int -> SocketAutocompleteInteraction -> Task) list
        
type GuildCommand<'config> = {
    info: Wrap.Apps.Slash.Command
    handler: (GuildCmdContext<'config> -> Task)
    autocompleters: (IGuildCommand -> int -> SocketAutocompleteInteraction -> Task) list
} with
    interface IGuildCommand with
        member this.info = this.info
        member this.handler = fun b g c s -> 
            let ctx = { invocation = s; bot = b; guild = g; cfg = c :?> 'config; guild_cfg = (b.try_guild_cfg g).Value }
            this.handler ctx
        member this.autocompleters = this.autocompleters

type IGuildFeature =
    abstract member name: string
    abstract member desc: string
    abstract member config_type: Type
    abstract member required_intents: GatewayIntents
    abstract member commands: IGuildCommand list
    abstract member handle_event: Bote -> SocketGuild -> obj -> obj -> Task

type GuildFeature<'config> = {
    name: string
    desc: string
    required_intents: GatewayIntents
    event_handlers: Dictionary<Type, (GuildEventContext<'config> -> obj -> Task)>
    commands: GuildCommand<'config> list
} with
    interface IGuildFeature with
        member this.name: string = this.name
        member this.desc: string = this.desc
        member this.config_type = typeof<'config>
        member this.required_intents: GatewayIntents = this.required_intents
        member this.commands: IGuildCommand list = this.commands >>= fun cmd -> cmd :> IGuildCommand
        member this.handle_event bote guild cfg event =
            if this.event_handlers.ContainsKey (event.GetType()) then
                let cfg = cfg :?> 'config
                let ctx = { cfg = cfg; bot = bote; guild = guild; guild_cfg = (bote.try_guild_cfg guild).Value }
                this.event_handlers[event.GetType()] ctx event
            else
                Task.CompletedTask

module Arg =
    let user name desc = Wrap.Apps.Slash.RequiredUserCommandOption(name, desc)

    let int name desc min max = Wrap.Apps.Slash.RequiredIntegerCommandOption(name, desc, min, max)
    let int_option name desc min max = Wrap.Apps.Slash.OptionalIntegerCommandOption(name, desc, min, max)
    let text name desc min max = Wrap.Apps.Slash.RequiredTextCommandOption(name, desc, min, max)

type ZGuildCommandBuilder<'c>(name, desc) =
    member val state = {
            info = {
                name = name
                description = desc
                in_dms = false
                in_guild = true
                in_private_channel = false
                is_nsfw = false
                is_permissible_by_default = None
                default_required_guild_permissions = None
                options = []
            }
            handler = fun _ -> failwith "command with no fn"
            autocompleters = []
        } with get, set
    member this.required_permission p =
        this.state <- { this.state with info.default_required_guild_permissions = Some p }
        this
    member this.fn (fn: GuildCmdContext<'c> -> Task) = {
        this.state with 
            handler = fn
    }
    member this.arg (arg: Wrap.Apps.Slash.ITypedCommandOption<'a0>) =
        ZGuildCommandBuilder1<'c, 'a0>(this.state, arg)

and ZGuildCommandBuilder1<'c, 'a0>(state, arg0) =
    let state = { state with info.options = [arg0.into_cmd_option()]}
    member this.fn (fn: GuildCmdContext<'c> -> 'a0 -> Task): GuildCommand<'c> = {
        state with 
            handler = ( fun ctx -> 
                let arg0 = arg0.from_cmd_inv ctx.invocation
                fn ctx arg0
            )
    }
    member this.arg(arg1: Wrap.Apps.Slash.ITypedCommandOption<'a1>) =
        ZGuildCommandBuilder2<'c, 'a0, 'a1>(state, arg0, arg1)

and ZGuildCommandBuilder2<'c, 'a0, 'a1>(state, arg0, arg1) =
    let state = { state with info.options = [arg0.into_cmd_option(); arg1.into_cmd_option()]}
    member this.fn (fn: GuildCmdContext<'c> -> 'a0 -> 'a1 -> Task): GuildCommand<'c> = {
        state with 
            handler = ( fun ctx -> 
                let arg0 = arg0.from_cmd_inv ctx.invocation
                let arg1 = arg1.from_cmd_inv ctx.invocation
                fn ctx arg0 arg1
            )
    }
    member this.arg(arg2: Wrap.Apps.Slash.ITypedCommandOption<'a2>) =
        ZGuildCommandBuilder3<'c, 'a0, 'a1, 'a2>(state, arg0, arg1, arg2)

and ZGuildCommandBuilder3<'c, 'a0, 'a1, 'a2>(state, arg0, arg1, arg2) =
    let state = { state with info.options = [arg0.into_cmd_option(); arg1.into_cmd_option(); arg2.into_cmd_option()]}
    member this.fn (fn: GuildCmdContext<'c> -> 'a0 -> 'a1 -> 'a2 -> Task): GuildCommand<'c> = {
        state with 
            handler = ( fun ctx -> 
                let arg0 = arg0.from_cmd_inv ctx.invocation
                let arg1 = arg1.from_cmd_inv ctx.invocation
                let arg2 = arg2.from_cmd_inv ctx.invocation
                fn ctx arg0 arg1 arg2
            )
    }

let cmd(name, desc) = ZGuildCommandBuilder<_>(name, desc)

type GuildFeatureBuilderState<'config> = {
    required_intents: GatewayIntents
    event_handlers:(Type * (GuildEventContext<'config> -> obj -> Task)) list
    commands: GuildCommand<'config> list
}

type _EventHandlerResults =
    static member result (x: Task<unit>): Task = x
    static member result (x: Task): Task = x
    static member result (x: Task<Discord.Rest.RestUserMessage>): Task = x

type GuildFeatureBuilder<'config> (name, desc) =
    member this.Zero (): GuildFeatureBuilderState<'config> = 
        { required_intents = GatewayIntents.None
          event_handlers = []
          commands = [] }
    member this.Yield (intent: GatewayIntents) = { this.Zero () with required_intents = intent }
    member this.Yield<'ev, 'r when 'r :> Task and 'ev :> Wrap.Events.IDiscordEvent> (event_handler: GuildEventContext<'config> -> 'ev -> 'r ) =
        { this.Zero () with
            event_handlers = [typeof<'ev>, fun a b -> event_handler a (b :?> 'ev) :> Task ] }
            
    member this.Yield (command: GuildCommand<'config>) =
        { this.Zero () with commands = [command] }

    member this.Delay f = f ()

    member this.Combine (prev: GuildFeatureBuilderState<'config>, next : GuildFeatureBuilderState<'config>) =
        { prev with 
            required_intents = prev.required_intents ||| next.required_intents
            event_handlers = List.append prev.event_handlers next.event_handlers
            commands = List.append prev.commands next.commands
        }

    member this.Run (state: GuildFeatureBuilderState<'config>) =
        {
            name = name
            desc = desc
            required_intents = state.required_intents
            event_handlers = mutable_map state.event_handlers
            commands = state.commands
        }

let feature<'config> name desc = GuildFeatureBuilder<'config>(name, desc)

let global_feature name desc: obj = failwith "todo"
