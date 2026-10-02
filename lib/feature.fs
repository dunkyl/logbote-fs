module Feature

open System
open System.Threading.Tasks
open System.Collections.Generic

open Discord
open Discord.WebSocket

open Bot

type GuildEventContext<'config> = {
    // guild: SocketGuild
    cfg: 'config
    // guild_cfg: GuildConfig
    bot: Bote
} with
    member this.send_channel channel text: Task = this.bot.send channel text

type GuildCmdContext<'config> = {
    guild: SocketGuild
    // cfg: 'config
    // guild_cfg: GuildConfig
    bot: Bote
    invocation: SocketSlashCommand
}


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
    handler: (Bote -> SocketGuild -> 'config -> SocketSlashCommand -> Task)
    autocompleters: (IGuildCommand -> int -> SocketAutocompleteInteraction -> Task) list
} with
    interface IGuildCommand with
        member this.info = this.info
        member this.handler = fun b g c s -> this.handler b g (c :?> 'config) s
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
                let ctx = { cfg = cfg; bot = bote }
                this.event_handlers[event.GetType()] ctx event
            else
                Task.CompletedTask

    
type GuildCommandBuilderState0<'config> = {
    cmd: GuildCommand<'config>
} with
    static member Init name desc = { cmd = {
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
        handler = fun bote guild cfg invocation -> Task.CompletedTask
        autocompleters = []
    }} 
   
type GuildCommandBuilderState1<'c, 'a> = {
    arg: Wrap.Apps.Slash.ITypedCommandOption<'a>
    prev: GuildCommandBuilderState0<'c>
} 

type GuildCommandBuilderState1Fin<'c, 'a> = {
    arg: Wrap.Apps.Slash.ITypedCommandOption<'a>
    prev: GuildCommandBuilderState0<'c>
    handler: (GuildCmdContext<'c> -> 'a -> Task<unit>)
} 

type GuildCommandBuilder<'c> (name, desc) =
    member this.Zero () = GuildCommandBuilderState0<'c>.Init name desc

    member this.Yield (arg: Wrap.Apps.Slash.ITypedCommandOption<'a>) = arg
    member this.Yield (handler: (GuildCmdContext<'c> -> 'a -> Task<unit>)) = handler

    member this.Delay f = f ()

    member this.Combine (a: GuildCommandBuilderState0<'c>, b: Wrap.Apps.Slash.ITypedCommandOption<'a>): GuildCommandBuilderState1<'c, 'a> =
        { arg = b; prev = a }

    member this.Combine (a: GuildCommandBuilderState1<'c, 'a>, b: (GuildCmdContext<'c> -> 'a -> Task<unit>)): GuildCommandBuilderState1Fin<'c, 'a> =
        { arg = a.arg; prev = a.prev; handler = b }
    member this.Combine (a: Wrap.Apps.Slash.ITypedCommandOption<'a>, b: (GuildCmdContext<'c> -> 'a -> Task<unit>)): GuildCommandBuilderState1Fin<'c, 'a> =
        { arg = a; prev = GuildCommandBuilderState0<'c>.Init name desc; handler = b }


    member this.Run (state: GuildCommandBuilderState0<'c>) =
        state.cmd
    member this.Run (state: GuildCommandBuilderState1Fin<'c, 'a>) =
        let cmd = state.prev.cmd
        { cmd with
            info.options = [state.arg.into_cmd_option()]
            handler = (fun bote guild cfg invocation -> 
                let ctx = { invocation = invocation; bot = bote; guild = guild }
                let arg = state.arg.from_cmd_inv invocation
                state.handler ctx arg
            )
        }

module Arg =
    let user name desc = Wrap.Apps.Slash.RequiredUserCommandOption(name, desc)
    
let (!/) name desc = GuildCommandBuilder<_>(name, desc)

let cmd1 name desc (arg: Wrap.Apps.Slash.ITypedCommandOption<'a>) fn =
    let builder = GuildCommandBuilder<_>(name, desc)
    builder.Combine(arg, fn)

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
    member this.Yield<'ev, 'r when 'r :> Task> (event_handler: GuildEventContext<'config> -> 'ev -> 'r ) =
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
