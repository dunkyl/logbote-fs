module Features.Joinlog

open System.Threading.Tasks
open Discord.WebSocket

open Events
open EventHook
open Feature
open Formats
open Features.Warnings

type HandlerNormalizer =
    static member normalize_args (f: 'a -> 'r): (obj -> 'r) =
        (fun evt -> evt :?> 'a) >> f

    static member normalize_args (f: EventContext -> 'a -> 'r): (obj -> 'r) =
        fun evt ->
            let ctx = EventContext.from_event evt
            let evt = evt :?> 'a
            f ctx evt

    static member normalize_return (f: obj -> unit): (obj -> unit) =
        f
    static member normalize_return (f: obj -> Task<'a>): (obj -> unit) =
        f >> ignore

type FeatureBuidlerState = {
    handlers: EventHook list
} with
    static member Empty = { handlers = [] }
    member this.with_handler h = { this with handlers = h::this.handlers }

type FeatureBuilder<'c>(name: string, desc: string) =
    member this.Zero () = FeatureBuidlerState.Empty
    member this.Yield (()) = this.Zero
    member this.Yield (handler: 'c -> 't -> unit) =
        {
            event_type = typeof<'t>
            handler = fun evt ->
                let cfg = failwith "todo"
                handler cfg (evt :?> 't)
        }
        |> FeatureBuidlerState.Empty.with_handler
    member this.Yield (handler: 't -> unit) =
        {
            event_type = typeof<'t>
            handler = fun evt ->
                handler (evt :?> 't)
        }
        |> FeatureBuidlerState.Empty.with_handler
    member this.Yield (handler: 't -> Task<unit>) =
        this.Yield (handler >> ignore)
    member this.Yield (handler: 'c -> 't -> Task<unit>) =
        this.Yield (handler >> ignore)


    // member this.Return x = x
    member this.Combine (a, b): FeatureBuidlerState = failwith "todo"
    member this.Delay f = f ()
    member this.Run (state: FeatureBuidlerState): Feature =
        {
            name = name
            desc = desc
            config_type = typeof<'c>
            commands = []
            event_handlers = state.handlers
        }

type JoinlogConfig = {
    channel: SocketTextChannel
}

type SocketTextChannel with
    member this.send(text: string) = task {
        let! _ = this.SendMessageAsync(
            text,
            allowedMentions = Discord.AllowedMentions.None
        )
        ()
    }



let joinlog (bot: Bot.Bote) =

    FeatureBuilder<JoinlogConfig>(
        name = "Joinlog",
        desc = "todo"
    ) {

        fun ({ channel = channel }) (Join user) ->
            let msg = $"✅ {Formats.Inline user} joined."

            let warnings = bot.get_warnings user

            let advisories = [

                match user.MutualGuilds |> List.ofSeq with
                | [] -> failwith "todo: joined, but no shared guilds"
                | [_] -> "🔰 Does not share any other servers."
                | a::b::rest ->
                    let other = if user.Guild = a then b else a
                    let name = bot.guild_cfg other >>= _.short_name |? other.Name
                    if rest.Length > 0 then
                        $"💱 From {name} and {rest.Length} others"
                    else
                        $"💱 From {name}"

                match warnings with
                | [] -> ()
                | _ ->
                    failwith "todo"
            ]
            channel.send (msg::advisories |> String.concat "\n> ")

        fun cfg (UsernameChange(user, old)) ->
            cfg.channel.send $"🔄 `{old}` ▷ {Formats.Inline user}."

    }