namespace Logbote

open Discord
open Discord.WebSocket

open Bot

// wraps Bote, manages its interactions with features
type LGBT(client: DiscordSocketClient) =
    member val bote = Bote(client)

    member val features = ResizeArray()


    member this.add_feature (feature: Bote -> Feature.Feature) =
        this.features.Add (feature this.bote)