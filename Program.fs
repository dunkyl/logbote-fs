open System.Threading.Tasks
open System.Text.Json
open System
open Discord
open Discord.WebSocket

task {
    printfn "Logbote (F♯ Edition)"

    let config = DiscordSocketConfig(
        GatewayIntents = (
            GatewayIntents.None
            ||| GatewayIntents.Guilds
        )
    )

    use client = new DiscordSocketClient(config)

    let bot = Logbote.LGBT client

    bot.add_feature Features.Joinlog.joinlog

    client.add_Log
        (fun msg -> task { printfn $"Log: {msg}" })

    do! client.LoginAsync(TokenType.Bot, IO.File.ReadAllText "./auth/token.txt")
    do! client.StartAsync()

    printfn "Started"

    use iid_available = new System.Threading.SemaphoreSlim(0, 1)

    client.add_GuildAvailable
        (fun guild -> task {
            if guild.Id = 399353570442346507UL then
                iid_available.Release() |> ignore
            printfn $"Available: {guild}"
        })



    do! iid_available.WaitAsync()

    let iid = client.GetGuild 399353570442346507UL

    let! role = iid.CreateRoleAsync (
        "the role for adding pluralkit",
        permissions = GuildPermissions(
            manageGuild = true
        )
    )

    printfn $"New role: {role}"

    do! Task.Delay 500
}
|> _.Wait()

