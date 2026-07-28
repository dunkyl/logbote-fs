module Services.Warnings


open Discord.WebSocket


type WarningsService() =
    member _.get_warnings (user: SocketUser): obj list =
        failwith "todo"