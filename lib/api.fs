module Api

open System
open System.Threading
open System.Threading.Tasks
open type System.Text.Encoding
open System.Security.Cryptography
open System.Net.WebSockets

open Microsoft.AspNetCore.Builder
open Microsoft.AspNetCore.Http
open Microsoft.AspNetCore.Hosting
open Microsoft.Extensions.Logging

open Log

let ws_recieve_message (ws: WebSocket) = task {
    let buf = Array.zeroCreate 4096 |> ArraySegment
    use out_stream = new IO.MemoryStream()
    let mutable more = true
    while more && not ws.CloseStatus.HasValue do
        let! r = ws.ReceiveAsync(buf, CancellationToken.None)
        out_stream.Write(buf.Slice(0, r.Count))
        more <- r.EndOfMessage
        ()
    return out_stream.ToArray() |> UTF8.GetString
}

type Api(port: int) =
    let connections = ResizeArray()
    let server = 
        let builder = WebApplication.CreateBuilder()
        let _ = builder.WebHost.UseUrls $"http://localhost:{port}/"
        let _ = builder.Logging.ClearProviders()
        builder.Build()
    do
        let _ = server.UseWebSockets(WebSocketOptions(KeepAliveTimeout = TimeSpan.FromSeconds 5L))
        // auth middleware
        let allowed = IO.File.ReadAllLines "auth/api.txt" >>= UTF8.GetBytes
        let token_is_ok (given: string) =
            let hmac = new HMACSHA256()
            let given_hash = hmac.ComputeHash(UTF8.GetBytes given)
            Seq.exists (fun (t: byte array) ->
                hmac.ComputeHash t = given_hash
            ) allowed
        let _ = server.Use(fun req_fn -> 
            RequestDelegate(
                fun http_ctx ->
                    let from = http_ctx.Request.Headers["X-Forwarded-For"]
                    let ok, tok = http_ctx.Request.Headers.TryGetValue "token"
                    task {
                        let timer = System.Diagnostics.Stopwatch.StartNew()
                        try
                            if ok && token_is_ok tok[0] then
                                do! req_fn.Invoke http_ctx
                            else
                                do! Results.Unauthorized().ExecuteAsync http_ctx
                            let status_col =
                                match http_ctx.Response.StatusCode/100 with
                                | 2 -> fg.gn
                                | 4 -> fg.yl
                                | 5 -> fg.rd
                                | _ -> fg.rst
                            log Wskt $"{http_ctx.Request.Path} {from} -> {status_col}{http_ctx.Response.StatusCode}{fg.rst} {timer.ElapsedMilliseconds}ms"
                        with
                        | e ->
                            log Errr $"{http_ctx.Request.Path} {from} -> {fg.rd}500{fg.rst} {timer.ElapsedMilliseconds}ms:\n{e}"
                    }
            )
        )
        let _ = server.MapGet("/", RequestDelegate(fun ctx -> task {
            if not ctx.WebSockets.IsWebSocketRequest then
                do! Results.BadRequest().ExecuteAsync ctx 
            else
                
            let from = ctx.Request.Headers["X-Forwarded-For"]
            let! ws = ctx.WebSockets.AcceptWebSocketAsync()
            try
                connections.Add ws
                Log.log Log.Wskt $"WS connected: {from}"
                while not ws.CloseStatus.HasValue do
                    let! msg = ws_recieve_message ws
                    Log.log Log.Wskt $"message from {from}:\n{msg}"
            with
            | _ -> ()
            let _ = connections.Remove ws
            Log.log Log.Wskt $"WS disconnected: {from}"
        }))

        Console.CancelKeyPress.AddHandler(fun _ _ ->
            exit 0
            )
        
        let _ = server.StartAsync()
        Log.log Log.Wskt $"Started server"
        ()

    member this.broadcast (msg: string) = task {
        let data = UTF8.GetBytes msg |> ArraySegment
        for ws in connections do
            do! ws.SendAsync(data, WebSocketMessageType.Text, true, CancellationToken.None)
    }

    member this.add_endpoint(path, handler) =
        let _ = server.MapGet(path, RequestDelegate handler)
        ()
