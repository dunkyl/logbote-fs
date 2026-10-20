module Features.Messagelog

open System.Threading.Tasks

open Discord

open Formats
open Wrap.Events
open Feature

type MessagelogConfig = {
    channel: uint64  // text channel
}

let strip_links (s: string) = s.Replace("://", ":\u200b//").Replace("discord", "discord\u200b")

let messagelog = 
    feature<MessagelogConfig> 
        "Messagelog" 
        "Keep track of deleted and edited messages." {
    GatewayIntents.GuildMessages
    GatewayIntents.MessageContent

    fun ctx (MessageDeleted msg) -> task {
        if msg.Channel.Id = ctx.cfg.channel then
            ()
        else
        let _ = task {
            // abort if pluralkit
            let! pk_message = ctx.bot.http_get $"https://api.pluralkit.me/v2/messages/{msg.Id}"
            if pk_message.IsOk then
                ()
            else

            // TODO: parent channel of forum and threads
            let src = $"<#{msg.Channel.Id}>"
                
            let log = String.concat "\n" [
                $"🈲 {Formats.Username msg.Author} in {src}"
                for line in msg.Content.Split '\n' do
                    "> " + if line = "" then "\u200b" else strip_links line
                match msg.Attachments |> List.ofSeq with
                | [] -> ()
                | [a] when a.ContentType.StartsWith "image" -> "-# had image 🖼"
                | [_] -> "-# had attachments 📎"
                | xs -> $"-# had {xs.Length} attachments"
                // embed(s)?
                // deletedBy?
            ]
            do! ctx.bot.send_long(ctx.cfg.channel, log)
        }
        ()
    }
    
    fun ctx (MessageEdited(old, msg)) ->
        if msg.Author.IsBot then
            Task.CompletedTask
        else
            
        let new_ = msg.Content
        let EDIT_TRIM_PADDING = 30
        let first_diff_idx = 
            Seq.tryFindIndex (fun (a, b) -> a <> b) (Seq.zip old new_)
            |? min old.Length new_.Length

        let last_same_idx =
            Seq.tryFindIndex (fun (a, b) -> a = b) (Seq.zip old new_ |> Seq.rev)
            |? min old.Length new_.Length

        let trim_start (s: string) =
            if first_diff_idx > EDIT_TRIM_PADDING + 3 then
                "..." + s[first_diff_idx - EDIT_TRIM_PADDING..]
            else s
        let trim_end (s: string) =
            if last_same_idx > EDIT_TRIM_PADDING + 3 then
                s[..s.Length - last_same_idx + EDIT_TRIM_PADDING - 1] + "..."
            else s
            
        let before = trim_end (trim_start old)
        let after = trim_end (trim_start new_)

        

        let log = String.concat "\n" [
            $"🚼 {Formats.Username msg.Author} in <#{msg.Channel.Id}>"
            for line in before.Split '\n' do
                "> " + strip_links line
            "-# ↓"
            for line in after.Split '\n' do
                "> " + if line = "" then "\u200b" else strip_links line
        ]
        ctx.bot.send_long(ctx.cfg.channel, log)
        
    
}
