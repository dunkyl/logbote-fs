module Features.Core

open System.Threading.Tasks
open Discord
open Discord.WebSocket

open Wrap.Events
open Feature


let core = 
    global_feature
        "Core" 
        "Common commands for all servers." 


    // TODO: /help
    // TODO: /clear, /delrange
    // TODO: /delete_from
    // TODO: /poll
    // TODO: /when
