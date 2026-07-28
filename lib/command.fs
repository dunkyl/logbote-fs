module Command

open System

type CommandContext = class end

type Command = {
    name: string
    desc: string

    handler: CommandContext -> unit
}