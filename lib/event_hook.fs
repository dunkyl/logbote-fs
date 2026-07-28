module EventHook

open System

type EventContext =
    static member from_event (evt: obj) =
        failwith "todo"

type EventHook = {
    event_type: Type
    handler: obj -> unit
}