module Feature

open System
open Command
open EventHook

type FeatureKind = Global | PerGuild | PerChannel

type IFeatureConfig = class end
type IGuildFeatureConfig = class end
type IChannelFeatureConfig = class end

type Feature = {
    name: string
    desc: string
    config_type: Type
    commands: Command list
    event_handlers: EventHook list
}

type GlobalFeature = class end
type GuildFeature = class end
type ChannelFeature = class end

// #nowarn "3535"
// type IFeature =
//     static abstract member name: string
//     static abstract member desc: string
//     static abstract member config_type: Type

// type Yetfeature = {
//     name: string
//     desc: string
//     config_type: Type
//     commands: Command list
//     constructor: obj * IFeatureConfig -> Feature
// }