// sent from websocket
type WebsocketMsg = {
    action: "unban",
    user: number,
    guild: {
        "id": number,
        "name": string
    },
    reason: string
} | {
    action: "netban"
    user: number,
    guild: number,
    reason: string
} | {
    action: "unnetban"
    user: number,
    guild: number,
    reason: string
}

// /fetch_report?user_id=<id>
type FetchReport = {
    is_netbanned: boolean,
    netban_reason: string,
    is_agebanned: boolean,
    guilds: {
        id: number,
        name: string,
        short_name: string, // e.g. HTC ; may be identical to `name`
        is_banned: boolean,
        is_netban: boolean,
        is_ageban: boolean,
        ban_reason: string | null,
        warning_level: number,
        warnings: {
            is_expired: boolean,
            level: number,
            date: string, // like YYYY-MM-DDTHH:MM:SS ; datetime.isoformat()
            reason: string
        }[]
    }[],
}
