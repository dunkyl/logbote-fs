# Logbote

Discord bot for OSC-Adjacent servers.

## Requirements

- .NET 10 SDK (with ASP.NET)
- PostgreSQL

## Config files

- `config.toml`: see `config_example.toml`
- `auth/db.txt`: database connection string, in a format like 
  > `Host=myserver;Username=mylogin;Password=mypass;Database=mydatabase`
- `auth/token.txt`: Discord bot token
- `auth/api.txt`: list of valid tokens Logbote's api should accept
