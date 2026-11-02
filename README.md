# Logbote

Discord bot for OSC-Adjacent servers.

## Features
### Moderation
  - `/warn` to log a warning to a shared database
    - based on per-server configuration, add a jail role for some time

### Joinlog
  - records when a user joins, changes their username (not nick), or leaves (by any means)
### Messagelog
  - records when a user edits or deletes their message

 ---

## Requirements

- .NET 10 SDK (with ASP.NET)
- PostgreSQL

## Config files

- `config.toml`: see `config_example.toml`
- `auth/db.txt`: database connection string, in a format like (make sure to **edit the password** here)
  > `Host=myserver;Username=logbote;Password=mypassword;Database=logbote`
- `auth/token.txt`: Discord bot token
- `auth/api.txt`: list of valid tokens Logbote's api should accept

## Database

A postgres instance must be accessible to Logbote. If you haven't setup a user to access it with yet, it might be as follows (make sure to **edit the password** here):

```sh
sudo -u postgres psql -c "CREATE USER logbote WITH PASSWORD 'mypassword'"
```

Create a database with the same name as in the configured connection string, probably `logbote`:

```sh
# create database:
sudo -u postgres psql -c 'CREATE DATABASE logbote'
# create tables:
psql -U logbote -d logbote -f migrations/2026_07_14.sql
```

## Run

```sh
dotnet run -c release 
```
