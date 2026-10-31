timestamp=$(date +%Y-%m-%d)
connstr=$(cat auth/db.txt)
host=$(echo $connstr | grep -oP 'Host=\K[^;]*')
db=$(echo $connstr | grep -oP 'Database=\K[^;]*')
username=$(echo $connstr | grep -oP 'Username=\K[^;]*')
pw=$(echo $connstr | grep -oP 'Password=\K[^;]*')
mkdir -p backups
PGPASSWORD=$pw pg_dump -a -h $host -U $username $db  > "./backups/logbote-psql-$timestamp.sql"
