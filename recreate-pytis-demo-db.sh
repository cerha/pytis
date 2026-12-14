#!/bin/bash

# Vytvoření DB Pytis Demo.
#
# Bez PGHOST na lokálním serveru.  S PGHOST (např. 'PGHOST=db
# ./recreate-pytis-demo-db.sh') na daném serveru: kroky vyžadující
# superuživatele se tam provedou přes ssh jako 'postgres' (jediným voláním
# sudo, takže se heslo zadává jen jednou), DMP se inicializuje lokálně přes
# TCP (libpq si PGHOST bere sám, heslo z ~/.pgpass).
#
# Bez PL/Pythonu (plpython3u) na serveru se objekty na něm závislé (funkce DMP
# a další) nevytvoří a DMP se neinicializuje.  Pro většinu dema to stačí.

set -e

sql=pytis-demo.sql
tools/gsql.py --plpython3 pytis.dbdefs.demo > $sql

# Kroky superuživatele, $1 je cesta k SQL souboru na stroji, kde běží.
admin_script() {
   cat <<EOF
set -e
cd /
dropdb pytis-demo --if-exists
createdb pytis-demo
psql pytis-demo -c "create extension if not exists ltree;"
plpython=\$(psql pytis-demo -tAc "select 1 from pg_available_extensions where name = 'plpython3u';")
if [ -n "\$plpython" ]; then
   psql pytis-demo -c "create extension if not exists plpython3u;"
fi
for role in pytis demo pytis-demo demowebuser pytiswebuser www-data
do
   psql pytis-demo -tAc "select 1 from pg_roles where rolname = '\$role';" | grep -q 1 || \\
      createuser "\$role"
   psql pytis-demo -c "grant \"\$role\" to \"$USER\";"
done
if [ -n "\$plpython" ]; then
   psql pytis-demo -v ON_ERROR_STOP=1 -1f "$1"
else
   echo "Warning: plpython3u not available, objects depending on it will fail." >&2
   psql -q pytis-demo -f "$1"
fi
psql pytis-demo -c "insert into cms_users (login, passwd, fullname) values ('demo', md5('xxxx'), 'Demo User');"
psql pytis-demo -c "insert into cms_languages (lang) values ('en');"
EOF
}

if [ -n "$PGHOST" ]; then
   dir=$(ssh "$PGHOST" mktemp -d)
   ssh "$PGHOST" "chmod 755 $dir && cat > $dir/$sql" < $sql
   admin_script $dir/$sql | ssh "$PGHOST" "cat > $dir/admin.sh"
   status=0
   ssh -t "$PGHOST" "sudo -u postgres bash $dir/admin.sh" || status=$?
   ssh "$PGHOST" "rm -r $dir"
   [ $status -eq 0 ] || exit $status
else
   if [ $(uname) == "Darwin" ]; then
      user=$USER
   else
      user='postgres'
   fi
   sudo -u $user bash -c "$(admin_script "$PWD/$sql")"
fi

# Reinicializace DMP (její funkce jsou v PL/Pythonu):
if [ -n "$(psql pytis-demo -tAc "select 1 from pg_extension where extname = 'plpython3u';")" ]; then
   tools/dmp --config=config.py --database=pytis-demo import
   tools/dmp --config=config.py --database=pytis-demo add-member $USER admin
   tools/dmp --config=config.py --database=pytis-demo commit
else
   echo "Note: plpython3u not installed, DMP not initialized." >&2
fi
