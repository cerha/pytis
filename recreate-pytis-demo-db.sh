#!/bin/bash

# Vytvoření DB Pytis Demo.
#
# Bez PGHOST na lokálním serveru.  S PGHOST (např. 'PGHOST=db
# ./recreate-pytis-demo-db.sh') na daném serveru: kroky vyžadující
# superuživatele se tam provedou přes ssh jako 'postgres' (jediným voláním
# sudo, takže se heslo zadává jen jednou), DMP se inicializuje lokálně přes
# TCP (libpq si PGHOST bere sám, heslo z ~/.pgpass).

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
psql pytis-demo -c "create extension if not exists plpython3u;"
for role in pytis demo pytis-demo demowebuser pytiswebuser www-data
do
   psql pytis-demo -tAc "select 1 from pg_roles where rolname = '\$role';" | grep -q 1 || \\
      createuser "\$role"
   psql pytis-demo -c "grant \"\$role\" to \"$USER\";"
done
psql pytis-demo -v ON_ERROR_STOP=1 -1f "$1"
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

# Reinicializace DMP:
tools/dmp --config=config.py --database=pytis-demo import
tools/dmp --config=config.py --database=pytis-demo add-member $USER admin
tools/dmp --config=config.py --database=pytis-demo commit
