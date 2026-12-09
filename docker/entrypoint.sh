#!/bin/bash

set -eu

SSL=on
[ "$HBA" = off ] && SSL=off

cp /certs/server.crt /certs/server.key /tmp/
chown postgres:postgres /tmp/server.crt /tmp/server.key
chmod 600 /tmp/server.key

exec docker-entrypoint.sh postgres \
  -c ssl=$SSL \
  -c ssl_cert_file=/tmp/server.crt \
  -c ssl_key_file=/tmp/server.key \
  -c hba_file=/hba/${HBA}.conf \
  -c oauth_validator_libraries=test_validator \
  -c log_connections=authentication
