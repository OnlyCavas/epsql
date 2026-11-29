FROM postgres:18.7-alpine3.24 AS build
RUN apk add --no-cache build-base openssl-dev krb5-dev
COPY ./validator/test_validator.c /src/
RUN cc -fPIC -shared -I"$(pg_config --includedir-server)" \
  -o /src/test_validator.so /src/test_validator.c

FROM postgres:18.7-alpine3.24
COPY --from=build /src/test_validator.so /usr/local/lib/postgresql/
