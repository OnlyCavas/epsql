export OCAMLRUNPARAM=b

# environemnt variable, hardcoded within epsql
export CA_CERT=./docker/certs/server.crt
# scram: tls (tls required) or plain (tls prefered) or off (tls off)
# oauth: (oauth)
export HBA=plain

.DEFAULT_GOAL := run

docker/certs/server.crt:
	mkdir -p docker/certs
	openssl req -new -x509 -days 365 -nodes -newkey rsa:2048 \
	  -keyout docker/certs/server.key -out docker/certs/server.crt \
	  -subj "/CN=localhost" \
	  -addext "subjectAltName=DNS:localhost,IP:127.0.0.1"

.PHONY: certs
certs: docker/certs/server.crt

.PHONY: dc-up
dc-up: certs
	podman compose -f docker/compose.yml up -d

.PHONY: dc-down
dc-down:
	podman compose -f docker/compose.yml down

.PHONY: release
release:
	dune build --profile release

.PHONY: install
install: release
	install -Dm755 _build/default/bin/main.exe $(HOME)/.local/bin/epsql

.PHONY: clean
clean:
	rm -f $(HOME)/.local/bin/epsql

.PHONY: build
build:
	dune build

.PHONY: run
run:
	dune exec epsql -- $(filter-out $@,$(MAKECMDGOALS))

%:
	@:
