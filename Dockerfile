
FROM ocaml/opam:alpine-ocaml-5.2 AS builder

# Install system dependencies needed by cohttp/ssl
RUN sudo apk add --no-cache gmp-dev openssl-dev m4 perl

WORKDIR /app
RUN opam install -y dune cohttp-lwt-unix yojson

COPY dune-project dune lang_stats.ml ./
RUN eval $(opam env) && dune build --release

# Lightweight runtime stage
FROM alpine:3.20
RUN apk add --no-cache ca-certificates gmp openssl

COPY --from=builder /app/_build/default/lang_stats.exe /usr/local/bin/lang_stats
COPY entrypoint.sh /entrypoint.sh

ENTRYPOINT ["/entrypoint.sh"]

