FROM ghcr.io/stefan-hoeck/idris2-pack:nightly-261214 as pack

WORKDIR /app

COPY scgi-example.ipkg .
RUN pack --no-prompt install-deps 

COPY . .
RUN pack build

CMD ["pack","run"]
