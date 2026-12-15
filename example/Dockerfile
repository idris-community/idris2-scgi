FROM ghcr.io/idris-community/idris2-pack:nightly-261214 

WORKDIR /app

COPY scgi-example.ipkg .
RUN pack --no-prompt install-deps 

COPY . .
RUN pack build

CMD ["pack","run"]
