#checkov:skip=CKV_DOCKER_3: The idris2-pack docker image uses root, so pack is only available for root.

FROM ghcr.io/idris-community/idris2-pack:nightly-261214 

WORKDIR /app

COPY scgi-example.ipkg .
RUN pack --no-prompt install-deps 

COPY . .
RUN pack build

HEALTHCHECK --interval=30s --timeout=3s --retries=3 CMD curl -f http://localhost:4000/scgi-example/health || exit 1

CMD ["pack","run"]
