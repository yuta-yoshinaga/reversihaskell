FROM haskell:9.12.4-slim-bookworm AS builder

WORKDIR /app
COPY reversihaskell.cabal cabal.project cabal.project.freeze ./
# cabal asks for the packages over port 80, which stalls behind some networks.
RUN cabal user-config init \
    && sed -i 's|url: http://hackage|url: https://hackage|; s|-- secure: True|secure: True|' ~/.config/cabal/config \
    && cabal update
# Every part is named: only the packages from outside are built, before the sources are there.
RUN cabal build --only-dependencies --disable-tests \
      lib:domain lib:usecase lib:adapter lib:web exe:server
COPY src/ ./src/
COPY app/ ./app/
RUN cabal build exe:server --disable-tests \
    && cp "$(cabal list-bin exe:server --disable-tests)" /app/server \
    && strip /app/server

FROM gcr.io/distroless/base-debian12:nonroot

WORKDIR /app
COPY --from=builder /usr/lib/x86_64-linux-gnu/libgmp.so.10 /usr/lib/x86_64-linux-gnu/libz.so.1 /usr/lib/x86_64-linux-gnu/
COPY --from=builder --chown=nonroot:nonroot /app/server ./server
COPY --chown=nonroot:nonroot public/ ./public/
ENV PORT=8080
EXPOSE 8080
CMD ["/app/server"]
