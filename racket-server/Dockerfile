FROM debian:bookworm-slim

ARG RACKET_VERSION=9.3

RUN apt-get update \
 && apt-get install -y --no-install-recommends ca-certificates curl \
 && arch="$(uname -m)" \
 && case "$arch" in x86_64|aarch64) ;; *) echo "No Racket installer for $arch" >&2; exit 1 ;; esac \
 && curl -fsSL -o /tmp/racket.sh \
      "https://download.racket-lang.org/installers/${RACKET_VERSION}/racket-minimal-${RACKET_VERSION}-${arch}-linux-cs.sh" \
 && sh /tmp/racket.sh --unix-style --dest /usr --create-dir \
 && rm /tmp/racket.sh \
 && apt-get purge -y curl \
 && apt-get autoremove -y \
 && rm -rf /var/lib/apt/lists/*

WORKDIR /app

RUN raco pkg install --auto --batch --skip-installed --no-docs \
      redex-lib web-server-lib hosted-minikanren

COPY src/ .

RUN raco make -v app.rkt

ENV PLTSTDERR=error

EXPOSE 5000

CMD ["racket", "app.rkt"]
