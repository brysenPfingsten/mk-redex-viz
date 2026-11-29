FROM racket/racket:9.3

WORKDIR /app

RUN raco pkg install --auto --batch --skip-installed \
      redex-lib web-server-lib hosted-minikanren

COPY src/ .

RUN raco make -v app.rkt

ENV PLTSTDERR=error

EXPOSE 5000

CMD ["racket", "app.rkt"]
