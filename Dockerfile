FROM ubuntu:24.04
RUN apt-get update \
 && apt-get install -y --no-install-recommends gfortran make lighttpd ca-certificates \
 && rm -rf /var/lib/apt/lists/*
WORKDIR /app
ENV APP_ROOT=/app
COPY . .
RUN make clean && make && mkdir -p database storage/logs && ./fortisan migrate --seed
EXPOSE 8000
CMD ["./fortisan", "serve", "--host=0.0.0.0", "--port=8000"]
