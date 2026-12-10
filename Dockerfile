# Reproducible build of the book with the package versions from renv.lock.
#   docker build -t davur-ebook .
#   docker run --rm -v "$PWD/_book:/book/_book" davur-ebook
FROM rocker/r-ver:4.6.2

RUN apt-get update && apt-get install -y --no-install-recommends pandoc \
    && rm -rf /var/lib/apt/lists/*

WORKDIR /book
COPY renv.lock renv.lock
COPY .Rprofile .Rprofile
COPY renv/activate.R renv/activate.R
COPY renv/settings.json renv/settings.json
RUN R -q -e 'renv::restore(prompt = FALSE)'

COPY . .
CMD ["sh", "_build.sh"]
