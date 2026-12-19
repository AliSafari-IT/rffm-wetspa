# WetSpa for the RFFM Platform: Fortran core + Python interface.
#   docker build -t rffm-wetspa .
#   docker run --rm -v "$PWD/run:/run" rffm-wetspa rffm-wetspa run /run/config.json
FROM python:3.12-slim AS build
RUN apt-get update && apt-get install -y --no-install-recommends gfortran cmake make \
    && rm -rf /var/lib/apt/lists/*
WORKDIR /src
COPY core core
RUN cmake -S core -B build -DCMAKE_BUILD_TYPE=Release \
    && cmake --build build -j \
    && ctest --test-dir build --output-on-failure \
    && cmake --install build --prefix /opt/wetspa

FROM python:3.12-slim
RUN apt-get update && apt-get install -y --no-install-recommends libgfortran5 \
    && rm -rf /var/lib/apt/lists/*
COPY --from=build /opt/wetspa/bin/wetspa /usr/local/bin/wetspa
COPY python /src/python
RUN pip install --no-cache-dir /src/python && rm -rf /src
WORKDIR /work
CMD ["wetspa", "--version"]
