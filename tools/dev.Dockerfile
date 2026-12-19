# Development image: compilers, CMake and Python test tools.
FROM python:3.12-slim
RUN apt-get update && apt-get install -y --no-install-recommends gfortran cmake make \
    && rm -rf /var/lib/apt/lists/*
RUN pip install --no-cache-dir "pydantic>=2.6" pytest pytest-cov ruff
