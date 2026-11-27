FROM rocker/geospatial:4.5.2
RUN apt-get update && apt-get install -y --no-install-recommends python3-venv \
    && rm -rf /var/lib/apt/lists/*
WORKDIR /opt/gtfswizard
COPY DESCRIPTION NAMESPACE ./
COPY R ./R
COPY data/*.rda ./data/
RUN Rscript -e 'install.packages(c("gtfsio", "zip", "jsonlite"), repos="https://cloud.r-project.org")' \
    && R CMD INSTALL .
COPY tools/chatgpt-plugin/requirements.txt tools/chatgpt-plugin/server.py \
    tools/chatgpt-plugin/feeds.py tools/chatgpt-plugin/analysis.R /opt/service/
RUN python3 -m venv /opt/venv && /opt/venv/bin/pip install --no-cache-dir -r /opt/service/requirements.txt
USER 65534:65534
EXPOSE 8000
ENV PYTHONDONTWRITEBYTECODE=1
CMD ["/opt/venv/bin/python", "/opt/service/server.py"]
