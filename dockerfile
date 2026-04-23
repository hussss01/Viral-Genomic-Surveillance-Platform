# ==============================================================================
# DOCKERFILE - OUTBREAK SEQUENCE DATABASE
# ==============================================================================
# Creates a Docker container with R, Shiny, Augur, and Auspice
# ==============================================================================

# Start with rocker/shiny base image (R 4.3.2 + Shiny Server)
FROM rocker/shiny:4.3.2

# Install system dependencies
RUN apt-get update && apt-get install -y \
    python3 \
    python3-pip \
    nodejs \
    npm \
    mafft \
    fasttree \
    libgdal-dev \
    libgeos-dev \
    libproj-dev \
    libudunits2-dev \
    libpq-dev \
    libsqlite3-dev \
    libssl-dev \
    libxml2-dev \
    libcurl4-openssl-dev \
    && rm -rf /var/lib/apt/lists/*

# Install IQ-TREE
RUN wget -q https://github.com/iqtree/iqtree2/releases/download/v2.2.5/iqtree-2.2.5-Linux.tar.gz \
    && tar -xzf iqtree-2.2.5-Linux.tar.gz \
    && mv iqtree-2.2.5-Linux/bin/iqtree2 /usr/local/bin/iqtree \
    && rm -rf iqtree-2.2.5-Linux*

# Install Augur
RUN pip3 install --no-cache-dir nextstrain-augur==23.1.0

# Install Auspice
RUN npm install --global auspice@2.50.0

# Install R packages
RUN R -e "install.packages(c('shiny', 'shinydashboard', 'shinyjs', 'DT', 'leaflet', 'plotly', 'ggplot2', 'dplyr', 'readr', 'jsonlite', 'RColorBrewer', 'countrycode', 'rnaturalearth', 'sf', 'processx'), repos='https://cloud.r-project.org/')"

# Create application directory structure
RUN mkdir -p /srv/shiny-server/outbreak-db/modules \
    && mkdir -p /srv/shiny-server/outbreak-db/data \
    && mkdir -p /srv/shiny-server/outbreak-db/workflow/input \
    && mkdir -p /srv/shiny-server/outbreak-db/workflow/output \
    && mkdir -p /srv/shiny-server/outbreak-db/workflow/auspice \
    && mkdir -p /srv/shiny-server/outbreak-db/logs

# Set working directory
WORKDIR /srv/shiny-server/outbreak-db

# Copy application files
COPY app.R ./
COPY modules/ ./modules/
COPY data_in/ ./data_in/

# Set permissions
RUN chown -R shiny:shiny /srv/shiny-server/outbreak-db

# Create startup script - FIXED AUSPICE COMMAND
RUN echo '#!/bin/bash\n\
echo "Starting Auspice server..."\n\
cd /srv/shiny-server/outbreak-db/workflow/auspice\n\
PORT=4000 auspice view --datasetDir . &\n\
sleep 3\n\
echo "Starting Shiny server..."\n\
exec shiny-server\n\
' > /usr/local/bin/start.sh && chmod +x /usr/local/bin/start.sh

# Configure Shiny Server
RUN echo 'run_as shiny;\n\
server {\n\
  listen 3838;\n\
  location / {\n\
    site_dir /srv/shiny-server/outbreak-db;\n\
    log_dir /var/log/shiny-server;\n\
    directory_index on;\n\
  }\n\
}' > /etc/shiny-server/shiny-server.conf

# Expose ports
EXPOSE 3838 4000

# Switch to non-root user
USER shiny

# Start services
CMD ["/usr/local/bin/start.sh"]
