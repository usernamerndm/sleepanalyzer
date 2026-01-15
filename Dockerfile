# 1. Base Image: Use the official R Shiny image
FROM rocker/shiny:latest

# 2. System Dependencies: Install libraries needed for packages
# libsqlite3-dev is REQUIRED for RSQLite to work
# zlib1g-dev is often needed for Excel writers
RUN apt-get update && apt-get install -y \
    libsqlite3-dev \
    zlib1g-dev \
    && rm -rf /var/lib/apt/lists/*

# 3. R Packages: Install all libraries used in your app.R
RUN R -e "install.packages(c('shiny', 'RSQLite', 'ggplot2', 'dplyr', 'tidyr', 'bslib', 'bsicons', 'DT', 'writexl'), repos='https://cran.rstudio.com/')"

# 4. Clean Up: Remove the default sample apps
RUN rm -rf /srv/shiny-server/*

# 5. Copy Files: Move your app.R and other files into the container
COPY . /srv/shiny-server/

# 6. Permissions: Give the 'shiny' user permission to write to the database
# (Crucial for SQLite to work!)
RUN chown -R shiny:shiny /srv/shiny-server

# 7. Run Command: Start the app on the port Render assigns
CMD ["R", "-e", "shiny::runApp('/srv/shiny-server/app.R', host = '0.0.0.0', port = as.numeric(Sys.getenv('PORT')))"]
