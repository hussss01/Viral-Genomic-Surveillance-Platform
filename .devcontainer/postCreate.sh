#!/usr/bin/env bash
set +e  # Don't exit on error

# R libs (restore if renv.lock exists)
if [ -f renv.lock ]; then
  echo "Restoring R packages with renv..."
  R -q -e "renv::restore(prompt = FALSE)" || {
    echo ""
    echo "WARNING: Some R packages failed to install."
    echo "Run 'renv::restore()' in R to retry"
  }
fi

# Python pinning (optional)
if [ -f requirements.txt ]; then
  pip3 install --no-cache-dir -r requirements.txt
fi

# (Optional) Auspice pin
if [ -f package.json ]; then
  npm ci
fi

echo "Dev container ready."