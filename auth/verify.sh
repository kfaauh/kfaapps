#!/bin/bash
# No secrets or response bodies are printed.
set -euo pipefail
cd /srv/shiny-server/kfaapps
cmp auth/kfa.R /usr/local/lib/kfaapps/kfa.R
for app in bivirkninger compliance graviditet lister lmforbrug lmgrupper lmgrupper2; do
  grep -q 'kfa_server(server)' "$app/app.R"
  (cd "$app"; runuser -u shiny -- /usr/bin/Rscript --vanilla -e '
  source("../auth/kfa.R")
  stopifnot(!is.null(kfa_read()))
  invisible(parse("app.R"))')
  echo "OK – $app"
done
systemctl is-active --quiet shiny-server
echo "OK – serveren kører. Test nu i browseren."
