#!/bin/bash
# Called from the reviewed checkout. Only installs the administration tool.
set -euo pipefail
cd "$(dirname "$0")/.."
test "$(id -u)" = 0 || { echo "Brug sudo bash auth/setup.sh"; exit 1; }
id shiny
getent group shiny
test -x /usr/bin/Rscript
runuser -u shiny -- /usr/bin/Rscript --vanilla -e '
stopifnot(requireNamespace("scrypt", quietly=TRUE),
          requireNamespace("shinymanager", quietly=TRUE),
          all(c("keep_token","timeout") %in% names(formals(shinymanager::secure_server))))
cat("OK – Shiny kan indlæse loginpakkerne.\n")'
install -d -o root -g root -m 0755 /usr/local/lib/kfaapps
install -o root -g root -m 0644 auth/kfa.R /usr/local/lib/kfaapps/kfa.R
install -o root -g root -m 0755 auth/kfa-change-password /usr/local/sbin/kfa-change-password
cd /
exec /usr/local/sbin/kfa-change-password
