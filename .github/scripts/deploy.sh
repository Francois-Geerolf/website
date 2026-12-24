#!/usr/bin/env bash
# Déploiement CI du dépôt (./) vers fgeerolf.com/public_html.
#
# Utilisé par tous les workflows de .github/workflows/ (themes, website, cepii,
# ife, ofce, ucla, oecd), depuis la racine du dépôt, après le rendu.
#
# Pourquoi ce script : l'hébergeur jette en silence (timeout, pas de refus)
# les connexions SSH sur le port 65002 venant de CERTAINS runners GitHub.
# Preuve : le 17/12/2026 à 11:20 UTC, CEPII a déployé par rsync pendant que
# Website Root faisait 3 timeouts sur le même hôte. Réessayer depuis le même
# runner (même IP) ne sert à rien.
#
#   1. Diagnostic : IP publique du runner + test TCP des ports 65002, 21, 443.
#   2. Port 65002 joignable  -> rsync sur SSH (comme avant, 3 tentatives).
#   3. Sinon (ou rsync en échec) -> repli lftp en FTPS (port 21), comme
#      ~/iCloud/website/website_short.sh. Identifiants : secrets FTP_USER et
#      FTP_PASSWORD (hPanel -> Fichiers -> Comptes FTP).
#
# Variables d'environnement :
#   FTP_USER, FTP_PASSWORD   identifiants FTP (secrets GitHub) ; sans eux, pas de repli
#   DEPLOY_INCLUDE_ROBOTS=1  pousse aussi /robots.txt (exclu sinon avec *.txt)
#   DEPLOY_EXTRA_EXCLUDES    motifs supplémentaires, séparés par des espaces (ex. "*.py")
#   DEPLOY_MODE              auto (défaut) | ssh | ftp  -- pour forcer un transport
#   DEPLOY_DRY_RUN=1         n'envoie rien (rsync -n / lftp --dry-run)
#   DEPLOY_HANDOFF=1         tous les ports muets : ne pas insister, préparer les pages rendues
#                            pour un autre runner (redeploy.yml) et finir sans erreur
#   DEPLOY_FTP_URL           cible lftp (défaut ftp://$HOST ; file:///tmp/x pour tester)

set -u

HOST=147.79.103.253               # = ftp.fgeerolf.com
SSH_PORT=65002
SSH_USER=u597408863
REMOTE_SSH='~/domains/fgeerolf.com/public_html/'
REMOTE_FTP='domains/fgeerolf.com/public_html/'

EXCLUDES=".git *.RData *.Rmd *.qmd *.xlsx *.xls *.txt *.zip *.csv *.sh *.parquet *.crdownload *.curltmp ${DEPLOY_EXTRA_EXCLUDES:-}"
MODE="${DEPLOY_MODE:-auto}"
DRY="${DEPLOY_DRY_RUN:-0}"

summary() {   # ligne dans le résumé du job (onglet Summary de GitHub Actions)
  [ -n "${GITHUB_STEP_SUMMARY:-}" ] && echo "$*" >> "$GITHUB_STEP_SUMMARY"
  return 0
}

port_open() {  # port_open <port> : connexion TCP en moins de 10 s ?
  nc -z -w 10 "$HOST" "$1" >/dev/null 2>&1
}

# --- 1. Diagnostic ------------------------------------------------------------
RUNNER_IP=$(curl -s --max-time 10 https://api.ipify.org || echo "?")
P_SSH=ko; P_FTP=ko; P_HTTPS=ko
port_open "$SSH_PORT" && P_SSH=ok
port_open 21          && P_FTP=ok
port_open 443         && P_HTTPS=ok
echo "Diagnostic : runner $RUNNER_IP -> $HOST  ssh:$SSH_PORT=$P_SSH  ftp:21=$P_FTP  https:443=$P_HTTPS"
summary "### Déploiement"
summary "Runner \`$RUNNER_IP\` → \`$HOST\` : SSH $SSH_PORT **$P_SSH**, FTP 21 **$P_FTP**, HTTPS 443 **$P_HTTPS**"

# Heure du checkout, d'après la première ligne du journal de git. (.git/index ne
# convient pas : l'étape "Commit calendrier" de themes.yml le réécrit après le rendu.)
CHECKOUT=$(sed -n '1s/.*> \([0-9]*\) [-+][0-9]*.*/\1/p' .git/logs/HEAD 2>/dev/null)
[ -n "$CHECKOUT" ] || CHECKOUT=$(stat -c %Y .git/index)

# Adresse refusée sur tous les ports : réessayer d'ici ne sert à rien (15 échecs sur 15
# du 20 au 24/12/2026). On passe les pages rendues à un autre runner.
if [ "$MODE" = auto ] && [ "${DEPLOY_HANDOFF:-0}" = 1 ] && [ "$P_SSH$P_FTP$P_HTTPS" = kokoko ]; then
  if python3 .github/scripts/pack_rendered.py "$CHECKOUT" "$RUNNER_TEMP/rendered.tar.gz" $(set -f; printf '%s ' "$EXCLUDES"); then
    echo "handoff=true" >> "$GITHUB_OUTPUT"
    echo "::warning::$RUNNER_IP refusé par l'hébergeur : envoi confié à un autre runner"
    summary "Transport : aucun depuis ce runner, envoi confié à un autre ↪"
    exit 0
  fi
  echo "::warning::préparation des pages impossible ; tentative directe"
fi

if [ "$MODE" = auto ]; then
  if [ "$P_SSH" = ok ]; then MODE=ssh; else MODE=ftp; fi
fi

# --- 2. rsync sur SSH ---------------------------------------------------------
deploy_ssh() {
  local args=(-avr -e "ssh -p$SSH_PORT -oHostKeyAlgorithms=+ssh-rsa -oConnectTimeout=20")
  [ "$DRY" = 1 ] && args+=(-n)
  [ "${DEPLOY_INCLUDE_ROBOTS:-0}" = 1 ] && args+=(--include=/robots.txt)
  local pat
  set -f
  for pat in $EXCLUDES; do args+=("--exclude=$pat"); done
  set +f
  rsync "${args[@]}" ./ "$SSH_USER@$HOST:$REMOTE_SSH"
}

if [ "$MODE" = ssh ]; then
  for i in 1 2 3; do
    if deploy_ssh; then
      summary "Transport : rsync/SSH ✅"
      exit 0
    fi
    echo "rsync : tentative $i échouée"
    [ "$i" -lt 3 ] && sleep $((i * 20))
  done
  echo "::warning::rsync/SSH en échec depuis $RUNNER_IP -- repli FTPS"
  MODE=ftp
fi

# --- 3. Repli lftp en FTPS ----------------------------------------------------
# Le checkout donne à tous les fichiers suivis l'heure du checkout : un miroir
# "par date" renverrait tout le dépôt. On fait donc deux passes :
#   a. les fichiers modifiés depuis le checkout (= tout ce que ce job a rendu) ;
#   b. les fichiers dont la taille diffère du serveur (fichiers suivis nouveaux
#      ou modifiés par un commit). Limite connue : un fichier suivi modifié sans
#      changer de taille n'est pas renvoyé par le repli FTP (il le sera au
#      prochain déploiement rsync, qui compare aussi les dates).
if [ "$MODE" = ftp ]; then
  if [ -z "${FTP_USER:-}" ] || [ -z "${FTP_PASSWORD:-}" ]; then
    echo "::error::rsync/SSH impossible depuis $RUNNER_IP (port $SSH_PORT : $P_SSH) et secrets FTP_USER/FTP_PASSWORD absents : pas de repli FTPS"
    summary "Transport : aucun ❌ (rsync/SSH impossible, secrets FTP absents)"
    exit 1
  fi
  if [ "$P_FTP" != ok ]; then
    echo "::warning::le port 21 semblait aussi fermé depuis $RUNNER_IP ; tentative FTPS quand même"
  fi
  if ! command -v lftp >/dev/null 2>&1; then
    sudo apt-get install -y -qq lftp >/dev/null || { echo "::error::installation de lftp impossible"; exit 1; }
  fi

  SINCE=$(date -u -d "@$(( CHECKOUT + 5 ))" '+%Y-%m-%d %H:%M:%S')

  xflags="-x ^\.git/"
  set -f
  for pat in $EXCLUDES; do
    [ "$pat" = .git ] && continue
    xflags="$xflags -X $pat"
  done
  set +f
  dryflag=""; [ "$DRY" = 1 ] && dryflag="--dry-run"

  robots=""
  if [ "${DEPLOY_INCLUDE_ROBOTS:-0}" = 1 ] && [ -f robots.txt ] && [ "$DRY" != 1 ]; then
    robots="put robots.txt -o ${REMOTE_FTP}robots.txt"
  fi

  # Identifiants passés par l'environnement (LFTP_PASSWORD + --env-password),
  # pour qu'ils n'apparaissent ni dans le script lftp ni dans les logs.
  export LFTP_PASSWORD="$FTP_PASSWORD"
  TZ=UTC lftp <<LFTP
set cmd:fail-exit true
set ssl:verify-certificate no
set ftp:ssl-force true
set ftp:ssl-protect-data true
set net:timeout 20
set net:max-retries 5
set net:reconnect-interval-base 5
set mirror:parallel-transfer-count 4
open --user "$FTP_USER" --env-password ${DEPLOY_FTP_URL:-ftp://$HOST}
mirror -R --newer-than="$SINCE" --no-perms --verbose=1 $dryflag $xflags ./ $REMOTE_FTP
mirror -R --ignore-time --no-perms --verbose=1 $dryflag $xflags ./ $REMOTE_FTP
$robots
bye
LFTP
  status=$?
  unset LFTP_PASSWORD
  if [ $status -ne 0 ]; then
    echo "::error::repli FTPS en échec (code $status) depuis $RUNNER_IP"
    summary "Transport : FTPS ❌ (code $status)"
    exit $status
  fi
  echo "::notice::déployé par FTPS depuis $RUNNER_IP (SSH $SSH_PORT : $P_SSH)"
  summary "Transport : FTPS (repli) ✅"
  exit 0
fi

echo "::error::DEPLOY_MODE inconnu : $MODE (attendu : auto | ssh | ftp)"
exit 1
