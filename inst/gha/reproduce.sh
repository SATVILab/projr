#!/usr/bin/env bash
set -euo pipefail

state=$(mktemp -d "$RUNNER_TEMP/projr-reproduce.XXXXXXXX")
marker=$(cat /proc/sys/kernel/random/uuid)
cleanup() {
  printf '\n::%s::\n' "$marker"
  rm -rf -- "$state"
}
trap cleanup EXIT
mkdir "$state/work" "$state/plan"
rscript=$(command -v Rscript)
r_libs=$("$rscript" --vanilla -e 'cat(paste(.libPaths(), collapse = ":"))')

sandbox=(
  bwrap --unshare-all --unshare-user --disable-userns --new-session --die-with-parent
  --ro-bind /usr /usr --ro-bind /opt /opt
  --ro-bind /bin /bin --ro-bind /lib /lib --ro-bind-try /lib64 /lib64
  --ro-bind-try /etc/ld.so.cache /etc/ld.so.cache
  --ro-bind /etc/os-release /etc/os-release
  --ro-bind-try /var/lib/dpkg/status /var/lib/dpkg/status
  --ro-bind-try /etc/alternatives /etc/alternatives
  --ro-bind-try /etc/R /etc/R --ro-bind-try /etc/fonts /etc/fonts
  --ro-bind /etc/passwd /etc/passwd --ro-bind /etc/group /etc/group
  --dev /dev --proc /proc --tmpfs /tmp --tmpfs /home --dir /home/projr
  --clearenv --setenv PATH "$PATH" --setenv HOME /home/projr --setenv R_LIBS "$r_libs"
  --setenv LANG C.UTF-8 --setenv RENV_CONFIG_AUTOLOADER_ENABLED false
  --setenv PROJR_AUTO_INSTALL false --setenv GIT_TERMINAL_PROMPT 0
  --setenv GIT_CONFIG_NOSYSTEM 1 --setenv GIT_CONFIG_GLOBAL /tmp/gitconfig
  --chdir /replay
)
IFS=: read -ra libs <<< "$r_libs"
for lib in "${libs[@]}"; do
  case "$lib" in
    /usr/*|/opt/*) ;;
    *) sandbox+=(--ro-bind "$lib" "$lib");;
  esac
done

online=(
  --share-net --ro-bind /etc/resolv.conf /etc/resolv.conf
  --ro-bind /etc/ssl/certs /etc/ssl/certs --setenv GIT_ALLOW_PROTOCOL https:file
  --setenv R_PROFILE_USER /dev/null --setenv R_ENVIRON_USER /dev/null
)
# Target-controlled text must not become GitHub workflow commands.
echo "::stop-commands::$marker"
"${sandbox[@]}" "${online[@]}" \
  --bind "$state/work" /replay --bind "$state/plan" /plan \
  --ro-bind-data 3 /run/projr-token \
  --setenv PROJR_CI_REPOSITORY "$PROJR_CI_REPOSITORY" \
  --setenv PROJR_CI_BRANCH "$PROJR_CI_BRANCH" \
  --setenv PROJR_CI_VERSION "$PROJR_CI_VERSION" \
  --setenv PROJR_CI_COMMIT "$PROJR_CI_COMMIT" \
  --setenv PROJR_CI_DESTINATION "$PROJR_CI_DESTINATION" \
  -- "$rscript" --vanilla -e 'getFromNamespace(".gha_reproduce_prepare", "projr")()' \
  3<<< "${GITHUB_TOKEN:-}"
unset GITHUB_TOKEN

"${sandbox[@]}" "${online[@]}" \
  --bind "$state/work" /replay --ro-bind "$state/plan" /plan \
  -- "$rscript" --vanilla -e 'getFromNamespace(".gha_reproduce_download", "projr")()'

"${sandbox[@]}" --bind "$state/work" /replay --ro-bind "$state/plan" /plan \
  -- "$rscript" --vanilla -e 'getFromNamespace(".gha_reproduce_offline", "projr")()'

# Compare in a fresh sandbox with only read access to the replay and baseline.
status=0
"${sandbox[@]}" --ro-bind "$state/work" /replay --ro-bind "$state/plan" /plan \
  -- "$rscript" --vanilla -e 'getFromNamespace(".gha_reproduce_offline", "projr")(compare = TRUE)' \
  > "$state/comparison.json" || status=$?
if [[ -s "$state/comparison.json" ]]; then
  mv -- "$state/comparison.json" "$RUNNER_TEMP/projr-comparison.json"
fi
exit "$status"
