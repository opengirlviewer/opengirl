# opengirl_env.sh - source (bash) near the top of a script that READS OPENGIRL_* settings.
# [NAME-SCRUB 2026-12-16] Settings were renamed from the old project prefix to OPENGIRL_.
# For each old-prefix variable, export its value under the OPENGIRL_ name when that name
# is unset or empty (OPENGIRL_ wins when both are set). Same rule as tools/opengirl_env.ps1.
_og_legacy_prefix=BABYGIRL_   # [NAME-SCRUB] the one place this script names the old prefix
for _og_old in $(compgen -e | grep "^${_og_legacy_prefix}" || true); do
  _og_new="OPENGIRL_${_og_old#"$_og_legacy_prefix"}"
  if [ -z "${!_og_new:-}" ] && [ -n "${!_og_old:-}" ]; then export "$_og_new=${!_og_old}"; fi
done
unset _og_old _og_new _og_legacy_prefix
