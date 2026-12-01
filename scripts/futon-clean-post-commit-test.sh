#!/usr/bin/env bash
set -euo pipefail

root=$(mktemp -d "${TMPDIR:-/tmp}/futon-clean-debounce-test.XXXXXX")
trap 'rm -rf "$root"' EXIT
fake=$root/systemd-run
marker=$root/pending
starts=$root/starts

cat >"$fake" <<'FAKE'
#!/usr/bin/env bash
set -eu
if (set -o noclobber; : >"$FAKE_PENDING") 2>/dev/null; then
  printf 'scheduled\n' >>"$FAKE_STARTS"
  exit 0
fi
exit 1
FAKE
chmod +x "$fake"

for _ in 1 2 3 4 5; do
  FAKE_PENDING=$marker FAKE_STARTS=$starts \
    FUTON_CLEAN_SYSTEMD_RUN=$fake FUTON_CLEAN_DEBOUNCE_SECONDS=1 \
    scripts/futon-clean-post-commit
done

test "$(wc -l <"$starts")" -eq 1
echo 'five rapid commits scheduled one worker start: PASS'
