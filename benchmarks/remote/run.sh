#!/usr/bin/env bash
# Runs borer's JMH benchmarks for one exact commit on a remote compute box (see `benchmarks/AGENTS.md`).
# NOTE: the box this was written for has been decommissioned. The script is kept for reference and a possible future box.
#
# Expects the code in a bare repo on the box (default `/root/bench/borer.git`), pushed via SSH:
#   git push ssh://root@<host>:<port>/root/bench/borer.git HEAD:refs/heads/master
# `REPO=/root/bench/borer.bundle` works as well, since `git clone` also accepts bundles.
#
# Start it detached from the SSH session, with a hard time cap:
#   systemd-run --unit=borer-bench -p RuntimeMaxSec=10800 /root/bench/run.sh <full-commit-sha>
# Quick end-to-end check first (Borer JSON and all CBOR benchmarks only, ~5 min):
#   systemd-run --unit=borer-bench-smoke --setenv=SMOKE=1 -p RuntimeMaxSec=1800 /root/bench/run.sh <full-commit-sha>
#
# Overrides for targeted re-runs (pass via `--setenv=NAME=value`):
#   JMH_OPTS='-f 1 -t 1 -wi 10 -w 2s -i 5 -r 2s -p fileName=a.json,b.json'   replaces the JMH settings
#   ONLY='<regex>'   runs a single group `custom` with this benchmark regex instead of the standard groups
#   LIBS='Borer'     space-separated subset of the libraries for the standard groups (e.g. 'Borer Jackson'),
#                    the CBOR libraries are `BorerCbor`, `BorerCborJacksonCompat` (no Dom, see `BorerCborJacksonCompat.scala`) and `JacksonCbor`
#   LABEL=<name>     suffix for the run id (default: `smoke` with SMOKE=1, `custom` with ONLY)
#
# Results go to `/root/bench/results/<YYYY-MM-DDTHHMMZ>_<sha7>[-<label>]/` (symlinked as `results/latest`).
set -uo pipefail

SHA_ARG="${1:?usage: run.sh <commit-sha>}"
BENCH=/root/bench
REPO="${REPO:-$BENCH/borer.git}"
export HOME=/root
export JAVA_HOME=/root/.sdkman/candidates/java/current
export PATH="$JAVA_HOME/bin:/root/.sdkman/candidates/sbt/current/bin:/usr/local/sbin:/usr/local/bin:/usr/sbin:/usr/bin:/sbin:/bin"

# Default JMH settings: quick profile, 588 runs in ~2.5 h incl. build. Note: 5 x 1s warmup is NOT enough for
# some Borer Model benchmarks (late JIT jumps after 15-20s), see `benchmarks/AGENTS.md`. For a solid baseline
# use e.g. JMH_OPTS='-f 3 -t 1 -wi 15 -w 2s -i 8 -r 2s' (~23h for everything, ~8h for the CBOR benchmarks only).
JMH_ARGS=(-f 1 -t 1 -wi 5 -w 1s -i 5 -r 2s)
# One group (= one JMH invocation and one `<group>.json`) per benchmark family and library, so that an
# interrupted run only loses the group in progress (JMH writes its JSON file only at the very end).
# Priority order: Model results feed `benchmarkResults`. Groups without matching benchmarks are skipped.
FAMILIES=(Model Dom Decoding Encoding)
LIBRARIES=(Borer BorerCbor BorerCborJacksonCompat Circe Jackson JacksonCbor JsoniterScala UPickle)
# intentionally word-split: LIBS is a plain list of library names
# shellcheck disable=SC2206
[[ -n "${LIBS:-}" ]] && LIBRARIES=($LIBS)

# SMOKE=1: quick end-to-end pipeline check (Borer JSON and all CBOR benchmarks only, single 100ms iteration)
if [[ "${SMOKE:-0}" == 1 ]]; then
  JMH_ARGS=(-f 1 -t 1 -wi 0 -i 1 -r 100ms)
  LIBRARIES=(Borer BorerCbor BorerCborJacksonCompat JacksonCbor)
  LABEL="${LABEL:-smoke}"
fi

GROUPS_ORDER=()
declare -A GROUP_REGEX=()
for fam in "${FAMILIES[@]}"; do
  for lib in "${LIBRARIES[@]}"; do
    g="${fam,,}-${lib,,}"
    GROUPS_ORDER+=("$g")
    GROUP_REGEX[$g]="io\.bullet\.borer\.benchmarks\.${lib}${fam}Benchmark\."
  done
done
if [[ -n "${ONLY:-}" ]]; then
  GROUPS_ORDER=(custom)
  GROUP_REGEX=([custom]="$ONLY")
  LABEL="${LABEL:-custom}"
fi
# intentionally word-split: JMH_OPTS is a plain list of JMH arguments
# shellcheck disable=SC2206
[[ -n "${JMH_OPTS:-}" ]] && JMH_ARGS=($JMH_OPTS)

RUN_ID="$(date -u +%Y-%m-%dT%H%MZ)_${SHA_ARG:0:7}${LABEL:+-$LABEL}"
OUT="$BENCH/results/$RUN_ID"
SRC="$BENCH/src/$RUN_ID"
mkdir -p "$OUT" "$BENCH/src"
exec > >(tee -a "$OUT/run.log") 2>&1
ln -sfn "$OUT" "$BENCH/results/latest"

log() { echo "[$(date -u +%H:%M:%S)] $*"; }
STATUS=1
VMSTAT_PID=
cleanup() {
  [[ -n "$VMSTAT_PID" ]] && kill "$VMSTAT_PID" 2>/dev/null
  log "re-enabling unattended upgrades"
  systemctl start apt-daily.timer apt-daily-upgrade.timer unattended-upgrades 2>/dev/null
  echo "finished: $(date -u +%FT%TZ)" >> "$OUT/meta.txt"
  echo "$STATUS" > "$OUT/exit-code"
  [[ "$STATUS" == 0 ]] && touch "$OUT/DONE"
  log "exit status $STATUS"
}
trap cleanup EXIT
trap 'log "received SIGTERM (time cap?)"; exit 143' TERM

log "run $RUN_ID starting"

# --- quiet the box ---
systemctl stop unattended-upgrades apt-daily.timer apt-daily-upgrade.timer apt-daily.service apt-daily-upgrade.service 2>/dev/null
while pgrep -x 'apt|apt-get|dpkg|unattended-upgr' >/dev/null; do log "waiting for apt/dpkg"; sleep 10; done

# --- checkout exact commit ---
git -c init.defaultBranch=master clone -q "$REPO" "$SRC" || exit 1
cd "$SRC"
git checkout -q --detach "$SHA_ARG" || exit 1
SHA="$(git rev-parse HEAD)"
log "checked out $SHA"

# --- build (in-process sbt, no lingering server) ---
log "building"
BUILD_START=$SECONDS
sbt --server --no-server -batch "benchmarks/Jmh/compile" "export benchmarks/Jmh/fullClasspath" > "$OUT/build.log" 2>&1 \
  || { log "build failed, see build.log"; exit 1; }
log "build done in $((SECONDS - BUILD_START))s"

# resolve sbt 2 virtual file refs to real paths
CP_RAW="$(sed 's/\x1b\[[0-9;]*[A-Za-z]//g' "$OUT/build.log" | grep '^List(' | tail -1)"
[[ -n "$CP_RAW" ]] || { log "no classpath found in build.log"; exit 1; }
CP_LIST="$(echo "$CP_RAW" | sed 's/^List(//; s/)$//' | tr ',' '\n' | sed 's/^ *//; s/>.*//' \
  | sed "s#\${OUT}#$SRC/target/out#; s#\${CSR_CACHE}#$HOME/.cache/coursier/v1#; s#\${SBT_BOOT}#$HOME/.sbt/boot#")"
MISSING=0
while read -r p; do [[ -e "$p" ]] || { log "missing classpath entry: $p"; MISSING=1; }; done <<< "$CP_LIST"
[[ "$MISSING" == 0 ]] || exit 1
CP="$(echo "$CP_LIST" | paste -sd:)"
echo "$CP" > "$OUT/classpath.txt"

if pgrep -f 'sbt-launch|xsbt.boot' >/dev/null; then log "WARNING: sbt process still running, killing"; pkill -f 'sbt-launch|xsbt.boot'; sleep 3; fi

BENCH_LIST="$(java -cp "$CP" org.openjdk.jmh.Main -l | grep '^io\.bullet')"
N_BENCH="$(grep -c . <<< "$BENCH_LIST")"
log "JMH sees $N_BENCH benchmark methods"

# --- metadata ---
{
  echo "run-id: $RUN_ID"
  echo "commit: $SHA"
  echo "commit-subject: $(git log -1 --format=%s)"
  echo "commit-date: $(git log -1 --format=%cI)"
  echo "describe: $(git describe --tags --always)"
  echo "version.sbt: $(cat version.sbt)"
  echo "host: $(hostname) / $(uname -srm)"
  echo "cpu: $(lscpu | sed -n 's/^Model name: *//p'), nproc=$(nproc), $(lscpu | sed -n 's/^Thread(s) per core: */threads-per-core=/p'), hypervisor=$(lscpu | sed -n 's/^Hypervisor vendor: *//p')"
  echo "memory: $(free -h | awk '/^Mem:/{print $2}')"
  echo "java: $(java -version 2>&1 | tr '\n' ' ')"
  echo "sbt: $(grep sbt.version project/build.properties)"
  echo "jmh-args: ${JMH_ARGS[*]}"
  for g in "${GROUPS_ORDER[@]}"; do echo "group-$g-regex: ${GROUP_REGEX[$g]}"; done
  echo "jmh-benchmark-methods: $N_BENCH"
  echo "started: $(date -u +%FT%TZ)"
} > "$OUT/meta.txt"

# --- run ---
vmstat -t 5 > "$OUT/vmstat.log" 2>&1 &
VMSTAT_PID=$!

FAILED=0
for g in "${GROUPS_ORDER[@]}"; do
  if ! grep -qE "${GROUP_REGEX[$g]}" <<< "$BENCH_LIST"; then
    log "group $g: no matching benchmarks, skipping"
    continue
  fi
  log "group $g starting"
  T0=$SECONDS
  java -cp "$CP" org.openjdk.jmh.Main "${JMH_ARGS[@]}" \
    -rf json -rff "$OUT/$g.json" -o "$OUT/$g.log" "${GROUP_REGEX[$g]}"
  RC=$?
  DUR=$((SECONDS - T0))
  echo "group-$g: exit=$RC duration=${DUR}s results=$(grep -c '"benchmark"' "$OUT/$g.json" 2>/dev/null || echo 0)" >> "$OUT/meta.txt"
  log "group $g done: exit=$RC in ${DUR}s"
  [[ "$RC" == 0 ]] || FAILED=1
done

STATUS=$FAILED
