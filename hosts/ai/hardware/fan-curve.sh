# shellcheck shell=bash

# EC fan tables (fan 1 at 0x11, fan 2 at 0x31) of 7 [temp, step-down, duty%] records; only the two below 45C change.
ec=/sys/kernel/debug/ec/ec0/io
bases=(17 49)
expect=(25 45)

duty=${1:-$IDLE_DUTY}
if ! [[ $duty =~ ^[0-9]+$ ]] || ((10#$duty > 100)); then
  echo "duty must be a percentage from 0 to 100, got '$duty'" >&2
  exit 2
fi
duty=$((10#$duty))

peek() { od -An -v -t u1 -j "$1" -N1 "$ec" | tr -d ' '; }
poke() { printf '%b' "\\x$(printf %02x "$2")" | dd of="$ec" bs=1 seek="$1" count=1 conv=notrunc status=none; }

# An EC firmware bump could reshuffle the tables, so vet every record before writing any of them.
for base in "${bases[@]}"; do
  for rec in 0 1; do
    got=$(peek "$((base + rec * 3))")
    [ "$got" = "${expect[rec]}" ] || {
      echo "EC record at $((base + rec * 3)) reads ${got}C, expected ${expect[rec]}C" >&2
      exit 1
    }
  done
done

for base in "${bases[@]}"; do
  for rec in 0 1; do
    poke "$((base + rec * 3 + 2))" "$duty"
  done
done

echo "fan duty below 45C set to ${duty}%; the stock 20% returns on power cycle"
