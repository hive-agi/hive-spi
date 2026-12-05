#!/usr/bin/env bash
# Classifies ClojureScript compiler output read on stdin.
#
#   scripts/cljs-warnings.sh REPO_ROOT KNOWN_FILE < compiler-output
#
# A compiler warning reads "WARNING: <message> at line <n> <path>".
#   - located in this repository (path relative, or under REPO_ROOT): FAILS;
#   - with no location: FAILS (nothing says it is not ours);
#   - located in a dependency: FAILS unless an entry of KNOWN_FILE matches it;
#   - an entry of KNOWN_FILE that matches no warning of the run: FAILS as stale.
# KNOWN_FILE holds one entry per line, "#" starts a comment:
#   <path suffix>|<message prefix>|<dependency>|<card id>
# An entry matches a warning whose path ENDS with the suffix and whose message
# STARTS with the prefix. Line numbers are not part of an entry.
# Prints one line per distinct accepted dependency warning and a last line with
# the verdict. Exit 0 on pass, 1 on failure, 2 on a usage error.
set -uo pipefail

if [ "$#" -ne 2 ]; then
  echo "usage: $0 REPO_ROOT KNOWN_FILE < compiler-output" >&2
  exit 2
fi
root_arg=$1
known=$2

fail() {
  echo "cljs-check: FAILED: $*"
  exit 1
}

[ -d "$root_arg" ] || fail "repository root '$root_arg' is not a directory"
[ -f "$known" ] && [ -r "$known" ] || fail "known dependency warning list '$known' is missing"
root_p=$(cd "$root_arg" && pwd -P)
root_l=$(cd "$root_arg" && pwd -L)

# --- the known list -----------------------------------------------------------
suffixes=() prefixes=() deps=() cards=() hits=()
n=0 lineno=0
while IFS= read -r line || [ -n "$line" ]; do
  lineno=$((lineno + 1))
  case "$line" in ''|'#'*) continue ;; esac
  IFS='|' read -r s p d c extra <<<"$line"
  if [ -n "${extra:-}" ] || [ -z "${s:-}" ] || [ -z "${p:-}" ] || [ -z "${d:-}" ] || [ -z "${c:-}" ]; then
    fail "$known line $lineno is not '<path suffix>|<message prefix>|<dependency>|<card id>': $line"
  fi
  suffixes[n]=$s prefixes[n]=$p deps[n]=$d cards[n]=$c hits[n]=0
  n=$((n + 1))
done <"$known"

# --- the compiler output ------------------------------------------------------
own=0 unlocated=0 unknown=0 accepted=0
declare -A distinct_count=() distinct_entry=()
distinct_order=()
problems=()
re='^WARNING: (.*) at line [0-9]+(, column [0-9]+)? (.+)$'
while IFS= read -r line || [ -n "$line" ]; do
  case "$line" in WARNING*) ;; *) continue ;; esac
  if [[ ! "$line" =~ $re ]]; then
    unlocated=$((unlocated + 1))
    problems+=("no location, counted as this repository's: $line")
    continue
  fi
  msg=${BASH_REMATCH[1]}
  path=${BASH_REMATCH[3]}
  path=${path#file:}
  # The known list is consulted FIRST, before the location is judged. A
  # dependency the compiler copied into target/ (or into its AOT cache) has a
  # plain relative path, so the location test below would otherwise call it
  # this repository's and never look the entry up.
  match=-1
  for ((i = 0; i < n; i++)); do
    # The suffix is UNQUOTED in the test so a `*` written in an entry acts as a
    # glob; without it a directory entry (`src/x/*`) never matches, because a
    # quoted expansion is literal.
    if [[ "$path" == *${suffixes[i]} && "$msg" == "${prefixes[i]}"* ]]; then
      match=$i
      break
    fi
  done
  if [ "$match" -lt 0 ]; then
    case "$path" in
      "$root_p"/*|"$root_l"/*|[!/]*)
        case "$path" in
          jar:*) ;;        # a dependency inside a jar
          *)
            own=$((own + 1))
            problems+=("in this repository: $line")
            continue ;;
        esac ;;
    esac
  fi
  if [ "$match" -lt 0 ]; then
    unknown=$((unknown + 1))
    problems+=("unknown dependency warning: $line")
    continue
  fi
  hits[match]=$((hits[match] + 1))
  accepted=$((accepted + 1))
  key="$match|$msg"
  if [ -z "${distinct_count[$key]+x}" ]; then
    distinct_count[$key]=0
    distinct_entry[$key]=$match
    distinct_order+=("$key")
  fi
  distinct_count[$key]=$((distinct_count[$key] + 1))
done

stale=0
for ((i = 0; i < n; i++)); do
  if [ "${hits[i]}" -eq 0 ]; then
    stale=$((stale + 1))
    problems+=("stale entry, matches no warning of this run (delete it once ${deps[i]} is fixed and bumped): ${suffixes[i]}|${prefixes[i]}|${deps[i]}|${cards[i]}")
  fi
done

for key in "${distinct_order[@]}"; do
  i=${distinct_entry[$key]}
  echo "cljs-check: known ${deps[i]} warning x${distinct_count[$key]} (card ${cards[i]}): ${key#*|} in ${suffixes[i]}"
done
for p in "${problems[@]}"; do
  echo "cljs-check: $p"
done

if [ $((own + unlocated + unknown + stale)) -gt 0 ]; then
  fail "$((own + unlocated)) warning(s) in this repository ($unlocated without a location); $unknown unknown dependency warning(s); $stale stale known entr(y/ies)"
fi
echo "cljs-check: 0 warning(s) in this repository; $accepted known dependency warning(s) (${#distinct_order[@]} distinct)"
