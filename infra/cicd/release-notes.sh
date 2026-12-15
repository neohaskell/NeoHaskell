#!/bin/sh
set -eu
fail() { printf '%s\n' "$*" >&2; exit 1; }
stable_pattern='^neo-v(0|[1-9][0-9]*)\.(0|[1-9][0-9]*)\.(0|[1-9][0-9]*)$'
latest_tag() {
  tags=$(git tag --merged HEAD --sort=-version:refname --list 'neo-v*') || return
  printf '%s\n' "$tags" | awk -v pattern="$stable_pattern" '$0 ~ pattern {print; exit}'
}
mode=${1-}
case "$mode" in
  check) [ "$#" -eq 2 ] || fail "Usage: $0 check BASE"; base=$2; published=$(latest_tag) ;;
  render)
    [ "$#" -le 2 ] || fail "Usage: $0 render [neo-vVERSION]"
    base=${2-}; if [ -z "$base" ]; then base=$(latest_tag); fi
    printf '%s\n' "$base" | grep -Eq "$stable_pattern" || fail "A stable release base tag is required"
    published=$base ;;
  *) fail "Usage: $0 check BASE | render [neo-vVERSION]" ;;
esac
base_commit=$(git rev-parse --verify --end-of-options "$base^{commit}")
changes=$(git diff --name-status --no-renames "$base_commit...HEAD" -- .changes/)
if [ -n "$published" ] && [ -n "$changes" ]; then
  used=$(git log --format= --name-only --no-renames "$published" -- .changes/)
  printf '%s\n' "$changes" | USED="$used" awk 'BEGIN{FS="\t"; n=split(ENVIRON["USED"],paths,"\n"); for(i=1;i<=n;i++) published[paths[i]]=1} $2 in published {bad=1} END{exit bad}' || fail "Published .changes/ fragment paths are immutable"
fi
fragments=$(printf '%s\n' "$changes" | awk 'BEGIN{FS="\t"} $1 ~ /^[AMT]$/ && NF==2 {print $2}')
if [ -z "$fragments" ]; then
  if [ "$mode" = check ]; then
    product=$(git diff --name-only "$base_commit...HEAD" -- core integrations telemetry testbed neo neoctl nix installer flake.nix flake.lock cabal.project ':(exclude,glob)**/*.md')
    [ -z "$product" ] || fail "Product changes require a .changes/ fragment"
  fi
  exit 0
fi
printf '%s\n' "$fragments" | awk '$0 !~ /^\.changes\/[a-z0-9][a-z0-9-]*\.md$/ {bad=1} END{exit bad}' || fail "Invalid .changes/ fragment path"
set -f
# shellcheck disable=SC2086
set -- $fragments
for file do
  [ -s "$file" ] && [ ! -L "$file" ] && [ ! -L .changes ] || fail "Expected a non-empty regular fragment at $file"
done
awk -v mode="$mode" -v base="${base#neo-v}" -v output="${GITHUB_OUTPUT-}" '
function invalid(reason) { print file ": " reason | "cat >&2"; bad=1; exit 1 }
function meaningful(text) { return length(text) >= 20 && tolower(text) !~ /(^|[^a-z])(todo|tbd|placeholder)([^a-z]|$)/ }
function collect() {
  if (!file) return
  if (meta != 2 || !meaningful(summary) || fence) invalid("Expected frontmatter and a substantive Summary")
  if (group != "platform" || component !~ /^(Framework|Integrations|CLI|IDE)$/ || !(category in categories) || impact !~ /^(none|compatible|breaking)$/) invalid("Invalid release metadata")
  if ((impact == "breaking") != (category == "Breaking changes")) invalid("Breaking changes require breaking impact and category")
  if (impact == "breaking" && (!meaningful(migration) || !meaningful(verify) || !prompt_closed || !meaningful(prompt))) invalid("Breaking changes require Migration with Verify steps and a fenced Agent prompt")
  if (impact == "none") return
  has_notes=1
  notes[category]=notes[category] "\n- **" component "**: " summary
  if (impact == "breaking") migrations=migrations "\n#### " component "\n" migration "\n<details>\n<summary>Copy this prompt to your coding agent</summary>\n\n" prompt "\n</details>\n"
}
BEGIN { count=split("Breaking changes|Added|Improved|Fixed|Deprecated|Removed", order, "|"); for(i=1;i<=count;i++) categories[order[i]]=i; tick=sprintf("%c",96) }
FNR == 1 { collect(); file=FILENAME; meta=fence=prompt_closed=verifying=0; group=component=impact=category=section=summary=migration=verify=prompt=""; for(key in seen) delete seen[key]; if ($0 != "---") invalid("Expected frontmatter"); next }
meta < 2 && $0 == "---" { meta=2; next }
meta < 2 {
  key=$1; value=substr($0,length(key)+2)
  if (seen[key]++ || $0 != key " " value) invalid("Invalid or duplicate metadata")
  if(key=="group:") group=value; else if(key=="component:") component=value; else if(key=="impact:") impact=value; else if(key=="category:") category=value; else invalid("Unknown metadata field")
  next
}
!fence && /^## (Summary|Migration|Agent prompt)$/ { section=substr($0,4); if(seen[section]++) invalid("Duplicate section"); next }
substr($0,1,3)==(tick tick tick) || /^~~~/ { mark=substr($0,1,1); if(!fence) fence=mark; else if(fence==mark) {fence=0; if(section=="Agent prompt" && mark==tick) prompt_closed=1} }
section=="Summary" && NF { summary=summary (summary ? " " : "") $0 }
section=="Migration" { if(!fence && /^### /) verifying=($0=="### Verify"); else if(verifying && NF) verify=verify " " $0; migration=migration "\n" $0 }
section=="Agent prompt" {prompt=prompt $0 "\n"}
END {
  if(bad) exit 1
  collect()
  if(mode!="render" || !has_notes) exit
  split(base,v,"."); major=v[1]; minor=v[2]; patch=v[3]
  if(migrations) {if(major==0) minor++; else {major++; minor=0}; patch=0} else patch++
  version=major "." minor "." patch
  print "## " version
  for(i=1;i<=count;i++) if(order[i] in notes) print "\n### " order[i] "\n" notes[order[i]]
  if(migrations) print "\n### Migration from " base "\n" migrations
  if(output) print "version=" version >> output
}' "$@"
