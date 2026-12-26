#!/bin/sh
set -eu
fail() { printf '%s\n' "$*" >&2; exit 1; }
stable_pattern='^neo-v(0|[1-9][0-9]*)\.(0|[1-9][0-9]*)\.(0|[1-9][0-9]*)$'
mode=${1-}
tag_head=HEAD
if [ "$mode:$#" = eligible:2 ]; then tag_head=$2; fi
tags=$(git tag --merged="$tag_head" --sort=-version:refname --list 'neo-v*')
published=$(printf '%s\n' "$tags" | awk -v pattern="$stable_pattern" '$0 ~ pattern {print; exit}')
case "$mode:$#" in
  check:2|eligible:2) base=$2 ;;
  render:1|render:2) base=${2:-$published}; published=$base; printf '%s\n' "$base" | grep -Eq "$stable_pattern" || fail "A stable release base tag is required" ;;
  *) fail "Usage: $0 (check | eligible) BASE | render [neo-vVERSION]" ;;
esac
base_commit=$(git merge-base "$(git rev-parse --verify --end-of-options "$base^{commit}")" HEAD)
changes=$(git diff --name-status --no-renames "$base_commit" HEAD -- .changes/)
fragments=$({
  if [ -n "$published" ] && [ -n "$changes" ]; then git log --format= --name-only --no-renames "$published" -- .changes/ || exit 1; fi
  printf '\t\n%s\n' "$changes"
} | awk 'BEGIN{FS="\t"} $0=="\t" {scanning_diff=1; next} !scanning_diff {published[$0]=1; next}
  $2 in published && NF {print "Published .changes/ fragment paths are immutable" | "cat >&2"; exit 1}
  $1 ~ /^[AMT]$/ && NF==2 {if($2 !~ /^\.changes\/[a-z0-9][a-z0-9-]*\.md$/) exit 2; print $2}
  END {if(!scanning_diff) exit 1}')
if [ "$mode" = check ]; then
  commits=$(git log --no-merges --format='%x1e%B' "$base_commit..HEAD")
  needs=$(printf '\036%s\n%s\n%s\n' "${RELEASE_PR_TITLE-}" "${RELEASE_PR_BODY-}" "$commits" | awk 'BEGIN{RS=sprintf("%c",30); FS="\n"}
    $1 ~ /^[[:alnum:]_]+(\([^)]+\))?!:/ || $0 ~ /(^|\n)BREAKING[ -]CHANGE:/ {breaking=1}
    $1 ~ /^(feat|fix|perf)(\([^)]+\))?:/ {compatible=1; if($1 !~ /^fix\(deps(-dev)?\):/) feature=1}
    END {print breaking ? "breaking" : feature ? "compatible" : compatible ? "deps" : "none"}')
fi
if [ "$mode" = check ] && [ -z "$fragments" ]; then
  product=$(git diff --name-only "$base_commit" HEAD -- core integrations telemetry testbed neo neoctl nix installer flake.nix flake.lock cabal.project ':(exclude,glob)**/*.md' ':(exclude,glob)**/*.mdx')
  delta=$(git diff --name-status --no-renames "$base_commit" HEAD)
  if { [ "$needs" = none ] || [ "$needs" = deps ]; } &&
     printf '%s\n' "$delta" | awk 'BEGIN{FS="\t"} NF {seen=1; if($1!="M" || $2 !~ /^neo\/assets\/ide\/package(-lock)?\.json$/) bad=1} END{exit (!seen || bad)}'; then
    for manifest in $product; do
      snapshots=$(git show "$base_commit:$manifest" && printf '\n' && git show "HEAD:$manifest")
      printf '%s\n' "$snapshots" | jq -es '
        def runtime: del(.devDependencies) | if has("packages") then .packages |= with_entries(select(.value.dev != true) | if .key == "" then .value |= del(.devDependencies) else . end) else . end;
        length == 2 and all(.[]; type == "object") and (map(runtime) | .[0] == .[1])' >/dev/null || fail "Runtime dependency changes require a .changes/ fragment"
    done
    exit 0
  fi
  [ "$needs" = none ] && [ -z "$product" ] || fail "Product or release changes require a .changes/ fragment"
fi
[ -n "$fragments" ] || exit 0
printf '%s\n' "$fragments" | while IFS= read -r file; do [ -s "$file" ] && [ ! -L "$file" ] && [ ! -L .changes ] || fail "Expected a non-empty regular fragment at $file"; done
printf '%s\n' "$fragments" | awk -v mode="$mode" -v base="${base#neo-v}" -v output="${GITHUB_OUTPUT-}" -v needs="${needs-none}" '
function invalid(reason) { print file ": " reason | "cat >&2"; bad=1; exit 1 }
function meaningful(text) { gsub(/^[[:space:]]+|[[:space:]]+$/, "", text); return length(text) >= 20 && tolower(text) !~ /(^|[^a-z])(todo|tbd|placeholder)([^a-z]|$)/ }
function collect() {
  if (!file) return
  if (meta != 2 || !meaningful(summary) || fence) invalid("Expected frontmatter and a substantive Summary")
  component=fields["component:"]; category=fields["category:"]; impact=fields["impact:"]
  if (fields["group:"] != "platform" || component !~ /^(Framework|Integrations|CLI|IDE)$/ || !(category in categories) || impact !~ /^(none|compatible|breaking)$/) invalid("Invalid release metadata")
  if ((impact == "breaking") != (category == "Breaking changes")) invalid("Breaking changes require breaking impact and category")
  if (impact == "breaking" && (!meaningful(migration) || !meaningful(verify) || !prompt_closed || !meaningful(prompt_body))) invalid("Breaking changes require Migration with Verify steps and a fenced Agent prompt")
  if (impact == "none") return; has_notes=1
  notes[category]=notes[category] "\n- **" component "**: " summary
  if (impact == "breaking") migrations=migrations "\n#### " component "\n" migration "\n<details>\n<summary>Copy this prompt to your coding agent</summary>\n\n" prompt "\n</details>\n"
}
BEGIN { while ((status=("cat" | getline pathname))>0) ARGV[ARGC++]=pathname; if(status<0 || close("cat")!=0) invalid("Cannot read fragment paths"); count=split("Breaking changes|Added|Improved|Fixed|Deprecated|Removed", order, "|"); for(i=1;i<=count;i++) categories[order[i]]=i; tick=sprintf("%c",96) }
FNR == 1 { collect(); file=FILENAME; meta=fence=prompt_closed=verifying=0; section=summary=migration=verify=prompt=prompt_body=""; for(key in seen) delete seen[key]; for(key in fields) delete fields[key]; if ($0 != "---") invalid("Expected frontmatter"); next }
meta < 2 { if ($0 == "---") {meta=2; next}
  if ($0 !~ /^(group|component|impact|category): .+$/ || $1 in fields) invalid("Invalid or duplicate metadata")
  fields[$1]=substr($0,length($1)+2); next }
!fence && /^## (Summary|Migration|Agent prompt)$/ { section=substr($0,4); if(seen[section]++) invalid("Duplicate section"); next }
substr($0,1,3)==(tick tick tick) || /^~~~/ { mark=substr($0,1,1); if(!fence) fence=mark; else if(fence==mark) {fence=0; if(section=="Agent prompt" && mark==tick) prompt_closed=1} }
section=="Summary" && NF { summary=summary (summary ? " " : "") $0 }
section=="Migration" { if(!fence && /^### /) verifying=($0=="### Verify"); else if(verifying && NF) verify=verify " " $0; migration=migration "\n" $0 }
section=="Agent prompt" {prompt=prompt $0 "\n"; if(fence==tick && substr($0,1,3)!=(tick tick tick)) prompt_body=prompt_body $0 "\n"}
END { if(bad) exit 1; collect()
  if(needs=="breaking" && !migrations) invalid("Breaking changes require a breaking fragment with migration instructions")
  if((needs=="compatible" || needs=="deps") && !has_notes) invalid("Feature, fix, or performance changes require a compatible or breaking fragment")
  if(mode=="eligible" && has_notes) print "true"
  if(mode!="render" || !has_notes) exit
  split(base,v,"."); major=v[1]; minor=v[2]; patch=v[3]
  version=!migrations ? major "." minor "." (patch+1) : major==0 ? "0." (minor+1) ".0" : (major+1) ".0.0"; print "## " version
  for(i=1;i<=count;i++) if(order[i] in notes) print "\n### " order[i] "\n" notes[order[i]]
  if(migrations) print "\n### Migration from " base "\n" migrations
  if(output) print "version=" version >> output
}'
