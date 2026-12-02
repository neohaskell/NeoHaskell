set -eu
PATH=/usr/bin:/bin:/run/current-system/sw/bin
export PATH
umask 077

nix=$1
action=$2
destination=$3
path=$4
expected_hash=$5
expected_size=$6
shift 6

printf 'started\n'
scratch=$(mktemp -d /tmp/neo-nar.XXXXXXXXXX)
trap 'rm -rf -- "$scratch"' EXIT
trap 'exit 130' INT
trap 'exit 143' TERM
export XDG_CACHE_HOME="$scratch/xdg"
export NIX_USER_CONF_FILES=/dev/null

nix_run() {
    "$nix" --extra-experimental-features 'nix-command flakes' --quiet "$@"
}

hash=$(nix_run hash convert --hash-algo sha256 --to nix32 "$expected_hash")
name=${path#/nix/store/}

stage_artifact() {
    source=$1
    key=$2
    signature=$3
    cache=$(mktemp -d "$scratch/cache.XXXXXXXXXX") || return 1
    narinfo="$cache/${name%%-*}.narinfo"
    stage="file://$cache"
    mkdir -m 700 "$cache/nar" || return 1

    (
        ulimit -f 2048
        nix_run --store "$source" path-info --json --json-format 1 --sigs "$path" > "$scratch/source.json"
    ) || return 1

    references=$(
        NEO_RECOVERY_INFO="$scratch/source.json" NEO_RECOVERY_PATH="$path" \
        NEO_RECOVERY_HASH="$expected_hash" NEO_RECOVERY_SIZE="$expected_size" \
        NEO_RECOVERY_SIGNATURE="$signature" \
        nix_run eval --impure --raw --expr '
            with builtins;
            let info = (fromJSON (readFile (getEnv "NEO_RECOVERY_INFO"))).${getEnv "NEO_RECOVERY_PATH"};
            in
                assert info.narHash == getEnv "NEO_RECOVERY_HASH";
                assert toString info.narSize == getEnv "NEO_RECOVERY_SIZE";
                assert elem (getEnv "NEO_RECOVERY_SIGNATURE") info.signatures;
                assert length info.references <= 512;
                concatStringsSep " " (map baseNameOf info.references)
        '
    ) || return 1

    artifact="$cache/nar/artifact.nar"
    (
        ulimit -f "$((expected_size / 512 + 2048))"
        nix_run --store "$source" store dump-path "$path" > "$artifact"
    ) || return 1
    actual_size=$(wc -c < "$artifact") || return 1
    [ "$actual_size" -eq "$expected_size" ] || return 1

    printf 'StoreDir: /nix/store\nWantMassQuery: 0\nPriority: 1\n' > "$cache/nix-cache-info" || return 1
    printf '%s\n' "StorePath: $path" 'URL: nar/artifact.nar' 'Compression: none' \
        "FileHash: sha256:$hash" "FileSize: $expected_size" "NarHash: sha256:$hash" \
        "NarSize: $expected_size" "References: $references" "Sig: $signature" > "$narinfo" || return 1

    nix_run --store "$stage" --option trusted-public-keys "$key" \
        store verify --sigs-needed 1 "$path" >&2
}

apply_artifact() {
    if [ "$action" = repair ]; then
        nix_run --store "$destination" --option substitute true --option substituters "$stage" \
            --option trusted-public-keys "$key" --option require-sigs true \
            --option builders '' --max-jobs 0 store repair "$path" >&2
    else
        nix_run --option trusted-public-keys "$key" --option require-sigs true \
            copy --no-recursive --from "$stage" --to "$destination" "$path" >&2
    fi
}

verified=
while [ "$#" -gt 0 ]; do
    if stage_artifact "$1" "$2" "$3"; then
        if [ -z "$verified" ]; then
            printf 'verified\n'
            verified=yes
        fi
        if apply_artifact; then
            printf 'recovered\n'
            exit 0
        fi
    fi
    rm -rf -- "${cache:-}"
    shift 3
done
exit 1
