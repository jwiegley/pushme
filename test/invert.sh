#!/usr/bin/env bash
# Run against the built executable; -n prints commands without contacting hosts.
set -e
pushme=$1
fixture=$(mktemp -d)
trap 'rm -f "$fixture/config.yaml" "$fixture/run.log" "$fixture/filesets/"{hera,clio}.yaml; rmdir "$fixture/tank/"{hera,clio} "$fixture/"{tank,hera,clio,filesets} "$fixture"' EXIT
mkdir -p "$fixture/filesets" "$fixture/tank" "$fixture/hera" "$fixture/clio"
printf 'GlobalOptions:\n  Options: ["--include-from=~/.config/ignore.lst", "--exclude-from", "~/.config/exclude.lst", "--rsync-path=~/bin/rsync"]\n' > "$fixture/config.yaml"

# Same label and stores, different ReceiveFrom and destination paths. Both
# routes must survive loading, regardless of directory enumeration order.
for source in hera clio; do
    mkdir "$fixture/tank/$source"
    printf 'Name: src\nStores:\n  hera: {Path: "%s/hera"}\n  clio: {Path: "%s/clio"}\n  tank: {Path: "%s/tank/%s", ReceiveFrom: [%s]}\n' \
        "$fixture" "$fixture" "$fixture" "$source" "$source" > "$fixture/filesets/$source.yaml"
done

for source in hera clio; do
    for mode in push pull; do
        flags=()
        src="$fixture/$source/"
        dst="$fixture/tank/$source/"
        if [[ $mode == pull ]]; then
            flags+=(--invert)
            src="$source:$src"
        else
            dst="tank:$dst"
        fi
        "$pushme" --config "$fixture" -nv "${flags[@]}" "$source" tank > "$fixture/run.log" 2>&1
        commands=$(grep -F '[DEBUG] rsync ' "$fixture/run.log")
        [[ $(printf '%s\n' "$commands" | wc -l) -eq 1 ]]
        grep -F "\"$src\" \"$dst\"" <<< "$commands" > /dev/null
        grep -F "\"--include-from=$HOME/.config/ignore.lst\"" <<< "$commands" > /dev/null
        grep -F "\"--exclude-from\" \"$HOME/.config/exclude.lst\"" <<< "$commands" > /dev/null
        grep -F '"--rsync-path=~/bin/rsync"' <<< "$commands" > /dev/null
    done
done
