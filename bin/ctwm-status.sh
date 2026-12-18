#!/bin/sh
# Status widget payload for ctwm: network throughput, wifi, battery.
#
# Runs inside the borderless systemmon xterm started by ctwm-session and
# refreshes every two seconds. Uses NetBSD base tools only; each reading is
# best effort and degrades to n/a when its probe is unavailable.

PATH="$PATH:/sbin:/usr/sbin"
INTERVAL=2

# All interface names, space separated on stdout.
interfaces() {
    ifconfig -l 2>/dev/null ||
        netstat -in 2>/dev/null | awk 'NR > 1 { print $1 }' | sort -u
}

# First non-loopback interface that is up.
pick_net_iface() {
    for iface in $(interfaces); do
        case "$iface" in
            lo0|lo) continue ;;
        esac
        if ifconfig "$iface" 2>/dev/null | grep -q 'flags=.*<.*UP'; then
            printf '%s\n' "$iface"
            return 0
        fi
    done
    return 1
}

# First interface that reports an 802.11 ssid.
pick_wifi_iface() {
    for iface in $(interfaces); do
        case "$iface" in
            lo0|lo) continue ;;
        esac
        if ifconfig "$iface" 2>/dev/null | grep -q '^[[:space:]]*ssid'; then
            printf '%s\n' "$iface"
            return 0
        fi
    done
    return 1
}

# Print "in_bytes out_bytes" counters for an interface.
net_counters() {
    netstat -ibn 2>/dev/null | awk -v i="$1" '$1 == i { print $5, $6; exit }'
}

# Render a bytes-per-interval delta as a rate with a unit suffix.
format_rate() {
    awk -v bytes="$1" -v secs="$INTERVAL" 'BEGIN {
        rate = bytes / secs;
        if (rate < 0) rate = 0;
        split("B K M G", unit, " ");
        idx = 1;
        while (rate >= 1024 && idx < 4) { rate /= 1024; idx++; }
        if (idx == 1) printf "%.0f%s/s", rate, unit[idx];
        else printf "%.1f%s/s", rate, unit[idx];
    }'
}

# Updates net_status and keeps the previous counters in this shell.
update_net() {
    iface=$(pick_net_iface) || iface=""
    if [ -z "$iface" ]; then
        net_status='NET n/a'
        return 0
    fi

    counters=$(net_counters "$iface")
    set -- $counters
    in=$1
    out=$2
    case "$in" in ''|*[!0-9]*) in="" ;; esac
    case "$out" in ''|*[!0-9]*) out="" ;; esac

    if [ -z "$in" ] || [ -z "$out" ]; then
        net_status='NET n/a'
        return 0
    fi

    if [ -n "$prev_in" ] && [ -n "$prev_out" ]; then
        din=$((in - prev_in))
        dout=$((out - prev_out))
        [ "$din" -lt 0 ] && din=0
        [ "$dout" -lt 0 ] && dout=0
    else
        din=0
        dout=0
    fi
    prev_in=$in
    prev_out=$out

    net_status="NET dn $(format_rate "$din") up $(format_rate "$dout")"
}

wifi_line() {
    wifi_if=$(pick_wifi_iface) || wifi_if=""
    if [ -z "$wifi_if" ]; then
        printf 'WIFI n/a\n'
        return 0
    fi

    ssid=$(ifconfig "$wifi_if" 2>/dev/null |
        sed -n 's/^[[:space:]]*ssid[[:space:]]*//p' |
        head -n 1 |
        sed 's/^[[:space:]]*//; s/[[:space:]]*$//')
    if [ -z "$ssid" ] || [ "$ssid" = '""' ]; then
        printf 'WIFI n/a\n'
        return 0
    fi
    ssid=$(awk -v s="$ssid" 'BEGIN { print substr(s, 1, 16) }')

    # Signal strength needs root for list scan; show SSID alone otherwise.
    sig=""
    scan=$(ifconfig "$wifi_if" list scan 2>/dev/null) || scan=""
    if [ -n "$scan" ]; then
        rssi=$(printf '%s\n' "$scan" |
            awk -v s="$ssid" 'NR > 1 && $1 == s { split($5, sn, ":"); print sn[1]; exit }')
        case "$rssi" in
            ''|*[!0-9-]*) rssi="" ;;
        esac
        if [ -n "$rssi" ]; then
            sig=$(awk -v r="$rssi" 'BEGIN {
                p = (r + 100) * 100 / 60;
                if (p > 100) p = 100;
                if (p < 0) p = 0;
                printf "%d%%", p;
            }')
        fi
    fi

    if [ -n "$sig" ]; then
        printf 'WIFI %s %s\n' "$ssid" "$sig"
    else
        printf 'WIFI %s\n' "$ssid"
    fi
}

battery_line() {
    if ! command -v envstat >/dev/null 2>&1; then
        printf 'BAT n/a\n'
        return 0
    fi

    bat=$(envstat -d acpibat0 2>/dev/null) || bat=""
    if [ -z "$bat" ]; then
        printf 'BAT n/a\n'
        return 0
    fi

    percent=$(printf '%s\n' "$bat" |
        grep -E '^[[:space:]]*charge:' |
        sed -n 's/.*(\([0-9][0-9.]*\)%).*/\1/p' |
        head -n 1)
    charging=$(printf '%s\n' "$bat" |
        awk '/^[[:space:]]*charging:/ { print $2; exit }')
    ac=$(envstat -d acpiacad0 2>/dev/null |
        awk '/^[[:space:]]*connected:/ { print $2; exit }')

    state=""
    case "$charging" in
        ON)  state="charging" ;;
        OFF)
            case "$ac" in
                ON) state="ac" ;;
                *)  state="battery" ;;
            esac
            ;;
    esac

    if [ -z "$percent" ] && [ -z "$state" ]; then
        printf 'BAT n/a\n'
        return 0
    fi

    if [ -n "$percent" ]; then
        percent=$(printf '%.0f%%' "$percent")
    fi
    if [ -n "$percent" ] && [ -n "$state" ]; then
        printf 'BAT %s %s\n' "$percent" "$state"
    elif [ -n "$percent" ]; then
        printf 'BAT %s\n' "$percent"
    else
        printf 'BAT %s\n' "$state"
    fi
}

prev_in=""
prev_out=""
net_status='NET n/a'

while :; do
    update_net
    wifi=$(wifi_line)
    bat=$(battery_line)

    printf '\033[H\033[J'
    printf '%s\n%s\n%s\n' "$net_status" "$wifi" "$bat"
    sleep "$INTERVAL"
done
