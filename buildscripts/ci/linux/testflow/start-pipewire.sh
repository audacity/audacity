#!/usr/bin/env bash
set -eu

wait_for() {
    local i
    for ((i = 0; i < 50; ++i)); do
        if "$@" >/dev/null 2>&1; then
            return 0
        fi
        sleep 0.1
    done
    echo "Timed out waiting for $*" >&2
    cat "$XDG_RUNTIME_DIR"/*.log >&2
    exit 1
}

pipewire >"$XDG_RUNTIME_DIR/pipewire.log" 2>&1 &
wait_for pw-cli info 0

# Omit the Bluetooth profile because the container has no systemd-logind service.
dbus-run-session -- wireplumber -c main.conf >"$XDG_RUNTIME_DIR/main.log" 2>&1 &
wireplumber -c policy.conf >"$XDG_RUNTIME_DIR/policy.log" 2>&1 &

# Keep the audio period short on virtual machines, which default to 1024 frames.
pw-metadata -n settings 0 clock.force-quantum 256
pw-cli create-node adapter '{
    factory.name = support.null-audio-sink
    node.name = test_output
    media.class = Audio/Sink
    audio.position = [ FL FR ]
    object.linger = true
}'
pw-cli create-node adapter '{
    factory.name = support.null-audio-sink
    node.name = test_input
    media.class = Audio/Source/Virtual
    audio.position = [ FL FR ]
    object.linger = true
}'

wait_for wpctl inspect @DEFAULT_AUDIO_SINK@
wait_for wpctl inspect @DEFAULT_AUDIO_SOURCE@
