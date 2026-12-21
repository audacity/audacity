FROM ubuntu:24.04

# The AppImage uses the host display, graphics drivers, fonts and audio libraries.
RUN apt-get -o APT::Update::Error-Mode=any update \
    && DEBIAN_FRONTEND=noninteractive apt-get install -y --no-install-recommends \
        ca-certificates git \
        xvfb xauth dbus-x11 \
        fonts-dejavu-core libfontconfig1 libfreetype6 libexpat1 \
        libegl1 libegl-mesa0 libgl1 libgl1-mesa-dri libglx-mesa0 libopengl0 \
        libx11-6 libx11-xcb1 libxcb1 libwayland-egl1 \
        libglib2.0-0t64 libgtk-3-0t64 libasound2t64 \
        pipewire pipewire-alsa wireplumber \
    && rm -rf /var/lib/apt/lists/*

ENV XDG_RUNTIME_DIR=/tmp/pipewire
RUN install -d -m 700 "$XDG_RUNTIME_DIR"
COPY --chmod=755 start-pipewire.sh /usr/local/bin/start-pipewire
