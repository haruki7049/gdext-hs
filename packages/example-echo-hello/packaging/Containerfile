FROM docker.io/library/haskell:9.12.4-bookworm

RUN apt-get update \
 && apt-get install -y --no-install-recommends libfontconfig1 patchelf unzip

# The cabal-install of the base image is too old for Cabal 3.18
RUN cd /tmp \
 && f=cabal-install-3.18.1.0-x86_64-linux-unknown.tar.xz \
 && curl -fsSLO "https://downloads.haskell.org/~cabal/cabal-install-3.18.1.0/$f" \
 && echo "c6385c155ff61f792dfed0e8c101004db63f8d8b556dd6c9838f81a012bf28a6  $f" | sha256sum -c \
 && tar -xJf "$f" -C /usr/local/bin cabal \
 && rm "$f"

RUN cd /tmp \
 && base=https://github.com/godotengine/godot/releases/download/4.5.1-stable \
 && editor=Godot_v4.5.1-stable_linux.x86_64 \
 && templates=Godot_v4.5.1-stable_export_templates.tpz \
 && curl -fsSLO "$base/$editor.zip" \
 && curl -fsSLO "$base/$templates" \
 && echo "5bccbed65a94b82c7c319fdb15719ee8113a6e503976cc54e16f1c61fe95f3d74e5e40b8449b5bb89ff7f424574c20af01a4f5ef08b389e4dc338b245185b0b9  $editor.zip" | sha512sum -c \
 && echo "8a65c73541184fbcf1a7afedb37c9c15ed0f3babdaafe36ff47ccc515548ac84bc7563ba5b94c253e6085b121ac608b7e03d35dfc0b2c8c690a646a8755b57e5  $templates" | sha512sum -c \
 && unzip -q "$editor.zip" \
 && install -m755 "$editor" /usr/local/bin/godot \
 && dir=/root/.local/share/godot/export_templates/4.5.1.stable \
 && mkdir -p "$dir" \
 && unzip -q -j "$templates" templates/linux_release.x86_64 templates/version.txt -d "$dir" \
 && rm "$editor" "$editor.zip" "$templates"

RUN cabal --version && cabal update

COPY build.sh /usr/local/bin/build-game
ENTRYPOINT ["/usr/local/bin/build-game"]
