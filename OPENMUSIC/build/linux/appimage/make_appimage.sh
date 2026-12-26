#!/bin/bash
#==============================================================================
# Make an OpenMusic AppImage (x86_64) from a delivered LispWorks image.
#
#   lispworks -build OPENMUSIC/build/deliver.lisp       # makes OPENMUSIC/OM_x.y
#   make_appimage.sh [OPENMUSIC folder] [output folder]
#
# Needs: apt-get, dpkg-deb, curl and the debian-archive-keyring package.
# Libraries come from Debian 11, so that the result also runs on older systems.
# GTK 3 is not bundled: it is taken from the host.
# WORK_DIR (default: a new temporary folder) keeps the downloads.
#==============================================================================
set -euo pipefail

SRC=$(readlink -f "$(dirname "$0")")
OM_DIR=$(readlink -f "${1:-$SRC/../../..}")
OUT=$(readlink -f "${2:-.}")
WORK=${WORK_DIR:-$(mktemp -d)}
VERSION=$(sed -n 's/^(defparameter \*version\* \([0-9]*\)\.\([0-9][0-9]\).*/\1 \2/p' \
            "$OM_DIR/build/build-om.lisp" | awk '{ print $1 "." $2 + 0 }')
IMAGE=$OM_DIR/OM_$VERSION
[ -x "$IMAGE" ] || { echo "No delivered image $IMAGE: run deliver.lisp first." >&2; exit 1; }

PACKAGES="libportmidi0 libsndfile1 libflac8 libogg0 libvorbis0a libvorbisenc2 libopus0
 libsamplerate0 libfluidsynth2 libinstpatch-1.0-2 libreadline8 libsdl2-2.0-0 libxss1
 libxxf86vm1 libxinerama1 libjack-jackd2-0 libpulse0 libasyncns0 libwrap0 libnsl2 libtirpc3
 libgbm1 libdrm2 libwayland-server0 libexpat1 libasound2 libglu1-mesa libcurl4 libnghttp2-14 libidn2-0 libunistring2 librtmp1
 libssh2-1 libpsl5 libssl1.1 libgssapi-krb5-2 libkrb5-3 libk5crypto3 libkrb5support0
 libcom-err2 libkeyutils1 libldap-2.4-2 libsasl2-2 libbrotli1 libgnutls30 libnettle8
 libhogweed6 libgmp10 libp11-kit0 libtasn1-6 libffi7 libgcrypt20 libgpg-error0"

#--- libraries ----------------------------------------------------------------
APT=$WORK/apt
mkdir -p "$APT"/{state/lists/partial,cache/archives/partial,etc} "$WORK/debs"
: > "$APT/status"
MIRROR=https://deb.debian.org/debian
curl -sfI $MIRROR/dists/bullseye/Release > /dev/null || MIRROR=https://archive.debian.org/debian
echo "deb [signed-by=/usr/share/keyrings/debian-archive-keyring.gpg check-valid-until=no] $MIRROR bullseye main" \
  > "$APT/etc/sources.list"
cat > "$APT/apt.conf" <<EOF
Dir::State "$APT/state"; Dir::State::status "$APT/status";
Dir::Cache "$APT/cache"; Dir::Etc "$APT/etc";
APT::Architecture "amd64"; APT::Architectures { "amd64"; };
EOF
export APT_CONFIG=$APT/apt.conf
apt-get -qq update
(cd "$WORK/debs" && apt-get -qq download $PACKAGES)

APPDIR=$WORK/AppDir
rm -rf "$APPDIR" "$WORK/x"
mkdir -p "$APPDIR/usr/lib/bundled" "$APPDIR/usr/share/openmusic" "$APPDIR/usr/share/doc" "$WORK/x"
for p in $PACKAGES; do dpkg-deb -x "$WORK/debs/$p"_*.deb "$WORK/x"; done
# one real file per soname
find "$WORK/x" -path '*-linux-gnu/*' -name 'lib*.so*' -type f \
     -not -path '*/alsa-lib/*' -not -path '*/engines-1.1/*' -not -path '*/sasl2/*' |
while read -r f; do
  so=$(objdump -p "$f" | awk '/SONAME/ { print $2 }')
  cp "$f" "$APPDIR/usr/lib/bundled/${so:-${f##*/}}"
done
cp -r "$WORK/x/usr/share/doc/." "$APPDIR/usr/share/doc/"    # licences

#--- OpenMusic ----------------------------------------------------------------
OM=$APPDIR/usr/share/openmusic
cp "$IMAGE" "$OM/openmusic-image"
cp -r "$OM_DIR/code" "$OM_DIR/init" "$OM_DIR/resources" "$OM/"
cp "$OM_DIR/build/linux/README.LINUX.md" "$OM_DIR/build/linux/NEWS" "$OM/"
[ ! -f "$OM_DIR/../LICENSE" ] || cp "$OM_DIR/../LICENSE" "$OM/"
[ ! -f "$SRC/../../../../LICENSE" ] || cp "$SRC/../../../../LICENSE" "$OM/"
find "$OM/code" \( -name '*fasl' -o -name '*~' \) -delete
find "$OM/resources/lib" -mindepth 1 -maxdepth 1 -not -name linux -exec rm -r {} +
rm -rf "$OM/resources/lib/linux/libfluidsynth.so" "$OM/resources/fonts/"{mac,win}
cp "$SRC/appimage.lisp" "$OM/init/"
# om-root-init maps /opt/... and /usr/... to ../share/openmusic: keep that valid
# when the AppImage is extracted there.
ln -s . "$APPDIR/usr/share/share"

install -m 755 "$SRC/AppRun" "$APPDIR/AppRun"
cp "$SRC/openmusic.desktop" "$APPDIR/"
cp "$OM_DIR/build/linux/omlogo.png" "$APPDIR/omlogo.png"
ln -s omlogo.png "$APPDIR/.DirIcon"
chmod -R u+rwX,go+rX "$APPDIR"

#--- pack ---------------------------------------------------------------------
TOOL=$WORK/appimagetool
[ -x "$TOOL" ] || { curl -sfLo "$TOOL" \
  https://github.com/AppImage/appimagetool/releases/download/continuous/appimagetool-x86_64.AppImage
  chmod +x "$TOOL"; }
ARCH=x86_64 "$TOOL" --no-appstream "$APPDIR" "$OUT/OpenMusic-$VERSION-x86_64.AppImage"
