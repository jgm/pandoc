#!/bin/bash
set -e

cabal update
cabal clean
# --ghc-option only reaches local packages; split the dependencies too,
# so the linker can drop their unused code.
printf 'package *\n  ghc-options: -split-sections -optc-Os\n' > cabal.project.local
cabal freeze $CABALOPTS
cat cabal.project.freeze
cabal build $CABALOPTS --ghc-options="$GHCOPTS" pandoc-cli
BINPATH=$(cabal list-bin $CABALOPTS --ghc-options="$GHCOPTS" pandoc-cli)
echo "Built executable: $BINPATH"

# Prints a --keep-unique option for every C and RTS function in a binary,
# so that identical code folding leaves them alone: C code may compare
# function addresses. Haskell functions end in _info or _slow; RTS
# names contain stg_.
keep_unique_options() {
  nm "$1" |
    awk '$2 == "T" && ($3 ~ /stg_/ || $3 !~ /_(info|slow)(\$def)?$/) { print "--keep-unique=" $3 }' |
    sort -u
}

# Writes the LTO objects of libgmp.a, compiled to machine code, to the
# given archive. Alpine builds GMP with GCC LTO, which lld can't read.
# The other objects (assembly) still come from libgmp.a.
gmp_lto_objects() {
  local dir
  dir=$(mktemp -d)
  pushd "$dir"
  ar x "$(gcc -print-file-name=libgmp.a)"
  for o in *.o; do
    if readelf -S "$o" | grep -q '\.gnu\.lto_'; then
      gcc -flto -flinker-output=nolto-rel -r -nostdlib -o "nolto-$o" "$o"
    fi
  done
  ar rcs "$1" $(find . -name 'nolto-*.o')
  popd
}

# Relink with lld and identical code folding, which merges functions
# that compile to the same machine code.
if command -v ld.lld > /dev/null; then
  echo "Relinking with lld --icf=all"
  LINKDIR=$(mktemp -d)
  keep_unique_options "$BINPATH" > "$LINKDIR/keep.rsp"
  gmp_lto_objects "$LINKDIR/libgmp.a"
  cat >> cabal.project.local <<EOF
package pandoc-cli
  ghc-options: -optl-fuse-ld=lld -optl-Wl,--icf=all
               -optl-Wl,@$LINKDIR/keep.rsp
               -optl-Wl,--whole-archive,$LINKDIR/libgmp.a,--no-whole-archive
EOF
  cabal build $CABALOPTS --ghc-options="$GHCOPTS" pandoc-cli
fi

WORK="$(pwd)"

MACHINE=$(uname -m)
case "$MACHINE" in
  x86_64)  ARCHITECTURE=amd64;;
  i686)    ARCHITECTURE=i386;;
  i386)    ARCHITECTURE=i386;;
  aarch64) ARCHITECTURE=arm64;;
  armv6l | armv7l) ARCHITECTURE=armhf;;
  riscv64) ARCHITECTURE=riscv64;;
  loongarch64) ARCHITECTURE=loong64;;
  *)       ARCHITECTURE=unknown;;
esac

ARTIFACTS="$WORK/linux-${ARCHITECTURE}"
echo "Creating $ARTIFACTS directory"
mkdir -p $ARTIFACTS

echo "Copying and stripping pandoc binary"
cp "$BINPATH" "$ARTIFACTS/pandoc"
strip "$ARTIFACTS/pandoc"

echo "Checking that the binary is statically linked..."
file "$ARTIFACTS/pandoc" | grep "statically linked"

echo "Checking that the binary has +lua and +server support..."
"$ARTIFACTS/pandoc" --version | grep -q '+server +lua'

echo "Checking that the binary has data files baked in..."
strings "$ARTIFACTS/pandoc" | grep -q '\$title\$'

make_deb() {
  VERSION=$("$ARTIFACTS"/pandoc --version | awk '{print $2; exit;}')
  REVISION=${REVISION:-1}
  DEBVER=$VERSION-$REVISION
  BASE=pandoc-$DEBVER-$ARCHITECTURE
  DIST=$WORK/$BASE
  DEST=$DIST/usr
  COPYRIGHT=$DEST/share/doc/pandoc/copyright

  mkdir -p "$DEST/bin"
  mkdir -p "$DEST/share/man/man1"
  mkdir -p "$DEST/share/doc/pandoc"

  find "$DIST" -type d -exec chmod 755 {} \;
  cp "$ARTIFACTS/pandoc" "$DEST/bin/"
  pushd "$DEST/bin"
  ln -s pandoc pandoc-server
  ln -s pandoc pandoc-lua
  popd
  for manpage in pandoc.1 pandoc-lua.1 pandoc-server.1
  do
    cp "$WORK/pandoc-cli/man/$manpage" "$DEST/share/man/man1/$manpage"
    gzip -9 "$DEST/share/man/man1/$manpage"
  done
  cp $WORK/COPYRIGHT "$COPYRIGHT"
  echo "" >> "$COPYRIGHT"

  INSTALLED_SIZE=$(du -k -s "$DEST" | awk '{print $1}')
  mkdir "$DIST/DEBIAN"
  perl -pe "s/VERSION/$DEBVER/" $WORK/linux/control.in | \
    perl -pe "s/ARCHITECTURE/$ARCHITECTURE/" | \
    perl -pe "s/INSTALLED_SIZE/$INSTALLED_SIZE/" \
    > "$DIST/DEBIAN/control"

  # we limit compression to avoid OOM error
  fakeroot dpkg-deb -Zgzip -z9 --build "$DIST"
  rm -rf "$DIST"
  cp "$BASE.deb" "$ARTIFACTS/"
  echo "Created $BASE.deb"
}

# Make tarball for pandoc
make_tarball() {
  TARGET=pandoc-$VERSION
  pushd "$ARTIFACTS"
  rm -rf "$TARGET"
  mkdir "$TARGET"
  mkdir "$TARGET/bin" "$TARGET/share" "$TARGET/share/man" "$TARGET/share/man/man1"
  cp $WORK/pandoc-cli/man/pandoc.1 $WORK/pandoc-cli/man/pandoc-server.1 $WORK/pandoc-cli/man/pandoc-lua.1 "$TARGET/share/man/man1"
  gzip -9 "$TARGET"/share/man/man1/*.1
  mv pandoc "$TARGET/bin"
  pushd "$TARGET/bin"
  ln -s pandoc pandoc-server
  ln -s pandoc pandoc-lua
  popd

  tar cvzf "$TARGET-linux-$ARCHITECTURE.tar.gz" "$TARGET"
  echo "Created $TARGET-linux-$ARCHITECTURE.tar.gz"
  rm -r "$TARGET"
  popd
}

echo "Making debian package..."
make_deb

echo "Making tarball..."
make_tarball

echo "Finished!"
exit 0
