#!/usr/bin/env bash
# 各 OS 向けの配布物を jpackage で作る (Java を同梱するので、使う人は Java を入れなくてよい)。
# GitHub Actions の release.yml の package ジョブから、その OS の上で呼ぶ (jpackage は自分の OS 向けしか作れない)。
#   bash .github/scripts/package.sh <配布用の jar> <出力先>
#   環境変数 RUNNER_OS (Linux / Windows / macOS。Actions が設定する)、ARCH_LABEL (x64 / arm64)
# 作るもの:
#   Linux   <名前>-<版>-linux-x64.tar.gz (展開して bin/<名前>) と .deb
#   Windows <名前>-<版>-windows-x64.zip  (展開して <名前>.exe。端末で使う --tui / --repl 用に <名前>-console.exe も)
#   macOS   <名前>-<版>-macos-arm64.dmg  (署名・公証なし)
set -euo pipefail

APP=polysted
MAIN=polysted.main
DESC="MIDI step editor and sequencer inspired by STED2"
ID=io.github.countzeronm.polysted
# 同梱する Java のモジュール (Swing・javax.sound.midi は java.desktop。windows-31j などの文字コードは jdk.charsets)
MODS=java.base,java.desktop,java.logging,java.sql,java.naming,java.management,java.xml,java.prefs,jdk.unsupported,jdk.charsets,jdk.zipfs

jar=$1
dest=$2
os=${RUNNER_OS:-Linux}
arch=${ARCH_LABEL:-x64}
ver=$(basename "$jar" .jar)
ver=${ver#"$APP"-}

# Windows の jpackage は /tmp などの bash のパスを読めないので、作業場所は今のフォルダーの下 (相対パス) にする
work=pkg-work
rm -rf "$work"
mkdir -p "$work/in" "$dest"
cp "$jar" "$work/in/"

# 内蔵音源の遅れを指定するための --add-exports は、jar の manifest (java -jar のとき) の代わりにここで渡す
common=(--name "$APP" --input "$work/in" --main-jar "$(basename "$jar")" --main-class "$MAIN"
        --add-modules "$MODS"
        --java-options "--add-exports=java.desktop/com.sun.media.sound=ALL-UNNAMED"
        --vendor CountZeroNM --description "$DESC" --copyright "MIT License")

case "$os" in
  Linux)
    jpackage "${common[@]}" --app-version "$ver" --type app-image --dest "$work/img"
    tar -C "$work/img" -czf "$dest/$APP-$ver-linux-$arch.tar.gz" "$APP"
    jpackage "${common[@]}" --app-version "$ver" --type deb --dest "$work/deb" \
             --linux-shortcut --linux-menu-group AudioVideo
    mv "$work"/deb/*.deb "$dest/$APP-$ver-linux-$arch.deb"
    ;;
  Windows)
    # インストーラー (.msi) は WiX が要るので、展開してすぐ使える zip にする
    # polysted.exe はウィンドウだけ (端末を開かない)。TUI と REPL は端末が要るので、端末で動く polysted-console.exe を足す
    printf 'win-console=true\n' > "$work/console.properties"
    jpackage "${common[@]}" --app-version "$ver" --type app-image --dest "$work/img" \
             --add-launcher "$APP-console=$work/console.properties"
    pwsh -NoProfile -Command "Compress-Archive -Path '$work/img/$APP' -DestinationPath '$dest/$APP-$ver-windows-$arch.zip'"
    ;;
  macOS)
    # macOS の jpackage は版の最初の数が 0 だと受け付けないので、そのときは版を渡さない (アプリの情報の版は 1.0 になる)
    verargs=()
    [[ "$ver" == 0.* ]] || verargs=(--app-version "$ver")
    jpackage "${common[@]}" ${verargs[@]+"${verargs[@]}"} --type dmg --dest "$work/dmg" --mac-package-identifier "$ID"
    mv "$work"/dmg/*.dmg "$dest/$APP-$ver-macos-$arch.dmg"
    ;;
  *)
    echo "知らない OS です: $os" >&2
    exit 1
    ;;
esac

rm -rf "$work"
ls -la "$dest"
