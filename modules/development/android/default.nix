{
  lib',
  ...
}:
{
  flake.nixosModules.android = lib'.mkModule "android" (
    {
      config,
      pkgs,
      lib,
      ...
    }:
    let
      inherit (lib)
        mkEnableOption
        mkOption
        types
        concatMapStrings
        mapAttrsToList
        concatStrings
        importJSON
        escapeShellArg
        ;

      cfg = config.modules.android;

      # androidenv.androidPkgs defaults to 5 platforms x 4 image types x 4 ABIs,
      # which is tens of GB of system images.
      sdk = pkgs.androidenv.composeAndroidPackages {
        platformVersions = [ "latest" ];
        systemImageTypes = [ "google_apis_playstore_ps16k" ];
        abiVersions = [ "x86_64" ];
        includeSystemImages = true;
        includeEmulator = true;
        includeNDK = true;
      };

      repo = importJSON "${pkgs.path}/pkgs/development/mobile/androidenv/repo.json";

      # sdkmanager marks a license accepted by storing the sha1 of its text
      acceptedLicense = texts: concatMapStrings (t: "\n" + builtins.hashString "sha1" t) texts;

      # androidenv puts everything under libexec with no bin/, no cmdline-tools/latest
      # and no licenses/, all three of which flutter and gradle expect.
      sdkRoot = pkgs.runCommand "android-sdk-root" { } ''
        src=${sdk.androidsdk}/libexec/android-sdk
        cmdlineTools=$src/${sdk.cmdline-tools-package.path}

        mkdir -p "$out"
        for entry in "$src"/*; do
          ln -s "$entry" "$out/"
        done

        rm "$out/cmdline-tools"
        mkdir "$out/cmdline-tools"
        for entry in "$src"/cmdline-tools/*; do
          ln -s "$entry" "$out/cmdline-tools/"
        done
        ln -s "$cmdlineTools" "$out/cmdline-tools/latest"

        mkdir "$out/bin"
        ln -s "$cmdlineTools"/bin/* "$out/bin/"
        if [ -e "$src/emulator/emulator" ]; then
          ln -s "$src/emulator/emulator" "$out/bin/"
        fi

        # version-independent path for aapt2FromMavenOverride
        for candidate in "$src"/build-tools/*/aapt2; do
          ln -sf "$candidate" "$out/aapt2"
        done

        mkdir "$out/licenses"
        ${concatStrings (
          mapAttrsToList (name: texts: ''
            printf %s ${escapeShellArg (acceptedLicense texts)} > "$out/licenses/${name}"
          '') repo.licenses
        )}
      '';
    in
    {
      options.modules.android = {
        sdk = mkEnableOption "Android SDK from nixpkgs; Android Studio brings its own";

        sdkRoot = mkOption {
          type = types.nullOr types.package;
          readOnly = true;
          default = if cfg.sdk then sdkRoot else null;
          defaultText = "the composed SDK when `sdk` is set, else `null`";
          description = ''
            ANDROID_HOME for the home module, or null when the SDK is Android Studio's.
          '';
        };
      };

      config = {
        # /dev/kvm for the emulator, whether it comes from the SDK or Android Studio
        users.groups.kvm.members = config.primaryUsers;

        environment.systemPackages = with pkgs; [
          android-tools
          jdk
        ];
      };
    }
  );

  flake.homeModules.android = lib'.mkModule "android" (
    {
      config,
      osConfig ? { },
      pkgs,
      lib,
      ...
    }:
    let
      inherit (lib)
        optionals
        optionalAttrs
        mkEnableOption
        lowPrio
        ;
      inherit (pkgs.stdenv.hostPlatform) isLinux;

      cfg = config.modules.android;

      # null unless the nixos module manages the SDK, in which case
      # Android Studio gets to keep using its own download.
      nixSdk = osConfig.modules.android.sdkRoot or null;

      sdkDir = if nixSdk != null then "${nixSdk}" else "${config.home.homeDirectory}/Android/Sdk";

      # Puts flutter and dart on PATH without `fvm run`. Prefers the SDK the
      # project pinned with `fvm use`, then the one from `fvm global`.
      fvmShim = pkgs.writeShellApplication {
        name = "fvm-shim";
        text = ''
          prog="''${0##*/}"

          dir="$PWD"
          while [ -n "$dir" ]; do
            if [ -x "$dir/.fvm/flutter_sdk/bin/$prog" ]; then
              exec "$dir/.fvm/flutter_sdk/bin/$prog" "$@"
            fi
            dir="''${dir%/*}"
          done

          global="''${FVM_CACHE_PATH:-$HOME/fvm}/default/bin/$prog"
          if [ -x "$global" ]; then
            exec "$global" "$@"
          fi

          echo "$prog: no fvm SDK. Run 'fvm use <version>' in the project, or 'fvm global <version>'." >&2
          exit 1
        '';
      };

      fvmTools = pkgs.runCommand "fvm-tools" { } ''
        mkdir -p "$out/bin"
        for prog in flutter dart; do
          ln -s ${fvmShim}/bin/fvm-shim "$out/bin/$prog"
        done
      '';
    in
    {
      options.modules.android = {
        ide = mkEnableOption "Android IDE";
      };

      config = {
        home.packages =
          [ fvmTools ]
          ++ (with pkgs; [
            fvm
            scrcpy
            qtscrcpy

            # Flutter/Gradle target JDK 17; the system jdk is 21
            jdk17
          ])
          ++ optionals isLinux (
            with pkgs;
            [
              # flutter build linux
              cmake
              ninja
              pkg-config
              gtk3
              (lowPrio clang)
            ]
          )
          ++ optionals cfg.ide [
            pkgs.android-studio
          ]
          ++ optionals (nixSdk != null) [ nixSdk ];

        home.sessionVariables = {
          ANDROID_HOME = sdkDir;
          ANDROID_SDK_ROOT = sdkDir;
          JAVA_HOME = "${pkgs.jdk17}";
        }
        // optionalAttrs isLinux {
          CHROME_EXECUTABLE = "${pkgs.chromium}/bin/chromium";
        }
        // optionalAttrs (nixSdk != null) {
          ANDROID_NDK_ROOT = "${sdkDir}/ndk-bundle";
          ANDROID_NDK_HOME = "${sdkDir}/ndk-bundle";
          # gradle downloads a prebuilt aapt2 from maven; use the patched one
          GRADLE_OPTS = "-Dorg.gradle.project.android.aapt2FromMavenOverride=${sdkDir}/aapt2";
        };

        home.sessionPath = [ "$HOME/.pub-cache/bin" ];
      };
    }
  );
}
