{ lib', ... }:
{
  flake.homeModules.git = lib'.mkModule "git" (
    {
      config,
      pkgs,
      lib,
      osConfig ? { },
      ...
    }:
    let
      inherit (builtins) readFile;
      inherit (lib)
        mkEnableOption
        mkOption
        mkDefault
        mkForce
        getExe
        escapeShellArg
        concatStringsSep
        optionalAttrs
        ;
      inherit (lib.types) listOf str nullOr;
      inherit (lib.strings) replaceString;
      inherit (pkgs.writers) writeNuBin writeText;

      cfg = config.modules.git;

      git-localignore = writeNuBin "git-localignore" {
        makeWrapperArgs = [
          "--prefix"
          "PATH"
          ":"
          (lib.makeBinPath (
            with pkgs;
            [
              fzf
              coreutils
            ]
          ))
        ];
      } (readFile ./bin/localignore.nu);

      realGit = pkgs.git;
      deltaCmd = getExe config.programs.delta.package;
      logPager = "${deltaCmd} --pager='less -RF +G'";

      gitLogWrapper = pkgs.writeShellScript "git" ''
        real=${realGit}/bin/git

        # Only reverse interactive `git log`; piped/scripted output stays untouched.
        if [ "''${1-}" = log ] && [ -t 1 ]; then
          shift
          for arg in "$@"; do
            case $arg in
              # Incompatible with --reverse: run normally, with delta anchored at the top.
              --graph|-g|--walk-reflogs)
                exec "$real" -c pager.log=${escapeShellArg deltaCmd} log "$@" ;;
              --) break ;;
            esac
          done
          exec "$real" log --reverse "$@"
        fi

        exec "$real" "$@"
      '';

      gitWrapped = pkgs.symlinkJoin {
        name = "git-${realGit.version}";
        paths = [ realGit ]; # keeps man pages, completions, git-* subcommands
        postBuild = ''
          rm $out/bin/git
          ln -s ${gitLogWrapper} $out/bin/git
        '';
        inherit (realGit) meta;
        passthru.version = realGit.version;
      };
    in
    {
      options.modules.git = {
        emailSelector = {
          enable = mkEnableOption "Enable email selector on clone";
          extraEmails = mkOption {
            type = listOf str;
            default = [ ];
            description = "Extra email addresses to use when committing.";
          };
        };

        signingKey = mkOption {
          default =
            let
              keys = osConfig.modules.ssh.keys or [ ];
            in
            if keys == [ ] then
              null
            else
              builtins.trace "modules.git.signingKey not set; defaulting to first SSH key '${(builtins.head keys).name}'. Set modules.git.signingKey explicitly to suppress this warning." (builtins.head keys)
              .name;
          type = nullOr str;
          description = "Name of SSH key used for signing. Defaults to the first key in modules.ssh.keys.";
        };

        name = mkOption {
          type = nullOr str;
          default = null;
          description = "Name to commit as.";
        };

        email = mkOption {
          type = nullOr str;
          default = null;
          description = "Email to commit as.";
        };

        gitlabAltSsh = mkEnableOption "Use alternative SSH server for GitLab";
      };

      config = {
        home.packages = [
          git-localignore
        ];

        programs = {
          git = {
            enable = true;
            # Workaround for making `git log` be reversed,
            # since there is no way to override a built-in git command.
            package = gitWrapped;

            lfs.enable = true;

            # delta claims pager.log too; mkForce in `settings` would not survive the
            # merge into iniContent, so override the leaf directly.
            iniContent.pager.log = mkForce logPager;

            settings = {
              init.defaultBranch = "main";
              init.templateDir = "${config.xdg.configHome}/git/templates";
              pull.rebase = true;
              push.autoSetupRemote = true;
              rerere.enabled = true;
              merge.conflictstyle = "zdiff3";
              help.autocorrect = "prompt";
              diff.algorithm = "histogram";
              transfer.fsckobjects = true;
              fetch.fsckobjects = true;
              receive.fsckObjects = true;
              status.submoduleSummary = true;
              diff.submodule = "log";
              submodule.recurse = true;
              commit.cleanup = "scissors";
              diff.colorMoved = "default";
              diff.colorMovedWS = "allow-indentation-change";
              fetch.prune = true;
              fetch.prunetags = true;
              log.date = "iso";
              rebase.missingCommitsCheck = "error";
              # https://andrewlock.net/working-with-stacked-branches-in-git-is-easier-with-update-refs/
              rebase.updateRefs = true;
              core.pager = "bat --plain";
              core.excludesFile =
                ''
                  # Created by https://www.toptal.com/developers/gitignore/api/linux,direnv,vim,jetbrains+all
                  # Edit at https://www.toptal.com/developers/gitignore?templates=linux,direnv,vim,jetbrains+all

                  ### direnv ###
                  .direnv
                  .envrc

                  ### JetBrains+all ###
                  # Covers JetBrains IDEs: IntelliJ, RubyMine, PhpStorm, AppCode, PyCharm, CLion, Android Studio, WebStorm and Rider
                  # Reference: https://intellij-support.jetbrains.com/hc/en-us/articles/206544839

                  # User-specific stuff
                  .idea/**/workspace.xml
                  .idea/**/tasks.xml
                  .idea/**/usage.statistics.xml
                  .idea/**/dictionaries
                  .idea/**/shelf

                  # AWS User-specific
                  .idea/**/aws.xml

                  # Generated files
                  .idea/**/contentModel.xml

                  # Sensitive or high-churn files
                  .idea/**/dataSources/
                  .idea/**/dataSources.ids
                  .idea/**/dataSources.local.xml
                  .idea/**/sqlDataSources.xml
                  .idea/**/dynamic.xml
                  .idea/**/uiDesigner.xml
                  .idea/**/dbnavigator.xml

                  # Gradle
                  .idea/**/gradle.xml
                  .idea/**/libraries

                  # Gradle and Maven with auto-import
                  # When using Gradle or Maven with auto-import, you should exclude module files,
                  # since they will be recreated, and may cause churn.  Uncomment if using
                  # auto-import.
                  # .idea/artifacts
                  # .idea/compiler.xml
                  # .idea/jarRepositories.xml
                  # .idea/modules.xml
                  # .idea/*.iml
                  # .idea/modules
                  # *.iml
                  # *.ipr

                  # CMake
                  cmake-build-*/

                  # Mongo Explorer plugin
                  .idea/**/mongoSettings.xml

                  # File-based project format
                  *.iws

                  # IntelliJ
                  out/

                  # mpeltonen/sbt-idea plugin
                  .idea_modules/

                  # JIRA plugin
                  atlassian-ide-plugin.xml

                  # Cursive Clojure plugin
                  .idea/replstate.xml

                  # SonarLint plugin
                  .idea/sonarlint/

                  # Crashlytics plugin (for Android Studio and IntelliJ)
                  com_crashlytics_export_strings.xml
                  crashlytics.properties
                  crashlytics-build.properties
                  fabric.properties

                  # Editor-based Rest Client
                  .idea/httpRequests

                  # Android studio 3.1+ serialized cache file
                  .idea/caches/build_file_checksums.ser

                  ### JetBrains+all Patch ###
                  # Ignore everything but code style settings and run configurations
                  # that are supposed to be shared within teams.

                  .idea/*

                  !.idea/codeStyles
                  !.idea/runConfigurations

                  ### Linux ###
                  *~

                  # temporary files which can be created if a process still has a handle open of a deleted file
                  .fuse_hidden*

                  # KDE directory preferences
                  .directory

                  # Linux trash folder which might appear on any partition or disk
                  .Trash-*

                  # .nfs files are created when an open file is removed but is still being accessed
                  .nfs*

                  ### Vim ###
                  # Swap
                  [._]*.s[a-v][a-z]
                  !*.svg  # comment out if you don't need vector files
                  [._]*.sw[a-p]
                  [._]s[a-rt-v][a-z]
                  [._]ss[a-gi-z]
                  [._]sw[a-p]

                  # Session
                  Session.vim
                  Sessionx.vim

                  # Temporary
                  .netrwhist
                  # Auto-generated tag files
                  tags
                  # Persistent undo
                  [._]*.un~

                  # End of https://www.toptal.com/developers/gitignore/api/linux,direnv,vim,jetbrains+all
                ''
                |> writeText ".gitignore"
                |> toString;

              user.email =
                if cfg.email != null then
                  cfg.email
                else
                  mkDefault (throw "neither modules.git.email nor programs.git.settings.user.email is set");
              user.name =
                if cfg.name != null then
                  cfg.name
                else
                  mkDefault (throw "neither modules.git.name nor programs.git.settings.user.name is set");

              signing = optionalAttrs (cfg.signingKey != null) {
                format = "ssh";
                signByDefault = true;
                key = "${config.home.homeDirectory}/.ssh/${cfg.signingKey}.pub";
              };

              alias =
                let
                  mkGitFn = body: "!fn() { ${replaceString "\n" " " body} }; fn";
                  # sets $default to origin's HEAD branch
                  defaultBranch = ''
                    default=$(git symbolic-ref --short refs/remotes/origin/HEAD 2>/dev/null | sed 's|^origin/||');
                    default=''${default:-$(git config --get init.defaultBranch || echo main)};
                  '';
                in
                rec {
                  alias = "config --get-regexp alias";

                  quick = mkGitFn "git add -A && git commit --allow-empty -m \"$*\" && git push;";
                  again = mkGitFn "git add -A && git commit --amend --no-edit --gpg-sign;";

                  # poop = mkGitFn ''git push && { ${getExe' pkgs.mplayer "mplayer"} "https://www.myinstants.com/media/sounds/fart-with-reverb.mp3" >/dev/null 2>&1; } || { ${getExe' pkgs.mplayer "mplayer"} "https://www.myinstants.com/media/sounds/fart-meme-sound_qo90QRs.mp3" >/dev/null 2>&1; };'';

                  unstage = "reset --";
                  discard = "!git reset --hard && git clean -df";

                  recent = "log -3";
                  latest = "log -1";
                  last = latest;
                  history = "log";

                  graph = "log --graph --pretty=format:'%Cred%h%Creset -%C(yellow)%d%Creset %s %Cgreen(%cr) %C(bold blue)<%an>%Creset' --abbrev-commit";

                  pull-all = mkGitFn "find . -type d -depth 1 -exec git --git-dir={}/.git --work-tree=$PWD/{} pull ';';";

                  delete-all-branches = mkGitFn ''
                    ${defaultBranch}
                    git checkout "$default";
                    git branch --format='%(refname:short)' | grep -vx "$default" | xargs -r git branch -D;
                  '';
                  discard-all = delete-all-branches;

                  purge = mkGitFn ''
                    ${defaultBranch}
                    git delete-all-branches;
                    git fetch --prune;
                    git reset --hard "origin/$default";
                    git clean -df;
                  '';

                  hide = mkGitFn ''
                    if [ "$#" -eq 0 ]; then
                        echo 'Usage: git hide <file>...';
                        exit 1;
                    fi;
                    for file in "$@"; do git update-index --skip-worktree "$file"; done;
                  '';

                  unhide = mkGitFn ''
                    if [ "$#" -eq 0 ]; then
                        echo 'Usage: git unhide <file>...';
                        exit 1;
                    fi;
                    for file in "$@"; do git update-index --no-skip-worktree "$file"; done;
                  '';

                  stash-hidden = mkGitFn ''
                    if git stash list | grep -q 'skip-worktree-stash'; then
                      echo 'A skip-worktree-stash already exists — run "git unstash-hidden" first.';
                      exit 1;
                    fi;
                    files=$(git ls-files -v | grep '^S ' | cut -c3-);
                    if [ -z "$files" ]; then
                      echo 'No skip-worktree files found.';
                      exit 0;
                    fi;
                    printf '%s\n' "$files" | while IFS= read -r file; do
                      git update-index --no-skip-worktree "$file";
                    done;
                    git stash push -m skip-worktree-stash -- $files;
                    echo 'Stashed and unhid:'; printf '%s\n' "$files";
                  '';

                  unstash-hidden = mkGitFn ''
                    count=$(git stash list | grep -c 'skip-worktree-stash');
                    if [ "$count" -eq 0 ]; then
                        echo 'No skip-worktree-stash found.';
                        exit 1;
                    fi;
                    if [ "$count" -gt 1 ]; then
                        echo "Warning: $count skip-worktree-stash entries found; popping the most recent.";
                    fi;
                    ref=$(git stash list | grep -m1 'skip-worktree-stash' | cut -d: -f1);
                    files=$(git stash show --name-only "$ref");
                    git stash pop "$ref";
                    printf '%s\n' "$files" | while IFS= read -r file; do
                        git update-index --skip-worktree "$file";
                    done;
                    echo 'Popped and re-hid:'; printf '%s\n' "$files";
                  '';
                };
            };
          };

          ssh.matchBlocks = optionalAttrs cfg.gitlabAltSsh {
            "gitlab.com" = {
              hostname = "altssh.gitlab.com";
              user = "git";
              port = 443;
              extraOptions.PreferredAuthentications = "publickey";
              # identityFile = "~/.ssh/id_priv.pub";
            };
          };

          gitui.enable = true;
          gh.enable = true;
          delta = {
            enable = true;
            enableGitIntegration = true;
          };
        };

        xdg.configFile."git/templates/hooks/post-checkout".source =
          let
            source = pkgs.writeShellApplication {
              name = "post-checkout";
              runtimeInputs = with pkgs; [ gum ];
              text = ''
                if [ "$1" != "0000000000000000000000000000000000000000" ]; then
                  exit 0
                fi

                # git only ever gives a hook a tty on stderr. No tty there means
                # something cloned us non-interactively (fvm, scripts, IDEs) and
                # there is nobody to answer the prompt.
                if [ ! -t 2 ]; then
                  exit 0
                fi

                remote_url="$(git config --get remote.origin.url)"
                case "$remote_url" in
                  *github.com*) exit 0;;
                esac

                email="$(gum filter \
                  --no-strict \
                  --limit 1 \
                  --header "Select email for this repository" \
                  --placeholder "Email..." \
                  --prompt "> " \
                  --indicator "»" \
                  --height "${toString (5 + (builtins.length cfg.emailSelector.extraEmails))}" \
                  --no-show-help \
                  ${
                    ([ config.programs.git.settings.user.email ] ++ cfg.emailSelector.extraEmails)
                    |> map (email: ''"${email}"'')
                    |> concatStringsSep " "
                  })"

                if [ -n "$email" ]; then
                  git config --local user.email "$email"
                fi
              '';
            };
          in
          "${source}/bin/post-checkout";
      };
    }
  );
}
