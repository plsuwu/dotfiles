{
  lib,
  config,
  ...
}:
let
  cfg = config.systemModules.shell;
  extraKeybind = builtins.readFile ./keybinds.zsh;
in
{
  config = lib.mkIf cfg.enable {
    xdg.configFile.".zshrc.d" = {
      source = ./.zshrc.d;
      recursive = true;
    };

    programs.zsh = {
      enable = true;
      enableCompletion = true;
      autosuggestion.enable = true;

      setOptions = [
        "CASE_GLOB"
        "HIST_REDUCE_BLANKS"
        "HIST_VERIFY"
      ];

      initContent =
        let
          early = lib.mkOrder 550 ''
            ZNIXDIR="$HOME/.config/.zshrc.d"
            fpath=($ZNIXDIR $fpath)
          '';

          norm = lib.mkOrder 1000 (
            ''
              autoload -Uz promptinit && promptinit && prompt violet
              unsetopt interactive_comments
            ''
            + extraKeybind
          );

          zoxide = lib.mkOrder 2000 ''
            if [[ -z "$CLAUDECODE" ]]; then
              eval "$(${lib.getExe config.programs.zoxide.package} init --cmd cd zsh)"
            fi
          '';
        in
        lib.mkMerge [
          early
          norm
          zoxide
        ];

      shellAliases = {
        zi = "cdi";
        la = "eza -lah";
      };

      antidote = {
        enable = true;
        useFriendlyNames = true;
        plugins = [
          "mattmc3/zephyr path:plugins/editor"
          "mattmc3/zephyr path:plugins/prompt"
          # "mattmc3/zephyr path:plugins/utility"
          # "mattmc3/zephyr path:plugins/compstyle"

          # queues `compdef` calls until `compinit` runs, so deferring here would leave 
          # them queueing forever
          "mattmc3/zephyr path:plugins/completion"
          "zsh-users/zsh-completions kind:fpath path:src"
          "zdharma-continuum/fast-syntax-highlighting kind:defer"
        ];
      };
    };
  };
}
