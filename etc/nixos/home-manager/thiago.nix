{ config, lib, pkgs, minimal-emacs-src, ... }:
{
  home.stateVersion = "25.05";

  home.packages = with pkgs; [
    # GUI
    keepassxc
    selectdefaultapplication
    virt-manager
    spotify
    pix
    celluloid
    zathura
    thunderbird
    obs-studio
    libreoffice-stable
    ## Dicionários para LibreOffice
    (hunspell.withDicts (dicts: with dicts;
      [pt_BR en_US]))
    slack

    # CLI
    glib # gio command

    # Programming
    bruno
    dbgate
    dotnetCorePackages.sdk_10_0
    antigravity-cli
    python3

    # Fonts
    fira-code
  ] ++ [
    # LSP
    nixd
    package-version-server
    omnisharp-roslyn
    lua-language-server
    ty
    ruff
    angular-language-server
    clang-tools
    neocmakelsp
    nginx-language-server
    bash-language-server
    shellcheck

    # Debuggers
    netcoredbg
    lldb
    gdb
  ];
  programs.alacritty = {
    enable = true;
    settings = {
      general = {
        import = [ "${config.xdg.configHome}/alacritty/themes/noctalia.toml" ];
      };
      terminal.shell = "fish";
    };
  };
  programs.luciole.enable = true;
  programs.librewolf = {
    enable = true;
    languagePacks = [ "pt-BR" "en-US" "de" ];
    settings = {
      "widget.gtk.libadwaita-colors.enabled" = false;
      "identity.fxaccounts.enabled" = true;
      "privacy.clearOnShutdown.history" = false;
      "privacy.clearOnShutdown.downloads" = false;
    };
  };
  programs.chromium = {
    enable = true;
    package = pkgs.ungoogled-chromium;
  };
  programs.fish = {
    enable = true;
    shellInit = ''
      set fish_color_user 5cf brblue
      set fish_color_cwd brgreen
      set fish_greeting
    '';
  };
  programs.bash.enable = true;
  programs.starship = {
    enable = true;
    enableFishIntegration = true;
    enableBashIntegration = true;
  };
  home.shellAliases = {
    gitlog = "git log --decorate --oneline --graph";
    dfgit = "git --git-dir=$HOME/.dotfiles --work-tree=/";
    dfgitlog = "dfgit log --decorate --oneline --graph";
  };
  services.kdeconnect.enable = true;
  services.ollama = {
    enable = false;
    acceleration = "cuda";
    package = pkgs.ollama-cuda;
  };
  programs.java.enable = true;

  programs.emacs = {
    enable = true;
    package = pkgs.emacs-pgtk;
    extraPackages = epkgs: with epkgs; [
      vterm
      treesit-grammars.with-all-grammars
    ];
  };
  services.emacs = {
    enable = true;
    defaultEditor = true;
    client = {
      enable = true;
      arguments = [ "-c" "-a" "emacs" ];
    };
  };

  programs.direnv = {
    enable = true;
    nix-direnv.enable = true;
  };

  xdg.enable = true;
  xdg.portal = {
    extraPortals = with pkgs; [
      xdg-desktop-portal-gtk
      umbriel
      luciole
    ];

    config.common = {
      default = [ "gtk" ];
      "org.freedesktop.impl.portal.FileChooser" = [ "luciole" "gtk" ];
      "org.freedesktop.impl.portal.ScreenCast" = [ "umbriel" ];
      "org.freedesktop.impl.portal.Screenshot" = [ "umbriel" ];
    };
  };

  xdg.configFile = lib.pipe (builtins.readDir minimal-emacs-src) [
    (lib.filterAttrs (name: type: type == "regular" && lib.hasSuffix ".el" name))
    (lib.mapAttrs' (name: _: lib.nameValuePair "emacs/${name}" {
      source = "${minimal-emacs-src}/${name}";
    }))
  ];

  programs.git = {
    enable = true;
    settings = {
      user.email = "thiago.rocha@triliton.com.br";
      user.name = "thiagorocha6";
    };
    ignores = [
      "*~"
      ".fuse_hidden*"
      ".directory"
      ".Trash-*"
      ".nfs*"
      ".dir-locals.el"
    ];
  };

  programs.ssh = {
    enable = true;
    enableDefaultConfig = false;
    settings = {
      "ssh.bitbucket.org" = {
        IdentityFile = "~/.ssh/bitbucket-triliton_rsa";
      };
      "github.com" = {
        IdentityFile = [ "~/.ssh/gh-ThwyIgo" "~/.ssh/gh-alan-petrobras" ];
      };
    };
  };

  xdg.autostart = {
    enable = true;
    readOnly = true;
    entries = [
      (pkgs.makeDesktopItem {
        destination = "";
        name = "Slack";
        desktopName = "Slack";
        startupWMClass = "Slack";
        exec = "${pkgs.slack}/bin/slack -su %U";
        icon = "slack";
        startupNotify = true;
        mimeTypes = [ "x-scheme-handler/slack" ];
      } + "/Slack.desktop")
    ];
  };

  services.ssh-agent.enable = true;

  fonts.fontconfig.enable = true;

  # See https://wiki.nixos.org/wiki/Virt-manager#Wayland
  home.pointerCursor = {
    enable = true;
    gtk.enable = true;
    package = pkgs.bibata-cursors;
    name = "Bibata-Modern-Ice";
  };

  programs.noctalia = {
    enable = true;
  };

  gtk = {
    enable = true;
    theme = {
      name = "adw-gtk3";
      package = pkgs.adw-gtk3;
    };
    gtk4.theme = null;
  };
  qt = {
    enable = true;
    platformTheme.name = "qtct";

    qt6ctSettings = {
      Appearance = {
        # ~/.config/qt6ct/qt6ct.conf
        color_scheme_path = "${config.xdg.configHome}/qt6ct/colors/noctalia.conf";
        custom_palette = true;
        style = "Fusion";
      };
    };
  };
}
