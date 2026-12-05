{ config, pkgs, lib, minimal-emacs-src, ... }:
{
  home.stateVersion = "26.11";

  home.packages = with pkgs; [
    # GUI
    keepassxc
    selectdefaultapplication
    virt-manager
    # spotify
    pix
    celluloid
    obs-studio
    kdePackages.kdenlive
    gimp
    libreoffice-stable
    ## Dicionários para LibreOffice
    (hunspell.withDicts (dicts: with dicts;
    [pt_BR en_US]))
    qbittorrent

    # CLI
    glib # gio command

    # Programming
    # antigravity-cli
    python3

    # LSP
    nixd
    bash-language-server

    # Audio
    qpwgraph
    ## Ardour
    ardour
    kapitonov-plugins-pack
    gxplugins-lv2
    zam-plugins
    x42-plugins
    gxplugins-lv2
    lsp-plugins
    calf
    mda_lv2
    rkrlv2
    fomp
    boops
    noise-repellent

    # Fonts
    fira-code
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

  home.shellAliases = {
    gitlog = "git log --decorate --oneline --graph";
    dfgit = "git --git-dir=${config.home.homeDirectory}/.dotfiles.git --work-tree=/";
    dfgitlog = "dfgit log --decorate --oneline --graph";
  };

  programs.fish = {
    enable = true;
    shellInit = ''
      set fish_color_user 5cf brblue
      set fish_color_cwd brgreen
      set fish_greeting
    '';
  };

  programs.starship = {
    enable = true;
    enableFishIntegration = true;
    enableBashIntegration = true;
  };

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
  xdg.configFile = lib.pipe (builtins.readDir minimal-emacs-src) [
    (lib.filterAttrs (name: type: type == "regular" && lib.hasSuffix ".el" name))
    (lib.mapAttrs' (name: _: lib.nameValuePair "emacs/${name}" {
      source = "${minimal-emacs-src}/${name}";
    }))
  ];

  programs.noctalia.enable = true;
  programs.luciole.enable = true;

  programs.librewolf = {
    enable = true;
    languagePacks = [ "pt-BR" "en-US" "de" ];

    policies = {
      ExtensionSettings = {
        "keepassxc-browser@keepassxc.org" = {
          installation_mode = "force_installed";
          install_url = "https://addons.mozilla.org/firefox/downloads/latest/keepassxc-browser/latest.xpi";
        };
      };
    };
  };
  home.file.".librewolf/native-messaging-hosts/org.keepassxc.keepassxc_browser.json".text = builtins.toJSON {
    name = "org.keepassxc.keepassxc_browser";
    description = "KeePassXC integration with native messaging support";
    path = "${pkgs.keepassxc}/bin/keepassxc-proxy";
    type = "stdio";
    allowed_extensions = [
      "keepassxc-browser@keepassxc.org"
    ];
  };

  programs.thunderbird.enable = true;

  programs.git = {
    enable = true;
    settings = {
      user.email = "thiagopachecorocha@hotmail.com";
      user.name = "ThwyIgo";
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
      "github.com" = {
        IdentityFile = "~/.ssh/gh-ThwyIgo";
      };
    };
  };
  services.ssh-agent.enable = true;

  programs.keepassxc = {
    enable = true;
    settings = {
      GUI.ApplicationTheme = "classic";
      Browser = {
        Enabled = true;
        UpdateBinaryPath = false;
      };
      General = {
        AutoSaveAfterEveryChange = true;
      };
    };
  };

  services.kdeconnect.enable = true;

  xdg = {
    enable = true;
    userDirs.createDirectories = true;
  };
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
