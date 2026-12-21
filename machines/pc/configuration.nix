{
  inputs,
  config,
  pkgs,
  ...
}:

{
  imports = [ ./fancontrol.nix ];

  boot = {
    loader = {
      efi.canTouchEfiVariables = true;
      systemd-boot.enable = true;
    };
    initrd.kernelModules = [ "amdgpu" ];
    extraModulePackages = with config.boot.kernelPackages; [
      acpi_call
      v4l2loopback
    ];
    kernelModules = [
      "nct6775"
      "v4l2loopback"
      "acpi_call"
    ];
    tmp.tmpfsSize = "87%";
    binfmt.emulatedSystems = [ "aarch64-linux" ];
  };

  environment = {
    systemPackages = with pkgs; [
      amdgpu_top
      (import ../../modules/with-native-optimizations.nix config.networking.hostName (
        whisper-cpp.override {
          rocmSupport = true;
          # whisper-cpp uses ggml from llama-cpp, so GPU targets and native
          # optimizations have to be applied there.
          llama-cpp = import ../../modules/with-native-optimizations.nix config.networking.hostName (
            llama-cpp.override {
              rocmGpuTargets = [ "gfx1100" "gfx1200" ];
            }
          );
        }
      ))
      (import ../../modules/with-native-optimizations.nix config.networking.hostName (
        pkgs.callPackage ../../modules/stable-diffusion-cpp.nix {
          vulkanSupport = true;
          rocmSupport = true;
          gpuTargets = "gfx1100;gfx1200";
          inherit inputs;
        }
      ))
      (import ../../modules/with-native-optimizations.nix config.networking.hostName (
        pkgs.callPackage ../../modules/audio-cpp.nix {
          vulkanSupport = true;
          inherit inputs;
        }
      ))
      (import ../../modules/with-native-optimizations.nix config.networking.hostName (
        pkgs.callPackage ../../modules/crispasr.nix {
          vulkanSupport = true;
        }
      ))
      (import ../../modules/with-native-optimizations.nix config.networking.hostName (
        pkgs.callPackage ../../modules/transcribe-cpp.nix {
          vulkanSupport = true;
          rocmSupport = true;
          gpuTargets = "gfx1100;gfx1200";
        }
      ))
      (import ../../modules/with-native-optimizations.nix config.networking.hostName (
        sandboxed.llama-cpp.override {
          rocmSupport = true;
          rocmGpuTargets = [ "gfx1100" "gfx1200" ];
          vulkanSupport = true;
        }
      ))
      (import ../../modules/with-native-optimizations.nix config.networking.hostName (
        pkgs.callPackage ../../modules/radiance.nix {
          gpuTargets = "gfx1100;gfx1200";
        }
      ))
      (callPackage ../../modules/apollo-air1-exporter.nix { })
    ];
    variables.RUSTICL_ENABLE = "radeonsi";
  };

  networking.hostName = "pc";

  systemd.network.networks."99-wg0".address = [ "192.168.14.5/32" ];

  nixpkgs.config.rocmSupport = true;

  hardware = {
    cpu.intel.updateMicrocode = true;
    graphics.extraPackages = with pkgs; [
      intel-vaapi-driver
      intel-media-driver
      libvdpau-va-gl
      mesa.opencl
    ];
    amdgpu.overdrive.enable = true;
  };

  services = {
    btrfs.autoScrub = {
      enable = true;
      fileSystems = [
        "/"
        "/home/kurnevsky/data"
      ];
    };
    xserver = {
      videoDrivers = [
        "intel"
        "amdgpu"
      ];
      deviceSection = ''
        Option "TearFree" "true"
      '';
    };
    esphome.enable = true;
    lact.enable = true;
  };

  age.secrets = {
    kurnevsky.file = ../../secrets/kurnevsky-pc.age;
    ww.file = ../../secrets/ww-pc.age;
    zz.file = ../../secrets/zz-pc.age;
    github.file = ../../secrets/github.age;
    store.file = ../../secrets/store-pc.age;
    hans.file = ../../secrets/hans.age;
    iodine.file = ../../secrets/iodine.age;
    shadowsocks.file = ../../secrets/shadowsocks.age;
    wg-private = {
      file = ../../secrets/wg-private-pc.age;
      owner = "systemd-network";
      group = "systemd-network";
    };
    wg-preshared = {
      file = ../../secrets/wg-preshared-pc.age;
      owner = "systemd-network";
      group = "systemd-network";
    };
    syncthing-key = {
      file = ../../secrets/syncthing-key-pc.age;
      owner = "kurnevsky";
      group = "users";
    };
    syncthing-cert = {
      file = ../../secrets/syncthing-cert-pc.age;
      owner = "kurnevsky";
      group = "users";
    };
  };

  system.stateVersion = "22.11";

  home-manager.users = {
    root.home.stateVersion = "22.11";
    kurnevsky.home.stateVersion = "22.11";
    ww.home.stateVersion = "22.11";
    zz.home.stateVersion = "22.11";
  };
}
