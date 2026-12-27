# This file defines overlays
{inputs, ...}: {
  # This one brings our custom packages from the 'pkgs' directory
  additions = final: _prev: import ../pkgs {pkgs = final;};

  # This one contains whatever you want to overlay
  # You can change versions, add patches, set compilation flags, anything really.
  # https://nixos.wiki/wiki/Overlays
  modifications = final: prev: {
    # pipx 1.14.0's test_inject.py uses comma-separated parametrize values that
    # pytest 9 rejects at collection time, before the -k deselects can apply.
    pipx = prev.pipx.overrideAttrs (oldAttrs: {
      disabledTestPaths = (oldAttrs.disabledTestPaths or []) ++ ["tests/test_inject.py"];
    });

    # TODO: remove once gfxstream builds on Darwin without this override.
    # gfxstream 0.1.2's macOS GL translator (host/gl/glestranslator/EGL/MacNative.m)
    # passes an IOSurfaceRef* where an IOSurfaceRef is expected, which clang rejects
    # as an error. The call is in the EGL IOSurface path, which krunkit's GPU
    # forwarding is not expected to exercise, so downgrade it to a warning to let
    # podman's krunkit dependency (krunkit -> libkrun-efi -> rutabaga_gfx ->
    # gfxstream) build. This hides a real upstream bug.
    # Check on each nixpkgs bump: drop the override, then run
    #   nix build nixpkgs#gfxstream
    # on aarch64-darwin. If it builds, the override is no longer needed.
    gfxstream = prev.gfxstream.overrideAttrs (oldAttrs: {
      env =
        (oldAttrs.env or {})
        // prev.lib.optionalAttrs prev.stdenv.hostPlatform.isDarwin {
          NIX_CFLAGS_COMPILE = "-Wno-error=incompatible-pointer-types";
        };
    });
  };

  # When applied, the unstable nixpkgs set (declared in the flake inputs) will
  # be accessible through 'pkgs.unstable'

  ## Switch to default unstable, YOLO
  # unstable-packages = final: _prev: {
  #   unstable = import inputs.nixpkgs-unstable {
  #     system = final.system;
  #     config.allowUnfree = true;
  #   };
  # };
}
