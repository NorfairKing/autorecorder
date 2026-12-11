final: prev:
with final.lib;
with final.haskell.lib;

let
  mkCastDerivationFunction = final.callPackage ./cast.nix { };
  mkCastDerivation = final.mkCastDerivationFunction { pkgs = final; };
  # [check:ref AutorecorderPath]
  # setsid is copied rather than symlinked because util-linux's bin output
  # refers to shadow and coreutils, which autorecorder does not need.
  # Its only other reference is the directory of translated messages, which
  # would pull in util-linux's libraries and their dependencies.
  # It is named and licensed as the part of util-linux it is, so that whoever
  # accounts for what autorecorder ships can tell what it is.
  # setsid compiles only sys-utils/setsid.c and the headers of util-linux that
  # it includes, which are all in the public domain, and links nothing else
  # of util-linux.
  autorecorderPath = final.runCommand "util-linux-setsid-${final.util-linux.version}"
    {
      pname = "util-linux-setsid";
      inherit (final.util-linux) version;
      nativeBuildInputs = [ final.removeReferencesTo ];
      meta.license = final.lib.licenses.publicDomain;
    } ''
    mkdir -p $out/bin
    cp ${final.util-linux.bin}/bin/setsid $out/bin/
    remove-references-to -t ${final.util-linux.lib} $out/bin/setsid
  '';
in
{
  autorecorder = (justStaticExecutables final.haskellPackages.autorecorder).overrideAttrs (old: {
    nativeBuildInputs = (old.nativeBuildInputs or [ ]) ++ [ final.makeWrapper ];
    postFixup = (old.postFixup or "") + ''
      wrapProgram $out/bin/autorecorder --prefix PATH : ${autorecorderPath}/bin
    '';
    passthru = (old.passtrhu or { }) // {
      inherit mkCastDerivationFunction mkCastDerivation;
      setsid = autorecorderPath;
    };
  });
  inherit mkCastDerivationFunction mkCastDerivation;
  haskellPackages = prev.haskellPackages.override (old: {
    overrides = final.lib.composeExtensions (old.overrides or (_: _: { })) (self: super: {
      autorecorder = self.generateOptparseApplicativeCompletions [ "autorecorder" ] (buildStrictly (self.callPackage ../autorecorder { }));
    });
  });
}
