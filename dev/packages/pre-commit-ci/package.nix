{
  lib,
  writeShellApplication,
  bats,
  pre-commit,
  pre-commit-config,
}:
# Run hooks on CI against the changed range, or a chosen subset on all files.
writeShellApplication {
  name = "pre-commit-ci";
  runtimeInputs = [ pre-commit ];
  text = ''
    export PRE_COMMIT="''${PRE_COMMIT:-${baseNameOf (lib.getExe pre-commit)}}"
    export PRE_COMMIT_CONFIG="''${PRE_COMMIT_CONFIG:-${pre-commit-config}}"
    ${builtins.readFile ./main.bash}
  '';
  derivationArgs = {
    nativeBuildInputs = [ bats ];
    postCheck = ''
      SUT="$target" bats --print-output-on-failure ${./tests.bats} --tap
    '';
  };
}
