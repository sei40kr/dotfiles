{ pkgs }:

pkgs.buildNpmPackage {
  pname = "quint-language-server";
  version = "0.20.0";

  # The server lives in the Quint monorepo with its own lockfile.
  inherit (pkgs.quint) src;
  sourceRoot = "source/vscode/quint-vscode/server";

  npmDepsHash = "sha256-Y0p5mYc8JsjnsBz0MQCEZl41NoDQeq/zAwxNJBRA4fI=";

  # Upstream imports a type from the VS Code client package, which only resolves in the extension's tree.
  postPatch = ''
    substituteInPlace src/complete.ts \
      --replace-fail "from 'vscode-languageclient'" "from 'vscode-languageserver'"
  '';

  npmBuildScript = "compile";

  meta = {
    description = "Language server for the Quint specification language";
    homepage = "https://github.com/informalsystems/quint";
    license = pkgs.lib.licenses.asl20;
    mainProgram = "quint-language-server";
  };
}
