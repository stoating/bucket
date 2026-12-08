{ pkgs, ... }:

let
  unfree = import pkgs.path { config.allowUnfree = true; system = pkgs.stdenv.hostPlatform.system; };
in {
  claude.code.enable = true;

  # clojure-mcp comes from the :mcp alias in deps.edn (fetched on first run)
  # and discovers the project nREPL via .nrepl-port. Codex reads the same
  # server from the committed .codex/config.toml.
  claude.code.mcpServers.clojure-mcp = {
    type = "stdio";
    command = "clojure";
    args = ["-X:mcp"];
  };

  dotenv.enable = true;

  # https://devenv.sh/basics/
  env.GREET = "bucket";

  # https://devenv.sh/packages/
  # clojure itself comes from languages.clojure (built on the JDK below)
  packages = with pkgs; [
    bash
    curl
    git
    lsof
    ripgrep
    unfree.claude-code
    unfree.codex
  ];

  # https://devenv.sh/languages/
  languages.clojure.enable = true;
  languages.clojure.jdk.package = pkgs.jdk27;
  languages.java.enable = true;
  languages.java.jdk.package = pkgs.jdk27;

  # https://devenv.sh/processes/
  processes.nrepl.exec = "clojure -M:dev:test:nrepl";

  # https://devenv.sh/scripts/
  scripts = {
    nrepl.exec = "clojure -M:dev:test:nrepl";
    test-all.exec = "clojure -M:test \"$@\"";
  };

  enterShell = ''
    echo ""
    echo "Entered $GREET dev environment"
    echo ""
    echo "Processes (devenv up):"
    echo "  nrepl    — nREPL with cider middleware (port written to .nrepl-port)"
    echo ""
    echo "Scripts:"
    echo "  nrepl    — start the nREPL in the foreground"
    echo "  test-all — run the test suite"
    echo ""
    # Warm clojure-mcp's deps once so the first MCP launch isn't a slow clone.
    # A resolved classpath for the alias lives in .cpcache; skip the JVM if present.
    if [ -z "''${CI:-}" ] && ! grep -qs clojure-mcp .cpcache/*.cp; then
      clojure -A:mcp -P >/dev/null 2>&1 || echo "warning: could not prefetch clojure-mcp deps"
    fi
  '';
}
