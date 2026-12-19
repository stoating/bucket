{ pkgs, lib, config, ... }:

let
  unfree = import pkgs.path { config.allowUnfree = true; system = pkgs.stdenv.hostPlatform.system; };

  # The coding agents a developer can choose, and the package of each. Keep
  # the names in step with `agents` in bb/src/agent_config.clj.
  agentPackages = {
    claude = unfree.claude-code;
    codex = pkgs.codex;
    copilot = unfree.github-copilot-cli;
    gemini = pkgs.gemini-cli;
  };

  agents = config.agents;
  usesAgents = agents != [ ];
in {
  # Each developer picks their agents in devenv.local.nix (not committed; see
  # devenv.local.nix.example). The shell then installs them and connects each
  # one to clojure-mcp, the :mcp alias in deps.edn, which finds the nREPL
  # through .nrepl-port.
  options.agents = lib.mkOption {
    type = lib.types.listOf (lib.types.enum (lib.attrNames agentPackages));
    default = [ ];
    example = [ "claude" "codex" ];
    description = "Coding agents to install and connect to clojure-mcp.";
  };

  config = {
    claude.code.enable = lib.elem "claude" agents;
    # No servers here, so devenv leaves .mcp.json to agent-config (by default
    # it would write one holding its own mcp.devenv.sh server).
    claude.code.mcpServers = { };

    # A .env file is optional and each developer's own (it's not committed):
    # load it when there is one, without a hint when there isn't.
    dotenv.enable = builtins.pathExists ./.env;

    # https://devenv.sh/basics/
    env.GREET = "bucket";

    # https://devenv.sh/packages/
    # clojure itself comes from languages.clojure (built on the JDK below)
    packages = with pkgs; [
      babashka
      bash
      curl
      git
      lsof
      ripgrep
    ] ++ map (agent: agentPackages.${agent}) agents;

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
      agent-config.exec = "bb --config \"$DEVENV_ROOT/bb.edn\" agent-config \"$@\"";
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
      echo "  agent-config <agent> ... — connect claude, codex, copilot or gemini to clojure-mcp"
      echo ""
    '' + (if usesAgents then ''
      echo "Agents (devenv.local.nix): ${lib.concatStringsSep ", " agents}"
      agent-config ${lib.escapeShellArgs agents}
      echo ""
      # Warm clojure-mcp's deps once so the first MCP launch isn't a slow clone.
      # A resolved classpath for the alias lives in .cpcache; skip the JVM if present.
      if [ -z "''${CI:-}" ] && ! grep -qs clojure-mcp .cpcache/*.cp; then
        clojure -A:mcp -P >/dev/null 2>&1 || echo "warning: could not prefetch clojure-mcp deps"
      fi
    '' else ''
      echo "No coding agents chosen: see devenv.local.nix.example"
      echo ""
    '');
  };
}
