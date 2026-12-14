# bucket skill

An agent skill for [Bucket](https://github.com/stoating/bucket), the Clojure
library that carries a value together with its logs, errors and metadata.

It helps you:

- **discover**: answer "how could I use buckets in this program?" by
  surveying your codebase and reporting concrete opportunities;
- **plan**: turn the opportunities you choose into a step-by-step adoption
  plan;
- **implement**: add buckets in your code's style, verifying each step;
- **use, test and monitor**: tests for the new behaviour, REPL debugging
  with `fill`, and logs, errors and traces sent to your monitoring (JSON
  lines, ECS, OpenTelemetry).

It also answers everyday questions about the API: `grab`, `pass`, `stir-in`,
`brigade`, `gather-with`, `recover`, `spill`, `wrap`, `funnel!`/`fill`, and
the rest.

## Install

The skill is listed in the [stoating/plugins](https://github.com/stoating/plugins)
marketplace, with the rest of stoating's skills.

### Claude Code

```
/plugin marketplace add stoating/plugins
/plugin install bucket@stoating
```

### GitHub Copilot CLI

```
copilot plugin marketplace add stoating/plugins
copilot plugin install bucket@stoating
```

### Codex CLI

```
codex plugin marketplace add stoating/plugins
codex plugin add bucket@stoating
```

Or pick it from `/plugins` inside Codex. Start a new session afterwards so
the skill is loaded.

### Gemini CLI

```
gemini extensions install https://github.com/stoating/clojure-bucket-skill
```

Check it was found with `/skills` (agent skills may need to be enabled in
your Gemini settings).

### Any agent that reads SKILL.md

Copy `skills/bucket/` into the agent's skills directory (for example
`~/.claude/skills/bucket`, `~/.agents/skills/bucket` for Codex, or
`.github/skills/bucket`).

## Layout

```
.claude-plugin/plugin.json        plugin manifest (Claude Code, Copilot CLI)
.codex-plugin/plugin.json         plugin manifest (Codex CLI)
gemini-extension.json             Gemini CLI extension manifest
skills/bucket/
  SKILL.md                        the workflow, the model, the gotchas
  references/                     api, instrumenting, planning, patterns, operating
  scripts/survey.sh               scans a Clojure repo for places buckets help
```

## Source

The skill is maintained in [stoating/bucket](https://github.com/stoating/bucket)
under `plugin/` (its tests live there too, in `plugin/skills/bucket/evals/`).
This repository is a copy that a GitHub workflow updates on every push to
bucket's main branch, so changes made here are overwritten. Open issues and
pull requests on stoating/bucket.

Licensed under the MIT license, like bucket itself.
