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

### Claude Code

```
/plugin marketplace add stoating/clojure-bucket-skill
/plugin install bucket@bucket
```

### GitHub Copilot CLI

```
copilot plugin marketplace add stoating/clojure-bucket-skill
copilot plugin install bucket@bucket
```

### Codex CLI

```
codex plugin marketplace add stoating/clojure-bucket-skill
codex plugin add bucket@bucket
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
.claude-plugin/marketplace.json   this repository as a one-plugin marketplace
.codex-plugin/plugin.json         plugin manifest (Codex CLI)
.agents/plugins/marketplace.json  this repository as a one-plugin Codex marketplace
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
