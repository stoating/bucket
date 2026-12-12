---
tags: [bucket]
max_turns: 60
timeout_seconds: 1500
allowed_tools: [Read, Glob, Grep, Skill, Write, Edit, Bash]
---

our nightly invoice import (clojure -M:run) dies on the first bad csv row and nobody knows which other rows were bad. use the bucket library (io.github.stoating/bucket, the source is checked out at /home/zack/code/bucket, use it as a :local/root dep) so the import processes every row, reports every bad row with its id or line, and exits with status 1 if anything failed. the mail api token must never show up in output or log files. add tests for the new behaviour and make sure clojure -M:test passes.

Input files: deps.edn, src/, test/, resources/
