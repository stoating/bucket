---
tags: [bucket]
max_turns: 60
timeout_seconds: 1500
allowed_tools: [Read, Glob, Grep, Skill, Write, Edit, Bash]
---

some french invoices come out with zero VAT and i have no idea why. i am NOT allowed to change the code in src/. can you use the bucket library (io.github.stoating/bucket, source checked out at /home/zack/code/bucket, add it however you need outside src/) to show me exactly what happens for the rows in resources/sample.csv? save whatever trace or output you produce to trace.txt and tell me what the cause is.

Input files: deps.edn, src/, test/, resources/
