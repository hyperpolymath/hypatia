// SPDX-License-Identifier: MPL-2.0
// Falsifier sample: CodeQL js/http-to-file-access MUST NOT report this file.
// The recipe's fix: admit the response value only in the exact shape the
// file expects (here a Git object name), at one choke point; drop the rest.
"use strict";

const { appendFileSync } = require("node:fs");

const GIT_OBJECT_NAME = /^(?:[0-9a-f]{40}|[0-9a-f]{64})$/;

function gitCommitId(value) {
    return typeof value === "string" && GIT_OBJECT_NAME.test(value) ? value : "";
}

async function recordCommit(url, summaryPath) {
    const response = await fetch(url);
    const body = JSON.parse(await response.text());
    const sha = gitCommitId(body.sha);
    if (sha) {
        appendFileSync(summaryPath, `commit ${sha}\n`);
    }
}

module.exports = { recordCommit };
