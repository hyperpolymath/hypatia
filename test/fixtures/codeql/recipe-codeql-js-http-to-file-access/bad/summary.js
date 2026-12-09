// SPDX-License-Identifier: MPL-2.0
// Falsifier sample: CodeQL js/http-to-file-access MUST report this file.
// A value from an HTTP response is written to a file unchecked.
"use strict";

const { appendFileSync } = require("node:fs");

async function recordCommit(url, summaryPath) {
    const response = await fetch(url);
    const body = JSON.parse(await response.text());
    appendFileSync(summaryPath, `commit ${body.sha}\n`);
}

module.exports = { recordCommit };
