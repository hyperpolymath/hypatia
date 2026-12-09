// SPDX-License-Identifier: MPL-2.0
// Falsifier sample: CodeQL js/file-system-race MUST report this file.
// The path is checked, then opened again by name: the file read need not be
// the file checked (CWE-367).
"use strict";

const { existsSync, readFileSync, statSync } = require("node:fs");

function loadEvidence(path) {
    if (!existsSync(path) || !statSync(path).isFile()) {
        return null;
    }
    return readFileSync(path, "utf8");
}

module.exports = { loadEvidence };
