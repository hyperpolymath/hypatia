// SPDX-License-Identifier: MPL-2.0
// Falsifier sample: CodeQL js/file-system-race MUST NOT report this file.
// The recipe's fix: open once, fstat the descriptor, read through it, so the
// check and the read see the same file.
"use strict";

const { closeSync, fstatSync, openSync, readFileSync } = require("node:fs");

function loadEvidence(path) {
    let fd;
    try {
        fd = openSync(path, "r");
    } catch {
        return null;
    }
    try {
        if (!fstatSync(fd).isFile()) {
            return null;
        }
        return readFileSync(fd, "utf8");
    } finally {
        closeSync(fd);
    }
}

module.exports = { loadEvidence };
