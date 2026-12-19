import { readFileSync } from 'node:fs';

const json = readFileSync('Assets/key-compositions.json');
const keyCompositions = JSON.parse(json);
const summary = {};

function sanitize(symbol) {
    const code = symbol.charCodeAt(0);

    return (code >= 0x0300 && code <= 0x036f) || (code >= 0x1dc4 && code <= 0x1dc9)
        ? '◌' + symbol
        : symbol;
}

function summarize(prefix, composedPrefix, keys) {
    for (const key of keys) {
        if (key.charCodeAt(0) > 127 && !key.startsWith(composedPrefix)) {
            continue;
        }

        const nextPrefix = (prefix ?? '') + key.substring(composedPrefix ? 1 : 0);
        const composedKey = keyCompositions[(composedPrefix ?? '') + key.substring(composedPrefix ? 1 : 0)];

        if (!(nextPrefix in summary) && nextPrefix.charCodeAt(0) <= 127) {
            summary[nextPrefix] = composedKey;
            
            const next = Object.getOwnPropertyNames(keyCompositions).filter(k => k.startsWith(composedKey));
            summarize(nextPrefix, composedKey, next);
        }
    }
}

summarize(null, null, Object.getOwnPropertyNames(keyCompositions));

for (const key of Object.getOwnPropertyNames(summary)) {
    console.log(`${key}\t=> ${sanitize(summary[key])}`);
}
