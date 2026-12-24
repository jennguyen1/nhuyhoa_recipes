import assert from 'node:assert/strict';
import fs from 'node:fs';
import path from 'node:path';
import { pathToFileURL } from 'node:url';

const modulePath = process.argv[2];
if (!modulePath) {
  throw new Error('Usage: node tests/check_parity.mjs <bundled-recipes-module-path>');
}

const { slugifyRecipeTitle, normalizeTag } = await import(
  pathToFileURL(path.resolve(modulePath)).href
);

const fixturePath = path.resolve(process.cwd(), 'tests', 'parity_cases.json');
const fixture = JSON.parse(fs.readFileSync(fixturePath, 'utf-8'));

for (const { input, expected } of fixture.slugify) {
  assert.equal(
    slugifyRecipeTitle(input),
    expected,
    `slugify mismatch for ${JSON.stringify(input)}`
  );
}

for (const { input, expected } of fixture.normalize_tag) {
  assert.equal(
    normalizeTag(input),
    expected,
    `normalize_tag mismatch for ${JSON.stringify(input)}`
  );
}

console.log(
  `Parity OK: ${fixture.slugify.length} slugify cases, ${fixture.normalize_tag.length} normalize_tag cases`
);
