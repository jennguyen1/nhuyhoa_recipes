import assert from 'node:assert/strict';
import path from 'node:path';
import { pathToFileURL } from 'node:url';

const modulePath = process.argv[2];
if (!modulePath) {
  throw new Error('Usage: node tests/check_search.mjs <bundled-search-module-path>');
}

const { parseSearchQuery, matchesSearchQuery } = await import(
  pathToFileURL(path.resolve(modulePath)).href
);

const parseCases = [
  {
    name: 'straight double quotes',
    input: '"fish sauce"',
    expected: { phrases: ['fish sauce'], words: [] },
  },
  {
    name: 'curly double quotes',
    input: '\u201cfish sauce\u201d',
    expected: { phrases: ['fish sauce'], words: [] },
  },
  {
    name: 'mixed curly and straight quotes with word',
    input: '\u201cfish sauce" tofu',
    expected: { phrases: ['fish sauce'], words: ['tofu'] },
  },
  {
    name: 'curly quoted phrase between words',
    input: 'garlic \u201cfish sauce\u201d lime',
    expected: { phrases: ['fish sauce'], words: ['garlic', 'lime'] },
  },
  {
    name: 'unclosed curly double quote',
    input: '\u201cfish sauce',
    expected: { phrases: ['fish sauce'], words: [] },
  },
];

for (const { name, input, expected } of parseCases) {
  assert.deepEqual(
    parseSearchQuery(input),
    expected,
    `parseSearchQuery mismatch for ${name}: ${JSON.stringify(input)}`
  );
}

const matchCases = [
  {
    name: 'unquoted words match across fields',
    text: 'catfish | soy sauce',
    query: 'fish sauce',
    expected: true,
  },
  {
    name: 'straight quoted phrase requires contiguous match',
    text: 'catfish | soy sauce',
    query: '"fish sauce"',
    expected: false,
  },
  {
    name: 'curly quoted phrase requires contiguous match',
    text: 'catfish | soy sauce',
    query: '\u201cfish sauce\u201d',
    expected: false,
  },
  {
    name: 'curly quoted phrase matches exact substring',
    text: 'pho | 2 tbsp fish sauce',
    query: '\u201cfish sauce\u201d',
    expected: true,
  },
];

for (const { name, text, query, expected } of matchCases) {
  assert.equal(
    matchesSearchQuery(text, query),
    expected,
    `matchesSearchQuery mismatch for ${name}`
  );
}

console.log(
  `Search OK: ${parseCases.length} parse cases, ${matchCases.length} match cases`
);
