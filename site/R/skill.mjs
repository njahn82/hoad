// Writes the parts of the agent skill in skills/hoad-open-access/ that follow from the data
// viewer: its views (scripts/setup.sql) and its queries (references/queries.md). Run from
// the project root after a change of assets/viewer-sql.js or of the release in settings.R:
// node site/R/skill.mjs. check-viewer.mjs stops the build if the files are out of date.
import { readFileSync, writeFileSync } from 'node:fs';
import { definitions, countSql, listSql, VIEWS } from '../assets/viewer-sql.js';

const settings = readFileSync('site/R/settings.R', 'utf8');
const setting = (name) => new RegExp(`^${name} <- "?([^"\\s]+)`, 'm').exec(settings)[1];
const release = setting('data_release'), y0 = Number(setting('y0')), y1 = Number(setting('y1'));
const inProgress = Number(/so_far <- (\d+)/.exec(settings)?.[1] ?? 0), years = Array.from({ length: (inProgress || y1) - y0 + 1 }, (_, i) => y0 + i);
const all = { kind: 'articles', years, tables: ['institutions', 'agreement_names', 'openapc', 'openapc_agreements'], views: Object.keys(VIEWS) };

const examples = [
  ['Publishers in one year', { by: 'publisher', show: 'access', year: y1 }],
  ['One publisher over the years', { by: 'year', show: 'access', publisher: 'Wiley' }],
  ['A country: with and without an agreement', { by: 'publisher', show: 'agreements', country: 'Germany', year: y1 }, 'For the country, an article is eligible if the participating institution is there.'],
  ['Countries at one publisher', { by: 'country', show: 'agreements', publisher: 'Elsevier', year: y1 }],
  ['One institution', { by: 'publisher', show: 'agreements', institution: '01y9bpm73', year: y1 }, 'The ID is that of the University of Göttingen. If the institution has an entry in `part_of`, search `unit_ids` instead of `institution_ids`.'],
  ['Institutions in a country', { by: 'institution', show: 'access', country: 'Austria', year: y1 }],
  ['An agreement over the years', { by: 'year', show: 'access', agreement: 'wiley2019deal|wiley2024deal' }, 'Two consecutive agreements together.'],
  ['Institutions in an agreement', { by: 'institution', show: 'access', agreement: 'wiley2024deal', year: y1 }],
  ['One institution in an agreement', { sql: `-- Articles eligible through this institution, as on the agreement pages\nSELECT\n  year,\n  count(*) AS articles,\n  count(*) FILTER (access = 'hybrid open access') AS hybrid_open,\n  count(*) FILTER (access = 'fully open access') AS fully_open,\n  count(*) FILTER (access = 'subscription') AS subscription,\n  round(avg((access <> 'subscription')::INT), 4) AS share_open\nFROM article_participants\nWHERE agreement_id = 'els2023deal'\n  AND institution_id = '01y9bpm73'\n  AND in_crossref\nGROUP BY year\nORDER BY year;` }],
  ['Journals with eligible articles that are not open access', { by: 'journal', show: 'access', agreement: 'wiley2024deal', access: 'subscription', year: y1 }],
  ['Licences', { by: 'publisher', show: 'licences', year: y1, access: 'hybrid open access' }],
  ['Metadata in Crossref', { by: 'publisher', show: 'metadata', year: y1 }],
  ['Eligible articles and OpenAPC', { by: 'publisher', show: 'openapc', country: 'Germany', year: y1 - 1 }, `Institutions report late, so take a year before ${y1}.`],
  ['Institutions in an agreement and OpenAPC', { by: 'institution', show: 'openapc', agreement: 'els2023deal', year: y1 - 1 }],
];
const block = (sql) => `\`\`\`sql\n${sql}\n\`\`\``;
const some = { by: 'publisher', show: 'agreements', country: 'Germany', year: y1 };

export const files = {
  'scripts/setup.sql': `-- Data release ${release}. Last complete year: ${y1}${inProgress ? `. ${inProgress} is in progress` : ''}\n-- Written by site/R/skill.mjs. {data} is the folder or address of the files\n${definitions(all, (f) => `{data}/${f}`).join('\n')}\n`,
  'references/queries.md': `# Queries of the dashboard

Written by \`site/R/skill.mjs\` from the code of the Data viewer. Change the names, years and columns.

${examples.map(([title]) => `- ${title}`).join('\n')}
- The articles behind a number

${examples.map(([title, p, note]) => `## ${title}\n${note ? `\n${note}\n` : ''}\n${block(p.sql ?? countSql(p))}`).join('\n\n')}

## The articles behind a number

Keep the conditions of the count, add those of the row and of the column, and select the articles. Here: the number in \`hybrid_closed_eligible\` for Wiley in "A country: with and without an agreement".

${block(listSql(countSql(some), { publisher: 'Wiley' }, 'hybrid_closed_eligible'))}
`,
};
export const folder = 'skills/hoad-open-access/';
if (process.argv[1].endsWith('skill.mjs')) for (const [name, text] of Object.entries(files)) writeFileSync(folder + name, text);
