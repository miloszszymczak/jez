import { readFileSync } from 'node:fs';

import starlight from '@astrojs/starlight';
import { defineConfig } from 'astro/config';
import linksValidator from 'starlight-links-validator';

const grammar = JSON.parse(readFileSync(new URL('../editors/vscode/syntaxes/jez.tmLanguage.json', import.meta.url), 'utf8'));

export default defineConfig({
  // GitHub Pages serves the site from here, so links in the pages start with `/jez/`.
  site: 'https://jez-lang.github.io',
  base: '/jez',
  redirects: { '/library/time-random-math': '/jez/library/random-math/' },
  integrations: [
    starlight({
      title: 'jez',
      description: 'The documentation of the jez programming language.',
      social: [{ icon: 'github', label: 'GitHub', href: 'https://github.com/jez-lang/jez' }],
      editLink: { baseUrl: 'https://github.com/jez-lang/jez/edit/main/docs/' },
      expressiveCode: { shiki: { langs: [grammar] } },
      plugins: [linksValidator()],
      sidebar: [
        {
          label: 'Start here',
          items: ['index', 'start/first-program', 'start/projects', 'start/packages', 'start/tests', 'start/editors', 'start/status'],
        },
        {
          label: 'Language',
          items: [
            'language/basics',
            'language/functions',
            'language/records-and-enums',
            'language/classes-and-traits',
            'language/services',
            'language/generics',
            'language/loops',
            'language/errors',
            'language/evaluation',
            'language/files-and-packages',
            'language/memory',
          ],
        },
        {
          label: 'Standard library',
          items: [
            'library/arrays',
            'library/strings',
            'library/decimal',
            'library/collections',
            'library/more-collections',
            'library/graphs',
            'library/datasets',
            'library/sketches',
            'library/files',
            'library/json',
            'library/yaml',
            'library/hocon',
            'library/avro',
            'library/concurrency',
            'library/streams',
            'library/network',
            'library/http',
            'library/sql',
            'library/sqlite-mysql',
            'library/time',
            'library/random-math',
          ],
        },
        // `sbt "Test/runMain jez.ApiSite"` writes these pages.
        { label: 'API', collapsed: true, items: [{ autogenerate: { directory: 'api', collapsed: true } }] },
      ],
    }),
  ],
});
