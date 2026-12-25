// Prints test/intl_tables.ml: what Intl (ICU, CLDR) answers for the languages
// that lib/plural_rules.ml and lib/locale_format.ml list.
//
//   node test/print_intl_tables.js > test/intl_tables.ml

// {1 Plural rules}

// Languages with one rule stand together. The script stops if Intl disagrees.
const pluralFamilies = [
  'bm bo dz id ig ii ja jv km ko lo ms my sg su th to vi wo yo zh',
  'af an az bg ce da de dv ee el en eo et eu fi fo fy gl ha hu ia io ka kk kl ks ku ky lb lg ' +
    'ml mn mr nb nd ne nl nn no nr ny om or os ps rm sc sd sn so sq ss st sv sw ta te tk tn tr ' +
    'ts ug ur uz ve vo xh yi',
  'ca es it pt-PT',
  'fr pt pt-AO pt-BR',
  'be ru uk',
  'pl',
  'cs sk',
  'ar',
];

const letters = { zero: 'z', one: 'o', two: 't', few: 'f', many: 'm', other: 'x' };
const largeCounts = [
  1_100, 9_999, 10_000, 100_000, 999_999, 1_000_000, 1_000_001, 1_000_002, 1_000_005, 1_000_011,
  1_000_100, 1_500_000, 2_000_000, 1_000_000_000, 1_000_000_001, 3_000_000_000_000,
];

function categories(language, counts) {
  const rules = new Intl.PluralRules(language);
  return counts.map((n) => letters[rules.select(n)]).join('');
}

const range = (from, to) => Array.from({ length: to - from }, (_, i) => from + i);

function pluralRow(family) {
  const languages = family.split(' ');
  const [small, large] = [range(0, 200), largeCounts].map((n) => categories(languages[0], n));
  for (const language of languages) {
    // From 200 on, the last two digits decide. The test relies on it.
    const all = categories(language, range(0, 1001));
    const repeated = range(0, 1001).map((n) => small[n < 200 ? n : 100 + (n % 100)]).join('');
    if (all !== repeated || categories(language, largeCounts) !== large)
      throw new Error(`${language} is not like ${languages[0]}`);
  }
  return `    (${text(family)},\n     "${small.slice(0, 100)}\\\n      ${small.slice(100)}",\n     "${large}");`;
}

// {1 Numbers, money and dates}

// Locales with one format stand together. The script stops if Intl disagrees.
const formatFamilies = [
  'en en-US', 'ko ko-KR', 'ja ja-JP', 'zh zh-CN zh-Hans zh-Hans-CN', 'th th-TH', 'de de-DE',
  'es es-ES', 'it it-IT', 'pt pt-BR', 'nl nl-NL', 'vi vi-VN', 'fr fr-FR', 'ru ru-RU', 'uk uk-UA',
  'pl pl-PL', 'cs cs-CZ', 'sk sk-SK', 'ar',
];

const numbers = [0, 7, 0.25, 999.5, 1234.5, 12345.67, -1234567.891, 1e15, 1e-7];
const currencies = ['USD', 'EUR', 'GBP', 'JPY', 'KRW', 'CNY'];
const amounts = [5, 1.005, -0.5, 1234.5, -98765.432];
// dateStyle "long" where it is written in digits, two-digit numbers elsewhere.
const longDates = ['ko', 'ja', 'zh'];
const dates = [[2024, 1, 5], [2026, 12, 25]];

function formats(locale) {
  const number = new Intl.NumberFormat(locale, { maximumFractionDigits: 20 });
  const date = new Intl.DateTimeFormat(locale, {
    timeZone: 'UTC',
    ...(longDates.includes(locale.slice(0, 2))
      ? { dateStyle: 'long' }
      : { year: 'numeric', month: '2-digit', day: '2-digit' }),
  });
  return [
    numbers.map((n) => number.format(n)),
    ...currencies.map((currency) => {
      const money = new Intl.NumberFormat(locale, { style: 'currency', currency });
      return amounts.map((n) => money.format(n));
    }),
    dates.map(([year, month, day]) => date.format(new Date(Date.UTC(year, month - 1, day)))),
  ];
}

function formatRow(family) {
  const locales = family.split(' ');
  const rows = formats(locales[0]);
  for (const locale of locales)
    if (JSON.stringify(formats(locale)) !== JSON.stringify(rows))
      throw new Error(`${locale} is not like ${locales[0]}`);
  const [numberRow, ...rest] = rows.map(list);
  const dateRow = rest.pop();
  const moneyRows = rest.map((row) => `       ${row};`).join('\n');
  return `    (${text(family)},\n     ${numberRow},\n     [\n${moneyRows}\n     ],\n     ${dateRow});`;
}

// {1 Output}

// An OCaml string in which spaces and marks that cannot be seen are written out.
const text = (s) =>
  JSON.stringify(s).replace(/[\u0080-\u00a0\u200b-\u200f\u2028-\u202f]/g, (c) => `\\u{${c.charCodeAt(0).toString(16)}}`);
const list = (strings) => `[ ${strings.map(text).join('; ')} ]`;
const floats = (ns) => `[ ${ns.map((n) => (/[.e]/.test(`${n}`) ? `${n}` : `${n}.`)).join('; ')} ]`;

console.log(`(* Printed by test/print_intl_tables.js with ICU ${process.versions.icu}, CLDR ${process.versions.cldr}.
   Do not edit. *)

(* Languages with one rule; their categories for 0 to 199 (z zero, o one,
   t two, f few, m many, x other); and for [large_counts]. Every count from
   200 to 1000 has the category of 100 + its last two digits. *)
let large_counts =
  [ ${largeCounts.join('; ')} ]

let plurals =
  [
${pluralFamilies.map(pluralRow).join('\n')}
  ]

(* Locales with one format; [numbers]; [amounts] in each of [currencies]; and
   [dates]. *)
let numbers = ${floats(numbers)}
let currencies = ${list(currencies)}
let amounts = ${floats(amounts)}
let dates = [ ${dates.map(([year, month, day]) => `(${year}, ${month}, ${day})`).join('; ')} ]

let formats =
  [
${formatFamilies.map(formatRow).join('\n')}
  ]`);
