// Prints test/intl_tables.ml: the plural rules and the scripts of all languages
// that Intl (ICU, CLDR) knows, the digits of all currencies, and the formats of
// the languages that lib/locale_format.ml lists. It needs a minute of CPU time,
// because Intl has no list of these: the script asks for every possible code.
//
//   node test/print_intl_tables.js > test/intl_tables.ml

// {1 Plural rules}

const letters = { zero: 'z', one: 'o', two: 't', few: 'f', many: 'm', other: 'x' };

// Whole thousands count in Cornish, whole millions in Breton and in most
// Romance languages; the last two digits decide in all the others.
const largeCounts = [
  1_000, 1_100, 2_000, 9_999, 10_000, 20_000, 21_000, 30_000, 40_000, 50_000, 60_000, 80_000,
  100_000, 101_000, 200_000, 999_999, 1_000_000, 1_000_001, 1_000_002, 1_000_005, 1_000_011,
  1_000_100, 1_100_000, 1_500_000, 2_000_000, 1_000_000_000, 1_000_000_001, 3_000_000_000_000,
];

const alphabet = [...'abcdefghijklmnopqrstuvwxyz'];
const oneMoreLetter = (codes) => codes.flatMap((code) => alphabet.map((letter) => code + letter));
const twoLetters = oneMoreLetter(alphabet);
const threeLetters = oneMoreLetter(twoLetters);

// Intl answers under another name when it has no rule for this one.
const hasRule = (tag) => new Intl.PluralRules(tag).resolvedOptions().locale === tag;
const languages = [...twoLetters, ...threeLetters].filter(hasRule).sort();
const regions = twoLetters.map((code) => code.toUpperCase());
const languagesInRegions = languages.flatMap((language) =>
  regions.map((region) => `${language}-${region}`).filter(hasRule));

function categories(tag, counts) {
  const rules = new Intl.PluralRules(tag);
  return counts.map((n) => letters[rules.select(n)]).join('');
}

const range = (from, to) => Array.from({ length: to - from }, (_, i) => from + i);

function pluralRow(tag) {
  const small = categories(tag, range(0, 1000));
  // From 200 on, the last two digits decide. The test relies on it.
  if (range(200, 1000).some((n) => small[n] !== small[100 + (n % 100)]))
    throw new Error(`the table is too short for ${tag}`);
  return `"${small.slice(0, 100)}\\\n      ${small.slice(100, 200)}",\n     "${categories(tag, largeCounts)}"`;
}

// Tags with the same row, as [row, tags].
const pluralFamilies = Object.entries(
  Object.groupBy([...languages, ...languagesInRegions].sort(), pluralRow));

// The languages in which only fractions have this category.
const onlyForFractions = (category) =>
  languages.filter((language) =>
    new Intl.PluralRules(language).resolvedOptions().pluralCategories.includes(category) &&
    !pluralRow(language).includes(letters[category]));
const fractionCategories = Object.keys(letters)
  .map((category) => [category, onlyForFractions(category)])
  .filter(([, tags]) => tags.length > 0)
  .map(([category, tags]) => `${category} in ${tags.join(' ')}`);

// {1 Scripts}

const likelyScript = (tag) => new Intl.Locale(tag).maximize().script;
const isOwnName = (tag) => new Intl.Locale(tag).toString() === tag;

const hasTexts = (tag) => new Intl.NumberFormat(tag).resolvedOptions().locale === tag;

const named = (type, codes) => {
  const names = new Intl.DisplayNames('en', { type, fallback: 'none' });
  return codes.filter((code) => names.of(code) !== undefined);
};
// Intl reads an old code such as BU (Burma) as the new one. Those are left out.
const namedRegions = named('region', regions).filter((region) => isOwnName(`und-${region}`));
const namedScripts = named('script',
  oneMoreLetter(threeLetters).map((code) => code[0].toUpperCase() + code.slice(1)));

// The other scripts of a language, each with the regions that stand for it. CLDR
// also has texts in scripts that no region stands for.
function otherScripts(language) {
  const found = Object.groupBy(namedRegions, (region) => likelyScript(`${language}-${region}`));
  if (hasTexts(language))
    for (const script of namedScripts)
      if (hasTexts(`${language}-${script}`)) found[script] ??= [];
  delete found[likelyScript(language)];
  return Object.entries(found);
}

const undetermined = 'und';
const scriptRows = [...twoLetters, ...threeLetters]
  .filter((language) =>
    language !== undetermined && isOwnName(language) && likelyScript(language) !== undefined)
  .sort()
  .map((language) => [language, otherScripts(language)])
  .filter(([, others]) => others.length > 0)
  .map(([language, others]) => {
    const rows = others.map(([script, regions]) => `("${script}", "${regions.join(' ')}")`);
    return `    ("${language}", "${likelyScript(language)}", [ ${rows.join('; ')} ]);`;
  });

// {1 Numbers, money and dates}

const defaultDigits = 2;
const allCurrencies = threeLetters.map((code) => code.toUpperCase());
const digitsOf = (currency) =>
  new Intl.NumberFormat('en', { style: 'currency', currency }).resolvedOptions().maximumFractionDigits;
const currenciesByDigits = Object.entries(Object.groupBy(allCurrencies, digitsOf))
  .filter(([digits]) => Number(digits) !== defaultDigits);

// Locales with one format stand together. The script stops if Intl disagrees.
const formatFamilies = [
  'en en-US', 'ko ko-KR', 'ja ja-JP', 'zh zh-CN zh-Hans zh-Hans-CN', 'th th-TH', 'de de-DE',
  'es es-ES', 'it it-IT', 'pt pt-BR', 'nl nl-NL', 'vi vi-VN', 'fr fr-FR', 'ru ru-RU', 'uk uk-UA',
  'pl pl-PL', 'cs cs-CZ', 'sk sk-SK', 'ar',
];

const numbers = [0, 7, 0.25, 999.5, 1234.5, 12345.67, -1234567.891, 1e15, 1e-7];
const currencies = ['USD', 'EUR', 'GBP', 'JPY', 'KRW', 'CNY'];
// kirin has no symbol for these, so the reference has their code. They have two
// digits, none, three and four.
const currenciesByCode = ['PLN', 'HUF', 'KWD', 'CLF'];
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
    ...[...currencies, ...currenciesByCode].map((currency) => {
      const currencyDisplay = currenciesByCode.includes(currency) ? 'code' : 'symbol';
      const money = new Intl.NumberFormat(locale, { style: 'currency', currency, currencyDisplay });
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
const folded = (s, end = '') => s.replace(/(.{70,85}) /g, `$1${end}\n    `);
// A backslash joins the lines of an OCaml string without the blanks between.
const foldedText = (s) => folded(text(s), ' \\').replace(/\n    /g, '\n      ');
const list = (strings) => `[ ${strings.map(text).join('; ')} ]`;
const floats = (ns) => `[ ${ns.map((n) => (/[.e]/.test(`${n}`) ? `${n}` : `${n}.`)).join('; ')} ]`;

console.log(`(* Printed by test/print_intl_tables.js with ICU ${process.versions.icu}, CLDR ${process.versions.cldr}.
   Do not edit. *)

(* The ${languages.length} languages that Intl.PluralRules has rules for, and the regions with
   a rule of their own. Those with one rule stand together; then come their
   categories for 0 to 199 (z zero, o one, t two, f few, m many, x other); then
   those for [large_counts]. Every count from 200 to 999 has the category of
   100 + its last two digits.

   Only fractions have the category ${fractionCategories.join(', and ')}. *)
let large_counts =
  [ ${folded(largeCounts.join('; '))} ]

let plurals =
  [
${pluralFamilies.map(([row, tags]) => `    (${foldedText(tags.join(' '))},\n     ${row});`).join('\n')}
  ]

(* All regions, and the languages that are written in more than one script: the
   usual script, then the others with the regions that stand for them. *)
let regions =
  ${foldedText(namedRegions.join(' '))}

let scripts =
  [
${scriptRows.join('\n')}
  ]

(* The codes from AAA to ZZZ that do not have ${defaultDigits} digits after the point. *)
let currency_digits =
  [
${currenciesByDigits.map(([digits, codes]) => `    (${digits},\n     ${foldedText(codes.join(' '))});`).join('\n')}
  ]

(* Locales with one format; [numbers]; [amounts] in each of [currencies]; and
   [dates]. *)
let numbers = ${floats(numbers)}
let currencies = ${list([...currencies, ...currenciesByCode])}
let amounts = ${floats(amounts)}
let dates = [ ${dates.map(([year, month, day]) => `(${year}, ${month}, ${day})`).join('; ')} ]

let formats =
  [
${formatFamilies.map(formatRow).join('\n')}
  ]`);
