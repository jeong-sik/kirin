// Prints test/intl_tables.ml: what Intl (ICU, CLDR) answers for the languages
// that lib/plural_rules.ml lists.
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
  return `    (${JSON.stringify(family)},\n     "${small.slice(0, 100)}\\\n      ${small.slice(100)}",\n     "${large}");`;
}

// {1 Output}

console.log(`(* Printed by test/print_intl_tables.js with ICU ${process.versions.icu}, CLDR ${process.versions.cldr}.
   Do not edit. *)

(* Languages with one rule; their categories for 0 to 199 (z zero, o one,
   t two, f few, m many, x other); and for [large_counts]. Every count from
   200 to 1000 has the category of 100 + its last two digits. *)
let large_counts = [ ${largeCounts.join('; ')} ]

let plurals =
  [
${pluralFamilies.map(pluralRow).join('\n')}
  ]`);
