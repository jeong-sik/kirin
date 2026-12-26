(* Printed by test/print_intl_tables.js with ICU 78.3, CLDR 48.0.
   Do not edit. *)

(* The 217 languages that Intl.PluralRules has rules for, and the regions with
   a rule of their own. Those with one rule stand together; then come their
   categories for 0 to 199 (z zero, o one, t two, f few, m many, x other); then
   those for [large_counts]. Every count from 200 to 999 has the category of
   100 + its last two digits.

   Only fractions have the category many in cs gv lt sgs sk, and other in be pl ru uk. *)
let large_counts =
  [ 1000; 1100; 2000; 9999; 10000; 20000; 21000; 30000; 40000; 50000; 60000; 80000;
    100000; 101000; 200000; 999999; 1000000; 1000001; 1000002; 1000005; 1000011; 1000100;
    1100000; 1500000; 2000000; 1000000000; 1000000001; 3000000000000 ]

let plurals =
  [
    ("af an asa ast az bal bem bez bg brx ce cgg chr ckb da de dv ee el en eo et eu fi fo \
      fur fy gl gsw ha haw hu ia ie io jgo jmc ka kaj kcg kk kkj kl ks ksb ku ky lb lg lij \
      mas mgo ml mn mr nah nb nd ne nl nn nnh no nr ny nyn om or os pap ps rm rof rwk saq \
      sc sd sdh seh sn so sq ss ssy st sv sw syr ta te teo tig tk tn tr ts ug ur uz ve vo \
      vun wae xh xog yi",
     "xoxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxx\
      xxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxx",
     "xxxxxxxxxxxxxxxxxxxxxxxxxxxx");
    ("ak am as bho bn csw doi fa ff gu guw hi hy kab kn kok ln mg nso pa pcm si ti wa \
      zu",
     "ooxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxx\
      xxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxx",
     "xxxxxxxxxxxxxxxxxxxxxxxxxxxx");
    ("ar ars",
     "zotffffffffmmmmmmmmmmmmmmmmmmmmmmmmmmmmmmmmmmmmmmmmmmmmmmmmmmmmmmmmmmmmmmmmmmmmmmmmmmmmmmmmmmmmmmmmm\
      xxxffffffffmmmmmmmmmmmmmmmmmmmmmmmmmmmmmmmmmmmmmmmmmmmmmmmmmmmmmmmmmmmmmmmmmmmmmmmmmmmmmmmmmmmmmmmmm",
     "xxxmxxxxxxxxxxxmxxxfmxxxxxxx");
    ("be ru uk",
     "mofffmmmmmmmmmmmmmmmmofffmmmmmmofffmmmmmmofffmmmmmmofffmmmmmmofffmmmmmmofffmmmmmmofffmmmmmmofffmmmmm\
      mofffmmmmmmmmmmmmmmmmofffmmmmmmofffmmmmmmofffmmmmmmofffmmmmmmofffmmmmmmofffmmmmmmofffmmmmmmofffmmmmm",
     "mmmmmmmmmmmmmmmmmofmmmmmmmom");
    ("blo cv ksh lag",
     "zoxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxx\
      xxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxx",
     "xxxxxxxxxxxxxxxxxxxxxxxxxxxx");
    ("bm bo dz hnj id ig ii ja jbo jv kde kea km ko lkt lo ms my nqo osa sah ses sg su th \
      to tpi vi wo yo yue zh",
     "xxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxx\
      xxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxx",
     "xxxxxxxxxxxxxxxxxxxxxxxxxxxx");
    ("br",
     "xotffxxxxfxxxxxxxxxxxotffxxxxfxotffxxxxfxotffxxxxfxotffxxxxfxotffxxxxfxxxxxxxxxxxotffxxxxfxxxxxxxxxx\
      xotffxxxxfxxxxxxxxxxxotffxxxxfxotffxxxxfxotffxxxxfxotffxxxxfxotffxxxxfxxxxxxxxxxxotffxxxxfxxxxxxxxxx",
     "xxxxxxxxxxxxxxxxmotxxxxxmmom");
    ("bs hr sr",
     "xofffxxxxxxxxxxxxxxxxofffxxxxxxofffxxxxxxofffxxxxxxofffxxxxxxofffxxxxxxofffxxxxxxofffxxxxxxofffxxxxx\
      xofffxxxxxxxxxxxxxxxxofffxxxxxxofffxxxxxxofffxxxxxxofffxxxxxxofffxxxxxxofffxxxxxxofffxxxxxxofffxxxxx",
     "xxxxxxxxxxxxxxxxxofxxxxxxxox");
    ("ca es it lld pt-PT scn vec",
     "xoxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxx\
      xxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxx",
     "xxxxxxxxxxxxxxxxmxxxxxxxmmxm");
    ("ceb fil",
     "ooooxoxooxooooxoxooxooooxoxooxooooxoxooxooooxoxooxooooxoxooxooooxoxooxooooxoxooxooooxoxooxooooxoxoox\
      ooooxoxooxooooxoxooxooooxoxooxooooxoxooxooooxoxooxooooxoxooxooooxoxooxooooxoxooxooooxoxooxooooxoxoox",
     "oooxoooooooooooxoooooooooooo");
    ("cs sk",
     "xofffxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxx\
      xxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxx",
     "xxxxxxxxxxxxxxxxxxxxxxxxxxxx");
    ("cy",
     "zotfxxmxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxx\
      xxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxx",
     "xxxxxxxxxxxxxxxxxxxxxxxxxxxx");
    ("dsb hsb sl",
     "xotffxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxx\
      xotffxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxx",
     "xxxxxxxxxxxxxxxxxotxxxxxxxox");
    ("fr pt",
     "ooxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxx\
      xxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxx",
     "xxxxxxxxxxxxxxxxmxxxxxxxmmxm");
    ("ga",
     "xotffffmmmmxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxx\
      xxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxx",
     "xxxxxxxxxxxxxxxxxxxxxxxxxxxx");
    ("gd",
     "xotffffffffotfffffffxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxx\
      xxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxx",
     "xxxxxxxxxxxxxxxxxxxxxxxxxxxx");
    ("gv",
     "fotxxxxxxxxotxxxxxxxfotxxxxxxxxotxxxxxxxfotxxxxxxxxotxxxxxxxfotxxxxxxxxotxxxxxxxfotxxxxxxxxotxxxxxxx\
      fotxxxxxxxxotxxxxxxxfotxxxxxxxxotxxxxxxxfotxxxxxxxxotxxxxxxxfotxxxxxxxxotxxxxxxxfotxxxxxxxxotxxxxxxx",
     "fffxfffffffffffxfotxofffffof");
    ("he iu naq sat se sma smi smj smn sms",
     "xotxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxx\
      xxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxx",
     "xxxxxxxxxxxxxxxxxxxxxxxxxxxx");
    ("is mk",
     "xoxxxxxxxxxxxxxxxxxxxoxxxxxxxxxoxxxxxxxxxoxxxxxxxxxoxxxxxxxxxoxxxxxxxxxoxxxxxxxxxoxxxxxxxxxoxxxxxxxx\
      xoxxxxxxxxxxxxxxxxxxxoxxxxxxxxxoxxxxxxxxxoxxxxxxxxxoxxxxxxxxxoxxxxxxxxxoxxxxxxxxxoxxxxxxxxxoxxxxxxxx",
     "xxxxxxxxxxxxxxxxxoxxxxxxxxox");
    ("kw",
     "zotfxxxxxxxxxxxxxxxxxmtfxxxxxxxxxxxxxxxxxmtfxxxxxxxxxxxxxxxxxmtfxxxxxxxxxxxxxxxxxmtfxxxxxxxxxxxxxxxx\
      xmtfxxxxxxxxxxxxxxxxxmtfxxxxxxxxxxxxxxxxxmtfxxxxxxxxxxxxxxxxxmtfxxxxxxxxxxxxxxxxxmtfxxxxxxxxxxxxxxxx",
     "txtxttxxtxttttxxxmtxxxtxxxmx");
    ("lt",
     "xoffffffffxxxxxxxxxxxoffffffffxoffffffffxoffffffffxoffffffffxoffffffffxoffffffffxoffffffffxoffffffff\
      xoffffffffxxxxxxxxxxxoffffffffxoffffffffxoffffffffxoffffffffxoffffffffxoffffffffxoffffffffxoffffffff",
     "xxxfxxxxxxxxxxxfxoffxxxxxxox");
    ("lv prg",
     "zoxxxxxxxxzzzzzzzzzzzoxxxxxxxxzoxxxxxxxxzoxxxxxxxxzoxxxxxxxxzoxxxxxxxxzoxxxxxxxxzoxxxxxxxxzoxxxxxxxx\
      zoxxxxxxxxzzzzzzzzzzzoxxxxxxxxzoxxxxxxxxzoxxxxxxxxzoxxxxxxxxzoxxxxxxxxzoxxxxxxxxzoxxxxxxxxzoxxxxxxxx",
     "zzzxzzzzzzzzzzzxzoxxzzzzzzoz");
    ("mt",
     "fotffffffffmmmmmmmmmxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxx\
      xxxffffffffmmmmmmmmmxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxx",
     "xxxxxxxxxxxxxxxxxxxfmxxxxxxx");
    ("pl",
     "mofffmmmmmmmmmmmmmmmmmfffmmmmmmmfffmmmmmmmfffmmmmmmmfffmmmmmmmfffmmmmmmmfffmmmmmmmfffmmmmmmmfffmmmmm\
      mmfffmmmmmmmmmmmmmmmmmfffmmmmmmmfffmmmmmmmfffmmmmmmmfffmmmmmmmfffmmmmmmmfffmmmmmmmfffmmmmmmmfffmmmmm",
     "mmmmmmmmmmmmmmmmmmfmmmmmmmmm");
    ("ro",
     "foffffffffffffffffffxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxx\
      xfffffffffffffffffffxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxx",
     "xxxxxxxxxxxxxxxxxffffxxxxxfx");
    ("sgs",
     "xotfffffffxxxxxxxxxxxoffffffffxoffffffffxoffffffffxoffffffffxoffffffffxoffffffffxoffffffffxoffffffff\
      xoffffffffxxxxxxxxxxxoffffffffxoffffffffxoffffffffxoffffffffxoffffffffxoffffffffxoffffffffxoffffffff",
     "xxxfxxxxxxxxxxxfxoffxxxxxxox");
    ("shi",
     "oofffffffffxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxx\
      xxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxx",
     "xxxxxxxxxxxxxxxxxxxxxxxxxxxx");
    ("tzm",
     "ooxxxxxxxxxooooooooooooooooooooooooooooooooooooooooooooooooooooooooooooooooooooooooooooooooooooooooo\
      xxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxx",
     "xxxxxxxxxxxxxxxxxxxxxxxxxxxx");
  ]

(* All regions, and the languages that are written in more than one script: the
   usual script, then the others with the regions that stand for them. *)
let regions =
  "AC AD AE AF AG AI AL AM AO AQ AR AS AT AU AW AX AZ BA BB BD BE BF BG BH BI BJ BL BM \
      BN BO BQ BR BS BT BV BW BY BZ CA CC CD CF CG CH CI CK CL CM CN CO CP CQ CR CU CV CW \
      CX CY CZ DE DG DJ DK DM DO DZ EA EC EE EG EH ER ES ET EU EZ FI FJ FK FM FO FR GA GB \
      GD GE GF GG GH GI GL GM GN GP GQ GR GS GT GU GW GY HK HM HN HR HT HU IC ID IE IL IM \
      IN IO IQ IR IS IT JE JM JO JP KE KG KH KI KM KN KP KR KW KY KZ LA LB LC LI LK LR LS \
      LT LU LV LY MA MC MD ME MF MG MH MK ML MM MN MO MP MQ MR MS MT MU MV MW MX MY MZ NA \
      NC NE NF NG NI NL NO NP NR NU NZ OM PA PE PF PG PH PK PL PM PN PR PS PT PW PY QA QO \
      RE RO RS RU RW SA SB SC SD SE SG SH SI SJ SK SL SM SN SO SR SS ST SV SX SY SZ TA TC \
      TD TF TG TH TJ TK TL TM TN TO TR TT TV TW TZ UA UG UM UN US UY UZ VA VC VE VG VI VN \
      VU WF WS XA XB XK YE YT ZA ZM ZW ZZ"

let scripts =
  [
    ("abq", "Cyrl", [ ("Latn", "TR") ]);
    ("az", "Latn", [ ("Arab", "IQ IR"); ("Cyrl", "RU") ]);
    ("bs", "Latn", [ ("Cyrl", "") ]);
    ("ff", "Latn", [ ("Adlm", "") ]);
    ("ha", "Latn", [ ("Arab", "CM SD") ]);
    ("hak", "Hans", [ ("Hant", "TW") ]);
    ("hi", "Deva", [ ("Latn", "") ]);
    ("kk", "Cyrl", [ ("Arab", "AF CN IR MN") ]);
    ("kok", "Deva", [ ("Latn", "") ]);
    ("ks", "Arab", [ ("Deva", "") ]);
    ("ku", "Latn", [ ("Cyrl", "AM AZ GE TM"); ("Arab", "IQ IR LB") ]);
    ("kxv", "Latn", [ ("Deva", ""); ("Orya", ""); ("Telu", "") ]);
    ("ky", "Cyrl", [ ("Arab", "CN"); ("Latn", "TR") ]);
    ("lzz", "Latn", [ ("Geor", "GE") ]);
    ("mey", "Arab", [ ("Latn", "SN") ]);
    ("mn", "Cyrl", [ ("Mong", "CN") ]);
    ("ms", "Latn", [ ("Arab", "CC") ]);
    ("nan", "Hans", [ ("Hant", "MO TW") ]);
    ("pa", "Guru", [ ("Arab", "PK") ]);
    ("pi", "Latn", [ ("Deva", "IN"); ("Sinh", "LK"); ("Mymr", "MM"); ("Thai", "TH") ]);
    ("pnt", "Grek", [ ("Cyrl", "RU"); ("Latn", "TR") ]);
    ("sd", "Arab", [ ("Deva", "IN") ]);
    ("shi", "Tfng", [ ("Latn", "") ]);
    ("sr", "Cyrl", [ ("Latn", "ME RO TR") ]);
    ("stu", "Lana", [ ("Tale", "CN") ]);
    ("tg", "Cyrl", [ ("Arab", "PK") ]);
    ("ug", "Arab", [ ("Cyrl", "KZ MN") ]);
    ("unr", "Beng", [ ("Deva", "NP") ]);
    ("uz", "Latn", [ ("Arab", "AF"); ("Cyrl", "CN") ]);
    ("vai", "Vaii", [ ("Latn", "") ]);
    ("yue", "Hant", [ ("Hans", "CN") ]);
    ("zh", "Hans", [ ("Hant", "AU BN GB GF HK ID MO PA PF PH SR TH TW US VN") ]);
  ]

(* The codes from AAA to ZZZ that do not have 2 digits after the point. *)
let currency_digits =
  [
    (0,
     "ADP AFN ALL BIF BYR CLP COP DJF ESP GNF HUF IDR IQD IRR ISK ITL JPY KMF KPW KRW LAK \
      LBP LUF MGA MGF MMK MRO PKR PYG RWF SLL SOS STD SYP TMM TRL UGX UYI VND VUV XAF XOF \
      XPF YER ZMK ZWD");
    (3,
     "BHD JOD KWD LYD OMR TND");
    (4,
     "CLF UYW");
  ]

(* Locales with one format; [numbers]; [amounts] in each of [currencies]; and
   [dates]. *)
let numbers = [ 0.; 7.; 0.25; 999.5; 1234.5; 12345.67; -1234567.891; 1000000000000000.; 1e-7 ]
let currencies = [ "USD"; "EUR"; "GBP"; "JPY"; "KRW"; "CNY"; "PLN"; "HUF"; "KWD"; "CLF" ]
let amounts = [ 5.; 1.005; -0.5; 1234.5; -98765.432 ]
let dates = [ (2024, 1, 5); (2026, 12, 25) ]

let formats =
  [
    ("en en-US",
     [ "0"; "7"; "0.25"; "999.5"; "1,234.5"; "12,345.67"; "-1,234,567.891"; "1,000,000,000,000,000"; "0.0000001" ],
     [
       [ "$5.00"; "$1.01"; "-$0.50"; "$1,234.50"; "-$98,765.43" ];
       [ "€5.00"; "€1.01"; "-€0.50"; "€1,234.50"; "-€98,765.43" ];
       [ "£5.00"; "£1.01"; "-£0.50"; "£1,234.50"; "-£98,765.43" ];
       [ "¥5"; "¥1"; "-¥1"; "¥1,235"; "-¥98,765" ];
       [ "₩5"; "₩1"; "-₩1"; "₩1,235"; "-₩98,765" ];
       [ "CN¥5.00"; "CN¥1.01"; "-CN¥0.50"; "CN¥1,234.50"; "-CN¥98,765.43" ];
       [ "PLN\u{a0}5.00"; "PLN\u{a0}1.01"; "-PLN\u{a0}0.50"; "PLN\u{a0}1,234.50"; "-PLN\u{a0}98,765.43" ];
       [ "HUF\u{a0}5"; "HUF\u{a0}1"; "-HUF\u{a0}1"; "HUF\u{a0}1,235"; "-HUF\u{a0}98,765" ];
       [ "KWD\u{a0}5.000"; "KWD\u{a0}1.005"; "-KWD\u{a0}0.500"; "KWD\u{a0}1,234.500"; "-KWD\u{a0}98,765.432" ];
       [ "CLF\u{a0}5.0000"; "CLF\u{a0}1.0050"; "-CLF\u{a0}0.5000"; "CLF\u{a0}1,234.5000"; "-CLF\u{a0}98,765.4320" ];
     ],
     [ "01/05/2024"; "12/25/2026" ]);
    ("ko ko-KR",
     [ "0"; "7"; "0.25"; "999.5"; "1,234.5"; "12,345.67"; "-1,234,567.891"; "1,000,000,000,000,000"; "0.0000001" ],
     [
       [ "US$5.00"; "US$1.01"; "-US$0.50"; "US$1,234.50"; "-US$98,765.43" ];
       [ "€5.00"; "€1.01"; "-€0.50"; "€1,234.50"; "-€98,765.43" ];
       [ "£5.00"; "£1.01"; "-£0.50"; "£1,234.50"; "-£98,765.43" ];
       [ "JP¥5"; "JP¥1"; "-JP¥1"; "JP¥1,235"; "-JP¥98,765" ];
       [ "₩5"; "₩1"; "-₩1"; "₩1,235"; "-₩98,765" ];
       [ "CN¥5.00"; "CN¥1.01"; "-CN¥0.50"; "CN¥1,234.50"; "-CN¥98,765.43" ];
       [ "PLN\u{a0}5.00"; "PLN\u{a0}1.01"; "-PLN\u{a0}0.50"; "PLN\u{a0}1,234.50"; "-PLN\u{a0}98,765.43" ];
       [ "HUF\u{a0}5"; "HUF\u{a0}1"; "-HUF\u{a0}1"; "HUF\u{a0}1,235"; "-HUF\u{a0}98,765" ];
       [ "KWD\u{a0}5.000"; "KWD\u{a0}1.005"; "-KWD\u{a0}0.500"; "KWD\u{a0}1,234.500"; "-KWD\u{a0}98,765.432" ];
       [ "CLF\u{a0}5.0000"; "CLF\u{a0}1.0050"; "-CLF\u{a0}0.5000"; "CLF\u{a0}1,234.5000"; "-CLF\u{a0}98,765.4320" ];
     ],
     [ "2024년 1월 5일"; "2026년 12월 25일" ]);
    ("ja ja-JP",
     [ "0"; "7"; "0.25"; "999.5"; "1,234.5"; "12,345.67"; "-1,234,567.891"; "1,000,000,000,000,000"; "0.0000001" ],
     [
       [ "$5.00"; "$1.01"; "-$0.50"; "$1,234.50"; "-$98,765.43" ];
       [ "€5.00"; "€1.01"; "-€0.50"; "€1,234.50"; "-€98,765.43" ];
       [ "£5.00"; "£1.01"; "-£0.50"; "£1,234.50"; "-£98,765.43" ];
       [ "￥5"; "￥1"; "-￥1"; "￥1,235"; "-￥98,765" ];
       [ "₩5"; "₩1"; "-₩1"; "₩1,235"; "-₩98,765" ];
       [ "元\u{a0}5.00"; "元\u{a0}1.01"; "-元\u{a0}0.50"; "元\u{a0}1,234.50"; "-元\u{a0}98,765.43" ];
       [ "PLN\u{a0}5.00"; "PLN\u{a0}1.01"; "-PLN\u{a0}0.50"; "PLN\u{a0}1,234.50"; "-PLN\u{a0}98,765.43" ];
       [ "HUF\u{a0}5"; "HUF\u{a0}1"; "-HUF\u{a0}1"; "HUF\u{a0}1,235"; "-HUF\u{a0}98,765" ];
       [ "KWD\u{a0}5.000"; "KWD\u{a0}1.005"; "-KWD\u{a0}0.500"; "KWD\u{a0}1,234.500"; "-KWD\u{a0}98,765.432" ];
       [ "CLF\u{a0}5.0000"; "CLF\u{a0}1.0050"; "-CLF\u{a0}0.5000"; "CLF\u{a0}1,234.5000"; "-CLF\u{a0}98,765.4320" ];
     ],
     [ "2024年1月5日"; "2026年12月25日" ]);
    ("zh zh-CN zh-Hans zh-Hans-CN",
     [ "0"; "7"; "0.25"; "999.5"; "1,234.5"; "12,345.67"; "-1,234,567.891"; "1,000,000,000,000,000"; "0.0000001" ],
     [
       [ "US$5.00"; "US$1.01"; "-US$0.50"; "US$1,234.50"; "-US$98,765.43" ];
       [ "€5.00"; "€1.01"; "-€0.50"; "€1,234.50"; "-€98,765.43" ];
       [ "£5.00"; "£1.01"; "-£0.50"; "£1,234.50"; "-£98,765.43" ];
       [ "JP¥5"; "JP¥1"; "-JP¥1"; "JP¥1,235"; "-JP¥98,765" ];
       [ "₩5"; "₩1"; "-₩1"; "₩1,235"; "-₩98,765" ];
       [ "¥5.00"; "¥1.01"; "-¥0.50"; "¥1,234.50"; "-¥98,765.43" ];
       [ "PLN\u{a0}5.00"; "PLN\u{a0}1.01"; "-PLN\u{a0}0.50"; "PLN\u{a0}1,234.50"; "-PLN\u{a0}98,765.43" ];
       [ "HUF\u{a0}5"; "HUF\u{a0}1"; "-HUF\u{a0}1"; "HUF\u{a0}1,235"; "-HUF\u{a0}98,765" ];
       [ "KWD\u{a0}5.000"; "KWD\u{a0}1.005"; "-KWD\u{a0}0.500"; "KWD\u{a0}1,234.500"; "-KWD\u{a0}98,765.432" ];
       [ "CLF\u{a0}5.0000"; "CLF\u{a0}1.0050"; "-CLF\u{a0}0.5000"; "CLF\u{a0}1,234.5000"; "-CLF\u{a0}98,765.4320" ];
     ],
     [ "2024年1月5日"; "2026年12月25日" ]);
    ("th th-TH",
     [ "0"; "7"; "0.25"; "999.5"; "1,234.5"; "12,345.67"; "-1,234,567.891"; "1,000,000,000,000,000"; "0.0000001" ],
     [
       [ "US$5.00"; "US$1.01"; "-US$0.50"; "US$1,234.50"; "-US$98,765.43" ];
       [ "€5.00"; "€1.01"; "-€0.50"; "€1,234.50"; "-€98,765.43" ];
       [ "£5.00"; "£1.01"; "-£0.50"; "£1,234.50"; "-£98,765.43" ];
       [ "¥5"; "¥1"; "-¥1"; "¥1,235"; "-¥98,765" ];
       [ "₩5"; "₩1"; "-₩1"; "₩1,235"; "-₩98,765" ];
       [ "CN¥5.00"; "CN¥1.01"; "-CN¥0.50"; "CN¥1,234.50"; "-CN¥98,765.43" ];
       [ "PLN\u{a0}5.00"; "PLN\u{a0}1.01"; "-PLN\u{a0}0.50"; "PLN\u{a0}1,234.50"; "-PLN\u{a0}98,765.43" ];
       [ "HUF\u{a0}5"; "HUF\u{a0}1"; "-HUF\u{a0}1"; "HUF\u{a0}1,235"; "-HUF\u{a0}98,765" ];
       [ "KWD\u{a0}5.000"; "KWD\u{a0}1.005"; "-KWD\u{a0}0.500"; "KWD\u{a0}1,234.500"; "-KWD\u{a0}98,765.432" ];
       [ "CLF\u{a0}5.0000"; "CLF\u{a0}1.0050"; "-CLF\u{a0}0.5000"; "CLF\u{a0}1,234.5000"; "-CLF\u{a0}98,765.4320" ];
     ],
     [ "05/01/2567"; "25/12/2569" ]);
    ("de de-DE",
     [ "0"; "7"; "0,25"; "999,5"; "1.234,5"; "12.345,67"; "-1.234.567,891"; "1.000.000.000.000.000"; "0,0000001" ],
     [
       [ "5,00\u{a0}$"; "1,01\u{a0}$"; "-0,50\u{a0}$"; "1.234,50\u{a0}$"; "-98.765,43\u{a0}$" ];
       [ "5,00\u{a0}€"; "1,01\u{a0}€"; "-0,50\u{a0}€"; "1.234,50\u{a0}€"; "-98.765,43\u{a0}€" ];
       [ "5,00\u{a0}£"; "1,01\u{a0}£"; "-0,50\u{a0}£"; "1.234,50\u{a0}£"; "-98.765,43\u{a0}£" ];
       [ "5\u{a0}¥"; "1\u{a0}¥"; "-1\u{a0}¥"; "1.235\u{a0}¥"; "-98.765\u{a0}¥" ];
       [ "5\u{a0}₩"; "1\u{a0}₩"; "-1\u{a0}₩"; "1.235\u{a0}₩"; "-98.765\u{a0}₩" ];
       [ "5,00\u{a0}CN¥"; "1,01\u{a0}CN¥"; "-0,50\u{a0}CN¥"; "1.234,50\u{a0}CN¥"; "-98.765,43\u{a0}CN¥" ];
       [ "5,00\u{a0}PLN"; "1,01\u{a0}PLN"; "-0,50\u{a0}PLN"; "1.234,50\u{a0}PLN"; "-98.765,43\u{a0}PLN" ];
       [ "5\u{a0}HUF"; "1\u{a0}HUF"; "-1\u{a0}HUF"; "1.235\u{a0}HUF"; "-98.765\u{a0}HUF" ];
       [ "5,000\u{a0}KWD"; "1,005\u{a0}KWD"; "-0,500\u{a0}KWD"; "1.234,500\u{a0}KWD"; "-98.765,432\u{a0}KWD" ];
       [ "5,0000\u{a0}CLF"; "1,0050\u{a0}CLF"; "-0,5000\u{a0}CLF"; "1.234,5000\u{a0}CLF"; "-98.765,4320\u{a0}CLF" ];
     ],
     [ "05.01.2024"; "25.12.2026" ]);
    ("es es-ES",
     [ "0"; "7"; "0,25"; "999,5"; "1234,5"; "12.345,67"; "-1.234.567,891"; "1.000.000.000.000.000"; "0,0000001" ],
     [
       [ "5,00\u{a0}US$"; "1,01\u{a0}US$"; "-0,50\u{a0}US$"; "1234,50\u{a0}US$"; "-98.765,43\u{a0}US$" ];
       [ "5,00\u{a0}€"; "1,01\u{a0}€"; "-0,50\u{a0}€"; "1234,50\u{a0}€"; "-98.765,43\u{a0}€" ];
       [ "5,00\u{a0}GBP"; "1,01\u{a0}GBP"; "-0,50\u{a0}GBP"; "1234,50\u{a0}GBP"; "-98.765,43\u{a0}GBP" ];
       [ "5\u{a0}JPY"; "1\u{a0}JPY"; "-1\u{a0}JPY"; "1235\u{a0}JPY"; "-98.765\u{a0}JPY" ];
       [ "5\u{a0}KRW"; "1\u{a0}KRW"; "-1\u{a0}KRW"; "1235\u{a0}KRW"; "-98.765\u{a0}KRW" ];
       [ "5,00\u{a0}CNY"; "1,01\u{a0}CNY"; "-0,50\u{a0}CNY"; "1234,50\u{a0}CNY"; "-98.765,43\u{a0}CNY" ];
       [ "5,00\u{a0}PLN"; "1,01\u{a0}PLN"; "-0,50\u{a0}PLN"; "1234,50\u{a0}PLN"; "-98.765,43\u{a0}PLN" ];
       [ "5\u{a0}HUF"; "1\u{a0}HUF"; "-1\u{a0}HUF"; "1235\u{a0}HUF"; "-98.765\u{a0}HUF" ];
       [ "5,000\u{a0}KWD"; "1,005\u{a0}KWD"; "-0,500\u{a0}KWD"; "1234,500\u{a0}KWD"; "-98.765,432\u{a0}KWD" ];
       [ "5,0000\u{a0}CLF"; "1,0050\u{a0}CLF"; "-0,5000\u{a0}CLF"; "1234,5000\u{a0}CLF"; "-98.765,4320\u{a0}CLF" ];
     ],
     [ "05/01/2024"; "25/12/2026" ]);
    ("it it-IT",
     [ "0"; "7"; "0,25"; "999,5"; "1234,5"; "12.345,67"; "-1.234.567,891"; "1.000.000.000.000.000"; "0,0000001" ],
     [
       [ "5,00\u{a0}USD"; "1,01\u{a0}USD"; "-0,50\u{a0}USD"; "1234,50\u{a0}USD"; "-98.765,43\u{a0}USD" ];
       [ "5,00\u{a0}€"; "1,01\u{a0}€"; "-0,50\u{a0}€"; "1234,50\u{a0}€"; "-98.765,43\u{a0}€" ];
       [ "5,00\u{a0}£"; "1,01\u{a0}£"; "-0,50\u{a0}£"; "1234,50\u{a0}£"; "-98.765,43\u{a0}£" ];
       [ "5\u{a0}JPY"; "1\u{a0}JPY"; "-1\u{a0}JPY"; "1235\u{a0}JPY"; "-98.765\u{a0}JPY" ];
       [ "5\u{a0}KRW"; "1\u{a0}KRW"; "-1\u{a0}KRW"; "1235\u{a0}KRW"; "-98.765\u{a0}KRW" ];
       [ "5,00\u{a0}CN¥"; "1,01\u{a0}CN¥"; "-0,50\u{a0}CN¥"; "1234,50\u{a0}CN¥"; "-98.765,43\u{a0}CN¥" ];
       [ "5,00\u{a0}PLN"; "1,01\u{a0}PLN"; "-0,50\u{a0}PLN"; "1234,50\u{a0}PLN"; "-98.765,43\u{a0}PLN" ];
       [ "5\u{a0}HUF"; "1\u{a0}HUF"; "-1\u{a0}HUF"; "1235\u{a0}HUF"; "-98.765\u{a0}HUF" ];
       [ "5,000\u{a0}KWD"; "1,005\u{a0}KWD"; "-0,500\u{a0}KWD"; "1234,500\u{a0}KWD"; "-98.765,432\u{a0}KWD" ];
       [ "5,0000\u{a0}CLF"; "1,0050\u{a0}CLF"; "-0,5000\u{a0}CLF"; "1234,5000\u{a0}CLF"; "-98.765,4320\u{a0}CLF" ];
     ],
     [ "05/01/2024"; "25/12/2026" ]);
    ("pt pt-BR",
     [ "0"; "7"; "0,25"; "999,5"; "1.234,5"; "12.345,67"; "-1.234.567,891"; "1.000.000.000.000.000"; "0,0000001" ],
     [
       [ "US$\u{a0}5,00"; "US$\u{a0}1,01"; "-US$\u{a0}0,50"; "US$\u{a0}1.234,50"; "-US$\u{a0}98.765,43" ];
       [ "€\u{a0}5,00"; "€\u{a0}1,01"; "-€\u{a0}0,50"; "€\u{a0}1.234,50"; "-€\u{a0}98.765,43" ];
       [ "£\u{a0}5,00"; "£\u{a0}1,01"; "-£\u{a0}0,50"; "£\u{a0}1.234,50"; "-£\u{a0}98.765,43" ];
       [ "JP¥\u{a0}5"; "JP¥\u{a0}1"; "-JP¥\u{a0}1"; "JP¥\u{a0}1.235"; "-JP¥\u{a0}98.765" ];
       [ "₩\u{a0}5"; "₩\u{a0}1"; "-₩\u{a0}1"; "₩\u{a0}1.235"; "-₩\u{a0}98.765" ];
       [ "CN¥\u{a0}5,00"; "CN¥\u{a0}1,01"; "-CN¥\u{a0}0,50"; "CN¥\u{a0}1.234,50"; "-CN¥\u{a0}98.765,43" ];
       [ "PLN\u{a0}5,00"; "PLN\u{a0}1,01"; "-PLN\u{a0}0,50"; "PLN\u{a0}1.234,50"; "-PLN\u{a0}98.765,43" ];
       [ "HUF\u{a0}5"; "HUF\u{a0}1"; "-HUF\u{a0}1"; "HUF\u{a0}1.235"; "-HUF\u{a0}98.765" ];
       [ "KWD\u{a0}5,000"; "KWD\u{a0}1,005"; "-KWD\u{a0}0,500"; "KWD\u{a0}1.234,500"; "-KWD\u{a0}98.765,432" ];
       [ "CLF\u{a0}5,0000"; "CLF\u{a0}1,0050"; "-CLF\u{a0}0,5000"; "CLF\u{a0}1.234,5000"; "-CLF\u{a0}98.765,4320" ];
     ],
     [ "05/01/2024"; "25/12/2026" ]);
    ("nl nl-NL",
     [ "0"; "7"; "0,25"; "999,5"; "1.234,5"; "12.345,67"; "-1.234.567,891"; "1.000.000.000.000.000"; "0,0000001" ],
     [
       [ "US$\u{a0}5,00"; "US$\u{a0}1,01"; "US$\u{a0}-0,50"; "US$\u{a0}1.234,50"; "US$\u{a0}-98.765,43" ];
       [ "€\u{a0}5,00"; "€\u{a0}1,01"; "€\u{a0}-0,50"; "€\u{a0}1.234,50"; "€\u{a0}-98.765,43" ];
       [ "£\u{a0}5,00"; "£\u{a0}1,01"; "£\u{a0}-0,50"; "£\u{a0}1.234,50"; "£\u{a0}-98.765,43" ];
       [ "JP¥\u{a0}5"; "JP¥\u{a0}1"; "JP¥\u{a0}-1"; "JP¥\u{a0}1.235"; "JP¥\u{a0}-98.765" ];
       [ "₩\u{a0}5"; "₩\u{a0}1"; "₩\u{a0}-1"; "₩\u{a0}1.235"; "₩\u{a0}-98.765" ];
       [ "CN¥\u{a0}5,00"; "CN¥\u{a0}1,01"; "CN¥\u{a0}-0,50"; "CN¥\u{a0}1.234,50"; "CN¥\u{a0}-98.765,43" ];
       [ "PLN\u{a0}5,00"; "PLN\u{a0}1,01"; "PLN\u{a0}-0,50"; "PLN\u{a0}1.234,50"; "PLN\u{a0}-98.765,43" ];
       [ "HUF\u{a0}5"; "HUF\u{a0}1"; "HUF\u{a0}-1"; "HUF\u{a0}1.235"; "HUF\u{a0}-98.765" ];
       [ "KWD\u{a0}5,000"; "KWD\u{a0}1,005"; "KWD\u{a0}-0,500"; "KWD\u{a0}1.234,500"; "KWD\u{a0}-98.765,432" ];
       [ "CLF\u{a0}5,0000"; "CLF\u{a0}1,0050"; "CLF\u{a0}-0,5000"; "CLF\u{a0}1.234,5000"; "CLF\u{a0}-98.765,4320" ];
     ],
     [ "05-01-2024"; "25-12-2026" ]);
    ("vi vi-VN",
     [ "0"; "7"; "0,25"; "999,5"; "1.234,5"; "12.345,67"; "-1.234.567,891"; "1.000.000.000.000.000"; "0,0000001" ],
     [
       [ "5,00\u{a0}US$"; "1,01\u{a0}US$"; "-0,50\u{a0}US$"; "1.234,50\u{a0}US$"; "-98.765,43\u{a0}US$" ];
       [ "5,00\u{a0}€"; "1,01\u{a0}€"; "-0,50\u{a0}€"; "1.234,50\u{a0}€"; "-98.765,43\u{a0}€" ];
       [ "5,00\u{a0}£"; "1,01\u{a0}£"; "-0,50\u{a0}£"; "1.234,50\u{a0}£"; "-98.765,43\u{a0}£" ];
       [ "5\u{a0}¥"; "1\u{a0}¥"; "-1\u{a0}¥"; "1.235\u{a0}¥"; "-98.765\u{a0}¥" ];
       [ "5\u{a0}₩"; "1\u{a0}₩"; "-1\u{a0}₩"; "1.235\u{a0}₩"; "-98.765\u{a0}₩" ];
       [ "5,00\u{a0}CN¥"; "1,01\u{a0}CN¥"; "-0,50\u{a0}CN¥"; "1.234,50\u{a0}CN¥"; "-98.765,43\u{a0}CN¥" ];
       [ "5,00\u{a0}PLN"; "1,01\u{a0}PLN"; "-0,50\u{a0}PLN"; "1.234,50\u{a0}PLN"; "-98.765,43\u{a0}PLN" ];
       [ "5\u{a0}HUF"; "1\u{a0}HUF"; "-1\u{a0}HUF"; "1.235\u{a0}HUF"; "-98.765\u{a0}HUF" ];
       [ "5,000\u{a0}KWD"; "1,005\u{a0}KWD"; "-0,500\u{a0}KWD"; "1.234,500\u{a0}KWD"; "-98.765,432\u{a0}KWD" ];
       [ "5,0000\u{a0}CLF"; "1,0050\u{a0}CLF"; "-0,5000\u{a0}CLF"; "1.234,5000\u{a0}CLF"; "-98.765,4320\u{a0}CLF" ];
     ],
     [ "05/01/2024"; "25/12/2026" ]);
    ("fr fr-FR",
     [ "0"; "7"; "0,25"; "999,5"; "1\u{202f}234,5"; "12\u{202f}345,67"; "-1\u{202f}234\u{202f}567,891"; "1\u{202f}000\u{202f}000\u{202f}000\u{202f}000\u{202f}000"; "0,0000001" ],
     [
       [ "5,00\u{a0}$US"; "1,01\u{a0}$US"; "-0,50\u{a0}$US"; "1\u{202f}234,50\u{a0}$US"; "-98\u{202f}765,43\u{a0}$US" ];
       [ "5,00\u{a0}€"; "1,01\u{a0}€"; "-0,50\u{a0}€"; "1\u{202f}234,50\u{a0}€"; "-98\u{202f}765,43\u{a0}€" ];
       [ "5,00\u{a0}£GB"; "1,01\u{a0}£GB"; "-0,50\u{a0}£GB"; "1\u{202f}234,50\u{a0}£GB"; "-98\u{202f}765,43\u{a0}£GB" ];
       [ "5\u{a0}JPY"; "1\u{a0}JPY"; "-1\u{a0}JPY"; "1\u{202f}235\u{a0}JPY"; "-98\u{202f}765\u{a0}JPY" ];
       [ "5\u{a0}₩"; "1\u{a0}₩"; "-1\u{a0}₩"; "1\u{202f}235\u{a0}₩"; "-98\u{202f}765\u{a0}₩" ];
       [ "5,00\u{a0}CNY"; "1,01\u{a0}CNY"; "-0,50\u{a0}CNY"; "1\u{202f}234,50\u{a0}CNY"; "-98\u{202f}765,43\u{a0}CNY" ];
       [ "5,00\u{a0}PLN"; "1,01\u{a0}PLN"; "-0,50\u{a0}PLN"; "1\u{202f}234,50\u{a0}PLN"; "-98\u{202f}765,43\u{a0}PLN" ];
       [ "5\u{a0}HUF"; "1\u{a0}HUF"; "-1\u{a0}HUF"; "1\u{202f}235\u{a0}HUF"; "-98\u{202f}765\u{a0}HUF" ];
       [ "5,000\u{a0}KWD"; "1,005\u{a0}KWD"; "-0,500\u{a0}KWD"; "1\u{202f}234,500\u{a0}KWD"; "-98\u{202f}765,432\u{a0}KWD" ];
       [ "5,0000\u{a0}CLF"; "1,0050\u{a0}CLF"; "-0,5000\u{a0}CLF"; "1\u{202f}234,5000\u{a0}CLF"; "-98\u{202f}765,4320\u{a0}CLF" ];
     ],
     [ "05/01/2024"; "25/12/2026" ]);
    ("ru ru-RU",
     [ "0"; "7"; "0,25"; "999,5"; "1\u{a0}234,5"; "12\u{a0}345,67"; "-1\u{a0}234\u{a0}567,891"; "1\u{a0}000\u{a0}000\u{a0}000\u{a0}000\u{a0}000"; "0,0000001" ],
     [
       [ "5,00\u{a0}$"; "1,01\u{a0}$"; "-0,50\u{a0}$"; "1\u{a0}234,50\u{a0}$"; "-98\u{a0}765,43\u{a0}$" ];
       [ "5,00\u{a0}€"; "1,01\u{a0}€"; "-0,50\u{a0}€"; "1\u{a0}234,50\u{a0}€"; "-98\u{a0}765,43\u{a0}€" ];
       [ "5,00\u{a0}£"; "1,01\u{a0}£"; "-0,50\u{a0}£"; "1\u{a0}234,50\u{a0}£"; "-98\u{a0}765,43\u{a0}£" ];
       [ "5\u{a0}¥"; "1\u{a0}¥"; "-1\u{a0}¥"; "1\u{a0}235\u{a0}¥"; "-98\u{a0}765\u{a0}¥" ];
       [ "5\u{a0}₩"; "1\u{a0}₩"; "-1\u{a0}₩"; "1\u{a0}235\u{a0}₩"; "-98\u{a0}765\u{a0}₩" ];
       [ "5,00\u{a0}CN¥"; "1,01\u{a0}CN¥"; "-0,50\u{a0}CN¥"; "1\u{a0}234,50\u{a0}CN¥"; "-98\u{a0}765,43\u{a0}CN¥" ];
       [ "5,00\u{a0}PLN"; "1,01\u{a0}PLN"; "-0,50\u{a0}PLN"; "1\u{a0}234,50\u{a0}PLN"; "-98\u{a0}765,43\u{a0}PLN" ];
       [ "5\u{a0}HUF"; "1\u{a0}HUF"; "-1\u{a0}HUF"; "1\u{a0}235\u{a0}HUF"; "-98\u{a0}765\u{a0}HUF" ];
       [ "5,000\u{a0}KWD"; "1,005\u{a0}KWD"; "-0,500\u{a0}KWD"; "1\u{a0}234,500\u{a0}KWD"; "-98\u{a0}765,432\u{a0}KWD" ];
       [ "5,0000\u{a0}CLF"; "1,0050\u{a0}CLF"; "-0,5000\u{a0}CLF"; "1\u{a0}234,5000\u{a0}CLF"; "-98\u{a0}765,4320\u{a0}CLF" ];
     ],
     [ "05.01.2024"; "25.12.2026" ]);
    ("uk uk-UA",
     [ "0"; "7"; "0,25"; "999,5"; "1\u{a0}234,5"; "12\u{a0}345,67"; "-1\u{a0}234\u{a0}567,891"; "1\u{a0}000\u{a0}000\u{a0}000\u{a0}000\u{a0}000"; "0,0000001" ],
     [
       [ "5,00\u{a0}USD"; "1,01\u{a0}USD"; "-0,50\u{a0}USD"; "1\u{a0}234,50\u{a0}USD"; "-98\u{a0}765,43\u{a0}USD" ];
       [ "5,00\u{a0}EUR"; "1,01\u{a0}EUR"; "-0,50\u{a0}EUR"; "1\u{a0}234,50\u{a0}EUR"; "-98\u{a0}765,43\u{a0}EUR" ];
       [ "5,00\u{a0}GBP"; "1,01\u{a0}GBP"; "-0,50\u{a0}GBP"; "1\u{a0}234,50\u{a0}GBP"; "-98\u{a0}765,43\u{a0}GBP" ];
       [ "5\u{a0}¥"; "1\u{a0}¥"; "-1\u{a0}¥"; "1\u{a0}235\u{a0}¥"; "-98\u{a0}765\u{a0}¥" ];
       [ "5\u{a0}KRW"; "1\u{a0}KRW"; "-1\u{a0}KRW"; "1\u{a0}235\u{a0}KRW"; "-98\u{a0}765\u{a0}KRW" ];
       [ "5,00\u{a0}CNY"; "1,01\u{a0}CNY"; "-0,50\u{a0}CNY"; "1\u{a0}234,50\u{a0}CNY"; "-98\u{a0}765,43\u{a0}CNY" ];
       [ "5,00\u{a0}PLN"; "1,01\u{a0}PLN"; "-0,50\u{a0}PLN"; "1\u{a0}234,50\u{a0}PLN"; "-98\u{a0}765,43\u{a0}PLN" ];
       [ "5\u{a0}HUF"; "1\u{a0}HUF"; "-1\u{a0}HUF"; "1\u{a0}235\u{a0}HUF"; "-98\u{a0}765\u{a0}HUF" ];
       [ "5,000\u{a0}KWD"; "1,005\u{a0}KWD"; "-0,500\u{a0}KWD"; "1\u{a0}234,500\u{a0}KWD"; "-98\u{a0}765,432\u{a0}KWD" ];
       [ "5,0000\u{a0}CLF"; "1,0050\u{a0}CLF"; "-0,5000\u{a0}CLF"; "1\u{a0}234,5000\u{a0}CLF"; "-98\u{a0}765,4320\u{a0}CLF" ];
     ],
     [ "05.01.2024"; "25.12.2026" ]);
    ("pl pl-PL",
     [ "0"; "7"; "0,25"; "999,5"; "1234,5"; "12\u{a0}345,67"; "-1\u{a0}234\u{a0}567,891"; "1\u{a0}000\u{a0}000\u{a0}000\u{a0}000\u{a0}000"; "0,0000001" ],
     [
       [ "5,00\u{a0}USD"; "1,01\u{a0}USD"; "-0,50\u{a0}USD"; "1234,50\u{a0}USD"; "-98\u{a0}765,43\u{a0}USD" ];
       [ "5,00\u{a0}€"; "1,01\u{a0}€"; "-0,50\u{a0}€"; "1234,50\u{a0}€"; "-98\u{a0}765,43\u{a0}€" ];
       [ "5,00\u{a0}GBP"; "1,01\u{a0}GBP"; "-0,50\u{a0}GBP"; "1234,50\u{a0}GBP"; "-98\u{a0}765,43\u{a0}GBP" ];
       [ "5\u{a0}JPY"; "1\u{a0}JPY"; "-1\u{a0}JPY"; "1235\u{a0}JPY"; "-98\u{a0}765\u{a0}JPY" ];
       [ "5\u{a0}KRW"; "1\u{a0}KRW"; "-1\u{a0}KRW"; "1235\u{a0}KRW"; "-98\u{a0}765\u{a0}KRW" ];
       [ "5,00\u{a0}CNY"; "1,01\u{a0}CNY"; "-0,50\u{a0}CNY"; "1234,50\u{a0}CNY"; "-98\u{a0}765,43\u{a0}CNY" ];
       [ "5,00\u{a0}PLN"; "1,01\u{a0}PLN"; "-0,50\u{a0}PLN"; "1234,50\u{a0}PLN"; "-98\u{a0}765,43\u{a0}PLN" ];
       [ "5\u{a0}HUF"; "1\u{a0}HUF"; "-1\u{a0}HUF"; "1235\u{a0}HUF"; "-98\u{a0}765\u{a0}HUF" ];
       [ "5,000\u{a0}KWD"; "1,005\u{a0}KWD"; "-0,500\u{a0}KWD"; "1234,500\u{a0}KWD"; "-98\u{a0}765,432\u{a0}KWD" ];
       [ "5,0000\u{a0}CLF"; "1,0050\u{a0}CLF"; "-0,5000\u{a0}CLF"; "1234,5000\u{a0}CLF"; "-98\u{a0}765,4320\u{a0}CLF" ];
     ],
     [ "05.01.2024"; "25.12.2026" ]);
    ("cs cs-CZ",
     [ "0"; "7"; "0,25"; "999,5"; "1\u{a0}234,5"; "12\u{a0}345,67"; "-1\u{a0}234\u{a0}567,891"; "1\u{a0}000\u{a0}000\u{a0}000\u{a0}000\u{a0}000"; "0,0000001" ],
     [
       [ "5,00\u{a0}US$"; "1,01\u{a0}US$"; "-0,50\u{a0}US$"; "1\u{a0}234,50\u{a0}US$"; "-98\u{a0}765,43\u{a0}US$" ];
       [ "5,00\u{a0}€"; "1,01\u{a0}€"; "-0,50\u{a0}€"; "1\u{a0}234,50\u{a0}€"; "-98\u{a0}765,43\u{a0}€" ];
       [ "5,00\u{a0}£"; "1,01\u{a0}£"; "-0,50\u{a0}£"; "1\u{a0}234,50\u{a0}£"; "-98\u{a0}765,43\u{a0}£" ];
       [ "5\u{a0}JP¥"; "1\u{a0}JP¥"; "-1\u{a0}JP¥"; "1\u{a0}235\u{a0}JP¥"; "-98\u{a0}765\u{a0}JP¥" ];
       [ "5\u{a0}₩"; "1\u{a0}₩"; "-1\u{a0}₩"; "1\u{a0}235\u{a0}₩"; "-98\u{a0}765\u{a0}₩" ];
       [ "5,00\u{a0}CN¥"; "1,01\u{a0}CN¥"; "-0,50\u{a0}CN¥"; "1\u{a0}234,50\u{a0}CN¥"; "-98\u{a0}765,43\u{a0}CN¥" ];
       [ "5,00\u{a0}PLN"; "1,01\u{a0}PLN"; "-0,50\u{a0}PLN"; "1\u{a0}234,50\u{a0}PLN"; "-98\u{a0}765,43\u{a0}PLN" ];
       [ "5\u{a0}HUF"; "1\u{a0}HUF"; "-1\u{a0}HUF"; "1\u{a0}235\u{a0}HUF"; "-98\u{a0}765\u{a0}HUF" ];
       [ "5,000\u{a0}KWD"; "1,005\u{a0}KWD"; "-0,500\u{a0}KWD"; "1\u{a0}234,500\u{a0}KWD"; "-98\u{a0}765,432\u{a0}KWD" ];
       [ "5,0000\u{a0}CLF"; "1,0050\u{a0}CLF"; "-0,5000\u{a0}CLF"; "1\u{a0}234,5000\u{a0}CLF"; "-98\u{a0}765,4320\u{a0}CLF" ];
     ],
     [ "05. 01. 2024"; "25. 12. 2026" ]);
    ("sk sk-SK",
     [ "0"; "7"; "0,25"; "999,5"; "1\u{a0}234,5"; "12\u{a0}345,67"; "-1\u{a0}234\u{a0}567,891"; "1\u{a0}000\u{a0}000\u{a0}000\u{a0}000\u{a0}000"; "0,0000001" ],
     [
       [ "5,00\u{a0}USD"; "1,01\u{a0}USD"; "-0,50\u{a0}USD"; "1\u{a0}234,50\u{a0}USD"; "-98\u{a0}765,43\u{a0}USD" ];
       [ "5,00\u{a0}€"; "1,01\u{a0}€"; "-0,50\u{a0}€"; "1\u{a0}234,50\u{a0}€"; "-98\u{a0}765,43\u{a0}€" ];
       [ "5,00\u{a0}GBP"; "1,01\u{a0}GBP"; "-0,50\u{a0}GBP"; "1\u{a0}234,50\u{a0}GBP"; "-98\u{a0}765,43\u{a0}GBP" ];
       [ "5\u{a0}JPY"; "1\u{a0}JPY"; "-1\u{a0}JPY"; "1\u{a0}235\u{a0}JPY"; "-98\u{a0}765\u{a0}JPY" ];
       [ "5\u{a0}KRW"; "1\u{a0}KRW"; "-1\u{a0}KRW"; "1\u{a0}235\u{a0}KRW"; "-98\u{a0}765\u{a0}KRW" ];
       [ "5,00\u{a0}CNY"; "1,01\u{a0}CNY"; "-0,50\u{a0}CNY"; "1\u{a0}234,50\u{a0}CNY"; "-98\u{a0}765,43\u{a0}CNY" ];
       [ "5,00\u{a0}PLN"; "1,01\u{a0}PLN"; "-0,50\u{a0}PLN"; "1\u{a0}234,50\u{a0}PLN"; "-98\u{a0}765,43\u{a0}PLN" ];
       [ "5\u{a0}HUF"; "1\u{a0}HUF"; "-1\u{a0}HUF"; "1\u{a0}235\u{a0}HUF"; "-98\u{a0}765\u{a0}HUF" ];
       [ "5,000\u{a0}KWD"; "1,005\u{a0}KWD"; "-0,500\u{a0}KWD"; "1\u{a0}234,500\u{a0}KWD"; "-98\u{a0}765,432\u{a0}KWD" ];
       [ "5,0000\u{a0}CLF"; "1,0050\u{a0}CLF"; "-0,5000\u{a0}CLF"; "1\u{a0}234,5000\u{a0}CLF"; "-98\u{a0}765,4320\u{a0}CLF" ];
     ],
     [ "05. 01. 2024"; "25. 12. 2026" ]);
    ("ar",
     [ "0"; "7"; "0.25"; "999.5"; "1,234.5"; "12,345.67"; "\u{200e}-1,234,567.891"; "1,000,000,000,000,000"; "0.0000001" ],
     [
       [ "\u{200f}5.00\u{a0}US$"; "\u{200f}1.01\u{a0}US$"; "\u{200f}\u{200e}-0.50\u{a0}US$"; "\u{200f}1,234.50\u{a0}US$"; "\u{200f}\u{200e}-98,765.43\u{a0}US$" ];
       [ "\u{200f}5.00\u{a0}€"; "\u{200f}1.01\u{a0}€"; "\u{200f}\u{200e}-0.50\u{a0}€"; "\u{200f}1,234.50\u{a0}€"; "\u{200f}\u{200e}-98,765.43\u{a0}€" ];
       [ "\u{200f}5.00\u{a0}UK£"; "\u{200f}1.01\u{a0}UK£"; "\u{200f}\u{200e}-0.50\u{a0}UK£"; "\u{200f}1,234.50\u{a0}UK£"; "\u{200f}\u{200e}-98,765.43\u{a0}UK£" ];
       [ "\u{200f}5\u{a0}JP¥"; "\u{200f}1\u{a0}JP¥"; "\u{200f}\u{200e}-1\u{a0}JP¥"; "\u{200f}1,235\u{a0}JP¥"; "\u{200f}\u{200e}-98,765\u{a0}JP¥" ];
       [ "\u{200f}5\u{a0}₩"; "\u{200f}1\u{a0}₩"; "\u{200f}\u{200e}-1\u{a0}₩"; "\u{200f}1,235\u{a0}₩"; "\u{200f}\u{200e}-98,765\u{a0}₩" ];
       [ "\u{200f}5.00\u{a0}CN¥"; "\u{200f}1.01\u{a0}CN¥"; "\u{200f}\u{200e}-0.50\u{a0}CN¥"; "\u{200f}1,234.50\u{a0}CN¥"; "\u{200f}\u{200e}-98,765.43\u{a0}CN¥" ];
       [ "\u{200f}5.00\u{a0}PLN"; "\u{200f}1.01\u{a0}PLN"; "\u{200f}\u{200e}-0.50\u{a0}PLN"; "\u{200f}1,234.50\u{a0}PLN"; "\u{200f}\u{200e}-98,765.43\u{a0}PLN" ];
       [ "\u{200f}5\u{a0}HUF"; "\u{200f}1\u{a0}HUF"; "\u{200f}\u{200e}-1\u{a0}HUF"; "\u{200f}1,235\u{a0}HUF"; "\u{200f}\u{200e}-98,765\u{a0}HUF" ];
       [ "\u{200f}5.000\u{a0}KWD"; "\u{200f}1.005\u{a0}KWD"; "\u{200f}\u{200e}-0.500\u{a0}KWD"; "\u{200f}1,234.500\u{a0}KWD"; "\u{200f}\u{200e}-98,765.432\u{a0}KWD" ];
       [ "\u{200f}5.0000\u{a0}CLF"; "\u{200f}1.0050\u{a0}CLF"; "\u{200f}\u{200e}-0.5000\u{a0}CLF"; "\u{200f}1,234.5000\u{a0}CLF"; "\u{200f}\u{200e}-98,765.4320\u{a0}CLF" ];
     ],
     [ "05\u{200f}/01\u{200f}/2024"; "25\u{200f}/12\u{200f}/2026" ]);
  ]
