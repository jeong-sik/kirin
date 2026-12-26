let mark = "\u{feff}"

let strip text =
  if String.starts_with ~prefix:mark text then
    let length = String.length mark in
    String.sub text length (String.length text - length)
  else text
