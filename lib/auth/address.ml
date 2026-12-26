let with_query pairs url =
  String.concat (if String.contains url '?' then "&" else "?") [ url; Kirin.Urlencoded.encode pairs ]
