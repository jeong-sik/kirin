(* Has everything that the conformance suite of MCP asks a server for. The names
   and the texts are those of the suite. usage: everything_server.exe PORT *)

module Mcp = Kirin_mcp
module Schema = Kirin.Schema

(* One red pixel, and a moment of silence. *)
let picture =
  Mcp.image ~mime:"image/png"
    (Base64.decode_exn
       "iVBORw0KGgoAAAANSUhEUgAAAAEAAAABCAYAAAAfFcSJAAAADUlEQVR42mP8z8DwHwAFBQIAX8jx0gAAAABJRU5ErkJggg==")

let sound =
  Mcp.audio ~mime:"audio/wav"
    (Base64.decode_exn "UklGRiYAAABXQVZFZm10IBAAAAABAAEAQB8AAAB9AAACABAAZGF0YQIAAAA=")

let tool name description content =
  Mcp.tool name ~description (Schema.return ()) (fun _ () -> Ok content)

let embedded = Mcp.document ~mime:"text/plain" "This is an embedded resource content."

(* Clients have to get to see all of it. *)
let address =
  Yojson.Safe.from_string
    {|{ "$schema": "https://json-schema.org/draft/2020-12/schema",
        "type": "object",
        "$defs": {
          "address": {
            "$anchor": "addressDef",
            "type": "object",
            "properties": { "street": { "type": "string" }, "city": { "type": "string" } } } },
        "properties": {
          "name": { "type": "string" },
          "address": { "$ref": "#/$defs/address" },
          "contactMethod": { "type": "string", "enum": [ "phone", "email" ] },
          "phone": { "type": "string" },
          "email": { "type": "string" } },
        "allOf": [ { "anyOf": [ { "required": [ "phone" ] }, { "required": [ "email" ] } ] } ],
        "if": { "properties": { "contactMethod": { "const": "phone" } }, "required": [ "contactMethod" ] },
        "then": { "required": [ "phone" ] },
        "else": { "required": [ "email" ] },
        "additionalProperties": false }|}

let tools =
  [ tool "test_simple_text" "Returns a text" [ Mcp.text "This is a simple text response for testing." ];
    tool "test_image_content" "Returns a picture" [ picture ];
    tool "test_audio_content" "Returns a sound" [ sound ];
    tool "test_embedded_resource" "Returns a resource" [ Mcp.embed ~uri:"test://embedded-resource" embedded ];
    tool "test_multiple_content_types" "Returns contents of several kinds"
      [ Mcp.text "Multiple content types test:"; picture;
        Mcp.embed ~uri:"test://mixed-content-resource"
          (Mcp.document ~mime:"application/json" {|{"test":"data","value":123}|}) ];
    Mcp.tool "test_error_handling" ~description:"Fails" (Schema.return ()) (fun _ () ->
      Error "This tool intentionally returns an error for testing");
    Mcp.tool "test_tool_with_progress" ~description:"Reports its progress" (Schema.return ()) (fun call () ->
      let report value = Mcp.progress call ~total:100. value in
      report 0.;
      Kirin.Time_compat.sleep 0.05;
      report 50.;
      Kirin.Time_compat.sleep 0.05;
      report 100.;
      Ok [ Mcp.text "Done" ]);
    Mcp.json_tool "json_schema_2020_12_tool" ~description:"Tool with JSON Schema 2020-12 features" address
      (fun _ arguments -> Ok [ Mcp.text (Yojson.Safe.to_string arguments) ]);
    tool "test_logging_tool" "Would log something, if there were a way to" [ Mcp.text "Done" ];
    tool "test_streaming_elicitation" "Would ask the user, if there were a way to" [ Mcp.text "Done" ] ]

let resources =
  [ Mcp.resource ~name:"Static text" "test://static-text" ~description:"A text" ~mime:"text/plain" (fun _ ->
      Some (Mcp.document "This is the content of the static text resource."));
    Mcp.resource ~name:"Static binary" "test://static-binary" ~description:"Bytes" ~mime:"image/png" (fun _ ->
      Some (Mcp.binary "\x89PNG\r\n\x1a\n"));
    Mcp.template ~name:"Template" "test://template/{id}/data" ~description:"By an id" ~mime:"application/json"
      Schema.(field "id" (string ()))
      (fun _ id ->
        let data = `Assoc [ ("id", `String id); ("templateTest", `Bool true); ("data", `String ("Data for ID: " ^ id)) ] in
        Some (Mcp.document (Yojson.Safe.to_string data))) ]

let prompts =
  [ Mcp.prompt "test_simple_prompt" ~description:"A prompt" (Schema.return ()) (fun _ () ->
      Ok [ Mcp.user (Mcp.text "This is a simple prompt for testing.") ]);
    Mcp.prompt "test_prompt_with_arguments" ~description:"A prompt with two arguments"
      Schema.(
        let+ arg1 = field "arg1" (string ()) ~description:"The first"
        and+ arg2 = field "arg2" (string ()) ~description:"The second" in
        (arg1, arg2))
      (fun _ (arg1, arg2) ->
        Ok [ Mcp.user (Mcp.text (Printf.sprintf "Prompt with arguments: arg1='%s', arg2='%s'" arg1 arg2)) ]);
    Mcp.prompt "test_prompt_with_embedded_resource" ~description:"A prompt about a resource"
      Schema.(field "resourceUri" (string ()) ~description:"Its address")
      (fun _ uri ->
        Ok
          [ Mcp.user (Mcp.embed ~uri (Mcp.document ~mime:"text/plain" "Embedded resource content for testing."));
            Mcp.user (Mcp.text "Please process the embedded resource above.") ]);
    Mcp.prompt "test_prompt_with_image" ~description:"A prompt about a picture" (Schema.return ()) (fun _ () ->
      Ok [ Mcp.user picture; Mcp.user (Mcp.text "Please analyze the image above.") ]) ]

let () =
  Kirin.Logger.configure ~min_level:Kirin.Logger.Warn ();
  let server = Mcp.server ~name:"everything" ~version:"1.0.0" (tools @ resources @ prompts) in
  Kirin.start ~port:(int_of_string Sys.argv.(1)) (Kirin.router (Mcp.routes server ~access:Mcp.anyone))
