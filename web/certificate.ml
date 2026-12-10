let path = Filename.concat
let data () = Sys.getenv "OPENHOST_APP_DATA_DIR"
let root () = path (data ()) "certificates"
let now () = int_of_float (Unix.time ())
let get = Bj.Kv.get
let escape = View.escape
let page = Admin.page
let bad = Admin.bad
let deny message = Admin.fail "403 Forbidden" message

type contest = { id : string; dir : string; title : string; starts : int; seconds : int; count : int }

let load id =
  if not (Bj.Contest.id_ok id) then Admin.fail "404 Not Found" "Contest not found";
  let dir = path (root ()) id in
  if not (Sys.file_exists (path dir "contest.txt")) then Admin.fail "404 Not Found" "Contest not found";
  let fields, _ = Bj.Kv.read (path dir "contest.txt") in
  { id; dir; title = get fields "title"; starts = int_of_string (get fields "starts");
    seconds = int_of_string (get fields "seconds"); count = int_of_string (get fields "variants") }

let variant c number suffix =
  if number < 1 || number > c.count then failwith "Invalid assignment";
  path (path c.dir "variants") (string_of_int number ^ "." ^ suffix)

let archive bytes =
  if bytes = "" then bad "Choose a ZIP file";
  let temporary = path (root ()) (".upload-" ^ Bj.Sub.id ()) in
  Bj.Admin_data.write temporary bytes 0o600;
  Fun.protect ~finally:(fun () -> Unix.unlink temporary) (fun () ->
    let zip = Zip.open_in temporary in
    Fun.protect ~finally:(fun () -> Zip.close_in zip) (fun () ->
      let entries = Zip.entries zip in
      if List.length entries > 301 then bad "At most 100 variants";
      let files = Hashtbl.create 301 and size = ref 0 in
      List.iter (fun (entry : Zip.entry) ->
        let name = entry.filename in
        if entry.is_directory then begin
          if name <> "variants/" then bad "Expected variants/"
        end else begin
          let file = match String.split_on_char '/' name with
            | [ "variants"; file ] -> file | _ -> bad "Expected variants/" in
          let number, suffix = match String.split_on_char '.' file with
            | [ number; suffix ] -> number, suffix | _ -> bad "Invalid variant file" in
          let n = match int_of_string_opt number with Some n -> n | None -> 0 in
          if n < 1 || n > 100 || string_of_int n <> number ||
             not (List.mem suffix [ "in"; "a"; "b" ]) then bad "Invalid variant file";
          if Hashtbl.mem files file then bad "Duplicate variant file";
          let limit = if suffix = "in" then 2097152 else 256 in
          if entry.uncompressed_size < 0 || entry.uncompressed_size > limit || entry.compressed_size < 0 then
            bad "Variant file too large";
          size := !size + entry.uncompressed_size;
          if !size > 16777216 then bad "Variants too large";
          let text = Zip.read_entry zip entry in
          if String.length text <> entry.uncompressed_size || String.length text > limit then
            bad "Invalid variant size";
          Hashtbl.add files file text
        end) entries;
      let count = Hashtbl.length files / 3 in
      if count < 2 || count > 100 || Hashtbl.length files <> count * 3 then
        bad "At least two complete variants are required";
      List.init count (fun i ->
        let n = string_of_int (i + 1) in
        let value suffix = match Hashtbl.find_opt files (n ^ "." ^ suffix) with
          | Some text -> text | None -> bad "Variants must be numbered from 1" in
        let answer suffix = String.trim (value suffix) in
        let a = answer "a" and b = answer "b" in
        if a = "" || b = "" then bad "Answers must not be empty";
        value "in", a, b)))

let create fields =
  let title = Admin.get fields "title" in
  let first = Admin.get fields "statement" and second = Admin.get fields "statement2" in
  (try Bj.Admin_data.title title with Failure message -> bad message);
  if String.trim first = "" || String.trim second = "" ||
     String.length first > 100000 || String.length second > 100000 then bad "Invalid statement";
  let starts = try Bj.Contest.timestamp (Admin.get fields "starts") with _ -> bad "Invalid UTC start" in
  let seconds = try int_of_string (Admin.get fields "submissions") with _ -> bad "Invalid duration" in
  if seconds < 1 || seconds > 30 * 24 * 60 * 60 then bad "Invalid duration";
  let variants = try archive (Admin.get fields "archive") with
    | Zip.Error (_, _, message) -> bad ("Invalid ZIP: " ^ message)
    | End_of_file | Sys_error _ -> bad "Invalid ZIP" in
  if starts <= now () then bad "Start must be in the future";
  Bj.Contest.with_lock (root ()) (fun () ->
    let next = path (root ()) ".next" in
    let rec available n = if Sys.file_exists (path (root ()) (string_of_int n)) then available (n + 1) else n in
    let id = available (if Sys.file_exists next then int_of_string (String.trim (Bj.File.read next)) else 1) in
    if id > 999999999999999 then failwith "No contest IDs left";
    Bj.Admin_data.write next (string_of_int (id + 1) ^ "\n") 0o600;
    let dir = path (root ()) (string_of_int id) in
    let staged = path (root ()) (".new-" ^ Bj.Sub.id ()) in
    Unix.mkdir staged 0o700;
    Fun.protect ~finally:(fun () -> if Sys.file_exists staged then Bj.Admin_data.remove staged) (fun () ->
      let variants_dir = path staged "variants" in
      List.iter (fun name -> Unix.mkdir (path staged name) 0o700) [ "variants"; "assignments"; "proofs" ];
      Bj.Kv.write (path staged "contest.txt") [ "title", title; "starts", string_of_int starts;
        "seconds", string_of_int seconds; "variants", string_of_int (List.length variants) ] "";
      Bj.Admin_data.write (path staged "part1.html") first 0o600;
      Bj.Admin_data.write (path staged "part2.html") second 0o600;
      List.iteri (fun i (input, a, b) ->
        let file suffix value = Bj.Admin_data.write
          (path variants_dir (string_of_int (i + 1) ^ "." ^ suffix)) value 0o600 in
        file "in" input; file "a" a; file "b" b) variants;
      Sys.rename staged dir);
    string_of_int id)

let assignment_file c username = path (path c.dir "assignments") username

let assignment c username =
  let file = assignment_file c username in
  if Sys.file_exists file then Some (fst (Bj.Kv.read file)) else None

let assigned c username =
  Bj.Contest.with_lock c.dir (fun () ->
    if now () < c.starts || now () >= c.starts + c.seconds then deny "Assignments are closed";
    match assignment c username with
    | Some fields -> Some fields
    | None ->
        let counts = Array.make (c.count + 1) 0 in
        let folder = path c.dir "assignments" in
        Array.iter (fun name ->
          if Account.username_ok name then begin
            let fields, _ = Bj.Kv.read (path folder name) in
            let n = int_of_string (get fields "variant") in
            if n < 1 || n > c.count then failwith "Invalid assignment";
            counts.(n) <- counts.(n) + 1
          end) (Sys.readdir folder);
        let best = ref 1 in
        for n = 2 to c.count do if counts.(n) < counts.(!best) then best := n done;
        let fields = [ "variant", string_of_int !best ] in
        Bj.Kv.write (assignment_file c username) fields "";
        Some fields)

let csrf fields user =
  if not (Bj.Contest.same (Admin.get fields "csrf") user.Account.csrf) then
    Admin.fail "403 Forbidden" "Invalid form token"

let assign c user fields =
  csrf fields user;
  ignore (assigned c user.Account.username);
  Admin.redirect ("/certificates/" ^ c.id)

let replace fields name value =
  List.filter (fun (key, _) -> key <> name) fields @ [ name, value ]

let submit c user fields =
  csrf fields user;
  let part = Admin.get fields "part" in
  if part <> "1" && part <> "2" then bad "Invalid part";
  let answer = String.trim (Admin.get fields "answer") in
  if answer = "" || String.length answer > 256 then bad "Invalid answer";
  Bj.Contest.with_lock c.dir (fun () ->
    let accepted = now () in
    if accepted < c.starts || accepted >= c.starts + c.seconds then deny "Answers are closed";
    let saved = match assignment c user.username with
      | Some saved -> saved | None -> deny "Open the puzzle first" in
    if part = "2" && List.assoc_opt "part1" saved = None then deny "Solve part 1 first";
    let key = "part" ^ part in
    if List.assoc_opt key saved = None then begin
      let n = int_of_string (get saved "variant") in
      let expected = String.trim (Bj.File.read (variant c n (if part = "1" then "a" else "b"))) in
      let last = match List.assoc_opt "last" saved with Some s -> int_of_string s | None -> 0 in
      if last + 3 > accepted then Admin.fail "429 Too Many Requests" "Wait before trying again";
      if not (Bj.Contest.same answer expected) then begin
        Bj.Kv.write (assignment_file c user.username) (replace saved "last" (string_of_int accepted)) "";
        bad "Wrong answer"
      end;
      Bj.Kv.write (assignment_file c user.username) (replace saved key (string_of_int accepted)) ""
    end);
  Admin.redirect ("/certificates/" ^ c.id)

let answer_form c user part =
  "<form method=\"post\" enctype=\"multipart/form-data\" action=\"/certificates/" ^ c.id ^ "/answer\">" ^
  "<input type=\"hidden\" name=\"csrf\" value=\"" ^ user.Account.csrf ^ "\">" ^
  "<input type=\"hidden\" name=\"part\" value=\"" ^ string_of_int part ^ "\">" ^
  "<p><label>Part " ^ string_of_int part ^ " answer <input name=\"answer\" required maxlength=\"256\"></label>" ^
  " <button>Submit</button></p></form>"

let view c =
  let time = now () in
  let phase = if time < c.starts then "Starts " ^ Bj.Contest.utc c.starts else
    if time < c.starts + c.seconds then "Answers close " ^ Bj.Contest.utc (c.starts + c.seconds)
    else "Finished" in
  let participant = match Account.local () with
    | None -> "<p>Sign in to receive an input.</p>"
    | Some user ->
        let saved = assignment c user.username in
        (match saved with
        | None when time >= c.starts && time < c.starts + c.seconds ->
            "<form method=\"post\" enctype=\"multipart/form-data\" action=\"/certificates/" ^ c.id ^ "/assign\">" ^
            "<input type=\"hidden\" name=\"csrf\" value=\"" ^ user.csrf ^ "\">" ^
            "<button>Get input</button></form>"
        | None -> "<p>No input assigned.</p>"
        | Some fields ->
            let n = int_of_string (get fields "variant") in
            let input = Bj.File.read (variant c n "in") in
            let p1 = List.assoc_opt "part1" fields <> None in
            let p2 = List.assoc_opt "part2" fields <> None in
            "<h2>Your input</h2><pre>" ^ escape input ^ "</pre>" ^
            "<p>Part 1: " ^ (if p1 then "solved" else "unsolved") ^
            "; part 2: " ^ (if p2 then "solved" else "unsolved") ^ ".</p>" ^
            (if p1 then "<h2>Part 2</h2>" ^ Bj.File.read (path c.dir "part2.html") else "") ^
            (if time < c.starts || time >= c.starts + c.seconds then "" else
             if not p1 then answer_form c user 1 else if not p2 then answer_form c user 2 else "") ^
            (if p1 && p2 && time >= c.starts + c.seconds then
              match List.assoc_opt "certificate" fields with
              | Some token -> "<p>" ^ View.link ("/certificates/" ^ c.id ^ "/proof/" ^ token) "View certificate" ^ "</p>"
              | None -> "<form method=\"post\" enctype=\"multipart/form-data\" action=\"/certificates/" ^ c.id ^ "/certificate\">" ^
                  "<input type=\"hidden\" name=\"csrf\" value=\"" ^ user.csrf ^ "\">" ^
                  "<button>Claim certificate</button></form>" else "")) in
  page c.title ("<p>" ^ phase ^ ".</p>" ^
    (if time < c.starts then "" else "<h2>Part 1</h2>" ^ Bj.File.read (path c.dir "part1.html")) ^ participant)

let proof_fields c author completed =
  [ "version", "1"; "issuer", Account.domain (); "contest", c.id;
    "author", author; "completed", string_of_int completed ]

let signed_text fields = String.concat "" (List.map (fun (name, value) -> name ^ ": " ^ value ^ "\n") fields) ^ "\n"

let certificate c user fields =
  csrf fields user;
  let token = Bj.Contest.with_lock c.dir (fun () ->
    if now () < c.starts + c.seconds then deny "Contest is not finished";
    let saved = match assignment c user.Account.username with
      | Some saved -> saved | None -> deny "Contest not completed" in
    let completed = match List.assoc_opt "part1" saved, List.assoc_opt "part2" saved with
      | Some _, Some time -> int_of_string time | _ -> deny "Contest not completed" in
    match List.assoc_opt "certificate" saved with
    | Some token -> token
    | None ->
        let token = Bj.Crypto.hex (Bj.Crypto.random 16) in
        let fields = proof_fields c user.author completed in
        let secret = Bj.File.read (path (path (data ()) "keys") "private") in
        let signature = Bj.Crypto.hex (Bj.Crypto.sign secret (signed_text fields)) in
        Bj.Kv.write (path (path c.dir "proofs") token) (fields @ [ "signature", signature ]) "";
        Bj.Kv.write (assignment_file c user.username) (saved @ [ "certificate", token ]) "";
        token) in
  Admin.redirect ("/certificates/" ^ c.id ^ "/proof/" ^ token)

let proof c token =
  if String.length token <> 32 || not (String.for_all (function
    | '0'..'9' | 'a'..'f' -> true | _ -> false) token) then
    Admin.fail "404 Not Found" "Certificate not found";
  let file = path (path c.dir "proofs") token in
  if not (Sys.file_exists file) then Admin.fail "404 Not Found" "Certificate not found";
  let fields, body = Bj.Kv.read file in
  let issuer = get fields "issuer" and contest = get fields "contest" in
  let author = get fields "author" and completed = get fields "completed" in
  let payload = proof_fields c author (int_of_string completed) in
  let secret = Bj.File.read (path (path (data ()) "keys") "private") in
  if issuer <> Account.domain () || contest <> c.id || get fields "version" <> "1" || body <> "" ||
     not (Bj.Crypto.verify (Bj.Crypto.public_key secret) (signed_text payload)
       (Bj.Crypto.unhex (get fields "signature"))) then
    Admin.fail "404 Not Found" "Certificate not found";
  if (try Sys.getenv "QUERY_STRING" = "download=1" with Not_found -> false) then
    View.send "200 OK" "text/plain; charset=utf-8" (Bj.File.read file)
  else page "Certificate" ("<p>Verified completion of " ^ escape c.title ^ " by " ^
    escape author ^ " on " ^ Bj.Contest.utc (int_of_string completed) ^ ".</p>" ^
    "<p>" ^ View.link ("/certificates/" ^ c.id ^ "/proof/" ^ token ^ "?download=1")
      "Download signed record" ^ "</p>")

let index () =
  let contests = Array.to_list (Sys.readdir (root ())) |> List.filter Bj.Contest.id_ok |>
    List.filter_map (fun id -> try Some (load id) with _ -> None) |>
    List.sort (fun a b -> compare (int_of_string b.id) (int_of_string a.id)) in
  let rows = List.map (fun c -> "<li>" ^ View.link ("/certificates/" ^ c.id) c.title ^
    " · " ^ Bj.Contest.utc c.starts ^ "</li>") contests in
  let create = match Account.local () with
    | Some user when user.admin -> "<p>" ^ View.link "/certificates/new" "Create contest" ^ "</p>"
    | _ -> "" in
  page "Certificate contests" (create ^ "<ul>" ^ String.concat "" rows ^ "</ul>")

let new_form () =
  let user = Admin.admin () in
  page "New certificate contest" (
    "<form method=\"post\" enctype=\"multipart/form-data\" action=\"/certificates/new\">" ^
    "<input type=\"hidden\" name=\"csrf\" value=\"" ^ user.csrf ^ "\">" ^
    "<p><label>Title <input name=\"title\" required maxlength=\"100\"></label></p>" ^
    "<p><label>Starts (UTC, YYYY-MM-DDTHH:MM:SSZ) <input name=\"starts\" required></label></p>" ^
    "<p><label>Answer window (seconds) <input name=\"submissions\" type=\"number\" min=\"1\" required></label></p>" ^
    "<p><label>Part 1 (HTML)<br><textarea name=\"statement\" rows=\"10\" cols=\"80\" required></textarea></label></p>" ^
    "<p><label>Part 2 (HTML)<br><textarea name=\"statement2\" rows=\"10\" cols=\"80\" required></textarea></label></p>" ^
    "<p><label>Variants ZIP <input name=\"archive\" type=\"file\" accept=\".zip\" required></label></p>" ^
    "<p>ZIP layout: variants/1.in, 1.a, 1.b, 2.in, 2.a, 2.b, and so on.</p>" ^
    "<button>Create</button></form>")

let handle parts = match (try Sys.getenv "REQUEST_METHOD" with Not_found -> ""), parts with
  | "GET", [] -> index ()
  | "GET", [ "new" ] -> new_form ()
  | "POST", [ "new" ] ->
      let id = create (Admin.form ~limit:4194304 ()) in
      Admin.redirect ("/certificates/" ^ id)
  | "GET", [ id ] -> view (load id)
  | "POST", [ id; "assign" ] ->
      let user = match Account.local () with Some user -> user | None -> deny "Sign in first" in
      let fields = Bj.Form.read (Sys.getenv "CONTENT_TYPE") (Sys.getenv "CONTENT_LENGTH") in
      assign (load id) user fields
  | "POST", [ id; "answer" ] ->
      let user = match Account.local () with Some user -> user | None -> deny "Sign in first" in
      let fields = Bj.Form.read (Sys.getenv "CONTENT_TYPE") (Sys.getenv "CONTENT_LENGTH") in
      submit (load id) user fields
  | "POST", [ id; "certificate" ] ->
      let user = match Account.local () with Some user -> user | None -> deny "Sign in first" in
      let fields = Bj.Form.read (Sys.getenv "CONTENT_TYPE") (Sys.getenv "CONTENT_LENGTH") in
      certificate (load id) user fields
  | "GET", [ id; "proof"; token ] -> proof (load id) token
  | _ -> Admin.fail "404 Not Found" "Not found"
