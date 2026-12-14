let path = Filename.concat
let data () = Sys.getenv "OPENHOST_APP_DATA_DIR"
let root () = path (data ()) "certificates"
let now () = int_of_float (Unix.time ())
let get = Bj.Kv.get
let bad = Admin.bad
let deny text = Admin.fail "403 Forbidden" text
let escape = View.escape
let link = View.link

type problem = { name : string; title : string; dir : string; points : int list; variants : int }
type contest = { id : string; dir : string; title : string; starts : int; seconds : int;
  published : bool; problems : problem list }

let problem dir name =
  let dir = path (path dir "problems") name in
  let fields, _ = Bj.Kv.read (path dir "problem.txt") in
  { name; dir; title = get fields "title";
    points = List.map int_of_string (String.split_on_char ',' (get fields "points"));
    variants = int_of_string (get fields "variants") }

let load id =
  if not (Bj.Contest.id_ok id) then Admin.fail "404 Not Found" "Contest not found";
  let dir = path (root ()) id in
  if not (Sys.file_exists (path dir "contest.txt")) then Admin.fail "404 Not Found" "Contest not found";
  let fields, _ = Bj.Kv.read (path dir "contest.txt") in
  let names = Array.to_list (Sys.readdir (path dir "problems")) |>
    List.filter (fun name -> String.length name = 1 && name.[0] >= 'a' && name.[0] <= 'z') |>
    List.sort compare in
  { id; dir; title = get fields "title"; starts = int_of_string (get fields "starts");
    seconds = int_of_string (get fields "seconds"); published = get fields "published" = "yes";
    problems = List.map (problem dir) names }

let visible c = if not c.published then Admin.fail "404 Not Found" "Contest not found"
let draft c = if c.published then Admin.fail "409 Conflict" "Contest is published"
let find_problem c name = match List.find_opt (fun p -> p.name = name) c.problems with
  | Some p -> p | None -> Admin.fail "404 Not Found" "Problem not found"
let draft_lock id f = Bj.Contest.with_lock (root ()) (fun () ->
  let c = load id in
  Bj.Contest.with_lock c.dir (fun () -> let c = load id in draft c; f c))
let open_now c time = c.starts <= time && time < c.starts + c.seconds
let total c = List.fold_left (fun n p -> n + List.fold_left (+) 0 p.points) 0 c.problems
let parts c = List.fold_left (fun n p -> n + List.length p.points) 0 c.problems
let member c username = path (path c.dir "assignments") username
let assignment c p username =
  let file = path (member c username) p.name in
  if Sys.file_exists file then Some (fst (Bj.Kv.read file)) else None

let progress c p username =
  match assignment c p username with
  | None -> 0, 0, 0
  | Some fields ->
      let rec solved i last =
        if i > List.length p.points then i - 1, last else
        match List.assoc_opt ("part" ^ string_of_int i) fields with
        | None -> i - 1, last | Some time -> solved (i + 1) (int_of_string time) in
      let count, last = solved 1 0 in
      let score = List.fold_left (+) 0 (List.filteri (fun i _ -> i < count) p.points) in
      count, score, last

let score c username =
  List.fold_left (fun (points, solved, last) p ->
    let n, value, time = progress c p username in
    points + value, solved + n, max last time) (0, 0, 0) c.problems

let standings c =
  Array.to_list (Sys.readdir (path c.dir "assignments")) |>
  List.filter Account.username_ok |>
  List.map (fun username -> username, score c username) |>
  List.sort (fun (a, (x, _, time_a)) (b, (y, _, time_b)) ->
    let result = compare y x in
    if result <> 0 then result else
    let result = compare (if x = 0 then max_int else time_a) (if y = 0 then max_int else time_b) in
    if result <> 0 then result else String.compare a b)

let ranked c =
  let rec go position previous rank = function
    | [] -> []
    | (username, ((points, _, last) as result)) :: rest ->
        let rank = if previous = (points, last) then rank else position in
        (rank, username, result) :: go (position + 1) (points, last) rank rest in
  go 1 (-1, -1) 0 (standings c)

let page ?(headers=[]) c active title body =
  let base = "/certificates/" ^ c.id in
  let destinations = [ "Problems", base; "My score", base ^ "/score";
    "Standings", base ^ "/standings"; "Certificate", base ^ "/certificate" ] @
    (match Account.local () with Some user when user.admin -> [ "Manage", base ^ "/manage" ] | _ -> []) in
  let nav = "<nav class=\"contest-nav\">" ^ String.concat "" (List.map (fun (name, url) ->
    "<a href=\"" ^ url ^ "\"" ^ (if active = name then " class=\"current\"" else "") ^ ">" ^ name ^ "</a>") destinations) ^ "</nav>" in
  View.send ~headers "200 OK" "text/html; charset=utf-8"
    (View.page title (Account.navigation (Account.local ()) ^ nav ^
      "<div class=\"certificate-contest\">" ^ body ^ "</div>"))

let bundle bytes =
  if bytes = "" then bad "Choose a ZIP file";
  let temporary = path (root ()) (".upload-" ^ Bj.Sub.id ()) in
  Bj.Admin_data.write temporary bytes 0o600;
  Fun.protect ~finally:(fun () -> Unix.unlink temporary) (fun () ->
    let zip = Zip.open_in temporary in
    Fun.protect ~finally:(fun () -> Zip.close_in zip) (fun () ->
      let entries = Zip.entries zip in
      if List.length entries > 402 then bad "Too many part or variant files";
      let files = Hashtbl.create 402 and size = ref 0 in
      List.iter (fun (entry : Zip.entry) ->
        let name = entry.filename in
        if entry.is_directory then begin
          if name <> "parts/" && name <> "variants/" then bad "Invalid ZIP directory"
        end else begin
          let folder, file = match String.split_on_char '/' name with
            | [ folder; file ] when folder = "parts" || folder = "variants" -> folder, file
            | _ -> bad "Invalid ZIP path" in
          let number, suffix = match String.split_on_char '.' file with
            | [ number; suffix ] -> number, suffix | _ -> bad "Invalid file name" in
          let n = match int_of_string_opt number with Some n -> n | None -> 0 in
          if n < 1 || n > 100 || string_of_int n <> number ||
             not (List.mem suffix (if folder = "parts" then [ "html"; "points" ] else [ "in"; "out" ])) then
            bad "Invalid file name";
          if Hashtbl.mem files name then bad "Duplicate ZIP entry";
          let limit = match suffix with "html" -> 100000 | "points" -> 12 | "in" -> 2097152 | _ -> 26000 in
          if entry.uncompressed_size < 0 || entry.uncompressed_size > limit || entry.compressed_size < 0 then
            bad "File too large";
          size := !size + entry.uncompressed_size;
          if !size > 16777216 then bad "Archive too large";
          let text = Zip.read_entry zip entry in
          if String.length text <> entry.uncompressed_size || String.length text > limit then bad "Invalid file size";
          Hashtbl.add files name text
        end) entries;
      let count folder extension = Hashtbl.fold (fun name _ n ->
        if String.starts_with ~prefix:(folder ^ "/") name && Filename.check_suffix name extension then n + 1 else n)
        files 0 in
      let part_count = count "parts" ".html" and variant_count = count "variants" ".in" in
      if part_count < 1 || variant_count < 2 || Hashtbl.length files <> 2 * (part_count + variant_count) then
        bad "Incomplete parts or variants";
      let file name = match Hashtbl.find_opt files name with
        | Some value -> value | None -> bad "Parts and variants must be numbered from 1" in
      let points = List.init part_count (fun i ->
        let n = string_of_int (i + 1) in
        let text = file ("parts/" ^ n ^ ".html") in
        if String.trim text = "" then bad "Empty part statement";
        let weight = match int_of_string_opt (String.trim (file ("parts/" ^ n ^ ".points"))) with
          | Some value when value > 0 && value <= 1000 -> value | _ -> bad "Invalid part points" in
        text, weight) in
      let variants = List.init variant_count (fun i ->
        let n = string_of_int (i + 1) in
        let input = file ("variants/" ^ n ^ ".in") in
        let answers = String.split_on_char '\n' (String.trim (file ("variants/" ^ n ^ ".out"))) |>
          List.map String.trim in
        if List.length answers <> part_count ||
           List.exists (fun answer -> answer = "" || String.length answer > 256) answers then
          bad "One answer per part is required";
        input, answers) in
      points, variants))

let csrf fields user =
  if not (Bj.Contest.same (Admin.get fields "csrf") user.Account.csrf) then
    Admin.fail "403 Forbidden" "Invalid form token"

let require_user () = match Account.local () with Some user -> user | None -> deny "Sign in first"

let create fields =
  let title = Admin.get fields "title" in
  (try Bj.Admin_data.title title with Failure text -> bad text);
  let starts = try Bj.Contest.timestamp (Admin.get fields "starts") with _ -> bad "Invalid UTC start" in
  let seconds = try int_of_string (Admin.get fields "submissions") with _ -> bad "Invalid duration" in
  if starts <= now () || seconds < 1 || seconds > 30 * 24 * 60 * 60 then bad "Invalid schedule";
  Bj.Contest.with_lock (root ()) (fun () ->
    let next = path (root ()) ".next" in
    let rec free id = if Sys.file_exists (path (root ()) (string_of_int id)) then free (id + 1) else id in
    let id = free (if Sys.file_exists next then int_of_string (String.trim (Bj.File.read next)) else 1) in
    if id > 999999999999999 then failwith "No contest IDs left";
    Bj.Admin_data.write next (string_of_int (id + 1) ^ "\n") 0o600;
    let dir = path (root ()) (string_of_int id) in
    Unix.mkdir dir 0o700;
    List.iter (fun name -> Unix.mkdir (path dir name) 0o700) [ "problems"; "assignments"; "awards"; "proofs" ];
    Bj.Kv.write (path dir "contest.txt") [ "title", title; "starts", string_of_int starts;
      "seconds", string_of_int seconds; "published", "no" ] "";
    string_of_int id)

let add_problem id fields =
  let title = Admin.get fields "title" in
  (try Bj.Admin_data.title title with Failure text -> bad text);
  let statements, variants = try bundle (Admin.get fields "archive") with
    | Zip.Error (_, _, text) -> bad ("Invalid ZIP: " ^ text)
    | End_of_file | Sys_error _ -> bad "Invalid ZIP" in
  draft_lock id (fun c ->
    let folder = path c.dir "problems" in
    let rec next n =
      if n > Char.code 'z' then bad "Maximum 26 problems";
      let name = String.make 1 (Char.chr n) in
      if Sys.file_exists (path folder name) then next (n + 1) else name in
    let name = next (Char.code 'a') in
    let staged = path folder (".new-" ^ Bj.Sub.id ()) in
    Unix.mkdir staged 0o700;
    Fun.protect ~finally:(fun () -> if Sys.file_exists staged then Bj.Admin_data.remove staged) (fun () ->
      List.iter (fun dir -> Unix.mkdir (path staged dir) 0o700) [ "parts"; "variants" ];
      Bj.Kv.write (path staged "problem.txt") [ "title", title;
        "points", String.concat "," (List.map (fun (_, weight) -> string_of_int weight) statements);
        "variants", string_of_int (List.length variants) ] "";
      List.iteri (fun i (html, _) ->
        Bj.Admin_data.write (path (path staged "parts") (string_of_int (i + 1) ^ ".html")) html 0o600) statements;
      List.iteri (fun i (input, answers) ->
        let base = path (path staged "variants") (string_of_int (i + 1)) in
        Bj.Admin_data.write (base ^ ".in") input 0o600;
        Bj.Admin_data.write (base ^ ".out") (String.concat "\n" answers ^ "\n") 0o600) variants;
      Sys.rename staged (path folder name)))

let publish id =
  draft_lock id (fun c ->
    if c.problems = [] || c.starts <= now () then bad "Add problems and set a future start";
    Bj.Kv.write (path c.dir "contest.txt") [ "title", c.title; "starts", string_of_int c.starts;
      "seconds", string_of_int c.seconds; "published", "yes" ] "")

let assigned c p username =
  Bj.Contest.with_lock c.dir (fun () ->
    if not (open_now c (now ())) then deny "Assignments are closed";
    match assignment c p username with
    | Some _ -> ()
    | None ->
        let counts = Array.make (p.variants + 1) 0 in
        let folder = path c.dir "assignments" in
        Array.iter (fun name ->
          if Account.username_ok name then match assignment c p name with
          | None -> ()
          | Some fields ->
              let n = int_of_string (get fields "variant") in
              if n < 1 || n > p.variants then failwith "Invalid assignment";
              counts.(n) <- counts.(n) + 1) (Sys.readdir folder);
        let best = ref 1 in
        for n = 2 to p.variants do if counts.(n) < counts.(!best) then best := n done;
        let user_dir = member c username in
        if not (Sys.file_exists user_dir) then Unix.mkdir user_dir 0o700;
        Bj.Kv.write (path user_dir p.name) [ "variant", string_of_int !best ] "")

let replace fields name value = List.filter (fun (key, _) -> key <> name) fields @ [ name, value ]

let answer c p user fields =
  csrf fields user;
  let number = match int_of_string_opt (Admin.get fields "part") with
    | Some n when n >= 1 && n <= List.length p.points -> n | _ -> bad "Invalid part" in
  let response = String.trim (Admin.get fields "answer") in
  if response = "" || String.length response > 256 then bad "Invalid answer";
  Bj.Contest.with_lock c.dir (fun () ->
    let accepted = now () in
    if not (open_now c accepted) then deny "Answers are closed";
    let fields = match assignment c p user.Account.username with
      | Some fields -> fields | None -> deny "Get your input first" in
    let solved, _, _ = progress c p user.username in
    if number > solved + 1 then deny "Solve the previous part first";
    if number = solved + 1 then begin
      let variant = int_of_string (get fields "variant") in
      if variant < 1 || variant > p.variants then failwith "Invalid assignment";
      let text = Bj.File.read (path (path p.dir "variants") (string_of_int variant ^ ".out")) in
      let expected = List.nth (String.split_on_char '\n' (String.trim text)) (number - 1) in
      let last = match List.assoc_opt "last" fields with Some time -> int_of_string time | None -> 0 in
      if last + 3 > accepted then Admin.fail "429 Too Many Requests" "Wait before trying again";
      let key = "part" ^ string_of_int number in
      let update value = Bj.Kv.write (path (member c user.username) p.name) (replace fields key value) "" in
      if not (Bj.Contest.same response expected) then begin
        Bj.Kv.write (path (member c user.username) p.name) (replace fields "last" (string_of_int accepted)) "";
        bad "Wrong answer"
      end;
      update (string_of_int accepted)
    end);
  Admin.redirect ("/certificates/" ^ c.id ^ "/problem/" ^ p.name)

let award_file c username = path (path c.dir "awards") username
let proof_fields c author points steps completed =
  [ "version", "1"; "issuer", Account.domain (); "contest", c.id;
    "author", author; "score", string_of_int points; "parts", string_of_int steps;
    "completed", string_of_int completed ]
let signed fields = String.concat "" (List.map (fun (name, value) -> name ^ ": " ^ value ^ "\n") fields) ^ "\n"

let claim c user =
  let token = Bj.Contest.with_lock c.dir (fun () ->
    if now () < c.starts + c.seconds then deny "Contest is not finished";
    let points, steps, completed = score c user.Account.username in
    if steps <> parts c then deny "Contest not completed";
    let award = award_file c user.username in
    if Sys.file_exists award then get (fst (Bj.Kv.read award)) "token" else begin
      let token = Bj.Crypto.hex (Bj.Crypto.random 16) in
      let fields = proof_fields c user.author points steps completed in
      let secret = Bj.File.read (path (path (data ()) "keys") "private") in
      let signature = Bj.Crypto.hex (Bj.Crypto.sign secret (signed fields)) in
      Bj.Kv.write (path (path c.dir "proofs") token) (fields @ [ "signature", signature ]) "";
      Bj.Kv.write award [ "token", token ] "";
      token
    end) in
  Admin.redirect ("/certificates/" ^ c.id ^ "/proof/" ^ token)

let proof c token =
  if String.length token <> 32 || not (String.for_all (function '0'..'9' | 'a'..'f' -> true | _ -> false) token) then
    Admin.fail "404 Not Found" "Certificate not found";
  let file = path (path c.dir "proofs") token in
  if not (Sys.file_exists file) then Admin.fail "404 Not Found" "Certificate not found";
  let fields, body = Bj.Kv.read file in
  let author = get fields "author" and completed = int_of_string (get fields "completed") in
  let points = int_of_string (get fields "score") and steps = int_of_string (get fields "parts") in
  let payload = proof_fields c author points steps completed in
  let secret = Bj.File.read (path (path (data ()) "keys") "private") in
  if get fields "issuer" <> Account.domain () || get fields "contest" <> c.id ||
     get fields "version" <> "1" || body <> "" ||
     not (Bj.Crypto.verify (Bj.Crypto.public_key secret) (signed payload)
       (Bj.Crypto.unhex (get fields "signature"))) then
    Admin.fail "404 Not Found" "Certificate not found";
  if (try Sys.getenv "QUERY_STRING" = "download=1" with Not_found -> false) then
    View.send "200 OK" "text/plain; charset=utf-8" (Bj.File.read file)
  else Admin.page "Certificate" ("<p>Verified completion of " ^ escape c.title ^ " by " ^
    escape author ^ " on " ^ Bj.Contest.utc completed ^ ".</p><p>" ^
    string_of_int steps ^ " parts accepted · " ^ string_of_int points ^ " points.</p><p>" ^
    link ("/certificates/" ^ c.id ^ "/proof/" ^ token ^ "?download=1") "Download signed record" ^ "</p>")

let index () =
  let contests = Array.to_list (Sys.readdir (root ())) |> List.filter Bj.Contest.id_ok |>
    List.filter_map (fun id -> try Some (load id) with _ -> None) |>
    List.sort (fun a b -> compare (int_of_string b.id) (int_of_string a.id)) in
  let admin = match Account.local () with Some user when user.admin -> true | _ -> false in
  let rows = List.filter_map (fun c -> if not (c.published || admin) then None else
    Some ("<li>" ^ link ("/certificates/" ^ c.id ^ (if c.published then "" else "/manage")) c.title ^
      (if c.published then " · " ^ Bj.Contest.utc c.starts else " · draft") ^ "</li>")) contests in
  Admin.page "Certificate contests" ((if admin then "<p>" ^ link "/certificates/new" "Create contest" ^ "</p>" else "") ^
    "<ul>" ^ String.concat "" rows ^ "</ul>")

let overview c =
  visible c;
  let time = now () in
  let user = Account.local () in
  let scoreline = match user with
    | None -> "<p>Sign in to participate.</p>"
    | Some user ->
        let points, steps, _ = score c user.username in
        let rank = match List.find_opt (fun (_, name, _) -> name = user.username) (ranked c) with
          | Some (number, _, _) -> string_of_int number | None -> "—" in
        "<div class=\"scoreline\"><b>My score: " ^ string_of_int points ^ "/" ^ string_of_int (total c) ^
        " points</b> · " ^ string_of_int steps ^ "/" ^ string_of_int (parts c) ^
        " parts solved · Live rank " ^ rank ^ "</div>" in
  let rows = List.map (fun p ->
    let solved, earned, _ = match user with Some user -> progress c p user.username | None -> 0, 0, 0 in
    let next = if solved = List.length p.points then "Completed" else if time < c.starts then "Not started"
      else if time >= c.starts + c.seconds then "Closed" else "Part " ^ string_of_int (solved + 1) ^ " available" in
    "<tr><td>" ^ link ("/certificates/" ^ c.id ^ "/problem/" ^ p.name) (String.uppercase_ascii p.name ^ ". " ^ p.title) ^
    "</td><td>" ^ string_of_int solved ^ "/" ^ string_of_int (List.length p.points) ^
    " parts</td><td class=\"num\"><b>" ^ string_of_int earned ^ "/" ^
    string_of_int (List.fold_left (+) 0 p.points) ^ "</b></td><td>" ^ next ^ "</td></tr>") c.problems in
  let phase = if time < c.starts then "Starts " ^ Bj.Contest.utc c.starts else
    if open_now c time then "Answers close " ^ Bj.Contest.utc (c.starts + c.seconds) else "Finished" in
  page c "Problems" c.title ("<p>" ^ phase ^ ".</p>" ^ scoreline ^
    "<h2>Problems</h2><table><tr><th>Problem</th><th>Parts</th><th>Earned</th><th>Next</th></tr>" ^
    String.concat "" rows ^ "</table>")

let form c p user number =
  "<form method=\"post\" enctype=\"multipart/form-data\" action=\"/certificates/" ^ c.id ^
  "/problem/" ^ p.name ^ "/answer\"><input type=\"hidden\" name=\"csrf\" value=\"" ^ user.Account.csrf ^
  "\"><input type=\"hidden\" name=\"part\" value=\"" ^ string_of_int number ^
  "\"><p><label>Answer <input name=\"answer\" required maxlength=\"256\"></label> " ^
  "<button>Submit</button></p></form>"

let problem_page c p =
  visible c;
  let time = now () in
  let user = Account.local () in
  let saved = match user with Some user -> assignment c p user.username | None -> None in
  let solved, earned, _ = match user with Some user -> progress c p user.username | None -> 0, 0, 0 in
  let rows = List.mapi (fun i points ->
    let status = if i < solved then "solved" else if time >= c.starts + c.seconds then "closed"
      else if i = solved && open_now c time then "available" else "locked" in
    "<tr><td>Part " ^ string_of_int (i + 1) ^ "</td><td>" ^ status ^ "</td><td class=\"num\">" ^
    (if i < solved then "+" else "") ^ string_of_int points ^ " points</td></tr>") p.points in
  let input = match user, saved with
    | None, _ -> "<p>Sign in to receive an input.</p>"
    | Some user, None when open_now c time ->
        "<form method=\"post\" enctype=\"multipart/form-data\" action=\"/certificates/" ^ c.id ^
        "/problem/" ^ p.name ^ "/assign\"><input type=\"hidden\" name=\"csrf\" value=\"" ^ user.csrf ^
        "\"><button>Get input</button></form>"
    | Some _, None -> "<p>No input assigned.</p>"
    | Some _, Some fields ->
        let variant = int_of_string (get fields "variant") in
        "<h2>Your input</h2><pre>" ^ escape (Bj.File.read
          (path (path p.dir "variants") (string_of_int variant ^ ".in"))) ^ "</pre>" in
  let statements = if time < c.starts then "" else
    String.concat "" (List.init (min (List.length p.points) (solved + 1)) (fun i ->
      "<h2>Part " ^ string_of_int (i + 1) ^ "</h2>" ^
      Bj.File.read (path (path p.dir "parts") (string_of_int (i + 1) ^ ".html")))) in
  let answer_form = match user, saved with
    | Some user, Some _ when open_now c time && solved < List.length p.points -> form c p user (solved + 1)
    | _ -> "" in
  page c "Problems" (String.uppercase_ascii p.name ^ ". " ^ p.title)
    ("<p>" ^ escape p.title ^ " · " ^ string_of_int solved ^ "/" ^ string_of_int (List.length p.points) ^
     " parts · <b>" ^ string_of_int earned ^ "/" ^
     string_of_int (List.fold_left (+) 0 p.points) ^ " points earned</b>.</p>" ^
     "<table><tr><th>Step</th><th>Status</th><th>Value</th></tr>" ^ String.concat "" rows ^ "</table>" ^
     input ^ statements ^ answer_form)

let score_page c =
  visible c;
  let user = Account.local () in
  let rows = List.map (fun p ->
    let solved, points, _ = match user with Some user -> progress c p user.username | None -> 0, 0, 0 in
    "<tr><td>" ^ link ("/certificates/" ^ c.id ^ "/problem/" ^ p.name) p.title ^ "</td><td>" ^
    string_of_int solved ^ "/" ^ string_of_int (List.length p.points) ^ "</td><td class=\"num\">" ^
    string_of_int points ^ "/" ^ string_of_int (List.fold_left (+) 0 p.points) ^ "</td></tr>") c.problems in
  let points, steps, _ = match user with Some user -> score c user.username | None -> 0, 0, 0 in
  page c "My score" "My score" ("<p>Each accepted part adds its points immediately.</p>" ^
    "<table><tr><th>Problem</th><th>Parts</th><th>Earned</th></tr>" ^ String.concat "" rows ^
    "<tr><th>Total</th><th>" ^ string_of_int steps ^ "/" ^ string_of_int (parts c) ^
    "</th><th class=\"num\">" ^ string_of_int points ^ "/" ^ string_of_int (total c) ^
    "</th></tr></table>")

let standings_page c =
  visible c;
  let rows = List.map (fun (rank, username, (points, solved, last)) ->
    "<tr><td>" ^ string_of_int rank ^ "</td><td>" ^ escape (Account.author username) ^
    "</td><td class=\"num\">" ^ string_of_int points ^ "</td><td>" ^
    string_of_int solved ^ "/" ^ string_of_int (parts c) ^ "</td><td>" ^
    (if last = 0 then "—" else Bj.Contest.utc last) ^ "</td></tr>") (ranked c) in
  page ~headers:[ "Refresh", "10" ] c "Standings" "Standings"
    ("<p>Live scores update as parts are accepted.</p><table><tr><th>Rank</th><th>Account</th>" ^
     "<th>Score</th><th>Parts</th><th>Last score</th></tr>" ^
     String.concat "" rows ^ "</table>")

let certificate_page c =
  visible c;
  let user = require_user () in
  let points, solved, _ = score c user.username in
  let complete = solved = parts c in
  let award = award_file c user.username in
  let action = if not complete then "<p>Not yet eligible. Complete every part before answers close.</p>"
    else if now () < c.starts + c.seconds then "<p>Eligible after the contest closes.</p>"
    else if Sys.file_exists award then
      "<p>" ^ link ("/certificates/" ^ c.id ^ "/proof/" ^ get (fst (Bj.Kv.read award)) "token") "View certificate" ^ "</p>"
    else "<form method=\"post\" enctype=\"multipart/form-data\" action=\"/certificates/" ^ c.id ^
      "/certificate\"><input type=\"hidden\" name=\"csrf\" value=\"" ^ user.csrf ^
      "\"><button>Claim certificate</button></form>" in
  page c "Certificate" "Certificate" ("<p>" ^ string_of_int solved ^ "/" ^ string_of_int (parts c) ^
    " required parts solved · " ^ string_of_int points ^ "/" ^ string_of_int (total c) ^
    " points.</p>" ^ action)

let manage c =
  ignore (Admin.admin ());
  let rows = List.map (fun p -> "<tr><td>" ^ escape (String.uppercase_ascii p.name ^ ". " ^ p.title) ^
    "</td><td>" ^ string_of_int (List.length p.points) ^ "</td><td>" ^
    String.concat ", " (List.map string_of_int p.points) ^ "</td><td>" ^ string_of_int p.variants ^
    "</td><td>" ^ (if c.published then "" else
      "<form method=\"post\" enctype=\"multipart/form-data\" action=\"/certificates/" ^ c.id ^
      "/manage/p/" ^ p.name ^ "/delete\"><input type=\"hidden\" name=\"csrf\" value=\"" ^
      (Admin.admin ()).csrf ^ "\"><button>Delete</button></form>") ^ "</td></tr>") c.problems in
  let base = "/certificates/" ^ c.id ^ "/manage" in
  let controls = if c.published then "" else
    "<form method=\"post\" enctype=\"multipart/form-data\" action=\"" ^ base ^ "/p\">" ^
    "<input type=\"hidden\" name=\"csrf\" value=\"" ^ (Admin.admin ()).csrf ^ "\">" ^
    "<p><label>Problem title <input name=\"title\" required maxlength=\"100\"></label></p>" ^
    "<p><label>Problem ZIP <input name=\"archive\" type=\"file\" accept=\".zip\" required></label></p>" ^
    "<p>ZIP layout: parts/1.html, 1.points, 2.html, 2.points; " ^
    "variants/1.in, 1.out, 2.in, 2.out. Each .out has one answer per part.</p>" ^
    "<button>Add problem</button></form>" ^
    "<form method=\"post\" enctype=\"multipart/form-data\" action=\"" ^ base ^ "/publish\">" ^
    "<input type=\"hidden\" name=\"csrf\" value=\"" ^ (Admin.admin ()).csrf ^
    "\"><button>Publish contest</button></form>" ^
    "<form method=\"post\" enctype=\"multipart/form-data\" action=\"" ^ base ^ "/delete\">" ^
    "<input type=\"hidden\" name=\"csrf\" value=\"" ^ (Admin.admin ()).csrf ^
    "\"><button>Delete draft</button></form>" in
  page c "Manage" c.title ("<p>" ^ (if c.published then "Published" else "Draft") ^
    " · Starts " ^ Bj.Contest.utc c.starts ^ " · Answer window " ^ string_of_int c.seconds ^
    " seconds.</p><table><tr><th>Problem</th><th>Parts</th><th>Points per part</th><th>Variants</th><th></th></tr>" ^
    String.concat "" rows ^ "</table>" ^ controls)

let new_form () =
  let user = Admin.admin () in
  Admin.page "New certificate contest" (
    "<form method=\"post\" enctype=\"multipart/form-data\" action=\"/certificates/new\">" ^
    "<input type=\"hidden\" name=\"csrf\" value=\"" ^ user.csrf ^ "\">" ^
    "<p><label>Title <input name=\"title\" required maxlength=\"100\"></label></p>" ^
    "<p><label>Starts (UTC, YYYY-MM-DDTHH:MM:SSZ) <input name=\"starts\" required></label></p>" ^
    "<p><label>Answer window (seconds) <input name=\"submissions\" type=\"number\" min=\"1\" required></label></p>" ^
    "<button>Create draft</button></form>")

let handle parts = match (try Sys.getenv "REQUEST_METHOD" with Not_found -> ""), parts with
  | "GET", [] -> index ()
  | "GET", [ "new" ] -> new_form ()
  | "POST", [ "new" ] -> Admin.redirect ("/certificates/" ^ create (Admin.form ()) ^ "/manage")
  | "GET", [ id; "manage" ] -> manage (load id)
  | "POST", [ id; "manage"; "p" ] ->
      let fields = Admin.form ~limit:4194304 () in
      ignore (Admin.admin ()); add_problem id fields;
      Admin.redirect ("/certificates/" ^ id ^ "/manage")
  | "POST", [ id; "manage"; "p"; name; "delete" ] ->
      ignore (Admin.form ());
      ignore (Admin.admin ());
      draft_lock id (fun c ->
        let p = find_problem c name in
        Bj.Admin_data.remove p.dir);
      Admin.redirect ("/certificates/" ^ id ^ "/manage")
  | "POST", [ id; "manage"; "publish" ] ->
      ignore (Admin.form ()); ignore (Admin.admin ()); publish id;
      Admin.redirect ("/certificates/" ^ id)
  | "POST", [ id; "manage"; "delete" ] ->
      ignore (Admin.form ()); ignore (Admin.admin ());
      draft_lock id (fun c -> Bj.Admin_data.remove c.dir);
      Admin.redirect "/certificates"
  | "GET", [ id ] -> overview (load id)
  | "GET", [ id; "score" ] -> score_page (load id)
  | "GET", [ id; "standings" ] -> standings_page (load id)
  | "GET", [ id; "certificate" ] -> certificate_page (load id)
  | "GET", [ id; "problem"; name ] ->
      let c = load id in visible c;
      problem_page c (find_problem c name)
  | "POST", [ id; "problem"; name; action ] when action = "assign" || action = "answer" ->
      let user = require_user () in
      let fields = Bj.Form.read (Sys.getenv "CONTENT_TYPE") (Sys.getenv "CONTENT_LENGTH") in
      csrf fields user;
      let c = load id in visible c;
      let p = find_problem c name in
      if action = "assign" then (assigned c p user.username; Admin.redirect ("/certificates/" ^ id ^ "/problem/" ^ name))
      else answer c p user fields
  | "POST", [ id; "certificate" ] ->
      let user = require_user () in
      let fields = Bj.Form.read (Sys.getenv "CONTENT_TYPE") (Sys.getenv "CONTENT_LENGTH") in
      csrf fields user;
      let c = load id in visible c;
      claim c user
  | "GET", [ id; "proof"; token ] -> let c = load id in visible c; proof c token
  | _ -> Admin.fail "404 Not Found" "Not found"
