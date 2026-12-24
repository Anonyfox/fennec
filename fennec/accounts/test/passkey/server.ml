(* An app with nothing but its passkeys, for passkey_test.ml. The page has what an app writes for them. *)

module A = Fennec_accounts.Accounts
open Paw

let page = {|<!DOCTYPE html>
<title>Passkeys</title>
<button onclick="addPasskey()">Add a passkey</button>
<button onclick="signIn()">Sign in</button>
<button onclick="secondFactor()">Password, then passkey</button>
<p id="said"></p>
<script>
const post = (url, body) =>
  fetch(url, { method: 'POST', headers: { 'content-type': 'application/json' }, body: JSON.stringify(body) }).then((r) => r.json());
const options = (url) => fetch(url).then((r) => r.json());

async function create(url, finish) {
  const o = await options(url);
  const credential = await navigator.credentials.create({ publicKey: PublicKeyCredential.parseCreationOptionsFromJSON(o.publicKey) });
  return post(finish, { ...credential.toJSON(), token: o.token });
}
async function get(url, finish, more) {
  const o = await options(url);
  const credential = await navigator.credentials.get({ publicKey: PublicKeyCredential.parseRequestOptionsFromJSON(o.publicKey) });
  return post(finish, { ...credential.toJSON(), token: o.token, ...more });
}

const show = (what) => { document.querySelector('#said').textContent = what; };
const told = (work) => { show(''); return work.then((a) => show(a.error ? 'refused: ' + JSON.stringify(a.error) : 'done'), (e) => show(e.name)); };
const addPasskey = () => told(create('/passkey/register/options', '/passkey/register'));
const signIn = () => told(get('/passkey/login/options', '/passkey/login'));
const secondFactor = () =>
  told(post('/password', {}).then((a) => get('/passkey/mfa/options', '/passkey/mfa', { mfaToken: a.mfaToken })));
</script>|}

let ok = function Ok x -> x | Error _ -> failwith "it should have worked"

let () =
  Mirage_crypto_rng_unix.use_default ();
  let port = int_of_string (Sys.getenv "PORT") in
  let a = A.make ~secret:"a secret of this test, 0123456789 0123456789" ~store:(A.Advanced.memory_store ()) ~password_hasher:(A.password_hasher ~iterations:1000 ()) () in
  let rp = A.Passkey.relying_party ~id:"localhost" ~name:"Passkeys" ~origins:[ Printf.sprintf "http://localhost:%d" port ] ()|> ok in
  let ada = ok (A.create_user a ~username:"ada" ~password:"a long password" ()) in
  let who c = Conn.text c (match A.user_id c with Some id when id = ada.id -> "ada" | Some _ -> "somebody else" | None -> "nobody") in
  let done_ c = Conn.json c "{}" in
  let enter c = A.set_login_cookie a c (snd (ok (A.login_with_password a (A.By_username "ada") ~password:"a long password"))) |> done_ in
  (* with a second factor of any kind, a password alone opens nothing any more *)
  let lock c =
    let setup = ok (A.enroll_totp a ada.id) in
    ignore (ok (A.confirm_totp_enrollment a setup.enrollment.id ~code:(A.Mfa.totp_code ~time:(Unix.gettimeofday ()) setup.totp)));
    done_ c
  in
  let password c =
    match ok (A.login_with_password_completion a (A.By_username "ada") ~password:"a long password") with
    | Complete_login _ -> Conn.json c {|{"error":"it asked for no second factor"}|}
    | Step_up_required { step_up; _ } -> Conn.json c (Printf.sprintf {|{"mfaToken":"%s"}|} (A.Challenge.token_to_string step_up.token))
  in
  let remove c =
    ok (A.linked_identities a ada.id) |> List.iter (fun (link : A.Identity.link) -> ignore (ok (A.unlink_identity a ada.id link.key)));
    done_ c
  in
  let at path make = make a rp ~path () in
  serve
    [ Endpoint.make ~name:"passkeys" ()
      |> Endpoint.use (A.paw a ())
      |> Endpoint.pipe
           [ at "/passkey/register/options" A.Advanced.passkey_registration_options_paw; at "/passkey/register" A.Advanced.passkey_registration_finish_paw;
             at "/passkey/login/options" A.Advanced.passkey_assertion_options_paw; at "/passkey/login" A.Advanced.passkey_assertion_finish_paw;
             at "/passkey/mfa/options" A.Advanced.mfa_passkey_assertion_options_paw; at "/passkey/mfa" A.Advanced.mfa_passkey_assertion_finish_paw ]
      |> Endpoint.get "/" (fun c -> Conn.html c page)
      |> Endpoint.get "/who" who |> Endpoint.post "/enter" enter |> Endpoint.post "/leave" (fun c -> done_ (A.logout a c)) |> Endpoint.post "/lock" lock
      |> Endpoint.post "/password" password |> Endpoint.post "/remove" remove ]
