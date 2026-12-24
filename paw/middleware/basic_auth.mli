(** HTTP Basic auth — answers 401 with a [WWW-Authenticate] challenge unless the request's
    credentials match. Credentials are compared in constant time.

    For protected routes, attach this paw with {!Endpoint.use_matched} or
    {!Endpoint.pipe_matched}. That guards real matches, whose handlers never run without the
    credentials, while keeping unrelated paths as 404. Attach it in the always phase, in front of
    the routes, only when every request to the endpoint should require credentials.

    {[
      endpoint
      |> Endpoint.app ssr_handler
      |> Endpoint.pipe_matched
           [ Basic_auth.make ~username:"admin" ~password:"admin" ~realm:"Admin" () ]
    ]} *)

(** Build the basic-auth paw guarding everything downstream. [realm] (default ["Restricted"])
    is shown in the browser's auth prompt. *)
val make : username:string -> password:string -> ?realm:string -> unit -> Pipeline.t
