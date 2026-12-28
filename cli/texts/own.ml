let place = "Fennec"
let langs = [ "de"; "fr"; "es"; "it"; "nl"; "pt"; "pl" ]

(* by the word in the files of an app that has them *)
let forms =
  [ ("is required", [ "fehlt"; "est obligatoire"; "es obligatorio"; "è obbligatorio"; "is verplicht"; "é obrigatório"; "jest wymagane" ]);
    ("must not be empty", [ "darf nicht leer sein"; "ne doit pas être vide"; "no puede estar vacío"; "non può essere vuoto"; "mag niet leeg zijn"; "não pode ficar vazio"; "nie może być puste" ]);
    ("must be at least {n} characters", [ "muss mindestens {n} Zeichen haben"; "doit avoir au moins {n} caractères"; "debe tener al menos {n} caracteres"; "deve avere almeno {n} caratteri"; "moet minstens {n} tekens hebben"; "deve ter pelo menos {n} caracteres"; "musi mieć co najmniej {n} znaków" ]);
    ("must be at most {n} characters", [ "darf höchstens {n} Zeichen haben"; "doit avoir au plus {n} caractères"; "debe tener como máximo {n} caracteres"; "deve avere al massimo {n} caratteri"; "mag hoogstens {n} tekens hebben"; "deve ter no máximo {n} caracteres"; "może mieć najwyżej {n} znaków" ]);
    ("must be a valid email address", [ "muss eine gültige E-Mail-Adresse sein"; "doit être une adresse e-mail valide"; "debe ser una dirección de correo válida"; "deve essere un indirizzo e-mail valido"; "moet een geldig e-mailadres zijn"; "deve ser um endereço de e-mail válido"; "musi być poprawnym adresem e-mail" ]);
    ("must be a valid URL", [ "muss eine gültige Internetadresse sein"; "doit être une adresse web valide"; "debe ser una dirección web válida"; "deve essere un indirizzo web valido"; "moet een geldig webadres zijn"; "deve ser um endereço web válido"; "musi być poprawnym adresem internetowym" ]);
    ("must be one of: {it}", [ "muss eines davon sein: {it}"; "doit être l'une de ces valeurs : {it}"; "debe ser uno de estos valores: {it}"; "deve essere uno di questi valori: {it}"; "moet een van deze zijn: {it}"; "deve ser um destes valores: {it}"; "musi być jedną z wartości: {it}" ]);
    ("must be ≥ {n}", [ "muss mindestens {n} sein"; "doit être au moins {n}"; "debe ser al menos {n}"; "deve essere almeno {n}"; "moet minstens {n} zijn"; "deve ser pelo menos {n}"; "musi wynosić co najmniej {n}" ]);
    ("must be ≤ {n}", [ "darf höchstens {n} sein"; "doit être au plus {n}"; "debe ser como máximo {n}"; "deve essere al massimo {n}"; "mag hoogstens {n} zijn"; "deve ser no máximo {n}"; "może wynosić najwyżej {n}" ]);
    ("must be positive", [ "muss größer als null sein"; "doit être supérieur à zéro"; "debe ser mayor que cero"; "deve essere maggiore di zero"; "moet groter dan nul zijn"; "deve ser maior que zero"; "musi być większe od zera" ]);
    ("must not be negative", [ "darf nicht negativ sein"; "ne doit pas être négatif"; "no puede ser negativo"; "non può essere negativo"; "mag niet negatief zijn"; "não pode ser negativo"; "nie może być ujemne" ]);
    ("must be a multiple of {n}", [ "muss ein Vielfaches von {n} sein"; "doit être un multiple de {n}"; "debe ser múltiplo de {n}"; "deve essere un multiplo di {n}"; "moet een veelvoud van {n} zijn"; "deve ser múltiplo de {n}"; "musi być wielokrotnością {n}" ]);
    ("must have at least {n} items", [ "braucht mindestens {n} Einträge"; "doit avoir au moins {n} éléments"; "debe tener al menos {n} elementos"; "deve avere almeno {n} elementi"; "moet minstens {n} items hebben"; "deve ter pelo menos {n} itens"; "liczba pozycji musi wynosić co najmniej {n}" ]);
    ("must have at most {n} items", [ "darf höchstens {n} Einträge haben"; "doit avoir au plus {n} éléments"; "debe tener como máximo {n} elementos"; "deve avere al massimo {n} elementi"; "mag hoogstens {n} items hebben"; "deve ter no máximo {n} itens"; "liczba pozycji może wynosić najwyżej {n}" ]) ]

let accounts =
  [ ("Incorrect password", [ "Das Passwort stimmt nicht"; "Mot de passe incorrect"; "Contraseña incorrecta"; "Password errata"; "Onjuist wachtwoord"; "Senha incorreta"; "Nieprawidłowe hasło" ]);
    ("User not found", [ "Dieses Konto gibt es nicht"; "Compte introuvable"; "No existe esa cuenta"; "Account non trovato"; "Account niet gevonden"; "Conta não encontrada"; "Nie znaleziono konta" ]);
    ("Email already exists: {it}", [ "Diese E-Mail-Adresse hat schon ein Konto: {it}"; "Cette adresse e-mail a déjà un compte : {it}"; "Ese correo ya tiene una cuenta: {it}"; "Questo indirizzo e-mail ha già un account: {it}"; "Dit e-mailadres heeft al een account: {it}"; "Este e-mail já tem uma conta: {it}"; "Ten adres e-mail ma już konto: {it}" ]);
    ("Username already exists: {it}", [ "Dieser Name ist schon vergeben: {it}"; "Ce nom est déjà pris : {it}"; "Ese nombre ya está en uso: {it}"; "Questo nome è già in uso: {it}"; "Deze naam is al bezet: {it}"; "Este nome já está em uso: {it}"; "Ta nazwa jest już zajęta: {it}" ]);
    ("Not logged in", [ "Nicht angemeldet"; "Non connecté"; "No has iniciado sesión"; "Accesso non effettuato"; "Niet ingelogd"; "Sessão não iniciada"; "Nie zalogowano" ]);
    ("Account is not active", [ "Dieses Konto ist gesperrt"; "Ce compte n'est pas actif"; "Esta cuenta no está activa"; "Questo account non è attivo"; "Dit account is niet actief"; "Esta conta não está ativa"; "To konto nie jest aktywne" ]);
    ("Invalid login token", [ "Diese Anmeldung gilt nicht mehr"; "Cette connexion n'est plus valable"; "Esta sesión ya no es válida"; "Questo accesso non è più valido"; "Deze aanmelding is niet meer geldig"; "Este acesso já não é válido"; "To logowanie nie jest już ważne" ]);
    ("Incorrect MFA code", [ "Der Code stimmt nicht"; "Code incorrect"; "Código incorrecto"; "Codice errato"; "Onjuiste code"; "Código incorreto"; "Nieprawidłowy kod" ]);
    ("MFA code was already used", [ "Dieser Code wurde schon benutzt"; "Ce code a déjà été utilisé"; "Ese código ya se ha usado"; "Questo codice è già stato usato"; "Deze code is al gebruikt"; "Este código já foi usado"; "Ten kod został już użyty" ]);
    ("The password was changed after this link was sent", [ "Das Passwort wurde geändert, nachdem dieser Link verschickt war"; "Le mot de passe a été changé après l'envoi de ce lien"; "La contraseña se cambió después de enviar este enlace"; "La password è stata cambiata dopo l'invio di questo link"; "Het wachtwoord is gewijzigd nadat deze link was verstuurd"; "A senha foi alterada depois do envio deste link"; "Hasło zmieniono po wysłaniu tego linku" ]);
    ("Too many attempts. Please try again in {n} second.", [ "Zu viele Versuche. In {n} Sekunde geht es wieder."; "Trop de tentatives. Réessayez dans {n} seconde."; "Demasiados intentos. Inténtalo de nuevo en {n} segundo."; "Troppi tentativi. Riprova tra {n} secondo."; "Te veel pogingen. Probeer het over {n} seconde opnieuw."; "Tentativas demais. Tente de novo em {n} segundo."; "Zbyt wiele prób. Spróbuj ponownie za {n} s." ]);
    ("Too many attempts. Please try again in {n} seconds.", [ "Zu viele Versuche. In {n} Sekunden geht es wieder."; "Trop de tentatives. Réessayez dans {n} secondes."; "Demasiados intentos. Inténtalo de nuevo en {n} segundos."; "Troppi tentativi. Riprova tra {n} secondi."; "Te veel pogingen. Probeer het over {n} seconden opnieuw."; "Tentativas demais. Tente de novo em {n} segundos."; "Zbyt wiele prób. Spróbuj ponownie za {n} s." ]);
    ("Too many codes were wrong, try again in {n} minute", [ "Zu viele falsche Codes, in {n} Minute geht es wieder"; "Trop de codes incorrects, réessayez dans {n} minute"; "Demasiados códigos incorrectos, inténtalo de nuevo en {n} minuto"; "Troppi codici errati, riprova tra {n} minuto"; "Te veel onjuiste codes, probeer het over {n} minuut opnieuw"; "Códigos incorretos demais, tente de novo em {n} minuto"; "Zbyt wiele błędnych kodów, spróbuj ponownie za {n} min" ]);
    ("Too many codes were wrong, try again in {n} minutes", [ "Zu viele falsche Codes, in {n} Minuten geht es wieder"; "Trop de codes incorrects, réessayez dans {n} minutes"; "Demasiados códigos incorrectos, inténtalo de nuevo en {n} minutos"; "Troppi codici errati, riprova tra {n} minuti"; "Te veel onjuiste codes, probeer het over {n} minuten opnieuw"; "Códigos incorretos demais, tente de novo em {n} minutos"; "Zbyt wiele błędnych kodów, spróbuj ponownie za {n} min" ]) ]

let offline =
  [ ("Offline", [ "Offline"; "Hors ligne"; "Sin conexión"; "Offline"; "Offline"; "Sem conexão"; "Offline" ]);
    ("Offline — {n} change(s) queued", [ "Offline, noch zu speichern: {n}"; "Hors ligne, à enregistrer : {n}"; "Sin conexión, por guardar: {n}"; "Offline, da salvare: {n}"; "Offline, nog op te slaan: {n}"; "Sem conexão, a guardar: {n}"; "Offline, do zapisania: {n}" ]);
    ("Connecting…", [ "Verbinde …"; "Connexion…"; "Conectando…"; "Connessione…"; "Verbinden…"; "A ligar…"; "Łączenie…" ]);
    ("Saving… ({n})", [ "Speichere … ({n})"; "Enregistrement… ({n})"; "Guardando… ({n})"; "Salvataggio… ({n})"; "Opslaan… ({n})"; "A guardar… ({n})"; "Zapisywanie… ({n})" ]);
    ("Update available — tap to reload", [ "Es gibt eine neue Version. Tippen, um sie zu laden"; "Nouvelle version disponible. Touchez pour recharger"; "Hay una versión nueva. Toca para cargarla"; "Nuova versione disponibile. Tocca per ricaricare"; "Nieuwe versie beschikbaar. Tik om te herladen"; "Há uma nova versão. Toque para a carregar"; "Dostępna nowa wersja. Dotknij, aby odświeżyć" ]) ]

let wrong =
  [ ("This did not work. Please try again.", [ "Das hat nicht geklappt. Bitte versuche es noch einmal."; "Cela n'a pas fonctionné. Veuillez réessayer."; "No ha funcionado. Inténtalo de nuevo."; "Non ha funzionato. Riprova."; "Dit is niet gelukt. Probeer het opnieuw."; "Isto não funcionou. Tente de novo."; "Nie udało się. Spróbuj ponownie." ]);
    ("Back to the start", [ "Zurück zum Anfang"; "Retour à l'accueil"; "Volver al inicio"; "Torna all'inizio"; "Terug naar het begin"; "Voltar ao início"; "Powrót na początek" ]);
    ("This page was open for too long to be sent. Go back, load it again, and send it once more.",
      [ "Diese Seite war zu lange offen, um noch abgeschickt zu werden. Geh zurück, lade sie neu und schick sie noch einmal ab."; "Cette page est restée ouverte trop longtemps pour être envoyée. Revenez en arrière, rechargez-la et envoyez-la de nouveau."; "Esta página ha estado abierta demasiado tiempo. Vuelve atrás, cárgala de nuevo y envíala otra vez."; "Questa pagina è rimasta aperta troppo a lungo. Torna indietro, ricaricala e inviala di nuovo."; "Deze pagina stond te lang open om te versturen. Ga terug, laad haar opnieuw en verstuur haar nog eens."; "Esta página ficou aberta tempo demais para ser enviada. Volte atrás, carregue-a de novo e envie-a outra vez."; "Ta strona była otwarta zbyt długo, aby ją wysłać. Wróć, wczytaj ją ponownie i wyślij jeszcze raz." ]);
    ("You may not open this.", [ "Das darfst du nicht öffnen."; "Vous ne pouvez pas ouvrir ceci."; "No puedes abrir esto."; "Non puoi aprire questa pagina."; "Je mag dit niet openen."; "Não pode abrir isto."; "Nie możesz tego otworzyć." ]);
    ("Slow down — try again in a moment", [ "Etwas langsamer. Versuch es gleich noch einmal"; "Doucement, réessayez dans un instant"; "Más despacio, inténtalo de nuevo en un momento"; "Più piano, riprova tra un momento"; "Rustig aan, probeer het zo opnieuw"; "Mais devagar, tente de novo daqui a pouco"; "Wolniej, spróbuj ponownie za chwilę" ]);
    ("Bad Request", [ "Ungültige Anfrage"; "Requête incorrecte"; "Solicitud incorrecta"; "Richiesta non valida"; "Ongeldig verzoek"; "Pedido inválido"; "Nieprawidłowe żądanie" ]);
    ("Forbidden", [ "Nicht erlaubt"; "Accès refusé"; "Acceso denegado"; "Accesso negato"; "Geen toegang"; "Acesso negado"; "Brak dostępu" ]);
    ("Too Many Requests", [ "Zu viele Anfragen"; "Trop de requêtes"; "Demasiadas solicitudes"; "Troppe richieste"; "Te veel verzoeken"; "Pedidos demais"; "Zbyt wiele żądań" ]);
    ("Internal Server Error", [ "Hier ist etwas schiefgegangen"; "Une erreur est survenue"; "Algo ha salido mal"; "Qualcosa è andato storto"; "Er ging iets mis"; "Algo correu mal"; "Coś poszło nie tak" ]) ]

(* A day in each of the languages, by the names of its months *)
let months = [ "January"; "February"; "March"; "April"; "May"; "June"; "July"; "August"; "September"; "October"; "November"; "December" ]

let of_months =
  [ ((fun month -> "{n}. " ^ month ^ " {n2}"), "Januar Februar März April Mai Juni Juli August September Oktober November Dezember", "Jan. Feb. März Apr. Mai Juni Juli Aug. Sept. Okt. Nov. Dez.", fun month -> "{n}. " ^ month);
    ((fun month -> "{n} " ^ month ^ " {n2}"), "janvier février mars avril mai juin juillet août septembre octobre novembre décembre", "janv. févr. mars avr. mai juin juil. août sept. oct. nov. déc.", fun month -> "{n} " ^ month);
    ((fun month -> "{n} de " ^ month ^ " de {n2}"), "enero febrero marzo abril mayo junio julio agosto septiembre octubre noviembre diciembre", "ene feb mar abr may jun jul ago sept oct nov dic", fun month -> "{n} " ^ month);
    ((fun month -> "{n} " ^ month ^ " {n2}"), "gennaio febbraio marzo aprile maggio giugno luglio agosto settembre ottobre novembre dicembre", "gen feb mar apr mag giu lug ago set ott nov dic", fun month -> "{n} " ^ month);
    ((fun month -> "{n} " ^ month ^ " {n2}"), "januari februari maart april mei juni juli augustus september oktober november december", "jan. feb. mrt. apr. mei jun. jul. aug. sep. okt. nov. dec.", fun month -> "{n} " ^ month);
    ((fun month -> "{n} de " ^ month ^ " de {n2}"), "janeiro fevereiro março abril maio junho julho agosto setembro outubro novembro dezembro", "jan. fev. mar. abr. mai. jun. jul. ago. set. out. nov. dez.", fun month -> "{n} de " ^ month);
    ((fun month -> "{n} " ^ month ^ " {n2}"), "stycznia lutego marca kwietnia maja czerwca lipca sierpnia września października listopada grudnia", "sty lut mar kwi maj cze lip sie wrz paź lis gru", fun month -> "{n} " ^ month) ]

let long_days = List.mapi (fun i month -> (month ^ " {n}, {n2}", List.map (fun (say, long, _, _) -> say (List.nth (String.split_on_char ' ' long) i)) of_months)) months

(* The same without its year: each of them is "{n}", the month and "{n2}" *)
let month_days =
  let without_year long =
    let month = List.hd (Fennec_texts.words long) in
    "{n}" ^ (if String.ends_with ~suffix:" de " month then String.sub month 0 (String.length month - 4) else String.sub month 0 (String.length month - 1))
  in
  List.map (fun (text, others) -> (Filename.chop_suffix text ", {n2}", List.map without_year others)) long_days

let short_days = List.mapi (fun i month -> (String.sub month 0 3 ^ " {n}, {n2}:{n3}", List.map (fun (_, _, short, say) -> say (List.nth (String.split_on_char ' ' short) i) ^ ", {n2}:{n3}") of_months)) months

let days_ago =
  [ ("today", [ "heute"; "aujourd'hui"; "hoy"; "oggi"; "vandaag"; "hoje"; "dzisiaj" ]); ("yesterday", [ "gestern"; "hier"; "ayer"; "ieri"; "gisteren"; "ontem"; "wczoraj" ]);
    ("{n} days ago", [ "vor {n} Tagen"; "il y a {n} jours"; "hace {n} días"; "{n} giorni fa"; "{n} dagen geleden"; "há {n} dias"; "{n} dni temu" ]) ]

let groups = [ ([ "let view" ], wrong); ([ "let submit"; "let%action"; "Form." ], forms); ([ "Accounts"; "signed_in" ], accounts); ([ "pwa" ], offline); ([ "Time.long" ], long_days); ([ "Time.month_day" ], month_days); ([ "Time.short" ], short_days); ([ "Time.ago" ], days_ago) ]

let said has =
  List.concat_map (fun (words, group) -> if List.exists has words then List.map (fun (text, _) : Said.t -> { text; many = None; context = None; file = place; line = 0 }) group else []) groups

let is_own (said : Said.t) = said.file = place
let table = lazy (let table = Hashtbl.create 64 in List.iter (fun (_, group) -> List.iter (fun (text, others) -> Hashtbl.replace table text others) group) groups; table)

let in_a_script text =
  if List.mem_assoc text long_days || List.mem_assoc text month_days || List.mem_assoc text short_days then
    (* put together of the full name of its month *)
    List.find (String.starts_with ~prefix:(String.sub text 0 3)) months
  else List.fold_left (fun a b -> if String.length b > String.length a then b else a) "" (Fennec_texts.words text)

let translated ~lang text =
  Option.bind (List.find_index (( = ) (List.hd (String.split_on_char '-' lang))) langs) (fun i -> Option.map (fun others -> List.nth others i) (Hashtbl.find_opt (Lazy.force table) text))

let%test "a page gets the days that its script says" =
  List.map in_a_script [ "Sep {n}, {n2}:{n3}"; "May {n}, {n2}"; "must be at most {n} characters"; "yesterday" ] = [ "September"; "May"; "must be at most "; "yesterday" ]
  && translated ~lang:"de" "March {n}, {n2}" = Some "{n}. März {n2}" && translated ~lang:"pt" "March {n}" = Some "{n} de março" && translated ~lang:"de" "May {n}" = Some "{n}. Mai" && translated ~lang:"es" "Aug {n}, {n2}:{n3}" = Some "{n} ago, {n2}:{n3}"

let%test "each sentence is there in each language, with what it has to be given" =
  List.for_all
    (fun (_, group) ->
      List.for_all
        (fun (text, others) -> List.length others = List.length langs && List.for_all (fun other -> List.sort compare (Fennec_texts.holes other) = List.sort compare (Fennec_texts.holes text)) others)
        group)
    groups

let%test "an app without a login has nothing to say of one" =
  let texts = List.map (fun (said : Said.t) -> said.text) (said (( = ) "let submit")) in
  List.mem "is required" texts && not (List.mem "User not found" texts) && translated ~lang:"pt-BR" "is required" = Some "é obrigatório" && translated ~lang:"ja" "is required" = None
