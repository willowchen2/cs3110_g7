(* Demo: log connections, then close each client's connection. *)
open Cs3110_g7

type client = {
  output_channel : Lwt_io.output_channel;
  mutable role : string;
}

let lo5000_address = Unix.ADDR_INET (Unix.inet_addr_any, 5000)

let string_of_address = function
  | Unix.ADDR_INET (address, port) ->
      Printf.sprintf "%s:%d" (Unix.string_of_inet_addr address) port
  | Unix.ADDR_UNIX path -> path

let name_from_char = function
  | "l" -> "lettucer"
  | "t" -> "tomatoer"
  | "g" -> "griller"
  | "a" -> "assembler"
  | _ -> raise (Invalid_argument "invalid player role")

let init_pos_from_char = function
  | "l" -> Display.start_pos Display.Lettucer
  | "t" -> Display.start_pos Display.Tomatoer
  | "g" -> Display.start_pos Display.Griller
  | "a" -> Display.start_pos Display.Assembler
  | _ -> raise (Invalid_argument "invalid player role")

let send_screen ?(floor_items = []) clients avatars =
  let screen =
    "\027[H\027[2J\027[3J" ^ Display.update_map ~floor_items avatars ^ "\n"
  in
  Lwt_list.iter_p
    (fun c ->
      Lwt.catch
        (fun () ->
          let%lwt () = Lwt_io.write c.output_channel screen in
          Lwt_io.flush c.output_channel)
        (fun _ -> Lwt.return_unit))
    clients

(* Turns floor items into emojis for the display. *)
let ingredient_emojis (game_state : Game.t) =
  List.map
    (fun (it, pos) -> (Order.emoji it, pos))
    (game_state.floor @ Game.station_items game_state)

(*TO-DO: assign each client (client-address) to a player*)
let handle_client (game_state : Game.t) (connected_clients : client list ref)
    (game_over_p : bool Lwt.t) (game_over_r : bool Lwt.u) client_address
    (_client_in, _client_out) =
  connected_clients :=
    { output_channel = _client_out; role = "" } :: !connected_clients;

  let%lwt () =
    Lwt_io.printlf "Connection from %s." (string_of_address client_address)
  in

  let times_up = Lwt.bind game_over_p (fun _ -> Lwt.return_unit) in

  let rec loop () =
    let all_roles = [ "l"; "a"; "t"; "g" ] in
    let occupied_roles =
      List.fold_left
        (fun acc (player : Player.t) ->
          String.make 1 (Char.lowercase_ascii (Player.avatar player)) :: acc)
        [] game_state.players
    in
    (*check to see what characters are left.*)
    let remaining_roles =
      List.filter (fun role -> not (List.mem role occupied_roles)) all_roles
    in
    if remaining_roles <> [] then begin
      let%lwt () =
        Lwt_io.write_line _client_out
          ("What role do you want to play?: "
          ^ List.fold_left
              (fun acc role -> acc ^ name_from_char role ^ "(" ^ role ^ "),")
              "" remaining_roles)
      in
      let%lwt requested_role = Lwt_io.(read_line_opt _client_in) in
      (*print update *)
      let occupied_roles =
        List.fold_left
          (fun acc (player : Player.t) ->
            String.make 1 (Char.lowercase_ascii (Player.avatar player)) :: acc)
          [] game_state.players
      in
      (*check to see what characters are left.*)
      let remaining_roles =
        List.filter (fun role -> not (List.mem role occupied_roles)) all_roles
      in

      match requested_role with
      | None -> Lwt.return_unit (*client disconnected cleanly?*)
      | Some line ->
          if List.mem line remaining_roles then begin
            (*client entered valid role, then add client to playes and start a
              forever listening loop for more keyboard input*)
            (*update other players that new role is taken*)
            let rest_clients =
              List.filter
                (fun client ->
                  client.role = "" && client.output_channel != _client_out)
                !connected_clients
            in

            let updated_remaining_roles =
              List.filter (fun role -> role <> line) remaining_roles
            in

            let%lwt () =
              Lwt_list.iter_p
                (fun out ->
                  Lwt_io.(write_line out.output_channel)
                    ("Role taken: " ^ line ^ "\nAvailable Roles: "
                    ^ String.concat ","
                        (List.map name_from_char updated_remaining_roles)))
                rest_clients
            in

            List.iter
              (fun client ->
                if client.output_channel == _client_out then client.role <- line)
              !connected_clients;

            (*recent client added in, want to modify role*)
            let player =
              Player.create (name_from_char line)
                (match line with
                | "l" -> Player.Lettucer
                | "t" -> Player.Tomatoer
                | "g" -> Player.Griller
                | _ ->
                    Player.Assembler (* "a"; line was already checked above *))
                (init_pos_from_char line)
            in

            let active_clients =
              List.filter (fun client -> client.role <> "") !connected_clients
            in

            game_state.players <- player :: game_state.players;

            (*check if all 4 players are added*)
            if List.length active_clients = 3 then begin
              let timer_p = Lwt_unix.sleep 20000. in
              let _ =
                Lwt.bind timer_p (fun () ->
                    Lwt.wakeup_later game_over_r true;
                    Lwt.return ())
              in
              () (*cannot end a block in 'in'*)
            end;

            let avatars =
              List.map
                (fun (player : Player.t) ->
                  ( Char.lowercase_ascii (Player.avatar player),
                    Player.position player ))
                game_state.players
            in
            Display.render_screen
              ~floor_items:(ingredient_emojis game_state)
              avatars;

            let%lwt () =
              send_screen
                ~floor_items:(ingredient_emojis game_state)
                active_clients avatars
            in

            let rec listen_for_input () =
              let%lwt input = Lwt_io.(read_char_opt _client_in) in
              match input with
              | None -> Lwt.return_unit (*client disconnected cleanly?*)
              | Some ('\n' | '\r') -> listen_for_input () (*ignore enter*)
              | Some c ->
                  let key = String.make 1 c in
                  let%lwt () =
                    Lwt_io.printlf "Client %s entered: %s"
                      (string_of_address client_address)
                      key
                  in
                  (*send keyboard input of a certain player to game method*)
                  let valid_action = Game.process_move game_state player key in
                  let%lwt () =
                    if not valid_action then
                      Lwt_io.write_line _client_out
                        "You entered an invalid input."
                    else begin
                      let avatars =
                        List.map
                          (fun (player : Player.t) ->
                            ( Char.lowercase_ascii (Player.avatar player),
                              Player.position player ))
                          game_state.players
                      in
                      Display.render_screen
                        ~floor_items:(ingredient_emojis game_state)
                        avatars;

                      let active_clients =
                        List.filter
                          (fun client -> client.role <> "")
                          !connected_clients
                      in

                      send_screen
                        ~floor_items:(ingredient_emojis game_state)
                        active_clients
                        avatars (*send this only to active clients*)
                    end
                  in
                  listen_for_input ()
            in
            listen_for_input ()
          end
          else begin
            let%lwt () =
              Lwt_io.write_line _client_out "You entered an invalid role."
            in
            loop ()
          end
    end
    else begin
      let%lwt () =
        Lwt_io.write_line _client_out
          "The game is full! Maximum of 4 players allowed."
      in
      let%lwt () = Lwt_io.flush _client_out in
      Lwt.return_unit
    end
  in
  Lwt.finalize
    (fun () -> Lwt.pick [ loop (); times_up ])
    (fun () ->
      let%lwt () = Lwt_io.close _client_out in
      let%lwt () = Lwt_io.close _client_in in

      connected_clients :=
        List.filter
          (fun out -> out.output_channel != _client_out)
          !connected_clients;
      Lwt.return_unit)
(*deals with disconnected clients; runs even after first one fails*)

let p_main () =
  let game_state = Game.init () in

  let (game_over_p, game_over_r) : bool Lwt.t * bool Lwt.u = Lwt.wait () in

  let timer_p = Lwt.bind game_over_p (fun _ -> Lwt.return_unit) in

  let rec loop () =
    print_endline
      "What role do you want to play?: lettucer (l), tomatoer (t), griller (g), \n\
      \       assembler (a)";
    let%lwt role = Lwt_io.(read_line stdin) in
    if role = "l" || role = "t" || role = "g" || role = "a" then begin
      game_state.players <-
        [
          Player.create (name_from_char role)
            (match role with
            | "l" -> Player.Lettucer
            | "t" -> Player.Tomatoer
            | "g" -> Player.Griller
            | _ -> Player.Assembler)
            (init_pos_from_char role);
        ];
      Lwt.return_unit
    end
    else begin
      let%lwt () = Lwt_io.printl "Invalid input. Please enter a valid role." in
      (*promise cause there might be lag??*)
      loop ()
    end
  in
  let%lwt () = loop () in

  (* To spawn the ingredient emojis once the server player exists. *)
  Random.self_init ();
  List.iter (fun it -> ignore (Game.spawn_item game_state it)) Order.spawnable;

  let avatars =
    List.map
      (fun (player : Player.t) ->
        (Char.lowercase_ascii (Player.avatar player), Player.position player))
      game_state.players
  in
  Display.render_screen ~floor_items:(ingredient_emojis game_state) avatars;

  let server_player = List.hd game_state.players in

  let connected_clients = ref [] in
  let%lwt server =
    (*clients all send info to this server address, aka local machine*)
    Lwt_io.establish_server_with_client_address lo5000_address
      (handle_client game_state connected_clients game_over_p game_over_r)
  in
  let%lwt () = Lwt_io.printl "Listening. Press q to stop." in
  Display.enable_raw_mode ();

  let rec loop () =
    let%lwt c = Lwt_io.(read_char stdin) in

    if c = 'q' then Lwt.return_unit
    else begin
      let valid_action =
        Game.process_move game_state server_player (String.make 1 c)
      in
      if valid_action then begin
        let avatars =
          List.map
            (fun (player : Player.t) ->
              ( Char.lowercase_ascii (Player.avatar player),
                Player.position player ))
            game_state.players
        in
        Display.render_screen
          ~floor_items:(ingredient_emojis game_state)
          avatars;

        let active_clients =
          List.filter (fun client -> client.role <> "") !connected_clients
        in

        let%lwt () =
          send_screen
            ~floor_items:(ingredient_emojis game_state)
            active_clients avatars
        in
        loop ()
      end
      else loop ()
    end
    (*keep on accepting user input unless user enters exit*)
    (*tiem is up*)
  in
  (*why is ti okay to jsut do this?*)
  let%lwt () = Lwt.pick [ loop (); timer_p ] in

  let%lwt () = Lwt_io.printl "Shutting down." in
  Lwt_io.shutdown_server server

let run_client host =
  let%lwt ic, oc =
    Lwt_io.open_connection
      (Unix.ADDR_INET (Unix.inet_addr_of_string host, 5000))
  in
  Display.enable_raw_mode ();
  let rec keys () =
    match%lwt Lwt_io.read_char_opt Lwt_io.stdin with
    | None | Some '\003' -> Lwt.return_unit (* Ctrl+C *)
    | Some c ->
        (* local echo so the role you type is visible; the next redraw clears
           it *)
        let%lwt () = Lwt_io.write_char Lwt_io.stdout c in
        let%lwt () = Lwt_io.flush Lwt_io.stdout in
        let%lwt () = Lwt_io.write_char oc c in
        let%lwt () = Lwt_io.flush oc in
        keys ()
  in
  let rec screen () =
    match%lwt Lwt_io.read_char_opt ic with
    | None -> Lwt.return_unit
    | Some c ->
        let%lwt () = Lwt_io.write_char Lwt_io.stdout c in
        let%lwt () =
          if Lwt_io.buffered ic = 0 then Lwt_io.flush Lwt_io.stdout
          else Lwt.return_unit
        in
        screen ()
  in
  Lwt.pick [ keys (); screen () ]

let () =
  match Array.to_list Sys.argv with
  | _ :: "client" :: host :: _ -> Lwt_main.run (run_client host)
  | _ -> Lwt_main.run (p_main ())
