(* Demo: log connections, then close each client's connection. *)
open Cs3110_g7

type client = {
  output_channel : Lwt_io.output_channel;
  mutable role : string;
}

type states =
  | Waiting
  | Playing
  | Paused (* when a player disconnects, wait until another player joins *)
  | Finished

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

let get_avatars players =
  List.map
    (fun (player : Player.t) ->
      (Char.lowercase_ascii (Player.avatar player), Player.position player))
    players

(* Turns floor and station items into emojis for the display. *)
let ingredient_emojis (game_state : Game.t) =
  List.map
    (fun (it, pos) -> (Order.emoji it, pos))
    (game_state.floor @ Game.station_items game_state)

let render_mutex = Lwt_mutex.create ()
let phase = ref Waiting

let make_hud ~role (game_state : Game.t) =
  let role_line =
    let r = name_from_char role in
    let desc =
      if r = "lettucer" then "Your job: pick up 🥗 (press E x5 to chop)"
      else if r = "tomatoer" then "Your job: pick up 🍅 (press E x5 to slice)"
      else if r = "griller" then "Your job: pick up 🥩 (press E x5 to grill)"
      else "Your job: pick up 🥬, 🔴, 🍖, 🍞 (press E x5 to assemble)"
    in
    if role = "" then ""
    else
      Printf.sprintf "You are: %s %s (%s)\n" (name_from_char role)
        (Display.avatar_to_emoji role.[0])
        role
      ^ desc ^ "\n"
  in
  let burgers =
    if game_state.score = 0 then "None yet"
    else String.concat "" (List.init game_state.score (fun _ -> "🍔"))
  in
  Printf.sprintf "%s⏱️  Time left: %ds  |  Score: %d  |  Burgers: %s" role_line
    game_state.time_left game_state.score burgers

let send_screen ?(floor_items = []) clients (game_state : Game.t) =
  Lwt_mutex.with_lock render_mutex (fun () ->
      let avatars = get_avatars game_state.players in
      let base_map = Display.update_map ~floor_items avatars in

      Lwt_list.iter_p
        (fun c ->
          let client_hud = make_hud ~role:c.role game_state in
          let screen =
            "\027[H\027[2J\027[3J" ^ Display.game_title ^ "\n" ^ base_map ^ "\n"
            ^ client_hud ^ "\n"
          in
          Lwt.catch
            (fun () ->
              let%lwt () = Lwt_io.write c.output_channel screen in
              Lwt_io.flush c.output_channel)
            (function
              | Unix.Unix_error (Unix.ECONNRESET, _, _)
              | Unix.Unix_error (Unix.EPIPE, _, _)
              | Lwt_io.Channel_closed _ ->
                  if c.role <> "" && !phase = Playing then phase := Paused;
                  Lwt.return_unit
              | exn -> Lwt.fail exn))
        clients)

let send_to_clients (msg : string) clients (game_state : Game.t) =
  Lwt_mutex.with_lock render_mutex (fun () ->
      let server_role =
        match List.rev game_state.players with
        | p :: _ -> String.make 1 (Char.lowercase_ascii (Player.avatar p))
        | [] -> ""
      in
      Display.render_screen
        ~floor_items:(ingredient_emojis game_state)
        ~hud:(make_hud ~role:server_role game_state ^ "\n" ^ msg)
        (get_avatars game_state.players);

      Lwt_list.iter_p
        (fun c ->
          Lwt.catch
            (fun () ->
              let%lwt () = Lwt_io.write_line c.output_channel msg in
              Lwt_io.flush c.output_channel)
            (fun _ -> Lwt.return_unit))
        clients)

let rec start_timer (game_state : Game.t) clients game_over_r =
  let%lwt () = Lwt_unix.sleep 1. in

  match !phase with
  | Finished -> Lwt.return_unit
  | Waiting | Paused -> start_timer game_state clients game_over_r
  | Playing ->
      Game.tick game_state;

      if game_state.time_left <= 0 then begin
        phase := Finished;
        Lwt.wakeup_later game_over_r true;
        Lwt.return_unit
      end
      else begin
        let active_clients = List.filter (fun c -> c.role <> "") !clients in
        let%lwt () =
          send_screen
            ~floor_items:(ingredient_emojis game_state)
            active_clients game_state
        in
        start_timer game_state clients game_over_r
      end

let handle_client (game_state : Game.t) (connected_clients : client list ref)
    (game_over_p : bool Lwt.t) (game_over_r : bool Lwt.u) client_address
    (_client_in, _client_out) =
  let current_client = { output_channel = _client_out; role = "" } in
  connected_clients := current_client :: !connected_clients;

  let%lwt () =
    Lwt_io.printlf "Connection from %s." (string_of_address client_address)
  in

  let times_up = Lwt.bind game_over_p (fun _ -> Lwt.return_unit) in
  let%lwt () = Lwt_io.write_line _client_out Display.instructions_banner in
  let%lwt () = Lwt_io.flush _client_out in
  let rec loop () =
    let all_roles = [ "l"; "a"; "t"; "g" ] in
    let occupied_roles =
      List.fold_left
        (fun acc (player : Player.t) ->
          String.make 1 (Char.lowercase_ascii (Player.avatar player)) :: acc)
        [] game_state.players
    in
    let remaining_roles =
      List.filter (fun role -> not (List.mem role occupied_roles)) all_roles
    in

    if remaining_roles <> [] then begin
      let%lwt () =
        Lwt_io.write_line _client_out
          ("What role do you want to play?: "
          ^ String.concat ", "
              (List.map
                 (fun role ->
                   name_from_char role ^ " "
                   ^ Display.avatar_to_emoji role.[0]
                   ^ " (" ^ role ^ ")")
                 remaining_roles))
      in
      let%lwt requested_role = Lwt_io.(read_line_opt _client_in) in

      match requested_role with
      | None -> Lwt.return_unit
      | Some line ->
          if List.mem line remaining_roles then begin
            let rest_clients =
              List.filter
                (fun client ->
                  client.role = "" && client.output_channel != _client_out)
                !connected_clients
            in

            let updated_remaining_roles =
              List.filter (fun role -> role <> line) remaining_roles
            in

            let msg =
              "Role taken: " ^ line ^ "\nAvailable Roles: "
              ^ String.concat ", "
                  (List.map
                     (fun r ->
                       name_from_char r ^ " "
                       ^ Display.avatar_to_emoji r.[0]
                       ^ " (" ^ r ^ ")")
                     updated_remaining_roles)
            in

            let%lwt () = send_to_clients msg rest_clients game_state in

            List.iter
              (fun client ->
                if client.output_channel == _client_out then client.role <- line)
              !connected_clients;

            let player =
              Player.create (name_from_char line)
                (match line with
                | "l" -> Player.Lettucer
                | "t" -> Player.Tomatoer
                | "g" -> Player.Griller
                | _ -> Player.Assembler)
                (init_pos_from_char line)
            in

            let active_clients =
              List.filter (fun client -> client.role <> "") !connected_clients
            in

            game_state.players <- player :: game_state.players;

            (* Check if all 4 players (server + 3 clients) are ready *)
            if List.length active_clients = 3 then
              begin match !phase with
              | Waiting ->
                  phase := Playing;
                  Lwt.async (fun () ->
                      let%lwt () =
                        start_timer game_state connected_clients game_over_r
                      in
                      Lwt.return_unit)
              | Paused -> phase := Playing
              | Playing | Finished -> ()
              end;

            let%lwt () =
              send_screen
                ~floor_items:(ingredient_emojis game_state)
                active_clients game_state
            in

            let rec listen_for_input () =
              let%lwt input = Lwt_io.(read_char_opt _client_in) in
              match input with
              | None ->
                  if current_client.role <> "" && !phase = Playing then
                    phase := Paused;
                  Lwt.return_unit
              | Some ('\n' | '\r') -> listen_for_input ()
              | Some c ->
                  let key = String.make 1 c in

                  let%lwt () =
                    if !phase <> Playing then
                      Lwt_io.write_line _client_out
                        "Waiting for all 4 players..."
                    else begin
                      let valid_action =
                        Game.process_move game_state player key
                      in
                      if not valid_action then
                        Lwt_io.write_line _client_out
                          "You entered an invalid input."
                      else begin
                        let active_clients =
                          List.filter
                            (fun client -> client.role <> "")
                            !connected_clients
                        in
                        send_screen
                          ~floor_items:(ingredient_emojis game_state)
                          active_clients game_state
                      end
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
    (fun () ->
      Lwt.catch
        (fun () -> Lwt.pick [ loop (); Lwt.protected times_up ])
        (function
          | Unix.Unix_error (Unix.ECONNRESET, _, _)
          | Unix.Unix_error (Unix.EPIPE, _, _)
          | Lwt_io.Channel_closed _ ->
              if current_client.role <> "" && !phase = Playing then
                phase := Paused;
              Lwt.return_unit
          | exn -> Lwt.fail exn))
    (fun () ->
      let was_playing_active = current_client.role <> "" && !phase = Playing in
      if was_playing_active then phase := Paused;

      (* Remove the player's avatar. *)
      game_state.players <-
        List.filter
          (fun player ->
            String.make 1 (Char.lowercase_ascii (Player.avatar player))
            <> current_client.role)
          game_state.players;

      (* Notify remaining active players if paused due to disconnect. *)
      let%lwt () =
        if was_playing_active then begin
          let remaining_active =
            List.filter
              (fun c -> c.role <> "" && c != current_client)
              !connected_clients
          in
          send_to_clients
            "⏸️  Game paused: a player disconnected. Waiting for replacement..."
            remaining_active game_state
        end
        else Lwt.return_unit
      in

      (* Send game-over message to this client if time expired. *)
      let%lwt () =
        if !phase = Finished then
          Lwt.catch
            (fun () ->
              let%lwt () =
                Lwt_io.write_line _client_out
                  (Display.render_game_over ~score:game_state.score)
              in
              Lwt_io.flush _client_out)
            (function
              | Lwt_io.Channel_closed _
              | Unix.Unix_error (Unix.EPIPE, _, _)
              | Unix.Unix_error (Unix.ECONNRESET, _, _) -> Lwt.return_unit
              | exn -> Lwt.fail exn)
        else Lwt.return_unit
      in

      let close_safely channel =
        Lwt.catch (fun () -> Lwt_io.close channel) (fun _ -> Lwt.return_unit)
      in

      let%lwt () = close_safely _client_out in
      let%lwt () = close_safely _client_in in

      connected_clients :=
        List.filter (fun c -> c != current_client) !connected_clients;

      Lwt.return_unit)

let p_main () =
  let game_state : Game.t = Game.init ~time_left:180 () in
  let (game_over_p, game_over_r) : bool Lwt.t * bool Lwt.u = Lwt.wait () in
  let timer_p = Lwt.bind game_over_p (fun _ -> Lwt.return_unit) in
  print_endline Display.instructions_banner;
  let rec choose_role () =
    print_endline
      ("What role do you want to play?: "
      ^ String.concat ", "
          (List.map
             (fun r ->
               name_from_char r ^ " "
               ^ Display.avatar_to_emoji r.[0]
               ^ " (" ^ r ^ ")")
             [ "l"; "t"; "g"; "a" ]));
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
      Lwt.return role
    end
    else begin
      let%lwt () = Lwt_io.printl "Invalid input. Please enter a valid role." in
      choose_role ()
    end
  in
  let%lwt server_role = choose_role () in

  (* Spawn initial ingredient emojis once the server player exists. *)
  Random.self_init ();
  List.iter (fun it -> ignore (Game.spawn_item game_state it)) Order.spawnable;

  let avatars = get_avatars game_state.players in
  Display.render_screen
    ~floor_items:(ingredient_emojis game_state)
    ~hud:(make_hud ~role:server_role game_state)
    avatars;

  let server_player = List.hd game_state.players in

  let connected_clients = ref [] in
  let%lwt server =
    Lwt_io.establish_server_with_client_address lo5000_address
      (handle_client game_state connected_clients game_over_p game_over_r)
  in
  let%lwt () = Lwt_io.printl "Listening. Press q to stop." in
  Display.enable_raw_mode ();

  let rec input_loop () =
    let%lwt c = Lwt_io.(read_char stdin) in

    if c = 'q' then begin
      phase := Finished;
      (match Lwt.state game_over_p with
      | Lwt.Sleep -> Lwt.wakeup_later game_over_r true
      | _ -> ());
      Lwt.return_unit
    end
    else if !phase <> Playing then begin
      let%lwt () = Lwt_io.printl "Game paused: Waiting for 4 players" in
      input_loop ()
    end
    else begin
      let valid_action =
        Game.process_move game_state server_player (String.make 1 c)
      in
      if valid_action then begin
        let avatars = get_avatars game_state.players in
        Display.render_screen
          ~floor_items:(ingredient_emojis game_state)
          ~hud:(make_hud ~role:server_role game_state)
          avatars;

        let active_clients =
          List.filter (fun client -> client.role <> "") !connected_clients
        in

        let%lwt () =
          send_screen
            ~floor_items:(ingredient_emojis game_state)
            active_clients game_state
        in
        input_loop ()
      end
      else input_loop ()
    end
  in

  let rec wait_for_clients () =
    if !connected_clients <> [] then begin
      let%lwt _ = Lwt_unix.sleep 0.01 in
      wait_for_clients ()
    end
    else Lwt.return_unit
  in

  let%lwt () = Lwt.pick [ input_loop (); Lwt.protected timer_p ] in
  let%lwt () = Lwt_io.shutdown_server server in
  let%lwt () = wait_for_clients () in

  match Lwt.state timer_p with
  | Lwt.Return _ ->
      Lwt_io.printl (Display.render_game_over ~score:game_state.score)
  | Lwt.Sleep -> Lwt_io.printl "Exiting Game."
  | Lwt.Fail _ -> failwith "Error counting time"

let run_client host =
  let%lwt ic, oc =
    Lwt_io.open_connection
      (Unix.ADDR_INET (Unix.inet_addr_of_string host, 5000))
  in
  Display.enable_raw_mode ();
  let rec keys () =
    match%lwt Lwt_io.read_char_opt Lwt_io.stdin with
    | None | Some '\003' -> Lwt.return_unit
    | Some c ->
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
