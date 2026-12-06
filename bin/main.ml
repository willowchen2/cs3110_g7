(* Demo: log connections, then close each client's connection. *)
open Cs3110_g7

type client = {
  output_channel : Lwt_io.output_channel;
  mutable role : string;
}

type states =
  | Waiting
  | Playing
  | Paused (*when a player disconnects, wait until another player joins*)
  | Finished

let lo5000_address = Unix.ADDR_INET (Unix.inet_addr_any, 5000)

let string_of_address = function
  | Unix.ADDR_INET (address, port) ->
      Printf.sprintf "%s:%d" (Unix.string_of_inet_addr address) port
  | Unix.ADDR_UNIX path -> path

let name_from_char = function
  | "d" -> "dishwasher"
  | "c" -> "chopper"
  | "f" -> "fryer"
  | "a" -> "assembler"
  | _ -> raise (Invalid_argument "invalid player role")

let init_pos_from_char = function
  | "d" -> Display.start_pos Display.Lettucer
  | "c" -> Display.start_pos Display.Tomatoer
  | "f" -> Display.start_pos Display.Griller
  | "a" -> Display.start_pos Display.Assembler
  | _ -> raise (Invalid_argument "invalid player role")

let get_avatars players =
  List.map
    (fun (player : Player.t) ->
      (Char.lowercase_ascii (Player.avatar player), Player.position player))
    players

(* Turns floor items into emojis for the display. *)
let ingredient_emojis (game_state : Game.t) =
  List.map (fun (it, pos) -> (Order.emoji it, pos)) game_state.floor

let render_mutex = Lwt_mutex.create ()
let phase = ref Waiting

let send_screen ?(floor_items = []) clients (game_state : Game.t) =
  Lwt_mutex.with_lock render_mutex (fun () ->
      let avatars = get_avatars game_state.players in
      let time_left_msg = "Time left: " ^ string_of_int game_state.time_left in
      let screen =
        "\027[H\027[2J\027[3J" ^ Display.update_map avatars ^ time_left_msg
        ^ "\n"
      in

      Display.render_screen ~hud:time_left_msg avatars;

      Lwt_list.iter_p
        (fun c ->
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

let send_to_clients ?(floor_items = []) (msg : string) clients game_state =
  Lwt_mutex.with_lock render_mutex (fun () ->
      Display.render_screen
        ~floor_items:(ingredient_emojis game_state)
        (get_avatars game_state.players);

      Lwt_list.iter_p
        (fun c ->
          let%lwt () = Lwt_io.write_line c.output_channel msg in
          Lwt_io.flush c.output_channel)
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

(*TO-DO: assign each client (client-address) to a player*)
let handle_client (game_state : Game.t) (connected_clients : client list ref)
    (game_over_p : bool Lwt.t) (game_over_r : bool Lwt.u) client_address
    (_client_in, _client_out) =
  let current_client = { output_channel = _client_out; role = "" } in
  connected_clients := current_client :: !connected_clients;

  let%lwt () =
    Lwt_io.printlf "Connection from %s." (string_of_address client_address)
  in

  let times_up = Lwt.bind game_over_p (fun _ -> Lwt.return_unit) in

  let rec loop () =
    let all_roles = [ "c"; "a"; "d"; "f" ] in
    let remaining_roles () =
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
      remaining_roles
    in
    let remaining_roles = remaining_roles () in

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

      match requested_role with
      | None ->
          Lwt.return_unit (*if current_client.role <> "" then phase := Paused*)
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

            let msg =
              "Role taken: " ^ line ^ "\nAvailable Roles: "
              ^ String.concat ","
                  (List.map name_from_char updated_remaining_roles)
            in

            let%lwt () = send_to_clients msg rest_clients game_state in

            List.iter
              (fun client ->
                if client.output_channel == _client_out then client.role <- line)
              !connected_clients;

            (*recent client added in, want to modify role*)
            let player =
              Player.create (name_from_char line)
                (match line with
                | "d" -> Player.Dishwasher
                | "c" -> Player.Chopper
                | "f" -> Player.Fryer
                | _ ->
                    Player.Assembler (* "a"; line was already checked above *))
                (init_pos_from_char line)
            in

            let active_clients =
              List.filter (fun client -> client.role <> "") !connected_clients
            in

            game_state.players <- player :: game_state.players;

            (*check if all 4 players are added*)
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

            (*let avatars = get_avatars game_state.players in
              Display.render_screen ~floor_items:(ingredient_emojis game_state)
              avatars;*)
            let%lwt () =
              send_screen
                ~floor_items:(ingredient_emojis game_state)
                active_clients game_state
            in

            let rec listen_for_input () =
              let%lwt input = Lwt_io.(read_char_opt _client_in) in
              match input with
              | None ->
                  if current_client.role <> "" then phase := Paused;
                  Lwt.return_unit
              | Some ('\n' | '\r') -> listen_for_input () (*ignore enter*)
              | Some c ->
                  let key = String.make 1 c in
                  let%lwt () =
                    Lwt_io.printlf "Client %s entered: %s"
                      (string_of_address client_address)
                      key
                  in
                  (*send keyboard input of a certain player to game method*)
                  let%lwt () =
                    if !phase <> Playing then
                      Lwt_io.write_line _client_out "Waiting for 4 players ..."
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
                          active_clients
                          game_state (*send this only to active clients*)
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
          (*what deos protected do?*)
        (function
          | Unix.Unix_error (Unix.ECONNRESET, _, _)
          | Unix.Unix_error (Unix.EPIPE, _, _)
          | Lwt_io.Channel_closed _ ->
              if current_client.role <> "" && !phase = Playing then
                (*when is begin,end needed*)
                phase := Paused;
              Lwt.return_unit
          | exn -> Lwt.fail exn))
    (fun () ->
      (* Pause if an active player disconnected mid-game. *)
      if current_client.role <> "" && !phase = Playing then phase := Paused;

      (* Remove the player's avatar. *)
      game_state.players <-
        List.filter
          (fun player ->
            String.make 1 (Char.lowercase_ascii (Player.avatar player))
            <> current_client.role)
          game_state.players;

      (* Send game-over message to this client only. *)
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

      (* Remove the client after closing its connection. *)
      connected_clients :=
        List.filter (fun c -> c != current_client) !connected_clients;

      Lwt.return_unit)
(*deals with disconnected clients; runs even after first one fails*)

let p_main () =
  let game_state : Game.t = Game.init ~time_left:60 () in

  let (game_over_p, game_over_r) : bool Lwt.t * bool Lwt.u = Lwt.wait () in

  let timer_p = Lwt.bind game_over_p (fun _ -> Lwt.return_unit) in

  let rec loop () =
    print_endline
      "What role do you want to play?: dishwasher (d), chopper (c), fryer (f), \n\
      \       assembler (a)";
    let%lwt role = Lwt_io.(read_line stdin) in
    if role = "d" || role = "c" || role = "f" || role = "a" then begin
      game_state.players <-
        [
          Player.create (name_from_char role)
            (match role with
            | "d" -> Player.Dishwasher
            | "c" -> Player.Chopper
            | "f" -> Player.Fryer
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

  let avatars = get_avatars game_state.players in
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

    if c = 'q' then begin
      phase := Finished;
      (match Lwt.state game_over_p with
      | Lwt.Sleep -> Lwt.wakeup_later game_over_r true
      | _ -> ());
      Lwt.return_unit
    end
    else if !phase <> Playing then begin
      let%lwt () = Lwt_io.printl "Game paused: Waiting for 4 players" in
      loop ()
    end
    else begin
      let valid_action =
        Game.process_move game_state server_player (String.make 1 c)
      in
      if valid_action then begin
        let avatars = get_avatars game_state.players in
        Display.render_screen
          ~floor_items:(ingredient_emojis game_state)
          avatars;

        let active_clients =
          List.filter (fun client -> client.role <> "") !connected_clients
        in

        let%lwt () =
          send_screen
            ~floor_items:(ingredient_emojis game_state)
            active_clients game_state
        in
        loop ()
      end
      else loop ()
    end
    (*keep on accepting user input unless user enters exit*)
    (*tiem is up*)
  in

  let rec wait_for_clients () =
    if !connected_clients <> [] then begin
      let%lwt _ = Lwt_unix.sleep 0.01 in
      wait_for_clients ()
    end
    else Lwt.return_unit
  in

  let%lwt () = Lwt.pick [ loop (); Lwt.protected timer_p ] in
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

(*to do: fix clients shoudl exit when time is up when client disconnnects, then
  dletet heri avavtar form game whenever items change posiiton ont eh map,
  rerender ot all clients players cnat plau until evveryon ergister difference
  betwene playing and moving*)

(*to do: finish cs3110 rev notes physics rev exam and all hws englih essay math
  hw physics hw math prac probs*)
