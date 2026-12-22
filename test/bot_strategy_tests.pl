:- use_module(library(plunit)).
:- use_module(library(memfile)).
:- consult('../bot_strategy.pl').

:- begin_tests(bot_strategy).

test(a_star_finds_shortest_known_route,
     [setup(user:reset_bot_state)]) :-
    user:update_known_cell(1, 1, passable),
    user:update_known_cell(2, 1, passable),
    user:update_known_cell(3, 1, passable),
    user:update_known_cell(2, 2, passable),
    user:update_known_cell(3, 2, passable),
    user:find_path(1, 1, 3, 1, Path),
    assertion(Path == [[1, 1], [2, 1], [3, 1]]).

test(fast_mode_uses_current_action_delay,
     [setup(user:reset_bot_state)]) :-
    user:set_bot_speed_mode(fast),
    assertion(user:bot_action_delay(1.0)).

test(slow_mode_uses_fifteen_second_action_delay,
     [setup(user:reset_bot_state)]) :-
    user:set_bot_speed_mode(slow),
    assertion(user:bot_action_delay(15.0)).

test(rejects_unknown_bot_speed_mode,
     [throws(error(domain_error(bot_speed_mode, turbo), _))]) :-
    user:set_bot_speed_mode(turbo).

test(bot_moves_towards_visible_weapon,
     [setup(user:reset_bot_state)]) :-
    user:update_known_cell(1, 1, passable),
    user:update_known_cell(2, 1, passable),
    user:update_known_cell(3, 1, passable),
    user:set_visible_item(pistol, 3, 1, 1),
    user:decide_action(Action),
    assertion(Action == move(east)).

test(bot_attacks_enemy_with_weapon_and_ammo,
     [setup(user:reset_bot_state)]) :-
    user:update_my_pos(4, 5),
    user:set_my_inventory([pistol, ammo]),
    user:set_visible_enemy(north_guard, 6, 5, 6),
    user:decide_action(Action),
    assertion(Action == attack(north_guard)).

test(bot_activates_station_when_carrying_fuse,
     [setup(user:reset_bot_state)]) :-
    user:update_my_pos(6, 17),
    user:set_my_inventory([pistol, fuse]),
    user:decide_action(Action),
    assertion(Action == activate_fuse).

test(bot_activates_beacon_with_core,
     [setup(user:reset_bot_state)]) :-
    user:update_my_pos(27, 27),
    user:set_my_inventory([energy_core]),
    assertz(user:bot_station_active(a)),
    assertz(user:bot_station_active(b)),
    assertz(user:bot_boss_dead),
    user:decide_action(Action),
    assertion(Action == activate_beacon).

test(picked_up_ammo_updates_inventory_from_visible_stack,
     [setup(user:reset_bot_state)]) :-
    user:process_term(welcome(player1, 'Лестрейд'), _),
    user:set_visible_item(ammo, 3, 3, 6),
    user:process_term(event(pickup, player1, ammo, 3, 3), _),
    user:my_inventory(Inventory),
    assertion(Inventory == [ammo, ammo, ammo, ammo, ammo, ammo]),
    assertion(\+ user:visible_item(ammo, 3, 3, _)).

test(enemy_damage_reply_updates_bot_health,
     [setup(user:reset_bot_state)]) :-
    user:process_term(reply(ok, 'Враг north_guard нанёс вам 1 урона. Осталось здоровья: 8'), _),
    user:my_hp(HP),
    assertion(HP =:= 8).

test(chat_messages_are_retained_with_a_bounded_history,
     [setup(user:reset_bot_state)]) :-
    forall(between(1, 21, Number),
           ( format(atom(Message), 'message ~d', [Number]),
             format(string(Line), 'чат|player2|Мария|~w', [Message]),
             user:parse_server_line(Line, Term),
             user:process_term(Term, false)
           )),
    findall(Message, user:recent_chat(player2, 'Мария', Message), Messages),
    length(Messages, 20),
    assertion(Messages = ['message 2'|_]),
    last(Messages, 'message 21').

test(shared_next_step_chat_is_remembered_and_triggers_planning,
     [setup(user:reset_bot_state)]) :-
    user:parse_server_line(
        "чат|system|Система|Следующий шаг: подними энергетическое ядро",
        Term),
    user:process_term(Term, ActionNeeded),
    assertion(ActionNeeded == true),
    assertion(user:recent_chat(
                  system, 'Система',
                  'Следующий шаг: подними энергетическое ядро')).

test(other_player_state_tracks_events_and_visibility,
     [setup(user:reset_bot_state)]) :-
    user:process_term(welcome(player1, 'Лестрейд'), _),
    user:process_term(event(player_joined, player2, 'Мария', 2, 1), _),
    user:process_term(event(player_seen, player2, 'Мария', 3, 1, 10), _),
    user:process_term(event(move, player2, 4, 1), _),
    user:process_term(event(player_attacked, player2, player3, 2, 8), _),
    assertion(user:known_player(player2, 'Мария', 4, 1, 8, known)),
    user:process_term(event(player_hidden, player2), _),
    assertion(user:known_player(player2, 'Мария', unknown, unknown, 8, hidden)),
    user:process_term(event(respawn, player2, 1, 1, 10), _),
    assertion(user:known_player(player2, 'Мария', 1, 1, 10, known)),
    user:process_term(event(player_left, player2), _),
    assertion(\+ user:known_player(player2, _, _, _, _, _)).

test(other_players_pickups_and_transfers_update_bot_memory,
     [setup(user:reset_bot_state)]) :-
    user:process_term(welcome(player1, 'Лестрейд'), _),
    user:set_visible_item(ammo, 3, 3, 6),
    user:process_term(event(pickup, player2, ammo, 3, 3), _),
    findall(ammo, user:known_player_item(player2, ammo), PickedAmmo),
    length(PickedAmmo, 6),
    user:process_term(event(ammo_transferred, player2, player3, 2), _),
    findall(ammo, user:known_player_item(player2, ammo), RemainingAmmo),
    findall(ammo, user:known_player_item(player3, ammo), ReceivedAmmo),
    length(RemainingAmmo, 4),
    length(ReceivedAmmo, 2).

test(bot_picks_up_core_after_boss_and_activates_beacon,
     [setup(user:reset_bot_state)]) :-
    user:process_term(welcome(player1, 'Лестрейд'), _),
    user:update_my_pos(15, 19),
    user:update_known_cell(15, 19, passable),
    user:set_my_inventory([pistol, ammo, ammo]),
    assertz(user:bot_station_active(a)),
    assertz(user:bot_station_active(b)),
    user:process_term(event(enemy_defeated, core_guard, 15, 19), _),
    user:decide_action(PickupAction),
    assertion(PickupAction == pickup(energy_core)),
    user:process_term(event(pickup, player1, energy_core, 15, 19), _),
    user:my_inventory(Inventory),
    assertion(memberchk(energy_core, Inventory)),
    user:update_my_pos(27, 27),
    user:decide_action(BeaconAction),
    assertion(BeaconAction == activate_beacon),
    user:process_term(event(mission_complete), _),
    assertion(\+ user:decide_action(_)).

test(bot_waits_when_another_player_has_the_core,
     [setup(user:reset_bot_state)]) :-
    user:process_term(event(enemy_defeated, core_guard, 15, 19), _),
    user:process_term(event(pickup, player2, energy_core, 15, 19), _),
    assertion(user:known_player_item(player2, energy_core)),
    assertion(\+ user:decide_action(_)).

test(kill_is_announced_in_chat,
     [setup((user:reset_bot_state, assertz(user:my_name('Лестрейд'))))]) :-
    user:announcement_for(
        attack(north_guard),
        reply(ok, 'Враг north_guard убит с помощью пистолет на клетке (5,6)'),
        Message),
    assertion(Message == "Бот Лестрейд победил врага north_guard.").

test(pickup_is_announced_in_chat,
     [setup((user:reset_bot_state, assertz(user:my_name('Лестрейд'))))]) :-
    user:announcement_for(pickup(fuse), reply(ok, 'Вы подобрали fuse'), Message),
    assertion(Message == "Бот Лестрейд подобрал предохранитель.").

test(successful_pickup_sends_the_announcement_to_chat,
     [setup((user:reset_bot_state,
             assertz(user:my_name('Лестрейд')),
             assertz(user:pending_bot_action(pickup(fuse)))))]) :-
    new_memory_file(MemoryFile),
    setup_call_cleanup(
        open_memory_file(MemoryFile, write, Output),
        user:announce_action(
            bot_connection(none, none, Output),
            reply(ok, 'Вы подобрали fuse')),
        close(Output)),
    setup_call_cleanup(
        open_memory_file(MemoryFile, read, Input),
        read_string(Input, _, ChatLines),
        close(Input)),
    free_memory_file(MemoryFile),
    assertion(ChatLines == "t\nБот Лестрейд подобрал предохранитель.\n"),
    assertion(\+ user:pending_bot_action(_)).

test(successful_pickup_event_is_announced_for_this_bot,
     [setup((user:reset_bot_state,
             assertz(user:my_name('Лестрейд')),
             assertz(user:my_id(player1))))]) :-
    user:announcement_for(
        pickup(fuse),
        event(pickup, player1, fuse, 3, 10),
        Message),
    assertion(Message == "Бот Лестрейд подобрал предохранитель."),
    assertion(\+ user:announcement_for(
                    pickup(fuse),
                    event(pickup, player2, fuse, 3, 10),
                    _)).

test(rejected_pickup_removes_the_stale_target,
     [setup(user:reset_bot_state)]) :-
    user:update_my_pos(3, 10),
    user:set_visible_item(fuse, 3, 10, 1),
    assertz(user:pending_bot_action(pickup(fuse))),
    user:process_term(reply(error, 'Здесь нет такого предмета'), false),
    assertion(\+ user:visible_item(fuse, 3, 10, _)).

test(view_end_releases_the_single_action_latch,
     [setup(user:reset_bot_state)]) :-
    assertz(user:action_in_flight),
    user:process_term(view(end), true),
    assertion(\+ user:action_in_flight),
    user:process_term(snapshot(end), false).

test(bot_action_is_logged_and_sent,
     [setup((user:reset_bot_state,
             user:update_known_cell(1, 1, passable),
             user:update_known_cell(2, 1, passable),
             user:set_visible_item(pistol, 2, 1, 1),
             retractall(user:bot_action_delay(_)),
             assertz(user:bot_action_delay(0.0))))]) :-
    new_memory_file(MemoryFile),
    setup_call_cleanup(
        open_memory_file(MemoryFile, write, Output),
        with_output_to(
            string(Log),
            user:perform_next_action(bot_connection(none, none, Output))),
        close(Output)),
    setup_call_cleanup(
        open_memory_file(MemoryFile, read, Input),
        read_string(Input, _, Command),
        close(Input)),
    free_memory_file(MemoryFile),
    assertion(Log == "[BOT] action -> move(east)\n"),
    assertion(Command == "d\n").

test(successful_station_activation_consumes_the_local_fuse,
     [setup((user:reset_bot_state,
             assertz(user:pending_bot_action(activate_fuse))))]) :-
    user:set_my_inventory([pistol, fuse]),
    user:process_term(reply(ok, 'Подстанция включена!'), false),
    user:my_inventory(Inventory),
    assertion(Inventory == [pistol]).

test(successful_station_activation_is_announced,
     [setup((user:reset_bot_state, assertz(user:my_name('Лестрейд'))))]) :-
    user:update_my_pos(24, 17),
    user:announcement_for(activate_fuse, reply(ok, 'Подстанция включена!'), Message),
    assertion(Message == "Бот Лестрейд включил подстанцию B.").

:- end_tests(bot_strategy).