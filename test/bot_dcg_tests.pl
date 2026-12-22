:- use_module('../bot_dcg').
:- use_module(library(plunit)).

:- begin_tests(bot_dcg).

test(parses_welcome_and_utf8_name) :-
    parse_server_line("привет|player1|Иван", welcome(player1, 'Иван')).

test(parses_snapshot_values) :-
    parse_server_line("мир|30|30|продолжается", world(30, 30, ongoing)),
    parse_server_line("игрок|player1|Иван|1|1|10",
                      player(player1, 'Иван', 1, 1, 10)),
    parse_server_line("инвентарь|player1|патроны|6", ammo(player1, 6)),
    parse_server_line("инвентарь|player1|предохранитель|1",
                      inventory(player1, [fuse])),
    parse_server_line("оружие|player1|пистолет", weapon(player1, pistol)).

test(parses_visible_cells_and_entities) :-
    parse_server_line("видимая_клетка|5|6|проходима|лес",
                      event(cell, 5, 6, passable, forest)),
    parse_server_line("видимая_клетка|0|0|стена|стена",
                      event(cell, 0, 0, wall, wall)),
    parse_server_line("видимый_игрок|player2|Мария|2|1|10",
                      event(player_seen, player2, 'Мария', 2, 1, 10)),
    parse_server_line("видимый_враг|north_guard|5|6|6",
                      event(enemy, north_guard, 5, 6, 6)),
    parse_server_line("видимый_предмет|патроны|3|3|6",
                      event(item, ammo, 3, 3, 6)),
    parse_server_line("видимый_предмет|ammo|3|3|6",
                      event(item, ammo, 3, 3, 6)),
    parse_server_line("видимый_предмет|пистолет|3|3",
                      event(item, pistol, 3, 3)),
    parse_server_line("видимый_предмет|предохранитель|5|6",
                      event(item, fuse, 5, 6)).

test(parses_game_internal_item_ids) :-
    parse_server_line("видимый_предмет|ядро|15|19",
                      event(item, energy_core, 15, 19)),
    parse_server_line("событие|предмет_поднят|player1|fuse|5|6",
                      event(pickup, player1, fuse, 5, 6)),
    parse_server_line("событие|предмет_поднят|player1|core|15|19",
                      event(pickup, player1, energy_core, 15, 19)),
    parse_server_line("событие|предмет_выброшен|medkit|1|3|17",
                      event(item_dropped, medkit, 1, 3, 17)),
    parse_server_line("событие|оружие_поднято|player1|smg|2",
                      event(weapon_equipped, player1, assault_rifle, 2)).

test(parses_reply_chat_and_crlf) :-
    parse_server_line("ответ|ошибка|Игрок слишком далеко",
                      reply(error, 'Игрок слишком далеко')),
    parse_server_line("чат|введите сообщение", chat_prompt),
    parse_server_line("чат|player1|Иван|Всем привет!",
                      chat(player1, 'Иван', 'Всем привет!')),
    parse_server_line("снимок|начало\r", snapshot(begin)).

test(parses_events_to_contract_terms) :-
    parse_server_line("событие|движение|player1|3|4",
                      event(move, player1, 3, 4)),
    parse_server_line("событие|враг_получил_урон|north_guard|3|player1",
                      event(enemy_damaged, north_guard, 3, player1)),
    parse_server_line("событие|предмет_выброшен|предохранитель|1|24|8",
                      event(item_dropped, fuse, 1, 24, 8)),
    parse_server_line("событие|оружие_поднято|player1|пистолет|3",
                      event(weapon_equipped, player1, pistol, 3)),
    parse_server_line("событие|подстанция_включена|A",
                      event(station_activated, a)),
    parse_server_line("событие|миссия_завершена", event(mission_complete)).

test(parses_remaining_event_shapes) :-
    parse_server_line("событие|игрок_подключился|player2|Мария|2|1",
                      event(player_joined, player2, 'Мария', 2, 1)),
    parse_server_line("событие|игрок_отключился|player2",
                      event(player_left, player2)),
    parse_server_line("событие|игрок_скрылся|player2",
                      event(player_hidden, player2)),
    parse_server_line("событие|здоровье|player1|7",
                      event(health, player1, 7)),
    parse_server_line("событие|игрок_атакован|player1|player2|2|8",
                      event(player_attacked, player1, player2, 2, 8)),
    parse_server_line("событие|игрок_побеждён|player1|1|1",
                      event(player_defeated, player1, 1, 1)),
    parse_server_line("событие|враг_побеждён|north_guard|5|6",
                      event(enemy_defeated, north_guard, 5, 6)),
    parse_server_line("событие|враг_двинулся|forest_drone|12|17",
                      event(enemy_moved, forest_drone, 12, 17)),
    parse_server_line("событие|предмет_поднят|player1|предохранитель|5|6",
                      event(pickup, player1, fuse, 5, 6)),
    parse_server_line("событие|патроны_подняты|player1|6",
                      event(ammo_picked, player1, 6)),
    parse_server_line("событие|патроны_переданы|player1|player2|3",
                      event(ammo_transferred, player1, player2, 3)),
    parse_server_line("событие|патроны_израсходованы|player1|5",
                      event(ammo_spent, player1, 5)),
    parse_server_line("событие|предмет_появился|патроны|3|12|18",
                      event(item_appeared, ammo, 3, 12, 18)),
    parse_server_line("событие|предмет_передан|player1|player2|предохранитель",
                      event(transfer, player1, player2, fuse)),
    parse_server_line("событие|оружие_передано|player1|player2|пистолет",
                      event(weapon_transfer, player1, player2, pistol)),
    parse_server_line("событие|приветствие|player1|player2",
                      event(greeting, player1, player2)),
    parse_server_line("событие|аптечка_использована|player1|10",
                      event(medkit_used, player1, 10)),
    parse_server_line("событие|хранилище_открыто", event(vault_opened)),
    parse_server_line("событие|босс_активирован|core_guard|15|19|18",
                      event(boss_activated, core_guard, 15, 19, 18)),
    parse_server_line("событие|ядро_появилось|15|19",
                      event(core_appeared, 15, 19)),
    parse_server_line("событие|ядро_поднято|player2",
                      event(core_picked, player2)),
    parse_server_line("событие|возрождение|player1|1|1|10",
                      event(respawn, player1, 1, 1, 10)).

test(serializes_commands) :-
    serialize_command(move(north), ["w"]),
    serialize_command(move(west), ["a"]),
    serialize_command(move(south), ["s"]),
    serialize_command(move(east), ["d"]),
    serialize_command(attack(north_guard), ["ударь north_guard"]),
    serialize_command(attack_direction(east), ["атакуй восток"]),
    serialize_command(pickup(energy_core), ["подними ядро"]),
    serialize_command(pickup(medkit), ["подними аптечку"]),
    serialize_command(transfer(fuse, player2), ["передай предохранитель player2"]),
    serialize_command(transfer(medkit, player2), ["передай аптечка player2"]),
    serialize_command(transfer_ammo(3, player2),
                      ["передай патроны 3 player2"]),
    serialize_command(transfer(ammo(3), player2),
                      ["передай патроны 3 player2"]),
    serialize_command(chat("Всем привет!"), ["t", "Всем привет!"]).

test(rejects_invalid_command, [throws(error(domain_error(bot_command, _), _))]) :-
    serialize_command(move(up), _).

test(rejects_chat_with_protocol_delimiter,
     [throws(error(domain_error(bot_command, _), _))]) :-
    serialize_command(chat("invalid|chat"), _).

test(rejects_chat_longer_than_protocol_limit,
     [throws(error(domain_error(bot_command, _), _))]) :-
    length(Codes, 201),
    maplist(=(0'a), Codes),
    string_codes(Text, Codes),
    serialize_command(chat(Text), _).

test(rejects_malformed_server_line,
     [throws(error(domain_error(server_protocol_message, _), _))]) :-
    parse_server_line("неизвестный_тип|данные", _).

:- end_tests(bot_dcg).
