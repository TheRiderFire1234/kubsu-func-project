:- module(bot_dcg,
          [ parse_server_line/2,
            serialize_command/2
          ]).

% Разбор строк сервера в термы Prolog и сериализация команд обратно в строки.
:- use_module(library(error)).
:- use_module(library(dcg/basics), [eos//0]).

%% parse_server_line(+Line, -Message) parses one UTF-8 protocol line.
parse_server_line(Line0, Term) :-
    line_codes(Line0, Codes0),
    strip_carriage_return(Codes0, Codes),
    phrase(protocol_fields(FieldCodes), Codes),
    maplist(atom_codes, Fields, FieldCodes),
    server_message(Fields, Term).

line_codes(Line, Codes) :-
    string(Line),
    !,
    string_codes(Line, Codes).
line_codes(Line, Codes) :-
    atom(Line),
    !,
    atom_codes(Line, Codes).
line_codes(Line, _) :-
    type_error(atom_or_string, Line).

strip_carriage_return(Codes0, Codes) :-
    append(Codes, [13], Codes0),
    !.
strip_carriage_return(Codes, Codes).

%% The DCG preserves field contents while splitting only on protocol delimiters.
protocol_fields([Field|Fields]) -->
    protocol_field(Field),
    "|",
    !,
    protocol_fields(Fields).
protocol_fields([Field]) -->
    protocol_field(Field),
    eos.

protocol_field([Code|Codes]) -->
    [Code],
    { Code =\= 0'|, Code =\= 10, Code =\= 13 },
    !,
    protocol_field(Codes).
protocol_field([]) -->
    [].

server_message([привет, Id0, Name0], welcome(Id, Name)) :-
    !,
    identifier(Id0, Id),
    atom_field(Name0, Name).
server_message([ошибка, Reason0], reply(error, Reason)) :-
    !,
    atom_field(Reason0, Reason).
server_message([ответ, Status0, Message0], reply(Status, Message)) :-
    !,
    response_status(Status0, Status),
    atom_field(Message0, Message).
server_message([чат, введите_сообщение], chat_prompt) :-
    !.
server_message([чат, 'введите сообщение'], chat_prompt) :-
    !.
server_message([чат, Id0, Name0, Message0], chat(Id, Name, Message)) :-
    !,
    identifier(Id0, Id),
    atom_field(Name0, Name),
    atom_field(Message0, Message).
server_message([снимок, начало], snapshot(begin)) :-
    !.
server_message([снимок, конец], snapshot(end)) :-
    !.
server_message([обзор, начало], view(begin)) :-
    !.
server_message([обзор, конец], view(end)) :-
    !.
server_message([мир, Width0, Height0, Status0], world(Width, Height, Status)) :-
    !,
    integer_field(Width0, Width),
    integer_field(Height0, Height),
    world_status(Status0, Status).
server_message([игрок, Id0, Name0, X0, Y0, Health0],
               player(Id, Name, X, Y, Health)) :-
    !,
    identifier(Id0, Id),
    atom_field(Name0, Name),
    integer_field(X0, X),
    integer_field(Y0, Y),
    integer_field(Health0, Health).
server_message([инвентарь, Id0, пусто], inventory(Id, [])) :-
    !,
    identifier(Id0, Id).
server_message([инвентарь, Id0, патроны, Count0], ammo(Id, Count)) :-
    !,
    identifier(Id0, Id),
    integer_field(Count0, Count).
server_message([инвентарь, Id0, Item0, Count0],
               inventory(Id, Items)) :-
    !,
    identifier(Id0, Id),
    item_name(Item0, Item),
    integer_field(Count0, Count),
    inventory_items(Item, Count, Items).
server_message([инвентарь, Id0, Item0], inventory(Id, [Item])) :-
    !,
    identifier(Id0, Id),
    item_name(Item0, Item).
server_message([оружие, Id0, Weapon0], weapon(Id, Weapon)) :-
    !,
    identifier(Id0, Id),
    weapon_name(Weapon0, Weapon).
server_message([видимая_клетка, X0, Y0, проходима, Terrain0],
               event(cell, X, Y, passable, Terrain)) :-
    !,
    integer_field(X0, X),
    integer_field(Y0, Y),
    terrain_name(Terrain0, Terrain).
server_message([видимая_клетка, X0, Y0, стена, стена],
               event(cell, X, Y, wall, wall)) :-
    !,
    integer_field(X0, X),
    integer_field(Y0, Y).
server_message([видимый_игрок, Id0, Name0, X0, Y0, Health0],
               event(player_seen, Id, Name, X, Y, Health)) :-
    !,
    identifier(Id0, Id),
    atom_field(Name0, Name),
    integer_field(X0, X),
    integer_field(Y0, Y),
    integer_field(Health0, Health).
server_message([видимый_враг, Id0, X0, Y0, Health0],
               event(enemy, Id, X, Y, Health)) :-
    !,
    identifier(Id0, Id),
    integer_field(X0, X),
    integer_field(Y0, Y),
    integer_field(Health0, Health).
server_message([видимый_предмет, Item0, X0, Y0],
               event(item, Item, X, Y)) :-
    !,
    item_name(Item0, Item),
    integer_field(X0, X),
    integer_field(Y0, Y).
server_message([видимый_предмет, Item0, X0, Y0, Count0],
               event(item, Item, X, Y, Count)) :-
    !,
    item_name(Item0, Item),
    integer_field(X0, X),
    integer_field(Y0, Y),
    integer_field(Count0, Count).
server_message([событие|Fields], Term) :-
    !,
    event_message(Fields, Term).
server_message(Fields, _) :-
    domain_error(server_protocol_message, Fields).

event_message([игрок_подключился, Id0, Name0, X0, Y0],
              event(player_joined, Id, Name, X, Y)) :-
    identifier(Id0, Id),
    atom_field(Name0, Name),
    integer_field(X0, X),
    integer_field(Y0, Y).
event_message([игрок_отключился, Id0], event(player_left, Id)) :-
    identifier(Id0, Id).
event_message([движение, Id0, X0, Y0], event(move, Id, X, Y)) :-
    identifier(Id0, Id),
    integer_field(X0, X),
    integer_field(Y0, Y).
event_message([игрок_скрылся, Id0], event(player_hidden, Id)) :-
    identifier(Id0, Id).
event_message([здоровье, Id0, Health0], event(health, Id, Health)) :-
    identifier(Id0, Id),
    integer_field(Health0, Health).
event_message([игрок_атакован, Target0, Attacker0, Damage0, Health0],
              event(player_attacked, Target, Attacker, Damage, Health)) :-
    identifier(Target0, Target),
    identifier(Attacker0, Attacker),
    integer_field(Damage0, Damage),
    integer_field(Health0, Health).
event_message([игрок_побеждён, Id0, X0, Y0],
              event(player_defeated, Id, X, Y)) :-
    identifier(Id0, Id),
    integer_field(X0, X),
    integer_field(Y0, Y).
event_message([враг_получил_урон, Id0, Health0, Attacker0],
              event(enemy_damaged, Id, Health, Attacker)) :-
    identifier(Id0, Id),
    integer_field(Health0, Health),
    identifier(Attacker0, Attacker).
event_message([враг_побеждён, Id0, X0, Y0],
              event(enemy_defeated, Id, X, Y)) :-
    identifier(Id0, Id),
    integer_field(X0, X),
    integer_field(Y0, Y).
event_message([враг_двинулся, Id0, X0, Y0],
              event(enemy_moved, Id, X, Y)) :-
    identifier(Id0, Id),
    integer_field(X0, X),
    integer_field(Y0, Y).
event_message([предмет_поднят, Id0, Item0, X0, Y0],
              event(pickup, Id, Item, X, Y)) :-
    identifier(Id0, Id),
    item_name(Item0, Item),
    integer_field(X0, X),
    integer_field(Y0, Y).
event_message([патроны_подняты, Id0, Count0],
              event(ammo_picked, Id, Count)) :-
    identifier(Id0, Id),
    integer_field(Count0, Count).
event_message([патроны_переданы, From0, To0, Count0],
              event(ammo_transferred, From, To, Count)) :-
    identifier(From0, From),
    identifier(To0, To),
    integer_field(Count0, Count).
event_message([патроны_израсходованы, Id0, Count0],
              event(ammo_spent, Id, Count)) :-
    identifier(Id0, Id),
    integer_field(Count0, Count).
event_message([предмет_выброшен, Item0, Count0, X0, Y0],
              event(item_dropped, Item, Count, X, Y)) :-
    item_name(Item0, Item),
    integer_field(Count0, Count),
    integer_field(X0, X),
    integer_field(Y0, Y).
event_message([предмет_появился, Item0, Count0, X0, Y0],
              event(item_appeared, Item, Count, X, Y)) :-
    item_name(Item0, Item),
    integer_field(Count0, Count),
    integer_field(X0, X),
    integer_field(Y0, Y).
event_message([предмет_передан, From0, To0, Item0],
              event(transfer, From, To, Item)) :-
    identifier(From0, From),
    identifier(To0, To),
    item_name(Item0, Item).
event_message([оружие_передано, From0, To0, Weapon0],
              event(weapon_transfer, From, To, Weapon)) :-
    identifier(From0, From),
    identifier(To0, To),
    weapon_name(Weapon0, Weapon).
event_message([приветствие, From0, To0], event(greeting, From, To)) :-
    identifier(From0, From),
    identifier(To0, To).
event_message([аптечка_использована, Id0, Health0],
              event(medkit_used, Id, Health)) :-
    identifier(Id0, Id),
    integer_field(Health0, Health).
event_message([оружие_поднято, Id0, Weapon0, Damage0],
              event(weapon_equipped, Id, Weapon, Damage)) :-
    identifier(Id0, Id),
    weapon_name(Weapon0, Weapon),
    integer_field(Damage0, Damage).
event_message([подстанция_включена, Station0],
              event(station_activated, Station)) :-
    station_name(Station0, Station).
event_message([хранилище_открыто], event(vault_opened)).
event_message([босс_активирован, Id0, X0, Y0, Health0],
              event(boss_activated, Id, X, Y, Health)) :-
    identifier(Id0, Id),
    integer_field(X0, X),
    integer_field(Y0, Y),
    integer_field(Health0, Health).
event_message([ядро_появилось, X0, Y0], event(core_appeared, X, Y)) :-
    integer_field(X0, X),
    integer_field(Y0, Y).
event_message([ядро_поднято, Id0], event(core_picked, Id)) :-
    identifier(Id0, Id).
event_message([возрождение, Id0, X0, Y0, Health0],
              event(respawn, Id, X, Y, Health)) :-
    identifier(Id0, Id),
    integer_field(X0, X),
    integer_field(Y0, Y),
    integer_field(Health0, Health).
event_message([миссия_завершена], event(mission_complete)).

response_status(ок, ok).
response_status(ошибка, error).

world_status(продолжается, ongoing).
world_status(завершена, completed).
world_status(завершено, completed).

terrain_name(луг, meadow).
terrain_name(лес, forest).
terrain_name(руины, ruins).
terrain_name(лагерь, camp).

station_name(A, a) :-
    (A == 'A' ; A == a),
    !.
station_name(B, b) :-
    (B == 'B' ; B == b).

item_name(предохранитель, fuse).
item_name(энергетическое_ядро, energy_core).
item_name(ядро, energy_core).
item_name(аптечка, medkit).
item_name(патроны, ammo).
item_name(пистолет, pistol).
item_name(pistol, pistol).
item_name(fuse, fuse).
item_name(energy_core, energy_core).
item_name(core, energy_core).
item_name(medkit, medkit).
item_name(ammo, ammo).
item_name(винтовка, rifle).
item_name(rifle, rifle).
item_name(дробовик, shotgun).
item_name(shotgun, shotgun).
item_name(автомат, assault_rifle).
item_name(smg, assault_rifle).
item_name(assault_rifle, assault_rifle).

weapon_name(пистолет, pistol).
weapon_name(pistol, pistol).
weapon_name(винтовка, rifle).
weapon_name(rifle, rifle).
weapon_name(дробовик, shotgun).
weapon_name(shotgun, shotgun).
weapon_name(автомат, assault_rifle).
weapon_name(smg, assault_rifle).
weapon_name(assault_rifle, assault_rifle).

identifier(Value, Id) :-
    atom_field(Value, Id),
    atom_codes(Id, IdCodes),
    IdCodes \= [],
    \+ memberchk(0'|, IdCodes),
    maplist(graph_identifier_code, IdCodes).

atom_field(Value, Atom) :-
    atom(Value),
    Value \= '',
    Atom = Value.

integer_field(Value, Integer) :-
    atom(Value),
    atom_number(Value, Integer),
    integer(Integer).

inventory_items(Item, 1, [Item]) :-
    !.
inventory_items(Item, Count, [item(Item, Count)]).

%% serialize_command(+Command, -Lines) returns one line, or two lines for chat.
serialize_command(Command, Lines) :-
    must_be(ground, Command),
    (   command_lines(Command, Lines)
    ->  true
    ;   domain_error(bot_command, Command)
    ).

command_lines(move(Direction), [Line]) :-
    movement_line(Direction, Line).
command_lines(attack(Target0), [Line]) :-
    safe_identifier(Target0, Target),
    format(string(Line), 'ударь ~w', [Target]).
command_lines(attack_direction(Direction), [Line]) :-
    direction_name(Direction, Russian),
    format(string(Line), 'атакуй ~w', [Russian]).
command_lines(pickup(Item0), [Line]) :-
    pickup_item_command_name(Item0, Item),
    format(string(Line), 'подними ~w', [Item]).
command_lines(transfer(Item0, Player0), [Line]) :-
    item_command_name(Item0, Item),
    safe_identifier(Player0, Player),
    format(string(Line), 'передай ~w ~w', [Item, Player]).
command_lines(transfer(ammo(Count), Player0), [Line]) :-
    must_be(positive_integer, Count),
    safe_identifier(Player0, Player),
    format(string(Line), 'передай патроны ~d ~w', [Count, Player]).
command_lines(transfer_ammo(Count, Player0), [Line]) :-
    must_be(positive_integer, Count),
    safe_identifier(Player0, Player),
    format(string(Line), 'передай патроны ~d ~w', [Count, Player]).
command_lines(use(medkit), ["используй аптечку"]).
command_lines(activate_fuse, ["установи предохранитель"]).
command_lines(activate_beacon, ["активируй маяк"]).
command_lines(greet(Player0), [Line]) :-
    safe_identifier(Player0, Player),
    format(string(Line), 'привет ~w', [Player]).
command_lines(chat(Text0), ["t", Text]) :-
    text_string(Text0, Text),
    valid_chat_text(Text).

movement_line(north, "w").
movement_line(west, "a").
movement_line(south, "s").
movement_line(east, "d").

direction_name(north, север).
direction_name(south, юг).
direction_name(west, запад).
direction_name(east, восток).

item_command_name(fuse, предохранитель).
item_command_name(energy_core, ядро).
item_command_name(medkit, аптечка).
item_command_name(ammo, патроны).
item_command_name(pistol, пистолет).
item_command_name(rifle, винтовка).
item_command_name(shotgun, дробовик).
item_command_name(assault_rifle, автомат).

pickup_item_command_name(medkit, аптечку) :-
    !.
pickup_item_command_name(Item, Name) :-
    item_command_name(Item, Name).

safe_identifier(Value, Atom) :-
    (   atom(Value)
    ->  Atom = Value
    ;   string(Value)
    ->  atom_string(Atom, Value)
    ;   type_error(atom_or_string, Value)
    ),
    atom_codes(Atom, Codes),
    Codes \= [],
    \+ memberchk(0'|, Codes),
    \+ memberchk(10, Codes),
    \+ memberchk(13, Codes),
    maplist(graph_identifier_code, Codes).

graph_identifier_code(Code) :-
    code_type(Code, graph).

text_string(Value, Value) :-
    string(Value),
    !.
text_string(Value, String) :-
    atom(Value),
    !,
    atom_string(Value, String).
text_string(Value, _) :-
    type_error(atom_or_string, Value).

valid_chat_text(Text) :-
    string_codes(Text, Codes),
    length(Codes, Length),
    between(1, 200, Length),
    \+ memberchk(0'|, Codes),
    \+ memberchk(10, Codes),
    \+ memberchk(13, Codes).
