% ==========================================
% ПАМЯТЬ И СТРАТЕГИЯ АВТОНОМНОГО БОТА
% Сетевой обмен и разбор протокола находятся в bot_net.pl и bot_dcg.pl.
% ==========================================
:- use_module(library(lists)).
:- use_module(library(apply)).
:- use_module(bot_net).
:- use_module(bot_dcg).

:- dynamic(my_pos/2).
:- dynamic(my_hp/1).
:- dynamic(my_id/1).
:- dynamic(my_name/1).
:- dynamic(my_inventory/1).
:- dynamic(known_cell/3).
:- dynamic(known_player/6).
:- dynamic(known_player_item/2).
:- dynamic(recent_chat/3).
:- dynamic(visible_enemy/4).
:- dynamic(visible_item/4).
:- dynamic(bot_station_active/1).
:- dynamic(bot_vault_open/0).
:- dynamic(bot_boss_dead/0).
:- dynamic(bot_ground_fuse_taken/0).
:- dynamic(bot_north_guard_defeated/0).
:- dynamic(bot_mission_complete/0).
:- dynamic(pending_bot_action/1).
:- dynamic(action_in_flight/0).
:- dynamic(bot_action_delay/1).

my_pos(1, 1).
my_hp(10).
my_inventory([]).
bot_action_delay(1.0).
bot_mode_delay(fast, 1.0).
bot_mode_delay(slow, 15.0).

set_bot_speed_mode(Mode) :-
    (   bot_mode_delay(Mode, Delay)
    ->  retractall(bot_action_delay(_)),
        assertz(bot_action_delay(Delay))
    ;   domain_error(bot_speed_mode, Mode)
    ).

% ==========================================
% ОБНОВЛЕНИЕ БАЗЫ ФАКТОВ ИЗ DCG-ТЕРМОВ
% ==========================================
reset_bot_state :-
    retractall(my_pos(_, _)),
    retractall(my_hp(_)),
    retractall(my_id(_)),
    retractall(my_name(_)),
    retractall(my_inventory(_)),
    retractall(known_cell(_, _, _)),
    retractall(known_player(_, _, _, _, _, _)),
    retractall(known_player_item(_, _)),
    retractall(recent_chat(_, _, _)),
    retractall(visible_enemy(_, _, _, _)),
    retractall(visible_item(_, _, _, _)),
    retractall(bot_station_active(_)),
    retractall(bot_vault_open),
    retractall(bot_boss_dead),
    retractall(bot_ground_fuse_taken),
    retractall(bot_north_guard_defeated),
    retractall(bot_mission_complete),
    retractall(pending_bot_action(_)),
    retractall(action_in_flight),
    retractall(bot_action_delay(_)),
    assertz(my_pos(1, 1)),
    assertz(my_hp(10)),
    assertz(my_inventory([])),
    assertz(bot_action_delay(1.0)).

update_my_pos(X, Y) :-
    retractall(my_pos(_, _)),
    assertz(my_pos(X, Y)).

update_my_hp(HP) :-
    retractall(my_hp(_)),
    assertz(my_hp(HP)).

update_known_cell(X, Y, Type) :-
    retractall(known_cell(X, Y, _)),
    assertz(known_cell(X, Y, Type)).

set_visible_enemy(ID, X, Y, HP) :-
    retractall(visible_enemy(ID, _, _, _)),
    assertz(visible_enemy(ID, X, Y, HP)).

set_visible_item(Type, X, Y, Count) :-
    retractall(visible_item(Type, X, Y, _)),
    assertz(visible_item(Type, X, Y, Count)).

set_known_player(Id, Name, X, Y, HP, State) :-
    retractall(known_player(Id, _, _, _, _, _)),
    assertz(known_player(Id, Name, X, Y, HP, State)).

update_known_player_position(Id, X, Y) :-
    (   known_player(Id, Name, _, _, HP, _)
    ->  set_known_player(Id, Name, X, Y, HP, known)
    ;   set_known_player(Id, unknown, X, Y, unknown, known)
    ).

update_known_player_health(Id, HP) :-
    (   known_player(Id, Name, X, Y, _, State)
    ->  set_known_player(Id, Name, X, Y, HP, State)
    ;   set_known_player(Id, unknown, unknown, unknown, HP, known)
    ).

add_player_items(Id, Item, Count) :-
    (   my_id(MyId), Id == MyId
    ->  add_inventory_items(Item, Count)
    ;   add_known_player_items(Id, Item, Count)
    ).

remove_player_items(Id, Item, Count) :-
    (   my_id(MyId), Id == MyId
    ->  remove_inventory_items(Item, Count)
    ;   remove_known_player_items(Id, Item, Count)
    ).

add_known_player_items(_, _, Count) :-
    Count =< 0,
    !.
add_known_player_items(Id, Item, Count) :-
    repeat_item(Item, Count, Items),
    forall(member(StoredItem, Items),
           assertz(known_player_item(Id, StoredItem))).

remove_known_player_items(Id, Item, Count) :-
    findall(StoredItem, known_player_item(Id, StoredItem), Items),
    remove_n_items(Items, Item, Count, Remaining),
    retractall(known_player_item(Id, _)),
    forall(member(StoredItem, Remaining),
           assertz(known_player_item(Id, StoredItem))).

remember_chat(Id, Name, Message) :-
    findall(chat(OldId, OldName, OldMessage),
            recent_chat(OldId, OldName, OldMessage),
            Previous),
    append(Previous, [chat(Id, Name, Message)], Messages),
    trim_chat_history(Messages, Retained),
    retractall(recent_chat(_, _, _)),
    forall(member(chat(ChatId, ChatName, ChatMessage), Retained),
           assertz(recent_chat(ChatId, ChatName, ChatMessage))).

trim_chat_history(Messages, Retained) :-
    length(Messages, Count),
    Excess is max(0, Count - 20),
    length(Dropped, Excess),
    append(Dropped, Retained, Messages).

remove_visible_item(Type, X, Y) :-
    retractall(visible_item(Type, X, Y, _)).

set_my_inventory(Items0) :-
    normalize_inventory(Items0, Items),
    retractall(my_inventory(_)),
    assertz(my_inventory(Items)).

normalize_inventory([], []).
normalize_inventory([item(Type, Count)|Rest], Items) :-
    integer(Count),
    Count > 0,
    !,
    repeat_item(Type, Count, Expanded),
    normalize_inventory(Rest, Remaining),
    append(Expanded, Remaining, Items).
normalize_inventory([Item|Rest], [Item|Items]) :-
    normalize_inventory(Rest, Items).

health_from_reply(Message, HP) :-
    atomic_list_concat(Parts, 'Осталось здоровья: ', Message),
    last(Parts, HPText),
    atom_number(HPText, HP).

repeat_item(_, 0, []) :- !.
repeat_item(Item, Count, [Item|Rest]) :-
    Next is Count - 1,
    repeat_item(Item, Next, Rest).

add_inventory_items(_, 0) :- !.
add_inventory_items(Type, Count) :-
    my_inventory(Inventory),
    repeat_item(Type, Count, Added),
    append(Inventory, Added, Updated),
    set_my_inventory(Updated).

remove_inventory_items(_, 0) :- !.
remove_inventory_items(Type, Count) :-
    my_inventory(Inventory),
    remove_n_items(Inventory, Type, Count, Updated),
    set_my_inventory(Updated).

remove_n_items(Items, _, 0, Items) :- !.
remove_n_items([], _, _, []).
remove_n_items([Type|Rest], Type, Count, Updated) :-
    !,
    Remaining is Count - 1,
    remove_n_items(Rest, Type, Remaining, Updated).
remove_n_items([Item|Rest], Type, Count, [Item|Updated]) :-
    remove_n_items(Rest, Type, Count, Updated).

item_label(fuse, "предохранитель").
item_label(energy_core, "энергетическое ядро").
item_label(medkit, "аптечку").
item_label(ammo, "патроны").
item_label(pistol, "пистолет").
item_label(rifle, "винтовку").
item_label(shotgun, "дробовик").
item_label(assault_rifle, "автомат").
item_label(Item, Label) :-
    atom(Item),
    atom_string(Item, Label).

process_term(welcome(Id, Name), false) :-
    retractall(my_id(_)),
    retractall(my_name(_)),
    assertz(my_id(Id)),
    assertz(my_name(Name)).
process_term(player(Id, Name, X, Y, HP), false) :-
    retractall(my_id(_)),
    retractall(my_name(_)),
    assertz(my_id(Id)),
    assertz(my_name(Name)),
    update_my_pos(X, Y),
    update_my_hp(HP).
process_term(view(begin), false) :-
    retractall(visible_enemy(_, _, _, _)),
    retractall(visible_item(_, _, _, _)).
process_term(snapshot(begin), false) :-
    retractall(visible_enemy(_, _, _, _)),
    retractall(visible_item(_, _, _, _)).
process_term(event(cell, X, Y, Type, _), false) :-
    update_known_cell(X, Y, Type).
process_term(event(enemy, ID, X, Y, HP), false) :-
    set_visible_enemy(ID, X, Y, HP).
process_term(event(item, Type, X, Y), false) :-
    set_visible_item(Type, X, Y, 1).
process_term(event(item, ammo, X, Y, Count), false) :-
    set_visible_item(ammo, X, Y, Count).
process_term(chat(system, 'Система', Message), true) :-
    sub_atom(Message, 0, _, _, 'Следующий шаг:'),
    !,
    remember_chat(system, 'Система', Message).
process_term(chat(Id, Name, Message), false) :-
    !,
    remember_chat(Id, Name, Message).
process_term(event(player_seen, Id, Name, X, Y, HP), false) :-
    !,
    (   my_id(MyId), Id == MyId
    ->  update_my_pos(X, Y),
        update_my_hp(HP)
    ;   set_known_player(Id, Name, X, Y, HP, visible)
    ).
process_term(event(player_joined, Id, Name, X, Y), false) :-
    !,
    set_known_player(Id, Name, X, Y, unknown, known),
    (my_id(MyId), Id == MyId -> update_my_pos(X, Y) ; true).
process_term(event(move, Id, X, Y), false) :-
    !,
    (   my_id(MyId), Id == MyId
    ->  update_my_pos(X, Y)
    ;   update_known_player_position(Id, X, Y)
    ).
process_term(event(health, Id, HP), false) :-
    !,
    (   my_id(MyId), Id == MyId
    ->  update_my_hp(HP)
    ;   update_known_player_health(Id, HP)
    ).
process_term(event(player_attacked, Target, _Attacker, _Damage, HP), false) :-
    !,
    (   my_id(MyId), Target == MyId
    ->  update_my_hp(HP)
    ;   update_known_player_health(Target, HP)
    ).
process_term(event(player_hidden, Id), false) :-
    !,
    (   known_player(Id, Name, _, _, HP, _)
    ->  set_known_player(Id, Name, unknown, unknown, HP, hidden)
    ;   set_known_player(Id, unknown, unknown, unknown, unknown, hidden)
    ).
process_term(event(player_left, Id), false) :-
    !,
    retractall(known_player(Id, _, _, _, _, _)),
    retractall(known_player_item(Id, _)).
process_term(event(player_defeated, Id, X, Y), false) :-
    !,
    (   my_id(MyId), Id == MyId
    ->  update_my_hp(0)
    ;   (known_player(Id, Name, _, _, _, _) -> true ; Name = unknown),
        set_known_player(Id, Name, X, Y, 0, defeated)
    ).
process_term(reply(error, Message), false) :-
    pending_bot_action(pickup(Type)),
    sub_atom(Message, _, _, _, 'Здесь нет такого предмета'),
    my_pos(X, Y),
    !,
    remove_visible_item(Type, X, Y).
process_term(reply(ok, _Message), false) :-
    pending_bot_action(attack(_)),
    !,
    inventory_count(ammo, Ammo),
    (Ammo > 0 -> remove_inventory_items(ammo, 1) ; true).
process_term(reply(ok, Message), false) :-
    pending_bot_action(activate_fuse),
    sub_atom(Message, _, _, _, 'Подстанция включена'),
    !,
    remove_inventory_items(fuse, 1).
process_term(reply(ok, Message), false) :-
    pending_bot_action(use(medkit)),
    sub_atom(Message, _, _, _, 'использовали аптечку'),
    !,
    remove_inventory_items(medkit, 1),
    my_hp(HP),
    NewHP is min(10, HP + 5),
    update_my_hp(NewHP).
process_term(reply(ok, Message), false) :-
    health_from_reply(Message, HP),
    !,
    update_my_hp(HP).
process_term(event(respawn, Id, X, Y, HP), false) :-
    !,
    (   my_id(MyId), Id == MyId
    ->  update_my_pos(X, Y),
        update_my_hp(HP)
    ;   (known_player(Id, Name, _, _, _, _) -> true ; Name = unknown),
        set_known_player(Id, Name, X, Y, HP, known)
    ).
process_term(inventory(Id, Items), false) :-
    my_id(MyId),
    Id == MyId,
    !,
    set_my_inventory(Items).
process_term(ammo(Id, Count), false) :-
    my_id(MyId),
    Id == MyId,
    !,
    remove_inventory_items(ammo, 1000),
    add_inventory_items(ammo, Count).
process_term(weapon(Id, Weapon), false) :-
    my_id(MyId),
    Id == MyId,
    !,
    (my_inventory(Inventory), memberchk(Weapon, Inventory)
    -> true
    ;  add_inventory_items(Weapon, 1)).
process_term(event(pickup, Id, Type, X, Y), false) :-
    !,
    (visible_item(Type, X, Y, Count) -> true ; Count = 1),
    remove_visible_item(Type, X, Y),
    (Type == fuse, X =:= 3, Y =:= 10
    -> (bot_ground_fuse_taken -> true ; assertz(bot_ground_fuse_taken))
    ; true),
    add_player_items(Id, Type, Count).
process_term(event(ammo_picked, Id, Count), false) :-
    !,
    add_player_items(Id, ammo, Count).
process_term(event(ammo_spent, Id, Count), false) :-
    !,
    remove_player_items(Id, ammo, Count).
process_term(event(ammo_transferred, From, To, Count), false) :-
    !,
    remove_player_items(From, ammo, Count),
    add_player_items(To, ammo, Count).
process_term(event(transfer, From, To, Item), false) :-
    !,
    remove_player_items(From, Item, 1),
    add_player_items(To, Item, 1).
process_term(event(weapon_transfer, From, To, Weapon), false) :-
    !,
    remove_player_items(From, Weapon, 1),
    add_player_items(To, Weapon, 1).
process_term(event(enemy_moved, ID, X, Y), false) :-
    (visible_enemy(ID, _, _, HP) -> set_visible_enemy(ID, X, Y, HP) ; true).
process_term(event(enemy_damaged, ID, HP, _), false) :-
    (visible_enemy(ID, X, Y, _) -> set_visible_enemy(ID, X, Y, HP) ; true).
process_term(event(enemy_defeated, ID, X, Y), false) :-
    retractall(visible_enemy(ID, _, _, _)),
    add_enemy_drops(ID, X, Y),
    (ID == north_guard
    -> (bot_north_guard_defeated -> true ; assertz(bot_north_guard_defeated))
    ; true),
    (ID == core_guard
    -> (bot_boss_dead -> true ; assertz(bot_boss_dead))
    ; true).
process_term(event(item_dropped, Type, Count, X, Y), false) :-
    set_visible_item(Type, X, Y, Count).
process_term(event(item_appeared, Type, Count, X, Y), false) :-
    set_visible_item(Type, X, Y, Count).
process_term(event(core_appeared, X, Y), false) :-
    set_visible_item(energy_core, X, Y, 1).
process_term(event(core_picked, Id), false) :-
    !,
    retractall(visible_item(energy_core, _, _, _)),
    (   my_id(MyId), Id == MyId
    ->  (inventory_has(energy_core) -> true ; add_inventory_items(energy_core, 1))
    ;   (known_player_item(Id, energy_core)
        -> true
        ;  add_known_player_items(Id, energy_core, 1))
    ).
process_term(event(station_activated, Station), false) :-
    (bot_station_active(Station) -> true ; assertz(bot_station_active(Station))).
process_term(event(vault_opened), false) :-
    (bot_vault_open -> true ; assertz(bot_vault_open)).
process_term(event(medkit_used, Id, HP), false) :-
    my_id(MyId),
    Id == MyId,
    !,
    update_my_hp(HP),
    remove_inventory_items(medkit, 1).
process_term(event(mission_complete), false) :-
    (bot_mission_complete -> true ; assertz(bot_mission_complete)).
process_term(view(end), true) :-
    !,
    retractall(action_in_flight).
process_term(snapshot(end), false) :- !.
process_term(_, false).

add_enemy_drops(north_guard, X, Y) :-
    set_visible_item(fuse, X, Y, 1),
    set_visible_item(ammo, X, Y, 4).
add_enemy_drops(core_guard, X, Y) :-
    set_visible_item(energy_core, X, Y, 1),
    set_visible_item(ammo, X, Y, 10).
add_enemy_drops(_, _, _).

% ==========================================
% A* ПО ИЗВЕСТНЫМ ПРОХОДИМЫМ КЛЕТКАМ
% ==========================================
heuristic(X1, Y1, X2, Y2, H) :-
    H is abs(X1 - X2) + abs(Y1 - Y2).

find_path(StartX, StartY, GoalX, GoalY, Path) :-
    known_cell(GoalX, GoalY, passable),
    heuristic(StartX, StartY, GoalX, GoalY, H),
    search_a_star([node(H, 0, StartX, StartY, [[StartX, StartY]])],
                  GoalX, GoalY, [], Path).

search_a_star([], _, _, _, _) :-
    fail.
search_a_star(Open, GoalX, GoalY, Closed, Path) :-
    predsort(compare_nodes, Open,
             [node(_, Cost, X, Y, ReversedPath)|Rest]),
    (   closed_at_cost(X, Y, Closed, BestCost),
        BestCost =< Cost
    ->  search_a_star(Rest, GoalX, GoalY, Closed, Path)
    ;   (X =:= GoalX, Y =:= GoalY)
    ->  reverse(ReversedPath, Path)
    ;   findall(node(F, NextCost, NX, NY, [[NX, NY]|ReversedPath]),
                ( neighbor(X, Y, NX, NY),
                  known_cell(NX, NY, passable),
                  \+ (closed_at_cost(NX, NY, Closed, OldCost),
                      OldCost =< Cost + 1),
                  NextCost is Cost + 1,
                  heuristic(NX, NY, GoalX, GoalY, Estimate),
                  F is NextCost + Estimate
                ),
                NewNodes),
        append(Rest, NewNodes, NextOpen),
        search_a_star(NextOpen, GoalX, GoalY,
                      [[X, Y]-Cost|Closed], Path)
    ).

compare_nodes(Order, node(F1, G1, X1, Y1, _), node(F2, G2, X2, Y2, _)) :-
    compare(Order, F1-G1-X1-Y1, F2-G2-X2-Y2).

closed_at_cost(X, Y, [ [X, Y]-Cost | _ ], Cost) :- !.
closed_at_cost(X, Y, [_|Rest], Cost) :-
    closed_at_cost(X, Y, Rest, Cost).

neighbor(X, Y, NX, NY) :-
    member(DX-DY, [0-(-1), 1-0, 0-1, (-1)-0]),
    NX is X + DX,
    NY is Y + DY.

action_from_path([_, [NX, NY]|_], Action) :-
    my_pos(X, Y),
    movement_action(X, Y, NX, NY, Action).

movement_action(X, _, NX, _, move(east)) :- NX > X, !.
movement_action(X, _, NX, _, move(west)) :- NX < X, !.
movement_action(_, Y, _, NY, move(south)) :- NY > Y, !.
movement_action(_, Y, _, NY, move(north)) :- NY < Y.

% Navigate to a known goal, or reveal the next unknown cell on a route to it.
navigate_to(GoalX, GoalY, Action) :-
    my_pos(X, Y),
    (   find_path(X, Y, GoalX, GoalY, Path)
    ->  action_from_path(Path, Action)
    ;   frontier_toward(GoalX, GoalY, FrontierX, FrontierY, UnknownX, UnknownY, Path),
        (   Path = [_, _|_]
        ->  action_from_path(Path, Action)
        ;   movement_action(FrontierX, FrontierY, UnknownX, UnknownY, Action)
        )
    ).

frontier_toward(GoalX, GoalY, FrontierX, FrontierY, UnknownX, UnknownY, Path) :-
    my_pos(X, Y),
    findall(Key-frontier(FX, FY, UX, UY, CandidatePath),
            ( known_cell(FX, FY, passable),
              unknown_neighbor(FX, FY, UX, UY),
              find_path(X, Y, FX, FY, CandidatePath),
              length(CandidatePath, PathLength),
              heuristic(UX, UY, GoalX, GoalY, Remaining),
              Key = Remaining-PathLength
            ),
            Candidates),
    keysort(Candidates, [_-frontier(FrontierX, FrontierY,
                                    UnknownX, UnknownY, Path)|_]).

unknown_neighbor(X, Y, NX, NY) :-
    neighbor(X, Y, NX, NY),
    between(1, 28, NX),
    between(1, 28, NY),
    \+ known_cell(NX, NY, _).

frontier_exploration(Action) :-
    my_pos(X, Y),
    findall(Distance-frontier(FX, FY, UX, UY, Path),
            ( known_cell(FX, FY, passable),
              unknown_neighbor(FX, FY, UX, UY),
              find_path(X, Y, FX, FY, Path),
              length(Path, Distance)
            ),
            Candidates),
    keysort(Candidates, [_-frontier(FX, FY, UX, UY, Path)|_]),
    (   Path = [_, _|_]
    ->  action_from_path(Path, Action)
    ;   movement_action(FX, FY, UX, UY, Action)
    ).

% ==========================================
% ВЫБОР ЦЕЛЕЙ И ДЕЙСТВИЙ
% ==========================================
inventory_has(Item) :-
    my_inventory(Inventory),
    memberchk(Item, Inventory).

inventory_count(Item, Count) :-
    my_inventory(Inventory),
    include(==(Item), Inventory, Matches),
    length(Matches, Count).

weapon_range(Inventory, 2) :- memberchk(shotgun, Inventory), !.
weapon_range(Inventory, 4) :- memberchk(rifle, Inventory), !.
weapon_range(Inventory, 3) :- memberchk(pistol, Inventory), !.
weapon_range(Inventory, 4) :- memberchk(assault_rifle, Inventory), !.
weapon_range(_, 1).

has_firearm(Inventory) :-
    ( memberchk(pistol, Inventory)
    ; memberchk(rifle, Inventory)
    ; memberchk(shotgun, Inventory)
    ; memberchk(assault_rifle, Inventory)
    ).

usable_range(Inventory, Ammo, Range) :-
    has_firearm(Inventory),
    Ammo > 0,
    !,
    weapon_range(Inventory, Range).
usable_range(_, _, 1).

nearest_visible_enemy(ID, EX, EY) :-
    my_pos(X, Y),
    findall(Distance-ID0-EX0-EY0,
            ( visible_enemy(ID0, EX0, EY0, _),
              heuristic(X, Y, EX0, EY0, Distance)
            ),
            Enemies),
    keysort(Enemies, [_-ID-EX-EY|_]).

enemy_action(Action) :-
    nearest_visible_enemy(ID, EX, EY),
    my_pos(X, Y),
    heuristic(X, Y, EX, EY, Distance),
    my_inventory(Inventory),
    inventory_count(ammo, Ammo),
    usable_range(Inventory, Ammo, Range),
    (   Distance =< Range
    ->  Action = attack(ID)
    ;   attack_position(ID, EX, EY, Range, Action)
    ).

attack_position(_ID, EX, EY, Range, Action) :-
    my_pos(X, Y),
    findall(Distance-[TX, TY]-Path,
            ( known_cell(TX, TY, passable),
              heuristic(TX, TY, EX, EY, EnemyDistance),
              EnemyDistance =< Range,
              find_path(X, Y, TX, TY, Path),
              length(Path, Distance),
              Path = [_, _|_]
            ),
            Positions),
    keysort(Positions, [_-[_, _]-Path|_]),
    action_from_path(Path, Action),
    !.
attack_position(_, EX, EY, _, Action) :-
    navigate_to(EX, EY, Action).

nearest_item_target(Type, X, Y, Count, Action) :-
    my_pos(CurrentX, CurrentY),
    findall(Distance-[IX, IY]-Number,
            ( visible_item(Type, IX, IY, Number),
              find_path(CurrentX, CurrentY, IX, IY, Path),
              length(Path, Distance)
            ),
            Items),
    keysort(Items, [_-[X, Y]-Count|_]),
    (   CurrentX =:= X, CurrentY =:= Y
    ->  Action = pickup(Type)
    ;   navigate_to(X, Y, Action)
    ).

fuses_needed(Needed) :-
    findall(Station, bot_station_active(Station), Stations),
    length(Stations, Active),
    Needed is max(0, 2 - Active).

decide_action(_) :-
    bot_mission_complete,
    !,
    fail.
decide_action(_) :-
    bot_boss_dead,
    \+ inventory_has(energy_core),
    known_player_item(_, energy_core),
    !,
    fail.
decide_action(use(medkit)) :-
    my_hp(HP),
    HP =< 6,
    inventory_has(medkit),
    !.
decide_action(Action) :-
    my_hp(HP),
    HP =< 3,
    my_pos(X, Y),
    (X =\= 1 ; Y =\= 1),
    navigate_to(1, 1, Action),
    !.
decide_action(Action) :-
    my_inventory(Inventory),
    \+ has_firearm(Inventory),
    (   nearest_item_target(pistol, _, _, _, Action)
    ;   nearest_item_target(rifle, _, _, _, Action)
    ;   nearest_item_target(shotgun, _, _, _, Action)
    ;   nearest_item_target(assault_rifle, _, _, _, Action)
    ),
    !.
decide_action(Action) :-
    my_inventory(Inventory),
    has_firearm(Inventory),
    inventory_count(ammo, Ammo),
    Ammo < 2,
    nearest_item_target(ammo, _, _, _, Action),
    !.
decide_action(activate_fuse) :-
    inventory_has(fuse),
    my_pos(6, 17),
    \+ bot_station_active(a),
    !.
decide_action(activate_fuse) :-
    inventory_has(fuse),
    my_pos(24, 17),
    \+ bot_station_active(b),
    !.
decide_action(Action) :-
    inventory_has(fuse),
    \+ bot_station_active(a),
    navigate_to(6, 17, Action),
    !.
decide_action(Action) :-
    inventory_has(fuse),
    bot_station_active(a),
    \+ bot_station_active(b),
    navigate_to(24, 17, Action),
    !.
decide_action(Action) :-
    fuses_needed(Needed),
    inventory_count(fuse, Have),
    Have < Needed,
    (   nearest_item_target(fuse, _, _, _, Action)
    ;   (visible_enemy(north_guard, _, _, _), enemy_action(Action))
    ),
    !.
decide_action(Action) :-
    fuses_needed(Needed),
    inventory_count(fuse, Have),
    Have < Needed,
    \+ bot_ground_fuse_taken,
    navigate_to(3, 10, Action),
    !.
decide_action(Action) :-
    fuses_needed(Needed),
    inventory_count(fuse, Have),
    Have < Needed,
    \+ bot_north_guard_defeated,
    visible_enemy(north_guard, _, _, _),
    enemy_action(Action),
    !.
decide_action(Action) :-
    fuses_needed(Needed),
    inventory_count(fuse, Have),
    Have < Needed,
    \+ bot_north_guard_defeated,
    navigate_to(5, 6, Action),
    !.
decide_action(Action) :-
    my_hp(HP),
    HP < 9,
    nearest_item_target(medkit, _, _, _, Action),
    !.
decide_action(Action) :-
    fuses_needed(Needed),
    inventory_count(fuse, Have),
    Have < Needed,
    frontier_exploration(Action),
    !.
decide_action(Action) :-
    bot_station_active(a),
    bot_station_active(b),
    \+ bot_boss_dead,
    visible_enemy(core_guard, _, _, _),
    enemy_action(Action),
    !.
decide_action(Action) :-
    bot_station_active(a),
    bot_station_active(b),
    \+ bot_boss_dead,
    navigate_to(15, 19, Action),
    !.
decide_action(Action) :-
    inventory_has(energy_core),
    my_pos(27, 27),
    !,
    Action = activate_beacon.
decide_action(Action) :-
    inventory_has(energy_core),
    navigate_to(27, 27, Action),
    !.
decide_action(Action) :-
    nearest_item_target(energy_core, _, _, _, Action),
    !.
decide_action(Action) :-
    frontier_exploration(Action).

% ==========================================
% СООБЩЕНИЯ О ДЕЙСТВИЯХ БОТА В ОБЩИЙ ЧАТ
% ==========================================
announcement_for(attack(_), reply(ok, Message), Text) :-
    sub_atom(Message, _, _, _, 'убит с помощью'),
    atom_concat('Враг ', Rest, Message),
    atomic_list_concat([Enemy|_], ' ', Rest),
    my_name(Name),
    format(string(Text), 'Бот ~w победил врага ~w.', [Name, Enemy]).
announcement_for(pickup(Item), reply(ok, Message), Text) :-
    item_reply_matches(Item, Message),
    pickup_announcement(Item, Text),
    !.
announcement_for(pickup(Item), event(pickup, Id, Item, _, _), Text) :-
    my_id(MyId),
    Id == MyId,
    pickup_announcement(Item, Text).

announcement_for(activate_fuse, reply(ok, Message), Text) :-
    sub_atom(Message, _, _, _, 'Подстанция включена'),
    my_pos(6, 17),
    !,
    bot_name(Text, 'включил подстанцию A').
announcement_for(activate_fuse, reply(ok, Message), Text) :-
    sub_atom(Message, _, _, _, 'Подстанция включена'),
    my_pos(24, 17),
    !,
    bot_name(Text, 'включил подстанцию B').
announcement_for(activate_beacon, event(mission_complete), Text) :-
    !,
    bot_name(Text, 'активировал маяк — миссия завершена').

pickup_announcement(Item, Text) :-
    item_label(Item, Label),
    my_name(Name),
    format(string(Text), 'Бот ~w подобрал ~s.', [Name, Label]).

item_reply_matches(Item, Message) :-
    item_reply_id(Item, ReplyId),
    atom_concat('Вы подобрали ', ReplyId, Message).

item_reply_id(energy_core, core) :- !.
item_reply_id(assault_rifle, smg) :- !.
item_reply_id(Item, Item).

bot_name(Text, ActionText) :-
    my_name(Name),
    format(string(Text), 'Бот ~w ~s.', [Name, ActionText]).

announce_action(Connection, Term) :-
    (   pending_bot_action(Action),
        announcement_for(Action, Term, Text)
    ->  retractall(pending_bot_action(_)),
        send_command(Connection, chat(Text))
    ;   Term = reply(error, Message),
        pending_bot_action(Action)
    ->  retractall(pending_bot_action(_)),
        format("[ИИ] Команда ~w отклонена: ~w~n", [Action, Message])
    ;   Term = reply(ok, _),
        pending_bot_action(pickup(_))
    ->  true
    ;   (Term = reply(ok, _) ; Term = reply(error, _))
    ->  retractall(pending_bot_action(_))
    ;   true
    ).

% ==========================================
% ЦИКЛ ОБМЕНА С СЕРВЕРОМ
% ==========================================
start_autonomous_bot :-
    start_autonomous_bot('127.0.0.1', 7777, 'Лестрейд').

start_autonomous_bot(Host, Port, Name) :-
    start_autonomous_bot(Host, Port, Name, fast).

start_autonomous_bot(Host, Port, Name, Mode) :-
    set_bot_speed_mode(Mode),
    setup_call_cleanup(
        connect_bot(Host, Port, Name, Connection),
        ( retractall(my_name(_)),
          assertz(my_name(Name)),
          format('Бот подключился в режиме ~w. Начинаю цикл...~n', [Mode]),
          bot_loop(Connection)
        ),
        close_bot(Connection)).

bot_loop(Connection) :-
    receive_line(Connection, Line),
    (   Line == end_of_file
    ->  writeln('Соединение с сервером закрыто.')
    ;   catch(parse_server_line(Line, Term),
              Error,
              (print_message(warning, Error), Term = invalid_message)),
        (Term == invalid_message
        -> true
        ;  process_term(Term, ActionNeeded),
           announce_action(Connection, Term),
           (ActionNeeded == true -> perform_next_action(Connection) ; true)),
        bot_loop(Connection)
    ).

perform_next_action(Connection) :-
    (   action_in_flight
    ->  true
    ;   pending_bot_action(_)
    ->  true
    ;   decide_action(Action)
    ->  bot_action_delay(Delay),
        sleep(Delay),
        assertz(action_in_flight),
        assertz(pending_bot_action(Action)),
        format("[BOT] action -> ~q~n", [Action]),
        send_command(Connection, Action)
    ;   true
    ).
