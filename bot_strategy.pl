% ==========================================
% БАЗА ЗНАНИЙ БОТА
% ==========================================
:- dynamic(my_pos/2).
:- dynamic(my_hp/1).
:- dynamic(my_id/1).
:- dynamic(my_inventory/1).
:- dynamic(known_cell/3).
:- dynamic(visible_enemy/4).
:- dynamic(visible_item/3).
:- dynamic(bot_station_active/1).
:- dynamic(bot_vault_open/0).
:- dynamic(bot_boss_dead/0).

my_pos(1, 1).
my_hp(10).
my_inventory([]).

% ==========================================
% ОБНОВЛЕНИЕ ПАМЯТИ
% ==========================================
update_my_pos(X, Y) :- retractall(my_pos(_, _)), assertz(my_pos(X, Y)).
update_my_hp(HP) :- retractall(my_hp(_)), assertz(my_hp(HP)).
add_cell(X, Y, Type) :- (known_cell(X, Y, _) -> true ; assertz(known_cell(X, Y, Type))).
add_enemy(ID, X, Y, HP) :- assertz(visible_enemy(ID, X, Y, HP)).
add_item(Type, X, Y) :- assertz(visible_item(Type, X, Y)).

process_term(welcome(Id, _Name), false) :- 
    retractall(my_id(_)), assertz(my_id(Id)), format("[ИИ]: Мой ID ~w~n", [Id]).

process_term(player(Id, _Name, X, Y, HP), false) :- 
    retractall(my_id(_)), assertz(my_id(Id)), update_my_pos(X, Y), update_my_hp(HP).

process_term(view(begin), false) :- 
    retractall(visible_enemy(_,_,_,_)), retractall(visible_item(_,_,_)).
process_term(snapshot(begin), false) :- 
    retractall(visible_enemy(_,_,_,_)), retractall(visible_item(_,_,_)).

process_term(event(cell, X, Y, passable, _), false) :- add_cell(X, Y, passable).
process_term(event(cell, X, Y, wall, _), false) :- add_cell(X, Y, wall).
process_term(event(enemy, Id, X, Y, HP), false) :- add_enemy(Id, X, Y, HP).
process_term(event(item, Type, X, Y), false) :- add_item(Type, X, Y).

process_term(event(move, Id, X, Y), false) :- my_id(MyId), (Id == MyId -> update_my_pos(X, Y) ; true).
process_term(event(health, Id, HP), false) :- my_id(MyId), (Id == MyId -> update_my_hp(HP) ; true).

% Инвентарь
process_term(inventory(Id, Items), false) :- 
    my_id(MyId), Id == MyId, !, retractall(my_inventory(_)), assertz(my_inventory(Items)).
process_term(weapon(Id, Weapon), false) :-
    my_id(MyId), Id == MyId, !, 
    (my_inventory(Inv), \+ member(Weapon, Inv) -> 
        retractall(my_inventory(_)), assertz(my_inventory([Weapon|Inv])) ; true).

% Состояние квеста
process_term(event(station_activated, Station), false) :- 
    (bot_station_active(Station) -> true ; assertz(bot_station_active(Station))).
process_term(event(vault_opened), false) :- 
    (bot_vault_open -> true ; assertz(bot_vault_open)).
process_term(event(enemy_defeated, core_guard, _, _), false) :- 
    (bot_boss_dead -> true ; assertz(bot_boss_dead)).
process_term(event(core_appeared, X, Y), false) :- add_item(energy_core, X, Y).
process_term(event(core_picked, Id), false) :- 
    my_id(MyId), Id == MyId, !, retractall(visible_item(energy_core, _, _)).

% ТРИГГЕРЫ КОНЦА ОБЗОРА
process_term(view(end), true) :- !.
process_term(snapshot(end), true) :- !.
process_term(reply(error, _), true) :- !.
process_term(_, false).

% ==========================================
% ВСПОМОГАТЕЛЬНЫЕ ФУНКЦИИ
% ==========================================
heuristic(X1, Y1, X2, Y2, H) :- H is abs(X1 - X2) + abs(Y1 - Y2).

find_path(StartX, StartY, GoalX, GoalY, Path) :-
    heuristic(StartX, StartY, GoalX, GoalY, H),
    search_a_star([[H, [StartX, StartY], [[StartX, StartY]]]], GoalX, GoalY, Path).

search_a_star([[_, [GoalX, GoalY], ReversedPath]|_], GoalX, GoalY, Path) :-
    !, reverse(ReversedPath, Path).

search_a_star([[_, CurrentPos, CurrentPath] | RestOpen], GoalX, GoalY, Path) :-
    CurrentPos = [CX, CY],
    findall([NX, NY], (
        member([DX, DY], [[0,-1], [0,1], [-1,0], [1,0]]),
        NX is CX + DX, NY is CY + DY,
        known_cell(NX, NY, passable),
        \+ member([NX, NY], CurrentPath)
    ), Neighbors),
    
    findall([F, [NX, NY], [[NX, NY]|CurrentPath]], (
        member([NX, NY], Neighbors),
        length(CurrentPath, G),
        heuristic(NX, NY, GoalX, GoalY, H), F is G + H
    ), NewNodes),
    
    append(RestOpen, NewNodes, AllNodes),
    predsort(sort_by_priority, AllNodes, SortedOpen),
    search_a_star(SortedOpen, GoalX, GoalY, Path).

sort_by_priority(Order, [F1|_], [F2|_]) :- compare(Order, F1, F2).

% Извлекаем первый шаг из маршрута
action_from_path(Path, Action) :-
    Path = [Current, Next | _],
    Current = [CX, CY], Next = [NX, NY],
    (   NX > CX, Action = move(east)
    ;   NX < CX, Action = move(west)
    ;   NY > CY, Action = move(south)
    ;   NY < CY, Action = move(north)
    ).

% ==========================================
% ПРИНЯТИЕ РЕШЕНИЙ (ПО ПРИОРИТЕТАМ)
% ==========================================

% 1. СРОЧНОЕ ЛЕЧЕНИЕ (Если HP < 6 и есть аптечка)
decide_action(use(medkit)) :- 
    my_hp(HP), HP < 6, 
    my_inventory(Inv), member(medkit, Inv), !.

% 2. ОТСТУПЛЕНИЕ (Если HP < 4, бежим в лагерь на 1,1)
decide_action(Action) :- 
    my_hp(HP), HP < 4, 
    my_pos(X, Y), (X \= 1 ; Y \= 1),
    find_path(X, Y, 1, 1, Path), !,
    action_from_path(Path, Action).

% 3. АТАКА ВБЛИЗИ
decide_action(attack(ID)) :- 
    visible_enemy(ID, EX, EY, _), my_pos(MX, MY),
    Distance is abs(MX - EX) + abs(MY - EY), Distance =< 1, !.

% 4. ИДТИ К ВРАГУ
decide_action(Action) :- 
    my_pos(X, Y), visible_enemy(_, TX, TY, _),
    find_path(X, Y, TX, TY, Path), !,
    action_from_path(Path, Action).

% 5. ПОДОБРАТЬ ПРЕДМЕТ (Если стоим на нем)
decide_action(pickup(Type)) :- 
    visible_item(Type, IX, IY), my_pos(IX, IY), !.

% 6. КВЕСТ: Есть предохранитель -> Идем к подстанции А (6,17)
decide_action(Action) :- 
    my_inventory(Inv), member(fuse, Inv), \+ bot_station_active(a),
    my_pos(X, Y), find_path(X, Y, 6, 17, Path), !,
    action_from_path(Path, Action).

% 7. КВЕСТ: Есть предохранитель -> Идем к подстанции Б (24,17)
decide_action(Action) :- 
    my_inventory(Inv), member(fuse, Inv), bot_station_active(a), \+ bot_station_active(b),
    my_pos(X, Y), find_path(X, Y, 24, 17, Path), !,
    action_from_path(Path, Action).

% 8. КВЕСТ: Обе станции включены -> Идем к двери хранилища (15,16)
decide_action(Action) :- 
    bot_station_active(a), bot_station_active(b), \+ bot_vault_open,
    my_pos(X, Y), find_path(X, Y, 15, 16, Path), !,
    action_from_path(Path, Action).

% 9. КВЕСТ: Дверь открыта, босс жив -> Идем к боссу (15,19)
decide_action(Action) :- 
    bot_vault_open, \+ bot_boss_dead,
    my_pos(X, Y), find_path(X, Y, 15, 19, Path), !,
    action_from_path(Path, Action).

% 10. КВЕСТ: Босс мертв, у нас ядро -> Идем к маяку (27,27)
decide_action(Action) :- 
    my_inventory(Inv), member(energy_core, Inv),
    my_pos(X, Y), find_path(X, Y, 27, 27, Path), !,
    action_from_path(Path, Action).

% 11. ИДТИ К ВИДИМОМУ ПРЕДМЕТУ (сбор лута)
decide_action(Action) :- 
    my_pos(X, Y), visible_item(Type, TX, TY),
    \+ (Type == fuse, bot_station_active(a), bot_station_active(b)), % Не идем за лишними предохранителями
    find_path(X, Y, TX, TY, Path), !,
    action_from_path(Path, Action).

% 12. ИССЛЕДОВАНИЕ КАРТЫ (идем к границе неизвестности)
decide_action(Action) :-
    my_pos(X, Y),
    findall([NX, NY], (
        known_cell(NX, NY, passable),
        ( \+ known_cell(NX-1, NY, _) ; \+ known_cell(NX+1, NY, _) ;
          \+ known_cell(NX, NY-1, _) ; \+ known_cell(NX, NY+1, _) )
    ), Frontiers),
    Frontiers \= [],
    sort_by_dist(X, Y, Frontiers, [TX, TY | _]),
    find_path(X, Y, TX, TY, Path), !,
    action_from_path(Path, Action).

% 13. ЗАПАСНЫЕ ХОДЫ (Если всё заблокировано, просто бьемся об стену, чтобы сервер дал ошибку и мы обновили память)
decide_action(move(east)) :- my_pos(X, Y), NewX is X + 1, \+ known_cell(NewX, Y, wall), !.
decide_action(move(south)) :- my_pos(X, Y), NewY is Y + 1, \+ known_cell(X, NewY, wall), !.
decide_action(move(west)) :- my_pos(X, Y), NewX is X - 1, \+ known_cell(NewX, Y, wall), !.
decide_action(move(north)) :- my_pos(X, Y), NewY is Y - 1, \+ known_cell(X, NewY, wall), !.
decide_action(move(north)).

sort_by_dist(X, Y, Points, Sorted) :-
    maplist(add_dist(X, Y), Points, Pairs),
    keysort(Pairs, SortedPairs),
    pairs_values(SortedPairs, Sorted).
add_dist(X, Y, [PX, PY], Dist-[PX, PY]) :- Dist is abs(X - PX) + abs(Y - PY).

% ==========================================
% АВТОНОМНЫЙ ЦИКЛ
% ==========================================
start_autonomous_bot :-
    bot_net:connect_bot('127.0.0.1', 7777, 'Лестрейд', Connection),
    writeln('Бот подключился. Начинаю цикл...'),
    bot_loop(Connection).

bot_loop(Connection) :-
    catch(bot_net:receive_line(Connection, Line), _, (Line = "", fail)),
    (   Line == "" -> true
    ;   format("[СЕТЬ]: ~w~n", [Line]),
        (   catch(bot_dcg:parse_server_line(Line, Term), _, Term = none) -> true ; Term = none ),
        process_term(Term, ActionNeeded),
        
        (   ActionNeeded == true ->
            (   decide_action(Action), Action \= wait ->
                format("[ИИ]: Отправляю: ~w~n", [Action]),
                catch(bot_net:send_command(Connection, Action), _, true)
            ;   true )
        ;   true ),
        
        sleep(0.5),
        bot_loop(Connection)
    ).