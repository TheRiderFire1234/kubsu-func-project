% ==========================================
% БАЗА ЗНАНИЙ БОТА (Память)
% ==========================================
:- dynamic(my_pos/2).       % Текущая позиция (X, Y)
:- dynamic(my_hp/1).        % Текущее здоровье
:- dynamic(known_cell/3).   % Известные клетки (X, Y, Type)
:- dynamic(visible_enemy/4).% Видимые враги (ID, X, Y, HP)
:- dynamic(visible_item/3). % Видимые предметы (Type, X, Y)

% Начальное состояние
my_pos(1, 1).
my_hp(10).

% ==========================================
% ОБНОВЛЕНИЕ ПАМЯТИ (Вызывается из сетевого модуля)
% ==========================================

% Обновить свою позицию
update_my_pos(X, Y) :- 
    retractall(my_pos(_, _)), 
    assertz(my_pos(X, Y)).

% Обновить здоровье
update_my_hp(HP) :- 
    retractall(my_hp(_)), 
    assertz(my_hp(HP)).

% Очистить список видимых врагов и предметов (вызывается перед новым обзором)
clear_visible_enemies :- retractall(visible_enemy(_, _, _, _)).
clear_visible_items :- retractall(visible_item(_, _, _)).

% Добавить видимого врага
add_enemy(ID, X, Y, HP) :- 
    assertz(visible_enemy(ID, X, Y, HP)).

% Добавить видимый предмет
add_item(Type, X, Y) :- 
    assertz(visible_item(Type, X, Y)).

% Добавить видимую клетку (запоминаем только один раз)
add_cell(X, Y, Type) :- 
    (known_cell(X, Y, _) -> true ; assertz(known_cell(X, Y, Type))).


% ==========================================
% АЛГОРИТМ ПОИСКА ПУТИ (A*)
% ==========================================

% Эвристика: манхэттенское расстояние
heuristic(X1, Y1, X2, Y2, H) :-
    H is abs(X1 - X2) + abs(Y1 - Y2).

% Поиск пути: find_path(StartX, StartY, GoalX, GoalY, Path)
find_path(StartX, StartY, GoalX, GoalY, Path) :-
    heuristic(StartX, StartY, GoalX, GoalY, H),
    search_a_star([[H, [StartX, StartY], [[StartX, StartY]]]], GoalX, GoalY, Path).

search_a_star([[_, [GoalX, GoalY], ReversedPath]|_], GoalX, GoalY, Path) :-
    !, % Мы дошли до цели!
    reverse(ReversedPath, Path).

search_a_star([[_, CurrentPos, CurrentPath] | RestOpen], GoalX, GoalY, Path) :-
    CurrentPos = [CX, CY],
    % Генерируем соседние клетки (Север, Юг, Запад, Восток)
    findall([NX, NY], (
        member([DX, DY], [[0,-1], [0,1], [-1,0], [1,0]]),
        NX is CX + DX,
        NY is CY + DY,
        % Клетка должна быть проходимой и еще не посещенной в этом пути
        \+ known_cell(NX, NY, wall),
        \+ member([NX, NY], CurrentPath)
    ), Neighbors),
    
    % Для каждого соседа считаем приоритет (G + H) и добавляем в очередь
    findall([F, [NX, NY], [[NX, NY]|CurrentPath]], (
        member([NX, NY], Neighbors),
        length(CurrentPath, G),
        heuristic(NX, NY, GoalX, GoalY, H),
        F is G + H
    ), NewNodes),
    
    % Объединяем новые узлы со старой очередью и сортируем по F (приоритету)
    append(RestOpen, NewNodes, AllNodes),
    predsort(sort_by_priority, AllNodes, SortedOpen),
    
    % Продолжаем поиск с самой перспективной клетки
    search_a_star(SortedOpen, GoalX, GoalY, Path).

% Функция сортировки для predsort
sort_by_priority(Order, [F1|_], [F2|_]) :-
    compare(Order, F1, F2).


% ==========================================
% ПРИНЯТИЕ РЕШЕНИЙ (ИИ)
% ==========================================

% Главная функция: выбрать действие
% Возвращает: move(north), move(south), move(west), move(east), attack(enemy_id) или wait
decide_action(Action) :-
    % 1. Если рядом есть враг, атакуем его
    visible_enemy(ID, EX, EY, _),
    my_pos(MX, MY),
    Distance is abs(MX - EX) + abs(MY - EY),
    Distance =< 1,
    Action = attack(ID), !.
    
decide_action(Action) :-
    % 2. Если врагов рядом нет, ищем путь к ближайшей цели (врагу или предмету)
    my_pos(X, Y),
    (   visible_enemy(_, TX, TY, _) ; visible_item(_, TX, TY) ),
    find_path(X, Y, TX, TY, Path),
    Path = [_, [NextX, NextY] | _], % Берем второй элемент пути (первый шаг)
    (   NextX > X, Action = move(east)
    ;   NextX < X, Action = move(west)
    ;   NextY > Y, Action = move(south)
    ;   NextY < Y, Action = move(north)
    ), !.

decide_action(move(north)) :- 
    % 3. Если целей нет, просто идем на север, если там нет стены
    my_pos(X, Y), NewY is Y - 1, \+ known_cell(X, NewY, wall), !.

% 4. Если ничего не можем сделать (застряли) - ждем
decide_action(wait).