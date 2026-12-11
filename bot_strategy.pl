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

% Очистить список видимых врагов (вызывается перед новым обзором)
clear_visible_enemies :- 
    retractall(visible_enemy(_, _, _, _)).

% Добавить видимого врага
add_enemy(ID, X, Y, HP) :- 
    assertz(visible_enemy(ID, X, Y, HP)).

% Добавить видимую клетку (запоминаем только один раз)
add_cell(X, Y, Type) :- 
    (known_cell(X, Y, _) -> true ; assertz(known_cell(X, Y, Type))).


% ==========================================
% ПРИНЯТИЕ РЕШЕНИЙ
% ==========================================

% Главная функция: выбрать действие
% Возвращает: move(north), attack(enemy_id) или wait
decide_action(Action) :-
    % 1. Если рядом есть враг, атакуем его
    visible_enemy(ID, EX, EY, _),
    my_pos(MX, MY),
    Distance is abs(MX - EX) + abs(MY - EY),
    Distance =< 1,
    Action = attack(ID), !.
    
decide_action(Action) :-
    % 2. Иначе пытаемся куда-то пойти (север, юг, запад, восток)
    % Ищем клетку, про которую точно знаем, что там нет стены
    my_pos(X, Y),
    (   NewY is Y - 1, \+ known_cell(X, NewY, wall), Action = move(north)
    ;   NewY is Y + 1, \+ known_cell(X, NewY, wall), Action = move(south)
    ;   NewX is X - 1, \+ known_cell(NewX, Y, wall), Action = move(west)
    ;   NewX is X + 1, \+ known_cell(NewX, Y, wall), Action = move(east)
    ), !.
    
decide_action(wait). % Если ничего не можем сделать - ждем