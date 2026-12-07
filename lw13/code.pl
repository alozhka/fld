/* 5.1. Решение перевозок на Prolog:

a) Перевезти всех.
    Козёл, фермер возвращается один, волк, козёл, капуста,
    фермер возвращается один, козёл (7 переправ).
b) Перевезти всех и вернуться одному.
    Решения нет: волк и козёл останутся без фермера.
c) Капуста уже на другом берегу.
    Волк, фермер возвращается один, козёл (3 переправы).
d) Оставить капусту на исходном берегу.
    Козёл, фермер возвращается один, волк (3 переправы).
e) Козёл уже на другом берегу.
    Волк, козёл, капуста, фермер возвращается один, козёл (5 переправ).


Во всех пяти случаях ответы совпадают вариантом на Haskell

Разница:
- Решение на Prolog ищет в глубину и берёт первое решение (оно не обязательно будет кратчайшим)
- Решение на Haskell ищет в ширину и тем самым гарантирует кратчайший маршрут
*/

% Вход с улицы ведёт в b
door(b, c).
door(b, e).
door(c, d).
door(d, e).
door(d, h).
door(e, f).
door(e, j).
door(f, h).
door(f, i).
door(i, j).
door(i, k).
door(j, g).
door(j, l).
door(k, l).

neighbor(A, B) :- door(A, B).
neighbor(A, B) :- door(B, A).

windows(b, 1).
windows(c, 1).
windows(d, 0).
windows(e, 0).
windows(f, 1).
windows(g, 0).
windows(h, 3).
windows(i, 1).
windows(j, 1).
windows(k, 2).
windows(l, 1).

room_count(Count) :-
    aggregate_all(count, windows(_, _), Count).

room_path(Start, Goal, Forbidden, Path) :-
    windows(Start, _),
    \+ memberchk(Start, Forbidden),
    visit(Start, Goal, [Start|Forbidden], Path).

% Seen содержит посещённые и запрещённые комнаты
visit(Goal, Goal, _, [Goal]).
visit(Room, Goal, Seen, [Room|Rest]) :-
    Room \== Goal,
    neighbor(Room, Next),
    \+ memberchk(Next, Seen),
    visit(Next, Goal, [Next|Seen], Rest).

% 5.2. Напечатать выбранный Прологом путь из A в G
path2(Start, Goal, Path) :-
    once(room_path(Start, Goal, [], Path)),
    writeln(Path).

% 5.3. Напечатать путь из A в G, при входе в комнату X печатать "entering room X"
path3(Start, Goal, Path) :-
    windows(Start, _),
    once(visit_print(Start, Goal, [Start], Path)),
    writeln(Path).

visit_print(Room, Goal, Seen, [Room|Rest]) :-
    format('entering room ~w~n', [Room]),
    ( Room = Goal -> Rest = []
    ; neighbor(Room, Next),
      \+ memberchk(Next, Seen),
      visit_print(Next, Goal, [Next|Seen], Rest)
    ).

% 5.4. Вывести путь из A в G и число комнат, включая начальную и конечную
path4(Start, Goal, Path, Count) :-
    path2(Start, Goal, Path),
    length(Path, Count),
    writeln(Count).

% 5.5. Пройти из A в L, не входя в E
path5(Start, Goal, Forbidden, Path) :-
    once(room_path(Start, Goal, [Forbidden], Path)),
    writeln(Path).

% 5.6. Найти и напечатать все пути из A в L без повторений комнат
path6(Start, Goal, Paths) :-
    findall(Path, room_path(Start, Goal, [], Path), Paths),
    maplist(writeln, Paths).

% 5.7. Посчитать окна в комнатах на пути из A в L
path7(Start, Goal, Path, Count) :-
    room_path(Start, Goal, [], Path),
    maplist(windows, Path, Counts),
    sum_list(Counts, Count),
    format('~w ~w~n', [Path, Count]).

% 5.8. Найти кратчайший путь из A в L, обновляя way с помощью assert и retract. Верхняя граница на одну комнату больше размера дома
path8(Start, Goal, Path) :-
    room_count(Count),
    Bound is Count + 1,
    setup_call_cleanup(
        assertz(way(Bound, [])),
        ( forall(room_path(Start, Goal, [], Candidate), remember_shorter(Candidate)),
          way(_, Path), Path \= []
        ),
        retractall(way(_, _))
    ).

remember_shorter(Path) :-
    length(Path, Size),
    way(Best, _),
    ( Size < Best ->
        retract(way(Best, _)),
        assertz(way(Size, Path))
    ; true
    ).

% 5.9. Найти кратчайший путь из A в L без assert и retract
path9(Start, Goal, Path) :-
    once(path_by_increasing_length(Start, Goal, Shortest)),
    Path = Shortest.

% Длина пути — число комнат, включая начальную и конечную
path_by_increasing_length(Start, Goal, Path) :-
    room_count(RoomCount),
    between(1, RoomCount, Size),
    length(Path, Size),
    room_path(Start, Goal, [], Path).

/* 5.10. Найти кратчайший путь из A через все комнаты с кладом.
   Перебираем порядки сбора кладов и соединяем их кратчайшими путями.
   На следующем участке можно снова пройти через уже посещённую комнату
*/
treasure(g).
treasure(l).

path10(Start, Path) :-
    findall(Room, treasure(Room), Rooms),
    setof(Size-Route,
          (route_through_treasures(Start, Rooms, Route), length(Route, Size)),
          [_-Path|_]).

route_through_treasures(Start, Rooms, Route) :-
    permutation(Rooms, Order),
    treasure_route(Start, Order, Route).

treasure_route(Room, [], [Room]).
treasure_route(Start, [Goal|Goals], Path) :-
    path9(Start, Goal, Segment),
    treasure_route(Goal, Goals, [Goal|Rest]),
    append(Segment, Rest, Path).
