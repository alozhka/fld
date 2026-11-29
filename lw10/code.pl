% 1. Отрезки на рисунке: номер и две конечные точки.
seg(1, point(1, 11), point(14, 11)).
seg(2, point(2, 4), point(13, 4)).
seg(3, point(2, 2), point(9, 2)).
seg(4, point(3, 1), point(3, 10)).
seg(5, point(7, 10), point(13, 10)).
seg(6, point(8, 0), point(8, 13)).
seg(7, point(10, 3), point(10, 12)).
seg(8, point(11, 3), point(11, 13)).
seg(9, point(12, 2), point(12, 12)).

horiz(N) :-
    seg(N, point(_, Y), point(_, Y)).

vertical(N) :-
    seg(N, point(X, _), point(X, _)).

% Принадлежность замкнутому промежутку при любом порядке концов.
in_range(Value, End1, End2) :-
    Value >= min(End1, End2),
    Value =< max(End1, End2).

% 2. Пересечение вертикального и горизонтального отрезков.
% На рисунке параллельные отрезки не пересекаются.
cross(N, M, point(X, Y), NL, ML) :-
    seg(N, point(X, Y1), point(X, Y2)),
    seg(M, point(X1, Y), point(X2, Y)),
    in_range(X, X1, X2),
    in_range(Y, Y1, Y2),
    NL is abs(Y2 - Y1),
    ML is abs(X2 - X1).

% Тот же результат при обратном порядке номеров отрезков.
cross(N, M, Point, NL, ML) :-
    horiz(N),
    vertical(M),
    cross(M, N, Point, ML, NL).

% 3. Стороны прямоугольника: левая, верхняя, правая, нижняя.
% Такой порядок исключает повторения одного прямоугольника.
per_sq(A, B, C, D, P, S) :-
    vertical(A),
    horiz(B),
    vertical(C),
    horiz(D),
    cross(A, B, point(Left, Top), _, _),
    cross(C, D, point(Right, Bottom), _, _),
    Left < Right,
    Bottom < Top,
    cross(A, D, point(Left, Bottom), _, _),
    cross(C, B, point(Right, Top), _, _),
    Width is Right - Left,
    Height is Top - Bottom,
    P is 2 * (Width + Height),
    S is Width * Height.
