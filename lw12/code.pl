% 4.1. Отсечение красное: оно меняет множество решений.
% Для цели member(X, [a,b]) с отсечением получаем только X = a.
% Без отсечения при возврате во второе правило получаем X = a, затем X = b.

% 4.2. Нумерация начинается с 1. Ошибочный индекс вызывает исключение.
fib(N, F) :-
    must_be(integer, N),
    ( N < 1 -> domain_error(positive_integer, N)
    ; N =< 2 -> F = 1
    ; N1 is N - 1,
      N2 is N - 2,
      fib(N1, F1),
      fib(N2, F2),
      F is F1 + F2
    ).

% 4.3. Аргументы составного терма служат ячейками локального массива.
sort_3(List, Sorted) :-
    length(List, N),
    Gap is N // 2,
    Array =.. [array|List],
    shell_passes(Gap, N, Array),
    Array =.. [array|Sorted].

shell_passes(0, _, _) :- !.
shell_passes(Gap, N, Array) :-
    Start is Gap + 1,
    shell_pass(Start, N, Gap, Array),
    NextGap is Gap // 2,
    shell_passes(NextGap, N, Array).

shell_pass(I, N, Gap, Array) :-
    ( I > N -> true
    ; arg(I, Array, Value),
      shell_insert(I, Gap, Value, Array),
      Next is I + 1,
      shell_pass(Next, N, Gap, Array)
    ).

shell_insert(I, Gap, Value, Array) :-
    Prev is I - Gap,
    ( Prev > 0, arg(Prev, Array, Left), Left > Value ->
        setarg(I, Array, Left),
        shell_insert(Prev, Gap, Value, Array)
    ; setarg(I, Array, Value)
    ).

% 4.3.2 и 4.4. Общий диалог для всех пяти методов.
sort_dialog(Method) :-
    write('list? '), flush_output,
    read(List),
    call(Method, List, Sorted),
    format('answer: ~w.~n', [Sorted]).

sort_3   :- sort_dialog(sort_3).
sort_4   :- sort_4_1.
sort_4_1 :- sort_dialog(sort_4_1).
sort_4_2 :- sort_dialog(sort_4_2).
sort_4_3 :- sort_dialog(sort_4_3).
sort_4_4 :- sort_dialog(sort_4_4).

% 4.4.1. Первая упорядоченная перестановка.
sort_4_1(List, Sorted) :-
    once((permutation(List, Candidate), ordered(Candidate))),
    Sorted = Candidate.

ordered([]).
ordered([_]).
ordered([A,B|Rest]) :- A =< B, ordered([B|Rest]).

% 4.4.2. Каждый проход выносит максимум в конец.
sort_4_2([], []).
sort_4_2([X|Xs], Sorted) :-
    bubble_pass(Xs, X, Prefix, Max),
    sort_4_2(Prefix, Front),
    append(Front, [Max], Sorted).

bubble_pass([], Max, [], Max).
bubble_pass([X|Xs], Carry, [Small|Rest], Max) :-
    ( Carry > X -> Small = X, Next = Carry
    ; Small = Carry, Next = X
    ),
    bubble_pass(Xs, Next, Rest, Max).

% 4.4.3. Вставка в отсортированный хвост.
sort_4_3([], []).
sort_4_3([X|Xs], Sorted) :-
    sort_4_3(Xs, Tail),
    insert_sorted(X, Tail, Sorted).

insert_sorted(X, [], [X]).
insert_sorted(X, [Y|Ys], Sorted) :-
    ( X =< Y -> Sorted = [X,Y|Ys]
    ; Sorted = [Y|Rest], insert_sorted(X, Ys, Rest)
    ).

% 4.4.4. Быстрая сортировка с первым элементом в качестве опорного.
sort_4_4([], []).
sort_4_4([Pivot|Xs], Sorted) :-
    partition(>(Pivot), Xs, Smaller, GreaterOrEqual),
    sort_4_4(Smaller, Left),
    sort_4_4(GreaterOrEqual, Right),
    append(Left, [Pivot|Right], Sorted).

% 4.5. По примеру в условии требуется объединение двух списков.
common(L1, L2, L3) :-
    append(L1, L2, All),
    sort(All, L3).

% 4.7. После сортировки одинаковые элементы образуют соседние группы.
most_oft([], []).
most_oft([X|Xs], Result) :-
    msort([X|Xs], Sorted),
    count_runs(Sorted, Counts),
    findall(N, member(_-N, Counts), Frequencies),
    max_list(Frequencies, Max),
    findall(Item, member(Item-Max, Counts), Modes),
    ( Modes = [Only] -> Result = Only ; Result = Modes ).

count_runs([], []).
count_runs([X|Xs], Counts) :-
    count_runs(Xs, X, 1, Counts).

count_runs([], Item, N, [Item-N]).
count_runs([X|Xs], Item, N, Counts) :-
    ( X == Item ->
        Next is N + 1,
        count_runs(Xs, Item, Next, Counts)
    ; Counts = [Item-N|Rest],
      count_runs(Xs, X, 1, Rest)
    ).
