% Student code here

male(bill).
male(joe).
male(paul).
male(jim).
male(bob).

female(sue).
female(tammy).
female(ann).
female(mary).

parent(mary, jim).
parent(paul, jim).
parent(bill, joe).
parent(sue, joe).
parent(bill, ann).
parent(sue, ann).
parent(joe, tammy).
parent(ann, bob).
parent(jim, bob).

% 1.
son(X) :- parent(_, X), male(X).

% 2.
grandma(X, Y) :- female(X), parent(X, Z), parent(Z, Y).

% 3.
grandson(X, Y) :- male(X), parent(Y, Z), parent(Z, X).

% 4.
sister(X, Y) :- female(X), parent(Z, X), parent(Z, Y), X \= Y.

% 5.
aunt(X, Y) :- parent(Z, Y), sister(X, Z).

% 6.
sibling(X, Y) :- parent(Z, X), parent(Z, Y), X \= Y.
cousin(X, Y) :- parent(Z, X), sibling(Z, PZ), parent(PZ, Y).

% 7. База

likes(ellen, reading).
likes(john, computers).
likes(john, badminton).
likes(john, photo).
likes(john, reading).
likes(leonard, badminton).
likes(eric, swimming).
likes(eric, badminton).
likes(eric, chess).
likes(eric, game).
likes(paul, swimming).

% 8.
four_hobbies(X) :- setof(Y, likes(X, Y), Hobbies), length(Hobbies, 4).

% 9. Находит пары, у которых есть как минимум одно одинаковое хобби
same_hobbies(X, Y) :- likes(X, H), likes(Y, H), X \= Y.
