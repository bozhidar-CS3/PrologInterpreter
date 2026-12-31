human(socrates).
parent(ivan, maria).
parent(ivan, petar).
parent(maria, georgi).
mortal(X) :- human(X).
grandparent(X, Z) :- parent(X, Y), parent(Y, Z).
ancestor(X, Y) :- parent(X, Y).
ancestor(X, Z) :- parent(X, Y), ancestor(Y, Z).