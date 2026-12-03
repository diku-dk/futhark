-- A parametric module type used for two ascriptions in a row.  The
-- type parameters in the result of the parametric module type must be
-- freshened for each use, lest the solver see the same name as both a
-- rigid and a nonrigid type parameter.

module type ft = (X: {type t}) -> {val f 'a : X.t -> a -> a}

module g : ft = \(X: {type t}) -> {def f 'a (_: X.t) (x: a) = x}

module h : ft = g

-- The same for type parameters in the parameter of the parametric module type.

module type ft2 = (X: {type t val g 'a : t -> a -> a}) -> {val f : X.t -> i32 -> i32}

module g2 : ft2 = \(X: {type t val g 'a : t -> a -> a}) -> {def f (t: X.t) (x: i32) = X.g t x}

module h2 : ft2 = g2
