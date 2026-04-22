
let derivative (f: float -> float) = fun x -> let h = 1e-5 * (1.0 + abs x) in (f (x + h) - f (x - h)) / (2.0 * h)

let bisection_step xl xu f =
    let xm = (xl + xu) / 2.
    let fm = f xm
    if fm > 0. then xl, xm else xm, xu

let secant_step λ xk xkm1 f =
    let fk = f xk
    let fkm1 = f xkm1
    xk - λ * fk * (xk - xkm1) / (fk - fkm1)

let newton_step λ x f df = x - λ * f x / df x

let rec secant iters ε x0 x1 (fn: float -> float) =
    let x2 = x1 - fn x1 * ( x1 - x0 ) / ( fn x1 - fn x0 )
    if fn x2 < ε || iters <= 0 then x2
    else secant (iters - 1) ε x1 x2 fn

let inverse_quadratic iters ε x0 x1 x2 (fn: float -> float) =
    let mutable i = 0
    
    let mutable x0 = x0
    let mutable x1 = x1
    let mutable x2 = x2

    let mutable f0 = fn x0
    let mutable f1 = fn x1
    let mutable f2 = fn x2

    while i < iters && abs f0 > ε do
        x0 <-
            x2 * f1 * f0 / ((f2 - f1) * (f2 - f0))
            * x1 * f2 * f0 / ((f1 - f2) * (f1 - f0))
            * x0 * f2 * f1 / ((f0 - f2) * (f0 - f1))
        x1 <- x0
        x2 <- x1
        i <- i + 1
        
    x0


let newton iters ε x0 f =
    let mutable i = 0
    let df = derivative f
    let mutable x = x0
    let mutable y = f x
    while i < iters && abs y > ε do
        i <- i + 1
        x <- newton_step 1. x f df
        y <- f x
    x

let rec hybrid x0 xm1 (f: float -> float) (df: float -> float) ε iters =
    let x_newton = newton_step 1. x0 f df
    let x_secant = secant_step 1. x0 xm1 f
    let x_candidate = if abs (f x_newton) < abs (f x_secant) then x_newton else x_secant

    let x1 = // if new x is worse than old one, damp it, otherwise use it
        if abs (f x_candidate) > abs (f x0)
        then x0 + 0.5 * (x_candidate - x0)
        else x_candidate

    if x1 < ε || iters <= 0 then x0
    else hybrid x1 x0 f df ε (iters - 1)


// testing 
let f1 x = x * x - 4.0 // +/- 2
let f2 x = x * x * x - x - 2.0 // 1.52
let f3 x = System.Math.Exp(-x) - x // 0.57
let f4 x = System.Math.Sin(x) - 0.5 * x
let f5 x = System.Math.Pow(x - 1.0, 3.0) // 1
let f6 x = System.Math.Exp(x) - 2.0 // 0.69

let x0 = 0.1
let x1 = 0.9
let x2 = 1.1

let solve_newton = newton 1000 1e-7 x0
let solve_secant = secant 1000 1e-7 x0 x1
let solve_iq = inverse_quadratic 1000 1e-5 x0 x1 x2

let s1 = solve_secant f1, solve_newton f1, solve_iq f1, 2.
let s2 = solve_secant f2, solve_newton f2, solve_iq f2, 1.52
let s3 = solve_secant f3, solve_newton f3, solve_iq f3, 0.57
let s4 = solve_secant f4, solve_newton f4, solve_iq f4, 0.
let s5 = solve_secant f5, solve_newton f5, solve_iq f5, 1.
let s6 = solve_secant f6, solve_newton f6, solve_iq f6, 0.69

f5 1

let d1 = derivative f1