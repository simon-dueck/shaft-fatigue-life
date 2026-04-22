#load "numerical.fsx"

open Numerical

open System



let gerber σ_a σ_m σ_u =
    let r = σ_m / σ_u
    σ_a / (1. - min (r*r) 0.9)
let basquin_life σ_a_eq a b =
    (σ_a_eq / a) ** (1.0 / b)

let shaft_fatigue_gb r_o r_i T_max T_min S_ult S_e = 
    
    let J = Math.PI / 2. * (r_o ** 4. - r_i ** 4.)
    
    let τ_max = T_max * r_o / J
    let τ_min = T_min * r_o / J

    let σ_max = sqrt 3. * τ_max
    let σ_min = sqrt 3. * τ_min

    let σ_a = (σ_max - σ_min) / 2.
    let σ_m = (σ_max + σ_min) / 2.

    let r = σ_m / S_ult
    let σ_eq = σ_a / (1. - min (r*r) 0.9) // gerber equivalent stress

    let f = 1.06 - 4.1e-4 * S_ult + 1.5e-7 * S_ult * S_ult
    let a = (f * S_ult) ** 2. / S_e
    let b = - 1. / 3. * Math.Log10(f * S_ult / S_e)

    let N_f = (σ_eq / a) ** (1. / b)

    N_f

//let strain_life_cycles Δεdiv2 σ'_f ε'_f b c E = 
//    let mc (x: float) =
//        σ'_f / E * (2. * 10. ** x) ** b
//        + ε'_f * (2. * 10. ** x) ** c
//        - Δεdiv2
//    10. ** secant 3. 7. mc 1e-9 10000

//let fatigue_life_nro σ_max σ_min E K' n' σ'_f ε'_f b c =
//    
//    let ε σ = σ / E + (σ / K') ** (1./n')
//    let dε σ = 1. / E + 1. / (n' * K') * (σ / K') ** (1. / n' - 1.)
//
//    let neuber σ_e σ = σ * ε σ - σ_e * σ_e / E
//    let dneuber σ = ε σ + σ * dε σ
//
//    //let σ_neuber_max = secant_newton σ_max (0.8*σ_max) (neuber σ_max) dneuber 1e-6 1000
//    //let σ_neuber_min = secant_newton σ_min (0.8*σ_min) (neuber σ_min) dneuber 1e-6 1000
//    let σ_neuber_max = secant σ_max (0.8*σ_max) (neuber σ_max) 1e-9 100000
//    let σ_neuber_min = secant σ_min (0.8*σ_min) (neuber σ_min) 1e-9 100000
//
//    let Δεdiv2 = (ε σ_neuber_max - ε σ_neuber_min) / 2.
//    
//    let N_f = strain_life_cycles Δεdiv2 σ'_f ε'_f b c E
//
//    N_f


//let shaft_fatigue r_o r_i T_max T_min σ_ult E K' n' σ'_f ε'_f b c =
//
//    let J = Math.PI / 2. * (r_o ** 4. - r_i ** 4.)
//    
//    let τ_max = T_max * r_o / J
//    let τ_min = T_min * r_o / J
//
//    let σ_max = sqrt 3. * τ_max
//    let σ_min = sqrt 3. * τ_min
//
//    let N_gb = fatigue_life_gerber_basquin σ_max σ_min σ_ult σ'_f b
//    let N_nro = fatigue_life_hybrid σ_max σ_min E K' n' σ'_f ε'_f b c
//
//
//    N_gb, N_nro

let r_o = 2.8575e-2 / 2.
let r_i = 2.5273e-2 / 2.

let T_max = 135.583480442902
let T_min = 107.764425012192

let S_ult = 760e6
let S_e = 7.0206067280141E+06
let σ_yld = 590e6

//4130
let f = 8.66E+10
let a = (f * S_ult) / S_e
let σ'_f = 2199.68//1275e6
let b = -1./3. * Math.Log10(f * S_ult / S_e)//-0.076
let ε'_f = 0.93
let c = -0.65
let E = 210e9
let ε_f = 1.12

let K_t = 1.

let n' = 0.14//?
let K' = 1000000.

let σ_max = 100e5
let σ_min = -1000e4

//fatigue_life_gerber_basquin σ_max σ_min σ_ult σ'_f b
//shaft_fatigue r_o r_i T_max T_min S_ult E K' n' σ'_f ε'_f b c