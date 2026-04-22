let miner_power (loads: (float * float) seq) (a: float): float =
    loads
    |> Seq.map (fun (w,N) -> (w/N) ** a)
    |> Seq.sum
    |> (/) 1.

    // N_failure = ( Σ wi/Ni ) ^ -1

let miner loads = miner_power loads 1.