#!/usr/bin/env julia
# =============================================================================
# reproduce_bundle.jl : the self-contained reproduction script included in a
# country's code package. It reads the package's own returns and settings,
# runs the dated-regime regression and the online filter, writes the two
# outputs under output/, and compares them with expected/.
#
# Run from the package root:
#   julia --project=. reproduce.jl
# =============================================================================
using CSV, DataFrames, Dates, JSON3, FXRegime, LinearAlgebra, Printf, Statistics
include(joinpath(@__DIR__, "bocpd.jl"))
include(joinpath(@__DIR__, "variance.jl"))
using .BOCPD, .VarianceCUSUM

function regime_table(reg::FXRegimes)
    dates = index(reg); n = length(dates)
    bp, _ = breakpoints(reg)
    starts = vcat(1, bp .+ 1); ends = vcat(bp, n)
    cm = coef(reg); cn = coefnames(reg)
    fits = refit(reg)
    df = DataFrame(regime = [string(dates[s], "--", dates[e]) for (s, e) in zip(starts, ends)],
                   start = dates[starts], var"end" = dates[ends], n_obs = ends .- starts .+ 1,
                   r2 = [r2(f) for f in fits])
    for (j, name) in enumerate(cn)
        df[!, name] = cm[:, j]
    end
    df
end

function compare_numeric(path_got, path_exp, label)
    got = CSV.read(path_got, DataFrame)
    exp = CSV.read(path_exp, DataFrame)
    if nrow(got) != nrow(exp)
        println("  ", label, ": row count differs (got ", nrow(got), ", expected ", nrow(exp), ")")
        return
    end
    worst = 0.0; worst_name = ""
    for name in intersect(names(got), names(exp))
        a = got[!, name]; b = exp[!, name]
        (eltype(a) <: Number && eltype(b) <: Number) || continue
        av = Float64.(coalesce.(a, NaN)); bv = Float64.(coalesce.(b, NaN))
        d = maximum(abs.(av .- bv))
        if d > worst
            worst = d; worst_name = name
        end
    end
    println("  ", label, ": ", nrow(got), " rows, largest numeric difference ",
            @sprintf("%.3g", worst), worst_name == "" ? "" : " in " * worst_name)
end

function main()
    cfg = JSON3.read(read(joinpath(@__DIR__, "settings.json"), String), Dict{String,Any})
    iso3 = String(cfg["iso3"]); ccy = String(cfg["ccy"])
    s = cfg["settings"]
    regs = [String(r) for r in s["regressors"] if String(r) != ccy]

    raw = CSV.read(joinpath(@__DIR__, "data", "$(iso3)_returns.csv"), DataFrame)
    dates = sort(unique(Date.(string.(raw.date))))
    cols = vcat(ccy, regs)
    vals = fill(NaN, length(dates), length(cols))
    di = Dict(d => i for (i, d) in enumerate(dates))
    cj = Dict(c => j for (j, c) in enumerate(cols))
    for row in eachrow(raw)
        ismissing(row.ret) && continue
        vals[di[Date(string(row.date))], cj[String(row.series)]] = Float64(row.ret)
    end
    ret = FXSeries(dates, cols, vals)

    reg = fxregimes(ret; h = Int(s["h"]), breaks = Int(s["breaks"]), ic = Symbol(String(s["ic"])))
    tab = regime_table(reg)
    mkpath(joinpath(@__DIR__, "output"))
    got_reg = joinpath(@__DIR__, "output", "$(iso3)_regimes.csv")
    CSV.write(got_reg, tab)

    bc = cfg["bocpd"]; ac = bc["alert"]; vs = bc["variance"]
    prior = BOCPDPrior(Float64.(bc["mu0"]),
                       Matrix(Diagonal(1 ./ Float64.(bc["prior_sd"]) .^ 2)),
                       Float64(bc["a0"]), Float64(bc["b0"]), Float64(bc["lambda"]))
    cw = haskey(bc, "dsm") && bc["dsm"]["c"] !== nothing ? Float64(bc["dsm"]["c"]) : Inf
    ks = Int.(bc["ks"])
    y = ret[:, ccy]
    X = hcat(ones(length(y)), [ret[:, r] for r in regs]...)
    f = bocpd(y, X, prior; prune = Float64(bc["prune"]), ks = ks, c = cw)
    vc = variance_cusum(y, X, f.beta; rho = Float64(vs["rho"]), alpha = Float64(vs["alpha"]),
                        ucap = Float64(vs["ucap"]), refractory = Int(ac["refractory"]),
                        window = Int(vs["window"]))

    out = DataFrame(date = dates)
    for k in ks
        out[!, "p_change_$k"] = f.p_change[k]
    end
    out.r_map = f.r_map; out.start_map = dates[f.start_map]; out.r_mean = f.r_mean
    out.beta_Intercept = f.beta[:, 1]
    for (j, nm) in enumerate(regs)
        out[!, "beta_" * nm] = f.beta[:, j + 1]
    end
    for nm in ["USD", "JPY", "EUR", "GBP"]
        nm in regs || (out[!, "beta_" * nm] = fill(NaN, length(y)))
    end
    out.sigma2 = f.sigma2; out.logpred = f.logpred
    out.var_down = vc.down; out.var_up = vc.up; out.var_ref = vc.vref; out.var_alert = vc.alert
    got_online = joinpath(@__DIR__, "output", "$(iso3)_online.csv")
    CSV.write(got_online, out)

    println("Wrote ", relpath(got_reg, @__DIR__), " and ", relpath(got_online, @__DIR__))
    println("Comparison with expected/:")
    compare_numeric(got_reg, joinpath(@__DIR__, "expected", "$(iso3)_regimes.csv"), "regimes")
    compare_numeric(got_online, joinpath(@__DIR__, "expected", "$(iso3)_online.csv"), "online")
end

main()
