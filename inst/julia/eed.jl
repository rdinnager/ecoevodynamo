# Julia backend for ecoevodynamo. Loaded by R (JuliaConnectoR) into Main.
# The growth function and its parameters are generated in R (eed_translate_julia)
# and defined in Main; R then calls EED.run_named / EED.rhs_named with their names.
#
# State layout: one block per species, [x_1, ..., x_d, N], so speciation is a
# resize! that appends a block and extinction a deleteat! of whole blocks; the
# species order matches the R backend (removals keep order, births append).

module EED

using OrdinaryDiffEq, OrdinaryDiffEqTsit5, OrdinaryDiffEqRosenbrock, OrdinaryDiffEqSDIRK
using StochasticDiffEq, DiffEqCallbacks, ForwardDiff, Random, Distributions, LinearAlgebra

const SciMLBase = OrdinaryDiffEq.SciMLBase

struct EEDTag end
struct HessTag end

# JuliaConnectoR passes length-1 R vectors as scalars.
asvec(x::Number) = [Float64(x)]
asvec(x::AbstractArray) = Vector{Float64}(vec(x))

# Growth (g0) and selection gradient (G[i, k] = dg_i/dy_ik at y = x_i), in one
# call: each row of Y carries d dual partials, one per trait. Valid because
# growth is row-separable in y. Nested inside a stiff solver's own ForwardDiff
# Jacobian, X is already dual; the EEDTag-based tag keeps the two apart.
function selection(growth, X::AbstractMatrix{T}, N, par) where {T}
    m, d = size(X)
    TG = typeof(ForwardDiff.Tag(EEDTag(), T))
    Y = Matrix{ForwardDiff.Dual{TG,T,d}}(undef, m, d)
    for k in 1:d, i in 1:m
        Y[i, k] = ForwardDiff.Dual{TG,T,d}(X[i, k], ForwardDiff.Partials{d,T}(ntuple(j -> j == k ? one(T) : zero(T), d)))
    end
    g = growth(Y, X, N, par)
    G = zeros(T, m, d)
    g0 = Vector{T}(undef, m)
    for i in 1:m
        gi = g isa AbstractArray ? g[i] : g
        if gi isa ForwardDiff.Dual{TG}
            g0[i] = ForwardDiff.value(gi)
            for k in 1:d
                G[i, k] = ForwardDiff.partials(gi, k)
            end
        else
            g0[i] = gi
        end
    end
    G, g0
end

# Selection gradient at mutant traits Y0 (which may carry outer dual numbers)
# against residents X: G[i, k] = dg_i/dy_ik at y = Y0[i, :].
function grad_y(growth, Y0::AbstractMatrix{S}, X, N, par) where {S}
    m, d = size(Y0)
    TG = typeof(ForwardDiff.Tag(EEDTag(), S))
    Y = Matrix{ForwardDiff.Dual{TG,S,d}}(undef, m, d)
    for k in 1:d, i in 1:m
        Y[i, k] = ForwardDiff.Dual{TG,S,d}(Y0[i, k], ForwardDiff.Partials{d,S}(ntuple(j -> j == k ? one(S) : zero(S), d)))
    end
    g = growth(Y, X, N, par)
    G = zeros(S, m, d)
    for i in 1:m
        gi = g isa AbstractArray ? g[i] : g
        if gi isa ForwardDiff.Dual{TG}
            for k in 1:d
                G[i, k] = ForwardDiff.partials(gi, k)
            end
        end
    end
    G
end

# Selection gradient G (m x d) and, if needH, each species' Hessian of
# invasion fitness at its own traits, H[i, :, :] (by nested dual numbers: one
# pass per trait direction, all species at once, since growth is row-separable).
function grad_hess(growth, X, N, par, needH)
    m, d = size(X)
    if !needH
        G, _ = selection(growth, X, N, par)
        return G, nothing
    end
    TO = typeof(ForwardDiff.Tag(HessTag(), Float64))
    G = zeros(m, d)
    H = zeros(m, d, d)
    for l in 1:d
        Y0 = [ForwardDiff.Dual{TO,Float64,1}(X[i, k], ForwardDiff.Partials{1,Float64}((k == l ? 1.0 : 0.0,)))
              for i in 1:m, k in 1:d]
        Gd = grad_y(growth, Y0, X, N, par)
        for i in 1:m, k in 1:d
            H[i, k, l] = ForwardDiff.partials(Gd[i, k], 1)
            l == 1 && (G[i, k] = ForwardDiff.value(Gd[i, k]))
        end
    end
    G, H
end

# Largest eigenvalue of species i's symmetrised Hessian and its eigenvector,
# signed so that its largest-magnitude component is positive (as in R).
function top_curv(H, i, d)
    d == 1 && return H[i, 1, 1], [1.0]
    A = Symmetric((H[i, :, :] + permutedims(H[i, :, :])) / 2)
    e = eigen(A)
    v = e.vectors[:, end]
    j = argmax(abs.(v))
    v[j] < 0 && (v = -v)
    e.values[end], v
end

function rhs!(du, u, p, t)
    d = p.d
    m = length(u) ÷ (d + 1)
    U = reshape(u, d + 1, m)
    X = permutedims(U[1:d, :])
    N = U[d+1, :]
    G, g0 = selection(p.growth, X, N, p.par)
    D = reshape(du, d + 1, m)
    @inbounds for i in 1:m
        for k in 1:d
            D[k, i] = p.vr[k] * (p.evoN ? N[i] : 1.0) * G[i, k]
        end
        D[d+1, i] = N[i] * g0[i]
    end
    nothing
end

# Diagonal noise: Brownian trait drift (constant, or scaling as 1/sqrt(N) when
# trait_N_ref > 0), and noise on N with coefficient
# demog_sd * sqrt(T * N) + env_sd * N, where T is per-capita turnover (births plus
# deaths) from the model's turnover function, or 1 without one.
function noise!(du, u, p, t)
    d = p.d
    m = length(u) ÷ (d + 1)
    U = reshape(u, d + 1, m)
    D = reshape(du, d + 1, m)
    TV = nothing
    if p.turnover !== nothing && p.demog_sd > 0
        X = permutedims(U[1:d, :])
        TV = p.turnover(X, X, U[d+1, :], p.par)
    end
    @inbounds for i in 1:m
        Ni = max(U[d+1, i], zero(eltype(u)))
        tf = p.trait_N_ref > 0 ? sqrt(p.trait_N_ref / max(Ni, p.trait_N_floor)) : one(eltype(u))
        for k in 1:d
            D[k, i] = p.trait_sd[k] * tf
        end
        Ti = TV === nothing ? one(eltype(u)) : max((TV isa AbstractArray ? TV[i] : TV), zero(eltype(u)))
        D[d+1, i] = p.demog_sd * sqrt(Ti * Ni) + p.env_sd * U[d+1, i]
    end
    nothing
end

# per-capita turnover of every species at its own traits (1 without a turnover function)
function turnover_all(p, u)
    d = p.d
    m = nspecies(u, d)
    p.turnover === nothing && return ones(m)
    U = reshape(u, d + 1, m)
    X = permutedims(U[1:d, :])
    TV = p.turnover(X, X, U[d+1, :], p.par)
    TV isa AbstractArray ? Float64.(TV) : fill(Float64(TV), m)
end

# "FellerSplit": after each fixed step of length h, replace every abundance by a
# draw from the exact transition of dN = sigma sqrt(N) dW over h, with
# sigma^2 = demog_sd^2 * T (turnover T held fixed over the step): a Poisson
# number of exponential clusters, K ~ Poisson(c N), N' ~ Gamma(K, 1/c),
# c = 2 / (sigma^2 h). It keeps the mean, never goes negative, and reaches 0
# exactly (then the species is removed).
function feller!(integ, c)
    c.hazard && flush!(integ, c)
    p = integ.p
    h = integ.t - integ.tprev
    h > 0 || return nothing
    d = p.d
    T = turnover_all(p, integ.u)
    s2 = p.demog_est^2
    for i in 1:nspecies(integ.u, d)
        j = i * (d + 1)
        N = integ.u[j]
        v = s2 * max(T[i], 0.0)
        (N > 0 && v > 0) || continue
        cc = 2 / (v * h)
        K = rand(Poisson(cc * N))
        integ.u[j] = K == 0 ? 0.0 : rand(Gamma(K, 1 / cc))
    end
    SciMLBase.u_modified!(integ, true)
    if !c.checks
        m = cull!(integ, c, max(c.thr, eps()))
        if m == 0
            terminate!(integ)
        elseif c.lineage && m < length(T)
            schedule!(integ, c, m)
        end
    end
    nothing
end

# "Establish": a new daughter survives demographic drift with the probability
# that a linear birth-death process started from n0 = daughter_N / demog_sd^2
# individuals escapes extinction, 1 - (D/B)^n0, with per-capita births
# B = (T + g)/2 and deaths D = (T - g)/2 at the daughter's traits in the current
# community. Returns true if it establishes.
function establishes(integ)
    p = integ.p
    d = p.d
    u = integ.u
    m = nspecies(u, d)
    U = reshape(u, d + 1, m)
    X = permutedims(U[1:d, :])
    _, g0 = selection(p.growth, X, U[d+1, :], p.par)
    T = turnover_all(p, u)
    g, Tm = g0[m], max(T[m], abs(g0[m]))
    B, D = (Tm + g) / 2, (Tm - g) / 2
    B <= D && return false
    D <= 0 && return true
    n0 = u[end] / p.demog_est^2
    rand() < 1 - (D / B)^n0
end

mutable struct Ctx
    d::Int
    ids::Vector{Int}
    next_id::Int
    t_next::Float64
    k_e::Int
    k_s::Int
    E::Vector{Float64}
    U::Vector{Float64}
    Z::Matrix{Float64}
    rate::Float64
    lineage::Bool
    jump::Vector{Float64}
    daughter_N::Float64
    thr::Float64
    max_species::Int
    tmax::Float64
    log_t::Vector{Float64}
    log_ev::Vector{String}
    log_id::Vector{Int}
    log_parent::Vector{Int}
    hit_max_events::Bool
    hit_max_species::Bool
    checks::Bool          # extinction by check events instead of root finding
    check_rate::Float64
    birth_thr::Float64
    V::Vector{Float64}    # event-type uniforms
    next_spec::Bool
    hazard::Bool          # state-dependent rates (accumulated hazard)
    hz::Any               # rate functions and constants
    hz_acc::Float64       # hazard accumulated since the last event, up to hz_t
    hz_t::Float64
    hz_target::Float64    # threshold for the next event (a unit exponential)
    split::Bool           # split placement
    split_N::Float64
    hz_cache::Tuple{Float64,Float64,Float64}  # (a, b, integral) of the last quadrature
end

nspecies(u, d) = length(u) ÷ (d + 1)
abund(u, d) = view(u, (d+1):(d+1):length(u))

function draw_wait!(c::Ctx, m)
    rs = c.lineage ? c.rate * m : c.rate
    rc = c.checks ? c.check_rate : 0.0
    tot = rs + rc
    (tot <= 0 || m == 0) && return Inf
    if c.k_e > length(c.E)
        c.hit_max_events = true
        return Inf
    end
    w = c.E[c.k_e] / tot
    c.next_spec = c.V[c.k_e] < rs / tot
    c.k_e += 1
    w
end

function schedule!(integ, c::Ctx, m)
    c.hazard && return nothing
    c.t_next = integ.t + draw_wait!(c, m)
    c.t_next < c.tmax && add_tstop!(integ, c.t_next)
    nothing
end

# remove every species with N below `below`; returns the number left
function cull!(integ, c::Ctx, below)
    d = c.d
    N = abund(integ.u, d)
    dead = findall(<(below), N)
    isempty(dead) && return nspecies(integ.u, d)
    idx = sort(vcat([((r-1)*(d+1)+1):(r*(d+1)) for r in dead]...))
    for r in dead
        push!(c.log_t, integ.t); push!(c.log_ev, "extinction"); push!(c.log_id, c.ids[r]); push!(c.log_parent, -1)
    end
    deleteat!(c.ids, dead)
    deleteat!(integ, idx)
    SciMLBase.u_modified!(integ, true)
    nspecies(integ.u, d)
end

# a scheduled event: speciation (after a birth cull in checks mode) or a check
function event!(integ, c::Ctx)
    if !c.next_spec
        m = cull!(integ, c, c.thr)
    else
        m = c.checks ? cull!(integ, c, c.birth_thr) : nspecies(integ.u, c.d)
        m > 0 && return speciate!(integ, c)
    end
    if m == 0
        terminate!(integ)
    else
        schedule!(integ, c, m)
    end
    nothing
end

function speciate!(integ, c::Ctx)
    m = nspecies(integ.u, c.d)
    p = min(m, max(1, ceil(Int, c.U[c.k_s] * m)))
    place!(integ, c, p, nothing)
end

# Add a daughter of species p: a jump from the parent (placement "jump"), or a
# split of the parent along its most disruptive direction (placement "split",
# which needs the Hessians H).
function place!(integ, c::Ctx, p, H)
    d = c.d
    m = nspecies(integ.u, d)
    o = (p - 1) * (d + 1)
    if c.split
        x = integ.u[o+1:o+d]
        _, v = top_curv(H, p, d)
        sgn = c.Z[c.k_s, 1] < 0 ? -1.0 : 1.0
        off = (sgn * c.jump[1]) .* v
        child = x .+ off
        integ.u[o+1:o+d] .= x .- off
        Np = integ.u[o+d+1]
        Nd = c.split_N * Np
        integ.u[o+d+1] = Np - Nd
    else
        child = [integ.u[o+k] + c.jump[k] * c.Z[c.k_s, k] for k in 1:d]
        Nd = c.daughter_N
    end
    c.k_s += 1
    resize!(integ, length(integ.u) + d + 1)
    integ.u[end-d:end-1] .= child
    integ.u[end] = Nd
    newid = c.next_id
    c.next_id += 1
    push!(c.ids, newid)
    push!(c.log_t, integ.t); push!(c.log_ev, "speciation"); push!(c.log_id, newid); push!(c.log_parent, c.ids[p])
    SciMLBase.u_modified!(integ, true)
    if integ.p.mode == :establish && !c.split && integ.p.demog_est > 0 && !establishes(integ)
        # lost to drift at once: logged as an extinction at the same time
        push!(c.log_t, integ.t); push!(c.log_ev, "extinction"); push!(c.log_id, newid); push!(c.log_parent, -1)
        pop!(c.ids)
        deleteat!(integ, collect((length(integ.u) - d):length(integ.u)))
        SciMLBase.u_modified!(integ, true)
        schedule!(integ, c, m)
        return nothing
    end
    if m + 1 > c.max_species
        c.hit_max_species = true
        terminate!(integ)
        return nothing
    end
    schedule!(integ, c, m + 1)
    nothing
end

function extinguish!(integ, c::Ctx)
    c.hazard && flush!(integ, c)
    d = c.d
    N = abund(integ.u, d)
    dead = findall(<=(c.thr * (1 + 1e-6)), N)
    isempty(dead) && (dead = [argmin(N)])
    idx = sort(vcat([((r-1)*(d+1)+1):(r*(d+1)) for r in dead]...))
    for r in dead
        push!(c.log_t, integ.t); push!(c.log_ev, "extinction"); push!(c.log_id, c.ids[r]); push!(c.log_parent, -1)
    end
    deleteat!(c.ids, dead)
    deleteat!(integ, idx)
    SciMLBase.u_modified!(integ, true)
    m = nspecies(integ.u, d)
    if m == 0
        terminate!(integ)
    else
        schedule!(integ, c, m)
    end
    nothing
end

# ---- state-dependent rates ---------------------------------------------------

function clamp_rates(r, m)
    v = r isa AbstractArray ? Float64.(vec(r)) : fill(Float64(r), m)
    length(v) == m || (v = repeat(v, outer = cld(m, length(v)))[1:m])
    [isfinite(x) && x > 0 ? x : 0.0 for x in v]
end

# per-species speciation rates s, extinction rates e, the clade check rate, and
# (when needed) the Hessians, for state u
function hazard_rates(p, hz, u)
    d = p.d
    m = nspecies(u, d)
    m == 0 && return zeros(0), zeros(0), 0.0, nothing
    U = reshape(u[1:m*(d+1)], d + 1, m)
    X = permutedims(U[1:d, :])
    N = U[d+1, :]
    G, H = grad_hess(p.growth, X, N, p.par, hz.needH)
    Hv = H === nothing ? zeros(m) : [top_curv(H, i, d)[1] for i in 1:m]
    s = hz.spec_fn === nothing ? zeros(m) : clamp_rates(hz.spec_fn(X, N, G, Hv, hz.rpar), m)
    s .+= hz.lineage ? hz.rate : hz.rate / m
    e = hz.ext_fn === nothing ? zeros(m) : clamp_rates(hz.ext_fn(X, N, G, Hv, hz.rpar), m)
    e .+= hz.ext_rate
    s, e, hz.check, H
end

function total_rate(p, hz, u)
    s, e, chk, _ = hazard_rates(p, hz, u)
    sum(s) + sum(e) + chk
end

const GL_X = (-sqrt(3 / 5), 0.0, sqrt(3 / 5))
const GL_W = (5 / 9, 8 / 9, 5 / 9)

# integral of the total rate over [a, b] within the current step (3-point
# Gauss-Legendre on the solver's interpolant)
function hz_integral(integ, c::Ctx, a, b)
    b <= a && return 0.0
    ca, cb, cv = c.hz_cache
    (ca == a && cb == b) && return cv
    mid, half = (a + b) / 2, (b - a) / 2
    v = 0.0
    for q in 1:3
        v += GL_W[q] * total_rate(integ.p, c.hz, integ(mid + half * GL_X[q]))
    end
    v *= half
    c.hz_cache = (a, b, v)
    v
end

# add the hazard accumulated since hz_t; called at the end of every step and
# before anything modifies the state
function flush!(integ, c::Ctx)
    c.hz_acc += hz_integral(integ, c, c.hz_t, integ.t)
    c.hz_t = integ.t
    nothing
end

function hazard_event!(integ, c::Ctx)
    flush!(integ, c)
    s, e, chk, H = hazard_rates(integ.p, c.hz, integ.u)
    S, Ex = sum(s), sum(e)
    tot = S + Ex + chk
    v, uu = c.V[c.k_e], c.U[c.k_e]
    c.k_e += 1
    if tot > 0
        if v < S / tot
            place!(integ, c, pick(s, uu), H)
        elseif v < (S + Ex) / tot
            remove_one!(integ, c, pick(e, uu))
        else
            cull!(integ, c, c.thr)
        end
    end
    if !c.checks && c.thr > 0 && nspecies(integ.u, c.d) > 0
        cull!(integ, c, c.thr * (1 + 1e-6))
    end
    c.hz_acc = 0.0
    c.hz_t = integ.t
    if c.k_e > length(c.E)
        c.hit_max_events = true
        c.hz_target = Inf
    else
        c.hz_target = c.E[c.k_e]
    end
    nspecies(integ.u, c.d) == 0 && terminate!(integ)
    nothing
end

function pick(w, u)
    cw = cumsum(w) ./ sum(w)
    i = findfirst(>=(u), cw)
    i === nothing ? length(w) : i
end

function remove_one!(integ, c::Ctx, r)
    d = c.d
    push!(c.log_t, integ.t); push!(c.log_ev, "extinction"); push!(c.log_id, c.ids[r]); push!(c.log_parent, -1)
    deleteat!(c.ids, r)
    deleteat!(integ, collect(((r-1)*(d+1)+1):(r*(d+1))))
    SciMLBase.u_modified!(integ, true)
    nothing
end

# Individual form of a community-form function f(X, N, par): the growth of
# individuals with traits y is that of extra species with traits y and
# abundance 0.
function as_individual(f)
    (y, X, N, par) -> begin
        m = size(X, 1)
        f(vcat(X, y), vcat(N, zeros(eltype(N), size(y, 1))), par)[m+1:end]
    end
end

const ALGS = Dict(
    "Tsit5" => () -> Tsit5(), "Rodas5P" => () -> Rodas5P(), "KenCarp4" => () -> KenCarp4(),
    "SOSRI" => () -> SOSRI(), "SKenCarp" => () -> SKenCarp(), "LambaEM" => () -> LambaEM(),
    "FellerSplit" => () -> EM(), "Establish" => () -> SOSRI())

function toblock(X::AbstractMatrix, N)
    m, d = size(X)
    u = Vector{Float64}(undef, m * (d + 1))
    for i in 1:m
        o = (i - 1) * (d + 1)
        u[o+1:o+d] .= X[i, :]
        u[o+d+1] = N[i]
    end
    u
end

function run(growth, par, vr, X0, N0, ids0, times, E, U, Z, rate, lineage, jump, daughter_N, thr,
             max_species, alg_name, rtol, atol, stochastic, trait_sd, demog_sd, seed,
             V, checks, check_rate, birth_thr, env_sd, turnover = nothing, trait_N_ref = 0.0,
             trait_N_floor = 1e-3, floor_N = 0.0, dt = 0.0, hz_on = false, spec_fn = nothing,
             ext_fn = nothing, rpar = NamedTuple(), ext_rate = 0.0, split = false, split_N = 0.5,
             needH = false, evo_N = true)
    N0 = asvec(N0)
    X0 = reshape(asvec(X0), length(N0), :)
    d = size(X0, 2)
    times = asvec(times)
    # FellerSplit and Establish handle demographic noise themselves, outside the SDE
    mode = alg_name == "FellerSplit" ? :split : alg_name == "Establish" ? :establish : :sde
    p = (growth = growth, par = par, vr = asvec(vr), evoN = Bool(evo_N), d = d, mode = mode,
         trait_sd = asvec(trait_sd), demog_sd = mode == :sde ? Float64(demog_sd) : 0.0,
         demog_est = Float64(demog_sd), env_sd = Float64(env_sd),
         turnover = turnover, trait_N_ref = Float64(trait_N_ref), trait_N_floor = Float64(trait_N_floor))
    u0 = toblock(X0, N0)
    t0, tmax = first(times), last(times)
    c = Ctx(d, Int.(asvec(ids0)), Int(maximum(asvec(ids0))) + 1, Inf, 1, 1, asvec(E),
            asvec(U), reshape(asvec(Z), length(asvec(E)), d), Float64(rate),
            Bool(lineage), asvec(jump), Float64(daughter_N), Float64(thr), Int(max_species),
            tmax, Float64[], String[], Int[], Int[], false, false,
            Bool(checks), Float64(check_rate), Float64(birth_thr), asvec(V), true,
            Bool(hz_on),
            (spec_fn = spec_fn, ext_fn = ext_fn, rpar = rpar, rate = Float64(rate), lineage = Bool(lineage),
             ext_rate = Float64(ext_rate), check = Bool(checks) ? Float64(check_rate) : 0.0,
             needH = Bool(needH)),
            0.0, t0, Inf, Bool(split), Float64(split_N), (NaN, NaN, 0.0))
    if c.hazard
        c.hz_target = c.E[1]
    else
        c.t_next = t0 + draw_wait!(c, length(N0))
    end
    tstops = c.t_next < tmax ? [c.t_next] : Float64[]

    saved = SavedValues(Float64, Tuple{Vector{Float64},Vector{Int}})
    cbs = Any[SavingCallback((u, t, integ) -> (copy(u), copy(c.ids)), saved; saveat = times),
              DiscreteCallback((u, t, integ) -> t == c.t_next, integ -> event!(integ, c);
                               save_positions = (false, false))]
    if c.hazard
        # accumulate the hazard at the end of every step, before other callbacks
        # change the state; an event fires when the accumulated hazard reaches
        # the next exponential threshold
        push!(cbs, DiscreteCallback((u, t, integ) -> true, integ -> flush!(integ, c);
                                    save_positions = (false, false)))
        push!(cbs, ContinuousCallback((u, t, integ) -> c.hz_acc + hz_integral(integ, c, c.hz_t, t) - c.hz_target,
                                      integ -> hazard_event!(integ, c), nothing;
                                      save_positions = (false, false), interp_points = 0))
    end
    # abundance floor, tested after every step: species below it are removed at
    # once (with clade-scope speciation the pending event time is kept; with
    # lineage scope it is redrawn for the new richness)
    if floor_N > 0
        fl = Float64(floor_N)
        push!(cbs, DiscreteCallback((u, t, integ) -> minimum(abund(u, d)) < fl,
                                    integ -> begin
                                        m = cull!(integ, c, fl)
                                        if m == 0
                                            terminate!(integ)
                                        elseif c.lineage
                                            schedule!(integ, c, m)
                                        end
                                    end;
                                    save_positions = (false, false)))
    end
    if mode == :split && demog_sd > 0
        push!(cbs, DiscreteCallback((u, t, integ) -> true, integ -> feller!(integ, c);
                                    save_positions = (false, false)))
    end
    if !c.checks && thr > 0
        push!(cbs, ContinuousCallback((u, t, integ) -> minimum(abund(u, d)) - c.thr,
                                      integ -> extinguish!(integ, c);
                                      save_positions = (false, false)))
    end
    alg = ALGS[alg_name]()
    Random.seed!(Int(seed))
    prob = stochastic ? SDEProblem(rhs!, noise!, u0, (t0, tmax), p) : ODEProblem(rhs!, u0, (t0, tmax), p)
    fixed = mode == :split ? (dt = Float64(dt), adaptive = false) : (reltol = rtol, abstol = atol)
    sol = solve(prob, alg; fixed..., callback = CallbackSet(cbs...), tstops = tstops,
                save_everystep = false, save_start = false, save_end = true,
                maxiters = typemax(Int))  # long runs need many steps; max_species and the caller bound the cost

    # long table of saved states
    st, sid, sN = Float64[], Int[], Float64[]
    sX = Vector{Float64}[]
    for (t, (u, ids)) in zip(saved.t, saved.saveval)
        m = length(ids)
        for i in 1:m
            o = (i - 1) * (d + 1)
            push!(st, t); push!(sid, ids[i]); push!(sN, u[o+d+1]); push!(sX, u[o+1:o+d])
        end
    end
    SX = isempty(sX) ? zeros(0, d) : permutedims(reduce(hcat, sX))
    uf = sol.u[end]
    mf = length(c.ids)
    Xf = mf == 0 ? zeros(0, d) : permutedims(reshape(uf, d + 1, mf)[1:d, :])
    Nf = mf == 0 ? Float64[] : reshape(uf, d + 1, mf)[d+1, :]
    (state_time = st, state_id = sid, state_N = sN, state_X = SX,
     log_time = c.log_t, log_event = c.log_ev, log_id = c.log_id, log_parent = c.log_parent,
     final_X = Xf, final_N = Nf, final_ids = c.ids, t_end = sol.t[end], retcode = string(sol.retcode),
     hit_max_events = c.hit_max_events, hit_max_species = c.hit_max_species)
end

# args: as for run(), positionally; a 27th (the turnover function's name, "" for
# none) is looked up in Main.
function run_named(gname, pname, args...)
    a = collect(Any, args)
    if length(a) >= 27
        a[27] = a[27] == "" ? nothing : getfield(Main, Symbol(a[27]))
    end
    for j in (33, 34)
        length(a) >= j && (a[j] = a[j] == "" ? nothing : getfield(Main, Symbol(a[j])))
    end
    length(a) >= 35 && (a[35] = a[35] == "" ? NamedTuple() : getfield(Main, Symbol(a[35])))
    run(getfield(Main, Symbol(gname)), getfield(Main, Symbol(pname)), a...)
end

function rhs_named(gname, pname, vr, X, N, evo_N = true)
    N = asvec(N)
    X = reshape(asvec(X), length(N), :)
    d = size(X, 2)
    p = (growth = getfield(Main, Symbol(gname)), par = getfield(Main, Symbol(pname)),
         vr = asvec(vr), evoN = Bool(evo_N), d = d)
    u = toblock(X, N)
    du = similar(u)
    rhs!(du, u, p, 0.0)
    D = reshape(du, d + 1, length(N))
    (dX = permutedims(D[1:d, :]), dN = D[d+1, :])
end

end # module
