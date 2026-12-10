# julia 10.jl
const MOVES = (CartesianIndex(-1, 0), CartesianIndex(1, 0), CartesianIndex(0, -1), CartesianIndex(0, 1))
const FAR = typemax(Int) ÷ 2

regions = [permutedims(reduce(hcat, collect.(split(block, '\n'))))
           for block in split(strip(read("input/input_10.txt", String)), "\n\n")]

# bfs
function distances(grid, start)
    dist = Dict(start => 0)
    queue = [start]
    for p in queue, m in MOVES
        q = p + m
        if grid[q] != '#' && !haskey(dist, q)
            dist[q] = dist[p] + 1
            push!(queue, q)
        end
    end
    dist
end

# part 1
function fewest_moves(grid)
    robots, shelters = findall(==('@'), grid), findall(==('S'), grid)
    cost = [get(distances(grid, r), s, FAR) for r in robots, s in shelters]
    n = length(robots)
    # find cheapest pairing of robots with shelters bitmask DP
    best = fill(FAR, 1 << n)
    best[1] = 0
    for mask in 0:(1 << n) - 2
        robot = count_ones(mask) + 1
        for shelter in 1:n
            mask >> (shelter - 1) & 1 == 0 || continue
            next = mask | 1 << (shelter - 1)
            best[next + 1] = min(best[next + 1], best[mask + 1] + cost[robot, shelter])
        end
    end
    best[end]
end

# part 2
function section(grid, robot)
    cells = collect(keys(distances(grid, robot)))
    index = Dict(p => i for (i, p) in enumerate(cells))
    step = [get(index, p + m, i) for (i, p) in enumerate(cells), m in MOVES]   # blocked: stay put
    (step = step, start = index[robot], goal = index[only(filter(p -> grid[p] == 'S', cells))])
end

# reverse bfs
function pair_distances(a, b)
    na, nb = size(a.step, 1), size(b.step, 1)
    preds = [Tuple{Int,Int}[] for _ in 1:na, _ in 1:nb]
    for x in 1:na, y in 1:nb, d in 1:4
        push!(preds[a.step[x, d], b.step[y, d]], (x, y))
    end
    dist = fill(FAR, na, nb)
    dist[a.goal, b.goal] = 0
    queue = [(a.goal, b.goal)]
    for (x, y) in queue, (u, v) in preds[x, y]
        if dist[u, v] == FAR
            dist[u, v] = dist[x, y] + 1
            push!(queue, (u, v))
        end
    end
    dist
end

function fewest_broadcasts(grid)
    secs = [section(grid, r) for r in findall(==('@'), grid)]
    pairs = [(i, j, pair_distances(secs[i], secs[j])) for i in eachindex(secs) for j in i+1:length(secs)]
    estimate(s) = maximum((D[s[i], s[j]] for (i, j, D) in pairs); init = 0)
    start, goal = Tuple(s.start for s in secs), Tuple(s.goal for s in secs)
    S = typeof(start)
    best = Dict(start => 0)
    buckets = Dict(estimate(start) => [start])
    f = estimate(start)
    while true
        while isempty(get(buckets, f, S[]))
            f += 1
        end
        s = pop!(buckets[f])
        g = best[s]
        s == goal && return g
        g + estimate(s) == f || continue
        for d in 1:4
            t = ntuple(k -> secs[k].step[s[k], d], length(s))
            if g + 1 < get(best, t, FAR)
                best[t] = g + 1
                push!(get!(buckets, g + 1 + estimate(t), S[]), t)
            end
        end
    end
end

println("Part 1: ", prod(fewest_moves, regions))
println("Part 2: ", prod(fewest_broadcasts, regions))