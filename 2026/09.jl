# julia 09.jl
# Every link between two neighbouring tiles is on (1), off (0) or unknown (-1).
# Part 1 rule: every tile has exactly two links.
# Part 2 adds: a loop may only close once it runs through every tile.
const DIRS = (CartesianIndex(-1, 0), CartesianIndex(0, 1), CartesianIndex(1, 0), CartesianIndex(0, -1))  # up right down left
const CONN = Dict('|' => (1, 3), '-' => (2, 4), 'F' => (2, 3), '7' => (3, 4), 'L' => (1, 2), 'J' => (1, 4))
const COST = Dict('|' => 2, '-' => 3, 'F' => 5, '7' => 7, 'L' => 11, 'J' => 13)
const SHAPE = Dict(v => k for (k, v) in CONN)

grid = permutedims(reduce(hcat, collect.(filter(!isempty, readlines("input/input_9.txt")))))

function solve(grid, loops)
    tile(p) = checkbounds(Bool, grid, p) && grid[p] != '#'
    tiles = filter(tile, CartesianIndices(grid))
    link = fill(Int8(-1), size(grid)..., 4)
    for p in tiles, d in 1:4
        tile(p + DIRS[d]) || (link[p, d] = 0)        # edges and obstructions never connect
    end
    ends, len, stack = Dict{CartesianIndex{2},CartesianIndex{2}}(), Dict{CartesianIndex{2},Int}(), copy(tiles)

    function link!(p, d, v)
        link[p, d] == v && return
        link[p, d] == -1 || error("contradiction at $p")
        q = p + DIRS[d]
        link[p, d] = link[q, mod1(d + 2, 4)] = v
        push!(stack, p, q)
        (loops && v == 1) || return
        a, b = get(ends, p, p), get(ends, q, q)     # far ends of the two paths this link joins
        a == q && (len[a] == length(tiles) || error("loop closed early"); return)
        for x in (p, q)
            count(==(1), link[x, :]) == 2 && delete!(ends, x)
        end
        ends[a], ends[b] = b, a
        len[a] = len[b] = get(len, a, 1) + get(len, b, 1)
        if len[a] < length(tiles)                   # joining a to b now would close a short loop
            for d2 in 1:4
                a + DIRS[d2] == b && link!(a, d2, 0)
            end
        end
    end

    for p in tiles, d in 1:4                        # undamaged traces fix all four of their links
        haskey(CONN, grid[p]) && link!(p, d, d in CONN[grid[p]] ? 1 : 0)
    end
    while !isempty(stack)
        p = pop!(stack)
        on, unk = count(==(1), link[p, :]), count(==(-1), link[p, :])
        (on > 2 || on + unk < 2) && error("contradiction at $p")
        unk > 0 && (on == 2 || on + unk == 2) || continue
        for d in 1:4                                # two links already: rest off; only two possible: both on
            link[p, d] == -1 && link!(p, d, on == 2 ? 0 : 1)
        end
    end

    sum(COST[SHAPE[Tuple(findall(==(1), link[p, :]))]] * (p[1] + 1000 * (p[2] - 1))
        for p in tiles if !any(==(-1), link[p, :]))
end

println("Part 1: ", solve(grid, false))
println("Part 2: ", solve(grid, true))