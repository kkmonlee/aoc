# julia day3.jl
grid  = readlines("input/input_3.txt")
trees = Set(complex(x, y) for (y, row) in enumerate(grid) for (x, ch) in enumerate(row) if ch == '#')
pts   = collect(trees)

# because a -> b is one side of a square, we can turn it 90 degrees to get the other two corners
square(a, b, turn) = a + turn * (b - a) in trees && b + turn * (b - a) in trees

part1 = count(square(a, b, im) for a in pts, b in pts if imag(a) == imag(b) && real(b) > real(a))
part2 = count(square(a, b, t) for (i, a) in enumerate(pts) for b in pts[i+1:end] for t in (im, -im)) ÷ 4

println("Part 1: ", part1)
println("Part 2: ", part2)