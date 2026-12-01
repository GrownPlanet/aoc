ids = [parse(Int, l) for l = readlines("input.txt")]
count = Dict{Int, Int}()
for id in ids
    count[id] = get(count, id, 0) + 1
end
common = [x[1] for x = sort(collect(count), by = x -> -x[2])[1:3]]
println(prod(common))
