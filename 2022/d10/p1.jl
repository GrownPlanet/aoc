function increase_cycle(x, cycle, amount)
    milestone = nothing
    for i in 1:amount
        cycle += 1
        if (cycle - 20) % 40 == 0
            milestone = cycle * x
        end
    end
    return cycle, milestone
end

function main()
    input = readlines("input.txt")
    x = 1
    cycle = 0

    res = 0

    for instr_s in input
        instr = split(instr_s, " ")
        milestone = nothing
        if instr[1] == "noop"
            cycle, milestone = increase_cycle(x, cycle, 1)
        elseif instr[1] == "addx"
            cycle, milestone = increase_cycle(x, cycle, 2)
            x += parse(Int, instr[2])
        end

        if milestone != nothing
            res += milestone
        end
    end

    println(res)
end

main()
