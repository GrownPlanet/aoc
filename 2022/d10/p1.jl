function increase_cycle(x, res, cycle, amount)
    for i in 1:amount
        cycle += 1
        if (cycle - 20) % 40 == 0
            res += cycle * x
        end
    end
    return cycle, res
end

function main()
    input = readlines("input.txt")
    x = 1
    cycle = 0

    res = 0

    for instr_s in input
        instr = split(instr_s)
        if instr[1] == "noop"
            cycle, res = increase_cycle(x, res, cycle, 1)
        elseif instr[1] == "addx"
            cycle, res = increase_cycle(x, res, cycle, 2)
            x += parse(Int, instr[2])
        end
    end

    println(res)
end

main()
