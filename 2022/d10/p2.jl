function increase_cycle!(x, crt, cycle, amount)
    for i in 1:amount
        cycle += 1
        if (cycle - 1) % 40 <= x + 1 <= (cycle + 1) % 40
            crt[cycle] = '#'
        end
    end
    return cycle
end

function main()
    input = readlines("input.txt")
    x = 1
    cycle = 0

    crt = fill('.', 40*6)

    for instr_s in input
        instr = split(instr_s)
        if instr[1] == "noop"
            cycle = increase_cycle!(x, crt, cycle, 1)
        elseif instr[1] == "addx"
            cycle = increase_cycle!(x, crt, cycle, 2)
            x += parse(Int, instr[2])
        end

    end

    for (i, ch) in enumerate(crt)
        print(ch)
        if i % 40 == 0
            println()
        end
    end
end

main()
