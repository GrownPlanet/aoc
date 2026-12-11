ans1 = ans2 = 1; W = 1000


for R in open('test_input.txt').read().split('\n\n'):

    # parse input
    maze = {x+y*W:c for x,r in enumerate(R.splitlines())
                    for y,c in enumerate(r) if c != '#'}

    moves = {p:[p+d if p+d in maze else p
                    for d in (-1,1,-W,W)] for p in maze}


    # part 1
    todo =  list(p for p in maze if maze[p] == 'S')
    bots = tuple(p for p in maze if maze[p] == '@')
    dist = {p: 0 for p in todo}

    for u in todo:
        for v in moves[u]:
            if v not in dist:
                dist[v] = dist[u] + 1
                todo.append(v)

    for y, r in enumerate(R.splitlines()):
        for x, ch in enumerate(r):
            try:
                print(dist[y*W+x], end="")
            except:
                print(ch, end=" ")
        print()

    ans1 *= sum(dist[p] for p in bots)


    # part 2
    h = lambda bots: max(dist[b] for b in bots)
    f = h(bots)

    seen = set()
    todo = [[] for _ in range(1000)]
    todo[f] = [bots]

    while h(bots):
        while not todo[f]: f += 1

        bots = todo[f].pop()

        if bots in seen: continue
        seen.add(bots)

        g = f - h(bots) + 1
        for next in zip(*(moves[b] for b in bots)):
            if next not in seen:
                todo[g + h(next)].append(next)

    ans2 *= f


print(ans1, ans2)
