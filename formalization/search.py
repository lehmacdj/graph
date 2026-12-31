"""The search through every state of a model, breadth first."""

from collections import deque


def search(first, steps, is_end):
    """steps(w) gives (name, new state, problem or None, whether it is a fault).
    Returns the number of states, the first problem with the steps to it or
    None, and the steps to a state from which no end is reached without faults,
    or None."""
    came, back, todo = {first: None}, {}, deque([first])

    def way(w):
        names = []
        while came[w]:
            name, w = came[w]
            names.append(name)
        return names[::-1]

    while todo:
        w = todo.popleft()
        for name, new, problem, is_fault in steps(w):
            if problem:
                return len(came), (problem, way(w) + [name]), None
            if new not in came:
                came[new] = name, w
                todo.append(new)
            if not is_fault:
                back.setdefault(new, []).append(w)
    good = [w for w in came if is_end(w)]
    reach = set(good)
    while good:
        for w in back.get(good.pop(), ()):
            if w not in reach:
                reach.add(w)
                good.append(w)
    stuck = next((w for w in came if w not in reach), None)
    return len(came), None, stuck and way(stuck)
