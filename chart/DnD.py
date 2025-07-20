"""The standard geometry of the game Dungeons and Dragons.

See http://www.chaos.org.uk/~eddy/math/geometry/DnD.html for details.

See study.LICENSE for copyright and license information.
"""

def length(*coords):
    """Number of steps (each nominally 5') along a displacement.

    Each argument is understood to be a number of steps in a
    co-ordinate direction, each perpendicular to the others, Note that
    these, like the return, are not measured in feet: they are counts
    of steps, with each step representing 5'.  Along a diagonal, the
    first diagonal with n equal components, the first in every n steps
    counts as a single step, each of the rest as two.  Thus in two
    dimensions, [1, 1] has length 1 but [2, 2] has length 3; then [3,
    3] is longer by only one step again, of length 4, and [4, 4] has
    length 6.  In three dimensions, [1, 1, 1] has length 1, but [2, 2,
    2] has length 3 and [3, 3, 3] has length 5, before we get a single
    step again to [4, 4, 4] of length 6, then we're back to double
    steps to make [5, 5, 5]'s length 8 and [6, 6, 6]'s length 10.

    In three dimensions, a two-dimensional diagonal such as [2, 2, 0]
    or [3, 0, 3] follows the two-dimensional rule, ignoring the zero
    component.  Technically, thus, the same rules applies in the
    one-dimensional case, but since it resets to a single-step after
    every one (the dimension) step, every step is single.  (My
    generalisation to higher dimension is based on what my friend
    Julien decided to use in a campaign he's DM for.)\n"""

    coords, distance = [abs(x) for x in coords if x], 0
    while coords:
        dim = len(coords)
        step = min(coords)
        q, r = divmod(step, dim)
        distance += (2 * dim -1) * q
        if r: distance += 2 * r -1
        coords = [x for x in (c - step for c in coords) if x]
    return distance
