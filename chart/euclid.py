"""Euclidean geometry (in two dimensions).

See study.LICENSE for copyright and license information.
"""

class GeomTypeError (TypeError):
    """Euclidean geometry type mismatch.

    Gradients can be negated, scaled, subtracted and summed freely;
    they cannot be added to or subtracted from anything else.

    Displacements can be negated, scaled, subtracted and summed
    freely.  A position can be added to a displacement, to get a
    position; or a position can be subtracted from a position, to get
    a displacement.  The only other arithmetic possible on positions
    is mixing them, a weighted sum in which the weights *must* add up
    to 1; see Position.mix().

    Contraction (with .dot()) of a Gradient with a Displacement, or
    the other way round, yields a scalar.  No other contraction is
    permitted, save between tensors where each pair of ranks being
    traced out abides by this rule.

    Tensor multiplication isn't checked; it is assumed to not to be
    happening.\n"""

from study.maths.vector import Namely
class Cartesian2D (Namely):
    _component_names_ = ('x', 'y')
del Namely

class Vec2D (Cartesian2D):
    @classmethod
    def _sub_type_(cls, other):
        if issubclass(other, Displacement):
            return cls # Ideally most recent common ancestor of cls and other
        raise GeomTypeError("Can subtract only Displacement from Vec2D", other)

class Gradient (Cartesian2D):
    @classmethod
    def _add_type_(cls, other):
        if not issubclass(other, Gradient):
            raise GeomTypeError("Can't add Gradients to other types", other)

    _sub_type_ = _rsub_type_ = _add_type_

    def _check_contract_(self, other):
        if not isinstance(other, Displacement):
            raise GeomTypeError("Can contract Gradient only with Displacement", other)

class Displacement (Vec2D):
    @classmethod
    def _add_type_(cls, other):
         if issubclass(other, Vec2D):
             return other
         raise GeomTypeError("Can add Displacement only to Vec2D", other)

    @classmethod
    def _add_type_(cls, other):
         if issubclass(other, Vec2D):
             return other
         raise GeomTypeError("Can subtract Displacement only from Vec2D", other)

    def _check_contract_(self, other):
        if not isinstance(other, Gradient):
            raise GeomTypeError("Can contract Displacement only with Gradient", other)

class Position (Vec2D):
    @classmethod
    def _add_type(cls, other):
        if issubclass(other, Displacement):
            return Position
        raise GeomTypeError("Can add Position only to Displacement", other)

    @classmethod
    def _sub_type_(cls, other):
        if issubclass(other, Displacement):
            return Position
        if issubclass(other, Position):
            return Displacement
        raise GeomTypeError("Can subtract only Position or Displacement from Position", other)

    @classmethod
    def _rsub_type_(cls, other):
        assert not issubclass(other, Position) # or __sub__() would have handled it
        raise GeomTypeError("Can subtract Position only from Position", other)

    def _check_contract_(self, other):
        raise GeomTypeError("Can't contract a Position with anything", self)

    @staticmethod
    def __depair(pairs):
        seq = iter(pairs)
        left, count = 1., 1
        try:
            while True:
                pos = seq.next() # will StopIteration us out of here when we're done
                if not isinstance(pos, Position):
                    raise GeomTypeError('Can only mix Position()s', pos)
                try: weight = seq.next()
                except StopIteration:
                    weight, left = left, 0
                else:
                    left -= weight
                yield pos, weight
                count += 1
        except StopIteration:
            pass

        if abs(left) > 1e-7 * count:
            raise ValueError("Weights should sum to unity", unity)

    def mix(self, weight, *others):
        """Weighted sum of some positions

        First argument is the weight to apply to self; subsequent
        arguments should alternate Position objects and (scalar)
        weights; each weight (after the first) applies to the position
        preceding it.  The final weight may be omitted, in which case
        one minus the sum of the given weights (which should come to
        less than 1) is used as the last weight.  If all are given,
        the weights *must* sum to (within a narrow margin, the number
        of positions divided by ten million) 1.

        Returns the weighted sum of the positions; in principle, some
        fixed constant position M is chosen, each position is
        expressed as M plus a displacement, the sum of M * each weight
        is just M (because the sum of weights is 1), the sum of
        displacements times weights is computed in the usual way and
        the weighted sum is added back to M to get a position.  In
        practice, of course, this performs an equivalent
        computation.\n"""

        return reduce(lambda s, p: s + Vec2D(p[0]) * p[1],
                      self.__depair(others),
                      Vec2D(self) * weight)
