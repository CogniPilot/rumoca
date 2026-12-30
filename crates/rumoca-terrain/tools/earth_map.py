# SPDX-License-Identifier: Apache-2.0
"""Small 2D layer for the globe, decoded from the same tiles as the 3D world."""

if __package__:
    from .blocks import Blocks
    from .vector_tile import paths
else:
    from blocks import Blocks
    from vector_tile import paths

_LAYERS = (b'water', b'waterway', b'park', b'landcover', b'aeroway',
           b'transportation', b'building')


def style(layer, attrs, zoom):
    kind = attrs.get('class')
    if layer == 'transportation':
        if attrs.get('brunnel') == 'tunnel':
            return None
        if kind in ('motorway', 'trunk', 'primary', 'secondary'):
            return 'major'
        if kind in ('rail', 'transit'):
            return 'rail'
        if kind in ('tertiary', 'minor', 'service') and zoom >= 11:
            return 'minor'
    if layer in ('water', 'waterway', 'park', 'building'):
        return layer
    if layer == 'aeroway' and kind in ('runway', 'taxiway', 'apron'):
        return kind
    if layer == 'landcover' and kind in ('wood', 'grass'):
        return 'park'
    return None


class EarthMap(Blocks):
    def read(self, zoom, x, y):
        if not 0 <= zoom <= 14 or not 0 <= x < 1 << zoom or not 0 <= y < 1 << zoom:
            raise ValueError('Invalid map address')
        try:
            data = self._tile(x, y, zoom)
        except FileNotFoundError:
            return {'lines': []}
        lines = []
        for layer, tags, extent, path in paths(data, _LAYERS):
            kind = style(layer, tags, zoom)
            if not kind or len(path) < 2:
                continue
            points = [[round(u/extent, 5), round(v/extent, 5)] for u, v in path]
            lines.append((kind, points))
        return {'lines': lines}
