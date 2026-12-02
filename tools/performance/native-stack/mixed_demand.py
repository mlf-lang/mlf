"""Live and discarded mapM results and a short-circuiting IntMap right fold."""
import sys

import iteration

MODES = ('map-read', 'map-drop', 'map-read-poison', 'map-drop-poison', 'map-error',
         'map-let-read', 'map-let-drop', 'tree', 'tree-short', 'tree-poison', 'tree-size',
         'route-read', 'route-drop', 'route-skip', 'route-error')


def expected(mode, n):
    if mode == 'map-read-poison' and n:
        return 1, '', 'Runtime: mapped payload\n'
    if mode == 'tree-poison' and n >= 3:
        return 1, '', 'Runtime: tree payload\n'
    total = n * (n + 3) // 2
    drop = 9 if n == 4 else 71
    values = {'map-read': total, 'map-let-read': total, 'map-let-drop': drop,
              'map-read-poison': 0, 'map-drop': drop,
              'map-drop-poison': drop, 'map-error': 37 if n >= 3 else 71,
              'tree': n, 'tree-short': 0 if n >= 2 else n, 'tree-poison': n, 'tree-size': n,
              'route-read': total, 'route-drop': drop, 'route-skip': 0,
              'route-error': 37 if n >= 3 else 71}
    return 0, f'{values[mode]}\n', ''


if __name__ == '__main__':
    sys.exit(iteration.main('native-mixed-demand', 'MixedDemand.hs', MODES, expected,
                            ('map-drop', 'map-let-drop', 'tree', 'tree-short', 'route-drop', 'route-skip')))
