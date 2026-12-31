#!/usr/bin/env python3
"""Check dependency improvement through the expression and checked-crate drivers."""
import argparse
import json
from pathlib import Path
import re
import subprocess
import sys
import tempfile

import artifact_binary_open as wire
from test_direct import authenticate_build, sha

sys.path.insert(0, str(Path(__file__).resolve().parents[1] / 'testing'))
from receipt_selection import identity, inventory_json, select

PREFIX = 'functional-dependencies/'

MLF = '-- mlf:syntax mlf-haskell-v1\n'
SHARED = """-- mlf:syntax shared-haskell-v1
{-# LANGUAGE FlexibleContexts, FlexibleInstances, KindSignatures, MultiParamTypeClasses,
             OverloadedStrings, RankNTypes, NoImplicitPrelude, NoMonomorphismRestriction #-}
"""
LIBERAL = '{-# LANGUAGE UndecidableInstances #-}\n'
CONVERT = 'class Convert a b | a -> b where { convert :: a -> b }; '
INSTANCE = r'instance Convert Int Bool where { convert = \x -> True }; '
CONFLICT = 'functional dependencies conflict between instance declarations'
COVERAGE = 'functional dependency coverage condition fails'
STATE = 'class MonadState s (m :: * -> *) | m -> s where { get :: m s; put :: s -> m () }; '
STACK = (
    'data StateT s (m :: * -> *) a = StateT (s -> m (a, s)); '
    'data ReaderT r (m :: * -> *) a = ReaderT (r -> m a); ' + STATE +
    'instance forall s (m :: * -> *). MonadState s (StateT s m) where '
    '{ get = panic "get"; put = panic "put" }; '
    'instance forall s r (m :: * -> *). MonadState s m => MonadState s (ReaderT r m) where '
    '{ get = panic "get"; put = panic "put" }; '
)


def require(ok, message):
    if not ok:
        raise AssertionError(message)


def run(compiler, label, args, error=None):
    result = subprocess.run([compiler, *args], capture_output=True, text=True, timeout=60)
    output = result.stdout + result.stderr
    if error is None:
        require(result.returncode == 0, f'{label} failed: {output}')
    else:
        require(result.returncode == 1 and error in output, f'{label} expected {error!r}: {output}')
    if error and 'growing-' in label:
        require(len(output) < 2048, f'{label} diagnostic too large')
    return result.stdout.strip()


def expression_cases():
    cases = []

    def check(label, source, expected='Int', error=None, profile=MLF, pattern=None, action='--type'):
        cases.append((label, profile + source, expected, error, pattern, action))

    classes = ''.join('class Monad m => Monad' + name + ' a (m :: * -> *) | m -> a; '
                      for name in ('State', 'Reader', 'Writer', 'Error', 'Accum', 'Select'))
    check('mtl-superclasses', classes +
          'class (MonadReader r m, MonadWriter w m, MonadState s m) => '
          'MonadRWS r w s (m :: * -> *) | m -> r, m -> w, m -> s; 42')
    check('empty-lhs', 'class Fixed a | -> a where { fixed :: a }; '
          'instance Fixed Bool where { fixed = True }; fixed', 'Bool')
    check('method-closure', 'class Chain a b c | a -> b, b -> c where { f :: a -> Int }; '
          r'instance Chain Int Bool Int where { f = \x -> x }; f 42')
    check('instance', CONVERT + INSTANCE + 'convert 42', 'Bool')
    check('local-let', CONVERT + INSTANCE + r'let f = \x -> convert x in f 42', 'Bool')
    check('multi-output', LIBERAL + CONVERT + INSTANCE +
          'class C a b c | a -> b c where { f :: a -> (b,c) }; '
          'instance Convert a b => C [a] b b where { f = panic "p" }; f [42]', '(,) Bool Bool')
    check('nested-result', LIBERAL + CONVERT + INSTANCE +
          'instance Convert a b => Convert [a] (b,b) where { convert = panic "p" }; convert [[42]]',
          '(,) ((,) Bool Bool) ((,) Bool Bool)')
    check('given', CONVERT + r'let { f :: forall a b. Convert a b => a -> Int; '
          r'f = \x -> (\x y -> x) 42 (convert x) } in 42')
    check('given-projection', CONVERT + 'class Convert a b => Sub a b where { sub :: a -> b }; '
          r'let { f :: forall a b. Sub a b => a -> b -> Int; '
          r'f = \x y -> (\x y -> x) 42 (convert x) } in 42')
    check('rigid-superclass', CONVERT + 'class Convert a b => Sub a b where { sub :: a -> b }; '
          r'let { f :: forall a b c. Sub a b => a -> b -> c; f = \x y -> convert x } in 42',
          error='type constructor mismatch: Skolem')
    check('rigid-result', CONVERT + r'let { f :: forall a b c. Convert a b => a -> b -> c; '
          r'f = \x y -> convert x } in 42', error='type constructor mismatch: Skolem')
    check('wanted-pair', CONVERT + r'let f = \x -> (convert x, convert x) in f',
          pattern=r'forall (\w+)\. forall (\w+)\. <script>\.Convert \1 \2 => \1 -> \(,\) \2 \2')

    for tag, rhs, expected in (('var', 'b', 'Bool'), ('list', '[b]', '[] Bool'),
                               ('pair', '(b,b)', '(,) Bool Bool')):
        check('instance-context-' + tag, LIBERAL + CONVERT + INSTANCE +
              'instance Convert a b => Convert [a] ' + rhs +
              ' where { convert = panic "probe" }; convert [42]', expected)
    chain = (LIBERAL + CONVERT + INSTANCE + r'instance Convert Bool Int where { convert = \x -> 1 }; '
             'instance (Convert a b, Convert b c) => Convert [a] c where { convert = panic "probe" }; ')
    check('context-only-variable', chain + 'convert [42]')
    check('context-only-evidence', chain + 'let { x :: Int; x = convert [42] } in x')
    check('strict-coverage', STACK + '42', error=COVERAGE)
    check('liberal-coverage', LIBERAL + STACK + '42')
    check('reader-state', LIBERAL + STACK + 'let { run :: forall a. ReaderT Bool (StateT Int IO) a -> a; '
          'run = panic "probe"; f = get } in run f')
    check('nested-reader-state', LIBERAL + STACK +
          'let { run :: forall a. ReaderT Bool (ReaderT Int (StateT Bool IO)) a -> a; '
          'run = panic "probe" } in run get', 'Bool')
    check('reader-given', LIBERAL + STACK +
          'let { f :: forall s (m :: * -> *). MonadState s m => ReaderT Bool m (); '
          'f = ignore get; ignore :: forall a t (n :: * -> *). ReaderT t n a -> ReaderT t n (); '
          'ignore = panic "probe" } in 42')
    io = STATE + r'instance MonadState Int IO where { get = ioReturn 1; put = \x -> ioReturn () }; '
    check('execute', io + 'do { x <- get; put x; printInt x }', '1', action='--run')

    check('unsigned-do', io + 'do { x <- get; put x; ioReturn x }', 'IO Int')
    check('let-do', io + 'let go = do { x <- get; put x } in (go :: IO ())', 'IO ()')
    check('shared', CONVERT + '42', error='unexpected |', profile=SHARED)
    check('empty-rhs', 'class F a b | a -> where {}; 42',
          error='empty right-hand side of functional dependency')
    for tag, side in (('lhs', 'x -> b'), ('rhs', 'a -> x')):
        check('unknown-' + tag, 'class F a b | ' + side + '; 42',
              error='unknown class parameter in functional dependency: x')
    check('ambiguous', 'class C a b where { f :: a -> Int }; 42', error='ambiguous class method')
    check('uncovered', LIBERAL + CONVERT + 'instance Convert Int b where { convert = panic "x" }; 42',
          error=COVERAGE)
    for flag in ('', LIBERAL):
        check('conflict-' + ('liberal' if flag else 'strict'), flag + CONVERT + INSTANCE +
              r'instance Convert Int Int where { convert = \x -> x }; 42', error=CONFLICT)
    check('determinant-mgu', LIBERAL + CONVERT +
          'instance Convert [a] a where { convert = panic "x" }; '
          'instance Convert [Int] Bool where { convert = panic "x" }; 42', error=CONFLICT)
    check('paterson', 'class Loop a where { loop :: a -> Bool }; '
          'instance Loop [[a]] => Loop [a] where { loop = panic "x" }; 42',
          error='instance context must be structurally smaller than its head')
    check('overlap', LIBERAL + CONVERT + 'instance Convert [a] a where { convert = panic "p" }; '
          'instance Convert [Int] Int where { convert = panic "q" }; 42', error='overlap')
    check('call-stack', LIBERAL + CONVERT +
          'instance HasCallStack => Convert Int Bool where { convert = panic "x" }; 42',
          error='HasCallStack is not permitted in an instance context')
    check('kind', LIBERAL + CONVERT + 'instance Convert IO Int where { convert = panic "p" }; 42',
          error='class parameter kind mismatch')
    loop = (LIBERAL + 'class Loop a where { loop :: a -> Bool }; '
            'instance Loop [a] => Loop a where { loop = panic "probe" }; ')
    for tag, body in (('unsigned', 'loop 42'), ('signed', 'let { x :: Bool; x = loop 42 } in x')):
        check('depth-' + tag, loop + body, error='dictionary resolution reduction stack overflow:')

    check('first-error', 'data Box a = Box a; class C a b where { f :: a -> Box }; 42',
          error='ambiguous class method')
    check('first-error-cross-method',
          'data Box a = Box a; class C a b where { bad :: a -> b -> Box; later :: a -> Int }; 42',
          error='invalid type constructor arity: Box expects 1, got 0')
    check('first-error-single-method',
          'data Box a = Box a; class C a b where { bad :: a -> b -> Box }; 42',
          error='invalid type constructor arity: Box expects 1, got 0')
    check('first-error-data-header',
          'data Box a = Box a; data Bad = Bad Box; class C a b where { f :: a -> Int }; 42',
          error='constructor field must have kind *')
    check('first-error-superclass',
          'class S a; class S a a => C a b where { f :: a -> Int }; 42',
          error='class argument arity mismatch: S expects 1, got 2')
    check('first-error-fd-covered',
          'data Box a = Box a; class C a b | a -> b where { f :: a -> Box }; 42',
          error='invalid type constructor arity:')
    # Context-only FD variables must remain in scope for local method signatures
    # in mlf-haskell-v1 without being implicitly re-quantified.
    scope_prefix = (LIBERAL + 'class C a b | a -> b; instance C Int Bool; '
                    'class D p where { d :: p -> Int }; ')
    scope_body = ('where { d _ = let { ident :: b -> b; ident z = z } '
                  'in if ident True then ident 42 else 0 }; d [42]')
    check('context-scope-implicit-mismatch',
          scope_prefix + 'instance C a b => D [a] ' + scope_body,
          error='type constructor mismatch:')
    check('context-scope-explicit-mismatch',
          scope_prefix + 'instance forall a b. C a b => D [a] ' + scope_body,
          error='type constructor mismatch:')
    check('context-scope-implicit-use',
          LIBERAL + 'class C a b | a -> b where { getB :: a -> b }; '
          'instance C Int Bool where { getB _ = True }; '
          'class D p where { d :: p -> Int }; '
          'instance C a b => D [a] where { '
          'd (x : _) = let { ident :: b -> b; ident z = z; keep :: b -> Int -> Int; keep _ r = r } '
          'in keep (ident (getB x)) 42; '
          'd [] = 0 }; d [1]')
    check('context-scope-drop-synonym',
          LIBERAL + 'type Drop t = Int; class C a b | a -> b; instance C Int Int; '
          'class D p where { d :: p -> Int }; '
          'instance C a (Drop b) => D [a] ' + scope_body)
    check('context-scope-id-synonym-mismatch',
          LIBERAL + 'type Id t = t; class C a b | a -> b; instance C Int Bool; '
          'class D p where { d :: p -> Int }; '
          'instance C a (Id b) => D [a] ' + scope_body,
          error='type constructor mismatch:')
    box = ('data Box a = Box a; class C a where { value :: a -> Bool }; '
           'instance C a => C (Box a) where { value = panic "box" }; ')

    def nested(n, leaf):
        return '(Box ' * n + leaf + ')' * n

    for depth in (63, 64, 65):
        check('strict-box-' + str(depth), box + 'instance C Int where { value = panic "leaf" }; '
              'value (panic "input" :: ' + nested(depth, 'Int') + ')', 'Bool')
    check('given-leaf', box + 'let { f :: forall a. C a => ' + nested(65, 'a') +
          r' -> Bool; f = \x -> value x } in 42')
    check('growing-evidence', LIBERAL + 'data Pair a b = Pair a b; '
          'class Loop a where { loop :: a -> Bool }; '
          'instance Loop (Pair a a) => Loop a where { loop = panic "probe" }; loop 42',
          error='dictionary resolution reduction stack overflow:')
    check('growing-graph', LIBERAL + 'data Pair a b = Pair a b; '
          'class Loop a b c | a b -> c where { loop :: a -> b -> c }; '
          'instance Loop (Pair a a) (Pair a a) Bool => Loop a a Bool where { loop = panic "probe" }; '
          'let { v :: Bool; v = loop 42 42 } in v', error='functional dependency improvement work limit exceeded')
    # Sharing in the improved graph must not turn into an exponential
    # dictionary tree on the way out to elaboration.
    dup = ('data Pair a b = Pair a b; class C a b | a -> b where { c :: a -> b }; '
           'instance C a (Pair a a) where { c = panic "pair" }; ')
    for depth in (2, 40):
        check('growing-strict-' + str(depth), dup + 'let p = ' + 'c (' * depth +
              '42' + ')' * depth + r' in (\x -> 42) p',
              error='functional dependency dictionary expansion limit exceeded' if depth == 40 else None)
    out = 'class Out a c | a -> c where { out :: a -> c }; '
    recovery = (LIBERAL + CONVERT + INSTANCE +
                'instance Convert a b => Convert [a] b where { convert = panic "p" }; ' + out +
                'instance Convert a b => Out [a] Int where { out = panic "p" }; ')
    check('context-recovery', recovery + 'let { v :: Int; v = out [[42]] } in v')
    check('context-recovery-strict', recovery + 'let { v :: Int; v = out ' +
          '[' * 65 + '42' + ']' * 65 + ' } in v')
    check('context-recovery-column', LIBERAL + 'class C t a b | a -> b; instance C t Int Bool; ' + out +
          'instance C b a b => Out [a] Int where { out = panic "p" }; '
          'let { v :: Int; v = out [42] } in v')
    # The first column stays open, but its rigid components decide
    # which instance can supply the last column.
    for shape, template in [('pair', '(Pair {} {})'), ('arrow', '({} -> {})')]:
        heads = ['instance C ' + template.format(t, 'x') + ' Int Bool; ' for t in ('Int', 'Bool')]
        for order, declarations in [('forward', heads), ('reverse', reversed(heads))]:
            check('context-open-' + shape + '-' + order, LIBERAL +
                  'data Pair a b = Pair a b; class C t a b | a -> b; ' + ''.join(declarations) + out +
                  'instance C ' + template.format('Int', 'b') + ' a b => Out [a] Int where { out = panic "p" }; '
                  'let { v :: Int; v = out [42] } in v')
    # Backfill b from the third column before accepting the first.
    heads = ['instance C [x] Int [Bool]; ', 'instance C (Box y) Int [Bool]; ']
    for order, declarations in [('forward', heads), ('reverse', reversed(heads))]:
        check('context-repeat-' + order, LIBERAL +
              'data Box a = Box a; class C t a b | a -> b; ' + ''.join(declarations) + out +
              'instance C b a b => Out [a] Int where { out = panic "p" }; '
              'let { v :: Int; v = out [42] } in v')
    # Both C heads determine b. Only the complete one supplies t.
    heads = ['instance C (Box Bool) Int Bool; ', 'instance C [x] Int Bool; ']
    for order, declarations in [('forward', heads), ('reverse', reversed(heads))]:
        check('context-common-' + order, LIBERAL +
              'data Box a = Box a; class C t a b | a -> b; ' + ''.join(declarations) +
              'class D b t | b -> t; instance D x (Box x); ' + out +
              'instance (C t a b, D b t) => Out [a] Int where { out = panic "p" }; '
              'let { v :: Int; v = out [42] } in v')
    wrapper = (LIBERAL + CONVERT + INSTANCE + 'class Wrap a b where { wrap :: a -> b }; '
               'instance Convert a b => Wrap [a] b where { wrap = panic "wrap" }; ')
    check('plain-wrapper', wrapper + 'wrap [42]', 'Bool')
    check('given-wrapper', wrapper + 'let { f :: forall b. Wrap [Int] b => b; f = wrap [42] } in 42')
    check('projected-wrapper', wrapper + 'class Wrap a b => Sub a b; '
          'let { f :: forall b. Sub [Int] b => b; f = wrap [42] } in 42')

    # Only the equal-sized edges spend depth. A sibling starts again at
    # its parent's depth, even if the other branch spent its last step.
    def chain(depth, premises):
        return (LIBERAL + 'data Box a = Box a; class Leaf a; instance Leaf Int; '
                'class End a; instance End (Box Int); class C0 a where { f :: a -> Bool }; ' +
                ''.join(f'class C{i} a; ' for i in range(1, depth + 1)) +
                'instance C1 a => C0 a where { f = panic "p" }; ' +
                ''.join(f'instance C{i+1} a => C{i} a; ' for i in range(1, depth)) +
                f'instance {premises} => C{depth} (Box a); f (Box 42)')

    overflow = 'dictionary resolution reduction stack overflow:'
    for depth in (63, 64, 65):
        check('flat-' + str(depth), chain(depth, 'Leaf a'), 'Bool',
              error=overflow if depth > 64 else None)
    for label, premises in [('small-first', '(Leaf a, End (Box a))'),
                            ('small-last', '(End (Box a), Leaf a)')]:
        for depth in (63, 64):
            check(label + '-' + str(depth), chain(depth, premises), 'Bool',
                  error=overflow if depth == 64 else None)
    check('last-arrow', 'class Last x a | x -> a where { lastArg :: x -> a }; '
          'instance forall (f :: * -> *) a. Last (f a) a where { lastArg = panic "p" }; '
          r'let { fn :: Int -> Bool; fn = \x -> True } in lastArg fn', 'Bool')
    check('siblings', 'class C a b | a -> b where { c :: a -> b }; '
          'let { f :: forall b. C Int b => b; f = c 42; g :: forall c. C Int c => c; g = c 42 } in 42')
    higher = ('data Box a = Box a; data Hi (g :: * -> *) = Hi; '
              'class F t l r | l -> r where { f :: t -> l -> r }; '
              'instance forall (g :: * -> *) a. F Int (g a) Int where { f = panic "p" }; ')
    check('kind-consistency', higher + 'instance F Bool (Hi Box) Bool where { f = panic "q" }; 42')
    check('kind-wanted', higher + r'\x -> f x (Hi :: Hi Box)',
          pattern=r'forall (\w+)\. forall (\w+)\. .*\.F \1 .* \2 => \1 -> \2')
    # The determinant MGU has a linear DAG but its unfolded right side
    # would contain 2**40 copies of Int.
    n = 40
    lhs = ' '.join(f'x{i} x{i+1}' for i in range(n)) + f' x{n}'
    rhs = ' '.join(f'(P y{i} y{i}) y{i}' for i in range(n)) + ' Int'
    common = ('data P a b = P a b; data Row ' + ' '.join(f'a{i}' for i in range(2*n+1)) +
              ' = Row; class F t l r | l -> r; instance F Int (Row ' + lhs +
              ') x0; instance F Bool (Row ' + rhs + ') ')
    check('dag-consistent', common + '(P y0 y0); 42')
    check('dag-conflict', common + '(P y0 Bool); 42', error=CONFLICT)
    width = 96
    wide = 'Wide ' + ' '.join(['Int'] * width)
    check('wide-result', 'data Wide ' + ' '.join('p' + str(i) for i in range(width)) +
          ' = Wide; ' + CONVERT + 'instance Convert Int (' + wide +
          ') where { convert = panic "p" }; convert 42', wide)
    names = ['N' + str(i) for i in range(256)]
    check('late-premise', LIBERAL + CONVERT + INSTANCE +
          ''.join('class ' + name + ' a; instance ' + name + ' Int; ' for name in names) +
          'class Many a b | a -> b where { many :: a -> b }; instance (' +
          ', '.join([name + ' a' for name in names] + ['Convert a b']) +
          ') => Many [a] b where { many = panic "p" }; many [42]', 'Bool')
    return cases


def crates(compiler, root):
    root = root.resolve()

    def pack(*values):
        return wire.pack([str(value) for value in values])

    def inputs(name, modules, deps=()):
        prefix = root / name
        spec = prefix.with_suffix('.spec')
        sources = []
        for owner, source in modules.items():
            path = root / (owner + '.emlf')
            path.write_text(MLF + source)
            sources.append(pack(owner, path))
        libraries = pack(*(root / (dep + '.mlfci') for dep in deps))
        spec.write_text(pack('MLF-CRATE-1', name + '/1.0.0/library', '', 'true',
                             pack(*sources), libraries, root / 'cache', root / 'builtin'))
        return spec, prefix

    def build(name, modules, deps=(), error=None, groups=None):
        spec, prefix = inputs(name, modules, deps)
        run(compiler, name, ['build', '--emit', 'checked', spec, '-o', prefix], error)
        if error:
            print('PASS rejected', name, error)
            return None
        query = json.loads(prefix.with_suffix('.queries').read_bytes())
        counts = query['inferred_groups'], query['reused_groups']
        if groups is not None:
            require(counts == groups, f'{name} expected inferred/reused {groups}, got {counts}')
        ci = wire.decoded(prefix.with_suffix('.mlfci').read_bytes(), 3, 'CrateInterfaceFields')
        fields = wire.fields(ci, 242, 14)
        table = wire.items(wire.fields(fields[13], 220, 7)[6])
        bindings = {wire.text(k): v for k, v in
                    (wire.fields(row, 2, 2) for row in wire.items(fields[9]))}
        stamps = {wire.text(k): wire.text(v) for k, _, v in
                  (wire.fields(row, 3, 3) for row in wire.items(fields[1]))}
        print('PASS build', name, 'inferred/reused', counts, 'dependency rows', len(table))
        return table, bindings, stamps

    def result(built, name, ty):
        types = [v for k, v in built[1].items() if f'{len(name)}z3az{name}5z3azvalue' in k]
        require(types == [wire.node(44, wire.string(ty), wire.sequence([]))],
                f'{name} did not export exactly {ty}: {types}')

    a = r"""module A (Convert(..), via) where
import MLF.Primitive
class Convert a b | a -> b where { convert :: a -> b }
instance Convert Int Bool where { convert = \x -> True }
via :: forall a b. Convert a b => a -> b
via = convert
"""
    b = """module B where
import MLF.Primitive
import A
answer = via 42
"""
    # Independently exercise the DC block reader and the object verifier.
    parent_source = a.replace('Convert(..), via', 'Convert(..), via, Key').replace(
        'instance Convert Int Bool', 'type Key = Int\ntype Result = Bool\ninstance Convert Key Result')
    # Only the artifact provider has a default. Keep the checked-mode
    # dependency-only cache mutation below independent of this method.
    provider_source = parent_source.replace('where { convert :: a -> b }', """where
  convert :: a -> b
  choose :: forall v. Eq v => v -> v -> a -> a -> b
  choose x y l r = convert (if x == y then l else r)""")
    parent = inputs('parent', {'A': provider_source})
    spec, child = inputs('child', {'B': b}, ['parent'])
    plan = root / 'parent.plan'
    plan.write_text(pack('MLF-CRATE-PLAN-1', pack(pack(*parent))))
    run(compiler, 'checked-artifacts', ['build', '--emit', 'checked-artifacts', '--no-incremental',
                                       '--verify-artifacts', '--steps', plan, spec, '-o', child])
    for prefix in (parent[1], child):
        for suffix in ('.mlfci', '.mlfco'):
            require(prefix.with_suffix(suffix).stat().st_size > 0, f'missing {prefix}{suffix}')
    print('PASS verified parent and child artifact pairs')

    # A fresh process must read the DC v2 declarations without the parent
    # source, its object, or the in-memory interfaces retained by --steps.
    builtin = root / 'builtin.mlfci'
    provider = parent[1].with_suffix('.mlfci')
    (root / 'A.emlf').unlink()
    parent[1].with_suffix('.mlfco').unlink()
    installed = root / 'installed.plan'
    installed.write_text(pack('MLF-CRATE-PLAN-2', pack(
        pack('mlf:builtin-shared-haskell-v1:16', builtin, sha(builtin), '', ''),
        pack('parent/1.0.0/library', provider, sha(provider), '', builtin),
    ), ''))
    # Inherit the imported default in a disjoint instance. Both the new
    # dictionary and the provider's dictionary must work without A.emlf.
    accept = LIBERAL + b + """instance Convert Bool Key where { convert x = if x then 1 else 0 }
picked :: Key
picked = choose True False (choose True True (42 :: Key) 0) False
"""
    spec, accepted = inputs('agree', {'B': accept}, ['parent'])
    run(compiler, 'DC v2 constrained default',
        ['build', '--emit', 'checked-artifacts', '--no-incremental', '--verify-artifacts',
         '--steps', installed, spec, '-o', accepted])
    for suffix in ('.mlfci', '.mlfco'):
        require(accepted.with_suffix(suffix).stat().st_size > 0, f'missing {accepted}{suffix}')
    print('PASS inherited DC v2 constrained default on synonym instance')

    # The heads are disjoint on the result, so ordinary overlap cannot reject this pair.
    disagree = LIBERAL + b + 'type Input = Key\ninstance Convert Input Int where { convert x = x }\n'
    spec, rejected = inputs('disagree', {'B': disagree}, ['parent'])
    run(compiler, 'DC v2 synonym determinant conflict',
        ['build', '--emit', 'checked-artifacts', '--no-incremental', '--verify-artifacts',
         '--steps', installed, spec, '-o', rejected], error=CONFLICT)
    require(not rejected.with_suffix('.mlfci').exists()
            and not rejected.with_suffix('.mlfco').exists(),
            'conflicting synonym instance was published')
    print('PASS rejected DC v2 synonym determinant conflict')

    alpha = build('alpha', {'A': parent_source})
    require(len(alpha[0]) == 1, 'missing defining class')
    norm = """module N where
import MLF.Primitive
class Three a b c | b a a -> c c, a -> b, a b -> c
"""
    table = build('normal', {'N': norm})[0]
    require(len(table) == 1, 'missing canonical table')

    def indices(*xs):
        return wire.sequence([('int', x) for x in xs])

    def pair(left, right):
        return wire.node(2, left, right)

    require(wire.fields(table[0], 2, 2)[1] == wire.sequence([
        pair(indices(0), indices(1)), pair(indices(0, 1), indices(2))]),
        'dependency normalization or numeric ordering changed')
    (root / 'A.emlf').unlink()
    cold = build('bravo', {'B': b}, ['alpha'], groups=(1, 0))
    result(cold, 'answer', 'Bool')
    require(not cold[0], 'imported class acquired a second declaration')
    warm = build('bravo', {'B': b}, ['alpha'], groups=(0, 1))
    require(cold == warm, 'warm checked interface changed')
    conflict = b + 'instance Convert Int Int where { convert = \\x -> x }\n'
    build('conflict', {'B': conflict}, ['alpha'], error=CONFLICT)
    facade = 'module Facade (Convert(..)) where\nimport A\n'
    require(not build('reexport', {'Facade': facade}, ['alpha'])[0], 're-export copied the dependency')
    build('alpha', {'A': parent_source.replace(' | a -> b', '')})
    changed = build('bravo', {'B': b}, ['alpha'], groups=(1, 0))
    require(changed[2]['alpha/1.0.0/library'] != warm[2]['alpha/1.0.0/library']
            and changed[1] != warm[1], 'dependency-only edit did not invalidate consumer')
    hidden = build('hidden', {'A': a.replace('Convert(..), ', '')})
    require(len(hidden[0]) == 1, 'private class lost its dependency')
    result(build('user', {'B': b}, ['hidden']), 'answer', 'Bool')
    result(build('same', {'A': a, 'B': b}), 'answer', 'Bool')
    z = a.replace('module A', 'module Z').replace('Convert Int Bool', 'Convert Int Int').replace('True', 'x')
    both = b.replace('import A', 'import qualified A\nimport qualified Z').replace('via', 'A.via')
    two = build('sameleaf', {'A': a, 'Z': z, 'B': both + 'answer2 = Z.via 42\n'})
    require(len(two[0]) == 2, 'collapsed two class owners')
    result(two, 'answer', 'Bool')
    result(two, 'answer2', 'Int')

    lift = LIBERAL + r"""module L where
import MLF.Primitive
class State a b | b -> a where { load :: b -> a }
data T a = T a
instance State Int Bool where { load = \x -> 42 }
instance State a b => State a (T b) where { load (T x) = load x }
"""
    consume = """module Y where
import MLF.Primitive
import L
answer = load (T True)
"""
    local = consume + """data W b = W b
instance State a b => State a (W b) where { load (W x) = load x }
"""
    build('lift', {'L': lift})
    (root / 'L.emlf').unlink()
    result(build('use', {'Y': consume}, ['lift']), 'answer', 'Int')
    build('reject', {'Y': local}, ['lift'], error=COVERAGE)
    result(build('together', {'L': lift, 'Y': consume}), 'answer', 'Int')
    build('leak', {'L': lift, 'Y': local}, error=COVERAGE)
    alias_local = local.replace('load (T True)', 'load (W True)').replace(
        'instance State a b => State a (W b)', 'type Wrap t = W t\ninstance State a b => State a (Wrap b)')
    build('aliasleak', {'Y': alias_local, 'L': lift}, error=COVERAGE)
    build('aliasstrict', {'Y': alias_local}, ['lift'], error=COVERAGE)
    result(build('aliasliberal', {'Y': LIBERAL + alias_local}, ['lift']), 'answer', 'Int')

    eleven = """module Eleven where
import MLF.Primitive
class Eleven a b c d e f g h i j k | k -> b, c -> k b, -> b
"""
    wide = build('eleven', {'Eleven': eleven})[0]
    require(len(wide) == 1 and wire.fields(wide[0], 2, 2)[1] == wire.sequence([
        pair(indices(), indices(1)), pair(indices(2), indices(1, 10)), pair(indices(10), indices(1))]),
        'class dependency rows must use numeric index order')
    mixed = lift.replace('instance State a b', 'data Marker = Marker deriving (Eq)\ninstance State a b')
    strict = consume + 'data Other = Other deriving (Eq)\n'
    result(build('mixed', {'L': mixed, 'Y': strict}), 'answer', 'Int')
    result(build('reversed', {'Y': strict, 'L': mixed}), 'answer', 'Int')
    build('adjacent', {'Y': local, 'L': mixed}, error=COVERAGE)
    result(build('both-liberal', {'Y': LIBERAL + local, 'L': mixed}), 'answer', 'Int')

    # Each predicate fits at depth 11, even though their sum is 8193.
    # Successful discharge must actually remove the unsigned slot.
    def contract(depth):
        ty = 'Int'
        for _ in range(depth):
            ty = '(Pair ' + ty + ' ' + ty + ')'
        return """module Volume (answer) where
import MLF.Primitive
data Box a = Box a
data Pair a b = Pair a b
class C a where { value :: a -> Bool }
instance C a => C (Box a) where { value = panic "box" }
instance C (Pair a b) where { value = panic "pair" }
answer = value (panic "argument" :: Box """ + ty + ')\n'

    result(build('volume', {'Volume': contract(11)}), 'answer', 'Bool')
    build('oversized', {'Volume': contract(12)}, error='dictionary resolution reduction stack overflow:')
    require(not (root / 'oversized.mlfci').exists(), 'oversized unsigned contract was published')
    for depth in (11, 12):
        label = 'direct-volume-' + str(depth)
        spec, prefix = inputs(label, {'Volume': contract(depth)})
        run(compiler, label, ['build', '--emit', 'checked', '--no-incremental', spec, '-o', prefix],
            'dictionary resolution reduction stack overflow:' if depth == 12 else None)
        require(prefix.with_suffix('.mlfci').exists() == (depth == 11),
                'incorrect direct publication for ' + label)
        print('PASS direct unsigned', depth)
    divergent = LIBERAL + """module Divergent (answer) where
import MLF.Primitive
class Loop a where { loop :: a -> Bool }
instance Loop [a] => Loop a where { loop = panic "loop" }
answer = loop 42
"""
    build('divergent', {'Divergent': divergent}, error='dictionary resolution reduction stack overflow:')
    require(not (root / 'divergent.mlfci').exists(), 'divergent unsigned contract was published')
    # The list instance improves b via a -> b but cannot supply the final
    # dictionary: D forces t = Box b. Both declaration orders must work.
    box = 'instance C (Box Bool) Int Bool'
    lists = 'instance forall x. C [x] Int Bool'
    for order, first, second in [('box', box, lists), ('list', lists, box)]:
        source = LIBERAL + f"""module Determine (answer) where
import MLF.Primitive
data Box a = Box a
class C t a b | a -> b
{first}
{second}
class D b t | b -> t
instance D x (Box x)
class Out a c | a -> c where {{ out :: a -> c }}
instance (C t a b, D b t) => Out [a] Int where {{ out _ = 42 }}
answer = out [42]
"""
        result(build('determine-' + order, {'Determine': source}), 'answer', 'Int')

    # A deferred method reaches a later instance via an unsigned helper.
    # Removing the provider must replay the original missing-instance error.
    api = """module API where
import MLF.Primitive
class First a where { first :: a -> Int }
class Second a where { second :: a -> Int }
data Subject = Subject
"""
    impl = """module Impl where
import MLF.Primitive
import API
helper x = second x
instance First Subject where { first x = helper x }
"""
    consumer = """module Use (answer) where
import MLF.Primitive
import API
import Impl ()
answer = first Subject
"""
    modules = {'API': api, 'Impl': impl, 'Use': consumer}
    provider = 'instance Second Subject where { second _ = 42 }\n'
    result(build('later-provider', dict(modules, Impl=impl + provider)), 'answer', 'Int')
    build('missing-provider', modules, error='API.Second API.Subject')

    picks = """module Pick (answer) where
import MLF.Primitive
data A = A
data B = B
class Pick a where { choose :: a -> Int }
instance Pick A where { choose _ = 0 }
instance Pick B where { choose _ = 1 }
class Give a where { give :: a }
instance Give A where { give = A }
instance Give B where { give = B }
answer :: Int
"""
    build('ambiguous-choice', {'Pick': picks + 'answer = choose give\n'}, error='ambiguous uses')
    # The local choice has an incompatible domain with either instance.
    shadow = 'answer = let { choose x = 42 } in choose True\n'
    result(build('local-choice', {'Pick': picks + shadow}), 'answer', 'Int')

    # Verify first-error precedence through the file/module compilation path too.
    build('first-error-cross-method-crate', {'Cross': """module Cross (answer) where
import MLF.Primitive
data Box a = Box a
class C a b where
  bad :: a -> b -> Box
  later :: a -> Int
answer = 42
"""}, error='invalid type constructor arity:')
    build('first-error-data-header-crate', {'DataErr': """module DataErr (answer) where
import MLF.Primitive
data Box a = Box a
data Bad = Bad Box
class C a b where
  f :: a -> Int
answer = 42
"""}, error='constructor field must have kind *')
    build('first-error-same-method-crate', {'SameErr': """module SameErr (answer) where
import MLF.Primitive
data Box a = Box a
class C a b where
  f :: a -> Box
answer = 42
"""}, error='ambiguous class method')


def main():
    parser = argparse.ArgumentParser()
    parser.add_argument('--compiler', type=Path)
    parser.add_argument('--build-receipt', type=Path)
    parser.add_argument('--output', type=Path)
    parser.add_argument('--inventory', action='store_true')
    args = parser.parse_args()
    cases = expression_cases()
    labels = [row[0] for row in cases] + ['checked-crates']
    require(len(set(labels)) == len(labels), 'duplicate dependency case')
    if args.inventory:
        print(inventory_json(PREFIX, labels))
        return
    selected = select(PREFIX, labels)
    record = {'kind': 'functional-dependencies', 'complete': False, 'commands': []}
    if selected:
        record.update(scope='focused', selected_ids=[identity(PREFIX, selected)])
    if args.output:
        args.output.mkdir(parents=True, exist_ok=False)

    def save():
        if args.output:
            temp = args.output / 'receipt.json.tmp'
            temp.write_text(json.dumps(record, indent=2) + '\n')
            temp.replace(args.output / 'receipt.json')

    if args.build_receipt:
        require(args.output and not args.compiler, 'use --build-receipt with --output only')
        save()
        receipt = args.build_receipt.resolve(strict=True)
        producer = authenticate_build(receipt, receipt.parent / 'bin')
        require(producer['optimization'] == '2', 'functional dependencies require O2')
        compiler = receipt.parent / 'bin/emlf'
        record.update(producer_receipt_sha256=sha(receipt), compiler=producer['outputs']['emlf'])
    elif args.compiler and not args.output:
        compiler = args.compiler.resolve(strict=True)
    else:
        parser.error('pass --build-receipt and --output, or --compiler for a local run')

    def start(label):
        row = {'label': label, 'complete': False}
        record['commands'].append(row)
        save()
        return row

    for label, source, expected, error, pattern, action in cases:
        if selected and label != selected:
            continue
        row = start(label)
        actual = run(compiler, label, [action, '--expr', source], error)
        if error is None:
            ok = re.fullmatch(pattern, actual) if pattern else actual == expected
            require(ok, f'{label} expected {pattern or expected}, got {actual}')
        print('PASS expression', label, error or actual)
        row.update(complete=True, observation=error or actual)
    if selected in (None, 'checked-crates'):
        row = start('checked-crates')
        with tempfile.TemporaryDirectory() as root:
            crates(compiler, Path(root))
        row.update(complete=True)
    record['complete'] = True
    save()
    print('PASS functional dependencies, lexical instance permissions and warm interfaces')


if __name__ == '__main__':
    main()
