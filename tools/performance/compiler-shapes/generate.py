"""Deterministic, identical shared-Haskell programs with independent IO oracles."""
from pathlib import Path
import hashlib
import json

import data_shapes
import rank_shapes

REGISTRY = json.loads(Path(__file__).with_name('matrix.json').read_text())
HEADER = '''-- mlf:syntax shared-haskell-v1
{-# LANGUAGE NoImplicitPrelude, NoMonomorphismRestriction, RankNTypes,
             KindSignatures, FlexibleContexts, FlexibleInstances,
             MultiParamTypeClasses, OverloadedStrings #-}
module Main (main) where {
import MLF.Primitive;
'''
MAIN = r'''
main :: IO ();
main = ioBind (getArg 0) (\text -> printInt (entry (readInt text)))
}
'''
FAMILIES = tuple(name for name in REGISTRY['families'] if name != 'baseline')


def balanced(expressions, combine):
    if len(expressions) == 1:
        return expressions[0]
    half = len(expressions) // 2
    return combine(balanced(expressions[:half], combine), balanced(expressions[half:], combine))


def tag_selector(lo, hi):
    """Pick a tag with logarithmic expression depth; bounds are inclusive."""
    if lo == hi:
        return f'Tag{lo}'
    mid = (lo + hi + 1) // 2
    return f'if ltInt x {mid} then ({tag_selector(lo, mid-1)}) else ({tag_selector(mid, hi)})'


def packet_declarations(n):
    declarations = '''data Packet = Missing | Payload Int Int;
packet x = if eqInt x 0 then Missing else Payload (addInt x 3) (subInt 3 x);
'''
    for i in range(n):
        declarations += (f'probe{i} :: Packet -> Int;\n'
                         f'probe{i} packet = case packet of {{ Missing -> {i}; Payload left right -> '
                         f'if ltInt left {i} then addInt left {i} else subInt right {i} }};\n')
    return declarations


def local_recursive_checks(n):
    count = max(n, 1)
    helpers = []
    for i in range(count):
        following = (i + 1) % count
        helpers.append(f"""visit{i} term = let {{
  both a b = do {{ l <- visit{following} a; r <- visit{following} b; return (addInt l r) }};
  fallback a b = case visit{following} a of {{ Good value -> Good value; Refused -> do {{ value <- visit{following} b; return (addInt value {i}) }} }}
}} in case term of {{
  Leaf x -> Good (addInt x {i}); Pair a b -> both a b; Choice a b -> fallback a b; Absent -> Refused
}}""")
    return HEADER + '''data Subject = Leaf Int | Pair Subject Subject | Choice Subject Subject | Absent;
data Check a = Refused | Good a;
instance Functor Check where { fmap f value = case value of { Refused -> Refused; Good x -> Good (f x) } };
instance Applicative Check where { pure = Good; (<*>) vf vx = case vf of { Refused -> Refused; Good f -> fmap f vx } };
instance Monad Check where { (>>=) action next = case action of { Refused -> Refused; Good x -> next x } };
wrap k subject = if ltInt k 1 then subject else Choice Absent (wrap (subInt k 1) subject);
walk subject = let {
''' + ';\n'.join(helpers) + '''
} in visit0 subject;
entry x = case walk (wrap ''' + str(n) + ''' (Pair (Choice Absent (Leaf x)) (Pair (Leaf 4) (Leaf 7)))) of {
  Refused -> 0; Good value -> value
};
''' + MAIN


def polymorphic_instance_helpers(n):
    declarations = []
    terms = []
    for i in range(n):
        declarations.append(f'''data Cell{i} a = Empty{i} | Filled{i} a;
chain{i} :: forall a b. Cell{i} a -> (a -> Cell{i} b) -> Cell{i} b;
chain{i} value next = case value of {{ Empty{i} -> Empty{i}; Filled{i} item -> next item }};
instance Functor Cell{i} where {{
  fmap f value = chain{i} value (\\item -> Filled{i} (f item))
}};
instance Applicative Cell{i} where {{
  pure = Filled{i};
  (<*>) action value = chain{i} action (\\f -> chain{i} value (\\item -> Filled{i} (f item)))
}};
instance Monad Cell{i} where {{ (>>=) = chain{i} }};
step{i} :: Int -> Int;
step{i} x = case Filled{i} x >>= (\\item -> fmap (addInt {i+1}) (Filled{i} item)) of {{
  Empty{i} -> 0; Filled{i} answer -> answer
}};
''')
        terms.append(f'(step{i} x)')
    expr = balanced(terms, lambda a, b: f'(addInt {a} {b})') if terms else '0'
    return HEADER + ''.join(declarations) + f'entry :: Int -> Int;\nentry x = {expr};\n' + MAIN


def program(family, n):
    """Generate one shared module with a runtime input at its IO entry."""
    if family == 'baseline':
        declarations, expression = '', 'x'
    elif family == 'shared_profile_comments':
        declarations, expression = '{- source comment -}\n' * n, 'x'
    elif family == 'imported_closed_functions':
        return HEADER + 'import ImportedSteps;\nentry :: Int -> Int;\nentry x = runSteps x;\n' + MAIN
    elif family == 'imported_instruction_index':
        return HEADER + ('import qualified InstructionIndex as I;\n'
                         'entry :: Int -> Int;\n'
                         'entry x = I.fetch (I.Cell 17 (I.Cell 43 (I.Cell 97 I.Stop))) x;\n') + MAIN
    elif family == 'imported_predicates':
        return HEADER + 'import Searches;\nentry :: Int -> Int;\nentry x = hits x;\n' + MAIN
    elif family == 'imported_primitive_functions':
        return HEADER + 'import Accumulators;\nentry :: Int -> Int;\nentry x = total x;\n' + MAIN
    elif family == 'partial_recursive_alias':
        declarations = '''data Tree = Leaf Int | Fork Tree Tree;
tree :: Int -> Tree;
tree n = if ltInt n 1 then Leaf 0 else
  let { child = tree (subInt n 1) } in Fork child child;
'''
        for i in range(n):
            declarations += (f'probe{i} :: Int -> Tree -> Bool;\n'
                             f'probe{i} key t = let {{ visit = probe{i} key }} in case t of {{ '
                             f'Leaf x -> eqInt key (addInt x {i}); '
                             'Fork l r -> if visit l then True else visit r };\n')
        calls = [f'(if probe{i} x root then 1 else 0)' for i in range(n)]
        total = balanced(calls, lambda a, b: f'(addInt {a} {b})') if calls else '0'
        expression = f'let {{ root = tree 11 }} in {total}'
    elif family == 'call_live_workers':
        # The return arm bypasses the call. On the other arm seven operands
        # survive the recursive worker, followed by division and a variable shift.
        declarations = '''walk :: Int -> Int -> Int;
walk k value = if ltInt k 1 then value else walk (subInt k 1) (addInt value 3);
'''
        args = ' '.join(f'(addInt k {j})' for j in range(1, 9))
        calls = []
        for i in range(n):
            declarations += (f'hold{i} :: ' + 'Int -> ' * 9 + 'Int;\n'
                             f'hold{i} k a b c d e f g h = if ltInt k 0 then subInt a {i} else '
                             'addInt (remInt (walk k a) 13) (addInt (shiftLInt b (andInt k 3)) '
                             f'(addInt c (addInt d (addInt e (addInt f (addInt g (addInt h {i})))))));\n')
            calls.append(f'(hold{i} k {args})')
        total = balanced(calls, lambda a, b: f'(addInt {a} {b})') if calls else '0'
        expression = f'let {{ k = remInt x 17 }} in {total}'
    elif family == 'ordinary_monadic_fold':
        # Keep the method call and continuation in the generic source worker.
        # An action returns its current input, avoiding a deferred numeric sum.
        declarations = r"""
data Check a = Stop Int | Good a;
instance Functor Check where {
  fmap f action = case action of { Stop e -> Stop e; Good x -> Good (f x) }
};
instance Applicative Check where {
  pure = Good;
  (<*>) action value = case action of { Stop e -> Stop e; Good f -> fmap f value }
};
instance Monad Check where {
  (>>=) action next = case action of { Stop e -> Stop e; Good x -> next x }
};
foldM :: forall (m :: (* -> *)) a b. Monad m => (a -> b -> m a) -> a -> [b] -> m a;
foldM f acc xs = case xs of {
  [] -> return acc;
  y : ys -> f acc y >>= (\z -> foldM f z ys)
};
countdown n = if n <= 0 then [] else n : countdown (n - 1);
step stop _ y = if y == stop then Stop y else Good y;
"""
        expression = (f'case foldM (step x) 0 (countdown {n}) of '
                      '{ Stop y -> 0 - y; Good y -> y }')
    elif family == 'tail_forwarding_import':
        return HEADER + 'import ForwardWalk;\nentry :: Int -> Int;\nentry x = runWalks x;\n' + MAIN
    elif family == 'qualified_constructor_kinds':
        declarations, terms = [], []
        for i in range(n):
            name = f'QualifiedConstructorWithAnExplicitModuleAndDeclarationIdentityNumber{i}'
            declarations.append(f'data {name} a = Pack{i} a;\n'
                                f'unpack{i} :: {name} Int -> Int;\n'
                                f'unpack{i} (Pack{i} v) = addInt v {i};\n')
            terms.append(f'(unpack{i} (Pack{i} x))')
        declarations = ''.join(declarations)
        expression = balanced(terms, lambda a, b: f'(addInt {a} {b})') if terms else '0'
    elif family == 'constructor_alias_spine':
        declarations = '''data Box = Box Int;
data Seed = SeedValue Int | SeedPair Seed Seed;
open (Box x) = x;
measure tree = case tree of {
  SeedValue value -> value;
  SeedPair left right -> addInt (measure left) (measure right)
};
seedStep n tree = if ltInt n 1 then measure tree
  else seedStep (subInt n 1) (SeedPair (SeedValue 1) tree);
alias0 x = seedStep 2 (SeedValue x);
'''
        for i in range(1, n + 1):
            if i % 7:
                declarations += f'alias{i} = alias{i-1};\n'
            else:
                declarations += (f'alias{i} x = let {{ saved = alias{i-1}; '
                                 'wrap x = Box (saved x) } in open (wrap (addInt x 2));\n')
        expression = f'alias{n} x'
    elif family == 'distinct_string_rows':
        rows = ''.join(f'  ["option{i}", "value{i}"] -> {i + 1};\n' for i in range(n))
        declarations = ('pick :: [String] -> Int;\npick args = case args of {\n'
                        + rows + '  _ -> 23\n};\n')
        expression = 'pick ["missing", "value0"]'
        if n:
            expression = ('if ltInt x 0 then pick ["option0", "wrong"] else let { '
                          f'i = remInt x {n}; suffix = showInt i '
                          '} in pick [concatString "option" suffix, concatString "value" suffix]')
    elif family == 'nested_string_fallthrough':
        # Once the second list field fails, both failure paths have exactly
        # the same remaining rows. Only the suffix grows with n.
        suffix = ''.join(f'  ("option{i}":_) -> {i};\n' for i in range(n))
        declarations = ('pick :: [String] -> Int;\npick args = case args of {\n'
                        '  ["select", "strict"] -> 17;\n' + suffix + '  _ -> 23\n};\n')
        key = f'concatString "option" (showInt (remInt x {n}))' if n else '"unknown"'
        expression = ('if ltInt x 0 then pick ["select", "other"] else '
                      f'if eqInt x 0 then pick ["select", "strict"] else pick [{key}, "other"]')
    elif family == 'local_worker_demand_chain':
        # Only step0 tests its argument. The back edge keeps the local workers
        # mutually recursive while the demanded argument propagates up the chain.
        workers = [f'step0 v = if ltInt v 0 then step{n} 0 else addInt v 1']
        workers.extend(f'step{i} v = addInt (step{i-1} v) {i}' for i in range(1, n+1))
        declarations = ''
        expression = 'let { ' + ';\n'.join(workers) + f' }} in step{n} x'
    elif family == 'managed_signature_spans':
        declarations = '''hasSignatureFrame :: String -> Bool;
hasSignatureFrame text = let {
  marker = "an expression type signature,";
  width = stringLength marker;
  limit = subInt (stringLength text) width;
  search i = if ltInt limit i then False else if eqString (stringSlice text i width) marker
    then True else search (addInt i 1)
} in search 0;
observed :: HasCallStack => Int -> Int;
observed v = if hasSignatureFrame (textFromChars (prettyCallStack callStack))
  then v else panic "missing expression signature frame";
'''
        # Each successful result witnesses the managed signature's own frame.
        sites = [f'(observed :: HasCallStack => Int -> Int) (addInt x {i})'
                 for i in range(1, n+1)]
        expression = balanced(sites, lambda a, b: f'addInt ({a}) ({b})') if sites else 'x'
    elif family == 'ordered_worker_demands':
        if not n:
            declarations, expression = '', 'x'
        else:
            arguments = [f'a{i}' for i in range(1, n+1)]
            body = arguments[0]
            for argument in arguments[1:]:
                body = f'addInt ({body}) {argument}'
            signature = ' -> '.join(['Int'] * (n+1))
            declarations = f'sumMany :: {signature};\nsumMany {" ".join(arguments)} = {body};\n'
            before = ' '.join(f'(addInt x {i})' for i in range(1, n+1))
            after = ' '.join(f'(subInt x {i})' for i in range(1, n+1))
            expression = f'if ltInt x 0 then sumMany {before} else sumMany {after}'
    elif family == 'parenthesized_operator_sites':
        # Prefix operator references retain exact token spans; later source
        # suffixes grow with n. Every operand is also observed at runtime.
        declarations = 'f0 :: Int -> Int;\nf0 x = x;\n'
        declarations += ''.join(f'f{i} :: Int -> Int;\nf{i} x = (+) (f{i-1} x) 1;\n'
                                for i in range(1, n + 1))
        expression = f'f{n} x'
    elif family == 'sparse_pattern_binders':
        # Traversals repeatedly collect the bound fields of a constructor
        # pattern. The unused fields must remain lazy even in an active arm.
        declarations = (
            'data Packet = Skip Int Int Int Int | Even Int Int Int Int | Odd Int Int Int Int;\n'
            'packet :: Int -> Packet;\n'
            'packet x = let { unused = panic "unused packet field" } in '
            'if ltInt x 0 then Even x unused (addInt x 3) unused else '
            'if ltInt 0 x then Odd unused x unused (subInt x 5) else '
            'Skip unused unused unused unused;\n')
        scores = []
        for i in range(1, n + 1):
            declarations += (
                f'score{i} :: Packet -> Int;\n'
                f'score{i} p = case p of {{ Skip _ _ _ _ -> {i}; '
                f'Even lo _ hi _ -> addInt (mulInt {i} lo) hi; '
                f'Odd _ lo _ hi -> subInt (mulInt {i} hi) lo }};\n')
            scores.append(f'score{i} shared')
        total = balanced(scores, lambda a, b: f'addInt ({a}) ({b})') if scores else '0'
        expression = f'let {{ shared = packet x }} in addInt x ({total})'
    elif family == 'wide_pattern_rows':
        # A wildcard and as-pattern prefix must retain left-to-right Fresh
        # allocation, while the final Bool column selects between two rows.
        if not n:
            declarations, expression = '', 'x'
        else:
            patterns = [f'v{i}@_' if i % 2 == 0 else '_' for i in range(n)]
            values = [f'(addInt x {i+1})' for i in range(n)]
            observed = [f'mulInt v{i} {i+1}' for i in range(n) if i % 2 == 0]
            total = balanced(observed, lambda a, b: f'addInt ({a}) ({b})')
            signature = ' -> '.join(['Int'] * n + ['Bool', 'Int'])
            prefix = ' '.join(patterns)
            declarations = (f'row :: {signature};\n'
                            f'row {prefix} True = {total};\n'
                            f'row {prefix} False = subInt 0 ({total});\n')
            expression = f'row {" ".join(values)} (ltInt x 0)'
    elif family == 'recursive_checker_alternatives' and n:
        constructors = ''.join(f' | Form{i} Term Term' for i in range(n))
        arms = ';\n'.join(
            f'  Form{i} left right -> do {{ value <- infer left; check value right; return (addInt value {i+1}) }}'
            for i in range(n))
        def select(lo, hi):
            if lo == hi:
                return f'Form{lo}'
            mid = (lo + hi + 1) // 2
            return f'(if ltInt x {mid} then {select(lo, mid-1)} else {select(mid, hi)})'
        declarations = f"""data Term = Lit Int | Reject{constructors};
data Check a = Failed | OK a;
instance Functor Check where {{ fmap f v = case v of {{ Failed -> Failed; OK x -> OK (f x) }} }};
instance Applicative Check where {{ pure = OK; (<*>) f v = case f of {{ Failed -> Failed; OK g -> fmap g v }} }};
instance Monad Check where {{ (>>=) v k = case v of {{ Failed -> Failed; OK x -> k x }} }};
infer :: Term -> Check Int;
infer term = case term of {{
  Lit v -> OK v;
  Reject -> Failed;
{arms}
}};
check :: Int -> Term -> Check ();
check wanted term = do {{ actual <- infer term; if eqInt actual wanted then OK () else Failed }};
choose x = {select(0, n-1)};
"""
        expression = ('case infer (choose x (Lit x) (if ltInt x 0 then Reject else Lit x)) of '
                      '{ Failed -> 0; OK value -> value }')
    elif family == 'recursive_checker_alternatives':
        declarations, expression = '', 'x'
    elif family == 'guarded_boxed_results':
        declarations = """data Part = Below Int | Above Int;
value :: Part -> Int;
value part = case part of { Below y -> y; Above y -> y };
"""
        terms = []
        for i in range(n):
            declarations += (f'pick{i} :: Int -> Part;\n'
                             f'pick{i} v = if ltInt v {i} then Below (subInt v {i}) '
                             f'else Above (addInt v {i});\n')
            terms.append(f'(value (pick{i} x))')
        expression = balanced(terms, lambda a, b: f'(addInt {a} {b})') if terms else '0'
    elif family == 'recursive_worker_callbacks':
        declarations = """data Job = Job (Int -> Int);
runJob (Job callback) value = callback value;
walk depth value = if ltInt depth 1 then value else walk (subInt depth 1) (addInt value 1);
"""
        terms = []
        for i in range(n):
            declarations += (f'make{i} seed = let {{ apply value = walk {i + 1} (addInt seed value) }} '
                             f'in Job apply;\n')
            terms.append(f'(runJob (make{i} x) {i})')
        expression = balanced(terms, lambda a, b: f'(addInt {a} {b})') if terms else 'x'
    elif family == 'utf8_word_order':
        declarations = (
            'score :: Int -> Int -> String -> String -> Int;\n'
            'score x i a b = mulInt i (if ltInt x i then compareString b a else compareString a b);\n')
        terms = []
        for i in range(n):
            # Vary the first different byte across both words and later iterations.
            # The next byte and padding favor the opposite ordering.
            prefix = 'p' * (i % 16 + 64 * ((i // 16) % 4))
            a, b = ('zλzzzzzzz', 'λ00000000') if i % 2 else ('Azzzzzzzz', 'B00000000')
            terms.append(f'(score x {i+1} "{prefix}{a}{i}" "{prefix}{b}{i}")')
        expression = balanced(terms, lambda a, b: f'(addInt {a} {b})') if terms else '0'
    elif family == 'overlapping_string_rows':
        rows = ''.join(f'["emit", "mode{i}"] -> {i + 1}; ' for i in range(n))
        declarations = ('dispatch :: [String] -> Int;\n'
                        f'dispatch args = case args of {{ {rows}_ -> 0 }};\n')
        expression = 'dispatch ["emit", concatString "mode" (showInt x)]'
    elif family == 'literal_char_spines':
        fragments = ['', 'abc', 'λ', '中😀', 'xyz' * 10 + 'aλ', 'xyz' * 11]
        declarations = (
            'total :: [Char] -> Int;\n'
            'total xs = case xs of { [] -> 0; c : rest -> addInt (charCode c) (total rest) };\n')
        terms = []
        for i in range(n):
            text = json.dumps(fragments[i % 6], ensure_ascii=False)
            declarations += (f'worker{i} :: Int -> Int;\n'
                             f'worker{i} v = if ltInt v {i} then {i} else total (textToChars {text});\n')
            terms.append(f'(worker{i} x)')
        expression = balanced(terms, lambda a, b: f'(addInt {a} {b})') if terms else '0'
    elif family == 'overloaded_literal_chunks':
        chunks = [f'"{chr(65 + i % 26)}"' for i in range(n)] + ['"!"']
        declarations = ('message :: String;\n'
                        'message = concatStringList [' + ','.join(chunks) + '];\n')
        expression = ('let { size = stringLength message; '
                      'at = if ltInt x 0 then subInt size 1 else remInt x size } in '
                      'addInt (mulInt size 257) (stringCodeAt message at)')
    elif family == 'shared_list_spines':
        # A fixed chain of list builders is inlined into an already strict
        # spine. Vary recursion depth at runtime so the two calls traverse
        # first a suspended tail and then the same memoized list.
        declarations = ('depth0 :: Int -> Int;\ndepth0 _ = 0;\n'
                        'piecesAt :: Int -> Int -> [String];\n'
                        'piecesAt i v = if ltInt i 1 then [showInt v] else '
                        '(if ltInt v i then "A" else "界") : piecesAt (subInt i 1) v;\n')
        for i in range(1, n + 1):
            declarations += (f'depth{i} :: Int -> Int;\n'
                             f'depth{i} v = addInt (if ltInt v {i} then 1 else 2) (depth{i-1} v);\n')
        expression = (f'let {{ depth = depth{n} x; pieces = piecesAt depth x; '
                      'first = concatStringList pieces; second = concatStringList ("!" : pieces); '
                      'at = if ltInt x 0 then depth else remInt x (addInt depth 1) } in '
                      'addInt (mulInt (addInt (stringLength first) (stringLength second)) 257) '
                      '(addInt (stringCodeAt first at) (stringCodeAt second (addInt at 1)))')
    elif family == 'shared_string_suffixes':
        # Both branches retain a heap-backed suffix. Inspect the earlier
        # branch again after observing the lengths of both results.
        def prepend(piece):
            return f'(concatString "{piece}" ' * n + 'suffix' + ')' * n
        declarations = ''
        last = max(0, n - 1)
        expression = (f'let {{ suffix = concatString (showInt x) "{"q" * 260}"; '
                      f'left = {prepend("A")}; right = {prepend("界")}; '
                      'width = addInt (stringLength left) (stringLength right) } in '
                      'addInt (mulInt width 257) (addInt (stringCodeAt suffix 0) '
                      f'(addInt (stringCodeAt left {last}) (stringCodeAt right {last})))')
    elif family == 'repeated_interval_boundaries':
        # A literal contributes its scalar and the start of the next interval.
        # Merge all boundaries before dropping duplicates, as in table planning.
        declarations = (
            'merge :: [Int] -> [Int] -> [Int];\n'
            'merge xs ys = case xs of { [] -> ys; a : left -> case ys of {\n'
            '  [] -> xs; b : right -> if ltInt b a then b : merge xs right else a : merge left ys\n'
            '} };\n'
            'rank :: Int -> Int -> Int -> [Int] -> Int;\n'
            'rank x previous total points = case points of {\n'
            '  [] -> total; point : rest -> if ltInt x point then total\n'
            '    else rank x point (if eqInt point previous then total else addInt total 1) rest\n'
            '};\n')
        pairs = ['[0,1114112]'] + [('[126,127]', '[127,128]')[i % 2] for i in range(n)]
        points = balanced(pairs, lambda a, b: f'(merge {a} {b})')
        expression = f'rank x (subInt 0 1) 0 {points}'
    elif family == 'nullable_loop_exits':
        # The first visit to a self-loop schedules both its body and its exit.
        # Re-entry takes the exit immediately, ahead of the pending alternatives.
        declarations = (
            'visit :: Int -> [Int] -> Int -> Int -> Int;\n'
            'visit fresh pending misses ticks = case pending of {\n'
            '  [] -> ticks;\n'
            '  pc : rest -> let { cost = addInt ticks 1; exit = subInt pc 1 } in\n'
            '    if eqInt pc 0 then if eqInt misses 0 then cost\n'
            '      else visit fresh rest (subInt misses 1) cost\n'
            '    else if eqInt pc fresh then visit exit (pc : exit : rest) misses cost\n'
            '    else visit fresh (exit : rest) misses cost\n'
            '};\n')
        expression = f'visit {n} [{n}] x 0'
    elif family == 'reversed_string_slices':
        declarations = (
            'restore :: [String] -> [String] -> [String];\n'
            'restore xs acc = case xs of { [] -> acc; piece : rest -> restore rest (piece : acc) };\n'
            'gather :: String -> Int -> Int -> [String] -> String;\n'
            'gather source i limit pieces = if ltInt i limit then '
            'gather source (addInt i 1) limit ("!" : stringSlice source i 1 : pieces) '
            'else concatStringList (restore pieces ["$"]);\n')
        greek = ('αβ' * ((n + 1) // 2))[:n]
        ascii_text = ('AB' * ((n + 1) // 2))[:n]
        expression = (f'let {{ source = if ltInt x 0 then "{greek}" else "{ascii_text}"; '
                      f'message = gather source 0 {n} []; size = stringLength message; '
                      'at = if ltInt x 0 then 0 else remInt x size } in '
                      'addInt (mulInt size 257) (stringCodeAt message at)')
    elif family == 'module_string_literals' and n:
        common = ['coerce', 'Prelude', 'Bool', 'Dict_' + 'x' * 64]
        def select(start, stop):
            if stop - start == 1:
                kind = start % 5
                text = common[kind] if kind < 4 else 'λ' + 'abcdefghij' * 6 + '𐀀' + str(start)
                return json.dumps(text, ensure_ascii=False)
            middle = (start + stop) // 2
            return f'(if ltInt x {middle} then {select(start, middle)} else {select(middle, stop)})'
        declarations = 'pick :: Int -> String;\npick x = ' + select(0, n) + ';\n'
        expression = ('let { text = pick x; size = stringLength text } in '
                      'addInt (mulInt size 257) (stringCodeAt text (subInt size 1))')
    elif family == 'module_string_literals':
        declarations, expression = '', 'x'
    elif family == 'escaped_string_runs':
        payload = r'plain\65\&7\x3bb\&B\o77\&\"\\\n' * n + '!'
        declarations = f'literal :: String;\nliteral = "{payload}";\n'
        expression = ('let { size = stringLength literal; '
                      'at = if ltInt x 0 then subInt size 1 else remInt x size } in '
                      'addInt (mulInt size 257) (stringCodeAt literal at)')
    elif family == 'mixed_unicode_literal':
        # Positions include both Unicode scalars and both ends of the ASCII run.
        payload = 'λ' + 'abcdefghijklmnop' * n + '界'
        declarations = f'literal :: String;\nliteral = "{payload}";\n'
        expression = ('let { last = subInt (stringLength literal) 1; index = '
                      'if ltInt x 0 then 0 else if eqInt x 0 then last else remInt x last } '
                      'in addInt (stringLength literal) (stringCodeAt literal index)')
    elif family == 'captured_parameter_uses':
        declarations = ''.join(
            f'f{i} x = let {{ y = x }} in addInt y {i+1};\n' for i in range(n))
        calls = [f'(f{i} x)' for i in range(n)]
        expression = balanced(calls, lambda a, b: f'(addInt {a} {b})') if calls else '0'
    elif family in ('flat_functions', 'inferred_functions', 'local_functions', 'dependency_chain', 'inferred_chain'):
        declarations = ''
        for i in range(n):
            if family not in ('inferred_chain', 'inferred_functions'):
                declarations += f'f{i} :: Int -> Int;\n'
            rhs = f'addInt x {i}' if family in ('flat_functions','inferred_functions','local_functions') else ('addInt x 1' if i == 0 else f'f{i-1} (addInt x 1)')
            declarations += f'f{i} x = {rhs};\n'
        expression = (balanced([f'f{i} x' for i in range(n)], lambda a,b:f'addInt ({a}) ({b})')
                      if family in ('flat_functions','inferred_functions','local_functions') else f'f{n-1} x')
        if family == 'local_functions':
            expression = 'let {\n'+declarations+'} in '+expression
            declarations = ''
    elif family == 'demand_forwarding_chain':
        declarations = ('data Box = Box Int; data Wrap = Wrap Int;\n'
                        'class Score a where { score :: a -> Int };\n'
                        'instance Score Box where { score (Box x) = addInt x 1 };\n'
                        'instance Score Wrap where { score (Wrap x) = subInt x 1 };\n')
        chain = ['ref0 value = score value']
        chain.extend(f'ref{i} value = ref{i-1} value' for i in range(1, n+1))
        expression = ('let { ' + ';\n'.join(chain) + ' } in '
                      f'addInt (ref{n} (Box x)) (ref{n} (Wrap x))')
    elif family == 'independent_wide_recursive_groups':
        args = [f'p{i}' for i in range(16)]
        formals = ' '.join(args)
        sum_args = balanced(args, lambda a, b: f'(addInt {a} {b})')
        signature = ' -> '.join(['Int'] * 18)
        workers = []
        for i in range(n):
            for current, peer in [('left', 'right'), ('right', 'left')]:
                workers.append(f'{current}{i} :: {signature};\n'
                               f'{current}{i} fuel {formals} = if ltInt fuel 1 then addInt {sum_args} {i} '
                               f'else {peer}{i} (subInt fuel 1) {formals};\n')
        actuals = ' '.join(f'(addInt x {i})' for i in range(16))
        declarations = ''.join(workers)
        expression = balanced([f'(left{i} 2 {actuals})' for i in range(n)],
                              lambda a, b: f'(addInt {a} {b})') if n else '0'
    elif family == 'class_declaration_reservations':
        declarations = '''data Token = Token Int;
class Score a where { score :: a -> Int };
instance Score Token where { score (Token value) = value };
'''
        names = [f'compilerShapeReservationForIndependentTopLevelPredecessor{i}' for i in range(n)]
        for i, name in enumerate(names):
            declarations += (f'{name} :: Int -> Int;\n'
                             f'{name} x = score (Token (addInt x {i}));\n')
        expression = balanced([f'{name} x' for name in names],
                              lambda a, b: f'addInt ({a}) ({b})')
    elif family == 'forward_nominal_fields':
        # The field head follows every consuming declaration in both source
        # and lexical order. Each pair of fields uses the same final type.
        declarations = ''.join(f'data Cell{i} = Make{i} ZPayload ZPayload;\n' for i in range(n))
        declarations += 'data ZPayload = Payload Int;\n'
        reads = [f'case Make{i} (Payload x) (Payload {i}) of {{ '
                 f'Make{i} (Payload a) (Payload b) -> addInt a b }}' for i in range(n)]
        expression = balanced(reads, lambda a, b: f'addInt ({a}) ({b})') if reads else 'x'
    elif family == 'datatype_validation_fanout':
        declarations = 'data Token = ' + ' | '.join(f'Tag{i} Int' for i in range(n)) + ';\n'
        declarations += ''.join(
            f'probe{i} :: Token -> Int;\n'
            f'probe{i} t = case t of {{ Tag{i} x -> addInt x {i}; _ -> {i} }};\n'
            for i in range(n))
        calls = [f'probe{i} (if ltInt x 0 then Tag{(i+1)%n} x else Tag{i} x)' for i in range(n)]
        expression = balanced(calls, lambda a, b: f'addInt ({a}) ({b})')
    elif family == 'shared_datatype_fragments':
        alternatives = ' | '.join(f'Alternate{i}' for i in range(n))
        rows = [f'data Shared = Primary Int | {alternatives};']
        for i in range(n):
            rows.extend((f'data Local{i} = Local{i} Int;',
                         f'project{i} :: Shared -> Local{i} -> Int;',
                         f'project{i} shared (Local{i} y) = case shared of {{ Primary z -> addInt z y; _ -> y }};'))
        terms = [f'(project{i} shared (Local{i} {i}))' for i in range(n)]
        total = balanced(terms, lambda a, b: f'(addInt {a} {b})')
        rows.append('entry :: Int -> Int;\n'
                    f'entry x = let {{ shared = if ltInt x 0 then Alternate0 else Primary x }} in {total};')
        return HEADER + '\n'.join(rows) + '\n' + MAIN
    elif family == 'boxed_closure_factory':
        declarations = r'''data Box = Absent | Box (Int -> Int);
make :: Int -> Int -> Box;
make left right = Box (\x -> if ltInt x 0 then addInt (mulInt left right) x else addInt (subInt left right) (mulInt x x));
readBox :: Box -> Int -> Int;
readBox box input = case box of { Absent -> subInt 0 input; Box f -> f input };
data Chain = End | More Box Chain;
sumChain :: Int -> Chain -> Int;
sumChain x chain = case chain of { End -> 0; More box rest -> addInt (readBox box x) (sumChain x rest) };
'''
        chain = 'End'
        for i in range(n, 0, -1):
            chain = f'More (make x {i}) ({chain})'
        expression = f'sumChain x ({chain})'
    elif family in ('delayed_packet_fanout', 'retained_packet_dependency'):
        declarations = (packet_declarations(n) if family == 'delayed_packet_fanout'
                        else 'import PacketLibrary;\n')
        terms = [f'(probe{i} payload)' for i in range(n)]
        total = balanced(terms, lambda a, b: f'(addInt {a} {b})')
        return HEADER + declarations + f'entry x = let {{ payload = packet x }} in {total};\n' + MAIN
    elif family == 'wide_thunk_captures':
        declarations = '''data WideRow = WideRow Int Int;
data WideBatch = WideEnd | WideMore WideRow WideBatch;
readRows x batch = case batch of {
  WideEnd -> 0;
  WideMore row rest -> case row of {
    WideRow wide narrow -> addInt (if ltInt x 0 then wide else narrow) (readRows x rest)
  }
};
'''
        for i in range(1, n + 1):
            declarations += (f'make{i} a b c d e f g h = WideRow '
                             f'(addInt {i} (addInt (addInt (mulInt a b) (mulInt c d)) '
                             f'(addInt (mulInt e f) (mulInt g h)))) (subInt a {i});\n')
        args = ' '.join(['x'] + [f'(addInt x {i})' for i in range(1, 8)])
        rows = ''.join(f'WideMore (make{i} {args}) (' for i in range(1, n + 1))
        return HEADER + declarations + f'entry x = readRows x ({rows}WideEnd' + ')' * n + ');\n' + MAIN
    elif family == 'nested_thunk_frames':
        names = [f'f{i}' for i in range(n)]
        weighted = [f'(mulInt {name} {i+1})' for i, name in enumerate(names)]
        total = balanced(weighted, lambda a, b: f'(addInt {a} {b})') if names else '0'
        fields = ' '.join(['Fields', *['Int'] * n])
        pattern = ' '.join(['Fields', *names])
        values = ' '.join(['Fields', *[f'(addInt x {i})' for i in range(n)]])

        def fork(offset, depth, selector):
            if depth == 0:
                return f'(Payload (addInt {offset} {total}))'
            left = fork(offset + 1, depth - 1, selector)
            right = fork(offset + 2, depth - 1, selector)
            return f'(choose {left} {right} (readInt "{selector}"))'

        declarations = f'''data Fields = {fields};
data Payload = Payload Int;
data Pair = Pair Payload Payload;
choose :: Payload -> Payload -> Int -> Payload;
choose yes no flag = if ltInt flag 1 then yes else if ltInt flag 3 then no else choose no yes (subInt flag 3);
build :: Fields -> Pair;
build input = case input of {{ {pattern} -> Pair {fork(10, 2, 0)} {fork(20, 2, 3)} }};
sumPair pair = case pair of {{ Pair l r -> case l of {{ Payload a -> case r of {{ Payload b -> addInt a b }} }} }};
'''
        expression = f'sumPair (build ({values}))'
    elif family == 'overlapping_callback_captures':
        fields = [f'f{i}' for i in range(max(0, 2 * n - 1))]
        prefix = fields[:n]
        suffix = fields[-n:] if n else []

        def child(argument, captures):
            total = balanced([argument, 'arg', *captures], lambda a, b: f'(addInt {a} {b})')
            return f'(\\{argument} -> {total})'

        first = f'Pair {child("p", prefix)} {child("q", suffix)}'
        other = f'Pair {child("p", suffix)} {child("q", prefix)}'
        if fields:
            other = f'seq {fields[n // 2]} ({other})'
        selection = fields[0] if fields else '0'
        shape = ' '.join(['Fields', *['Int'] * len(fields)])
        pattern = ' '.join(['Fields', *fields])
        values = ' '.join(['Fields', *[f'(addInt (mulInt i {j + 1}) {j})' for j in range(len(fields))]])
        declarations = f"""data Fields = {shape};
data Fun = Fun (Int -> Pair); data Pair = Pair (Int -> Int) (Int -> Int);
choose :: (Int -> Pair) -> (Int -> Pair) -> Int -> (Int -> Pair);
choose yes no flag = if ltInt flag 1 then yes else if ltInt flag 3 then no else choose no yes (subInt flag 3);
make :: Fields -> Fun;
make input = case input of {{ {pattern} -> Fun (choose (\\arg -> {first}) (\\arg -> {other}) (remInt {selection} 5)) }};
use :: Fun -> Int -> Int;
use saved v = case saved of {{ Fun outer -> case outer v of {{ Pair left right -> addInt (left 3) (right 7) }} }};
roll :: Int -> Int -> Int;
roll i acc = if ltInt i 1 then acc else let {{
  item = make ({values}); value = addInt (use item i) (use item (addInt i 1)); next = addInt acc value
}} in seq next (roll (subInt i 1) next);
"""
        expression = 'roll (andInt x 15) 0'
    elif family == 'shared_unit_captures':
        cells = ''.join(f'cell{i} = make {i + 1} {i};\n' for i in range(n))
        def shared(names):
            items = [f'(use cell{i})' for i in names]
            return balanced(items, lambda a, b: f'(addInt {a} {b})') if items else '0'
        declarations = '''data Cell = Cell Int Int;
make k a = if eqInt k 0 then Cell a (panic "unused field") else make (subInt k 1) (addInt a 1);
use cell = case cell of { Cell v ignored -> v };
''' + cells + f'''forward k a = if eqInt k 0 then a else backward (subInt k 1) (addInt a {shared(range(n))});
backward k a = if eqInt k 0 then a else forward (subInt k 1) (addInt a {shared(reversed(range(n)))});
'''
        expression = 'forward (addInt 1 (andInt x 31)) x'
    elif family == 'wide_private_and_shared_captures':
        names = [f'a{i}' for i in range(n)]
        fields = ' '.join(['Fields', *['Int'] * n])
        values = ' '.join(['Fields', *[f'(addInt x {i})' for i in range(n)]])
        pattern = ' '.join(['Fields', *names])
        total = balanced(names, lambda a, b: f'(addInt {a} {b})') if names else '0'
        declarations = f'''data Fields = {fields};
data Saved = Saved Int (Int -> Int) Int;
fields steps x = if ltInt 0 steps then fields (subInt steps 1) x else {values};
save input = case input of {{
  {pattern} -> Saved {total} (\\arg -> addInt arg {total}) (panic "unused")
}};
use saved = case saved of {{
  Saved delayed f ignored -> addInt (addInt delayed delayed) (addInt (f 1) (f 2))
}};
'''
        expression = 'use (save (fields (andInt x 1) x))'
    elif family == 'medium_thunk_captures':
        declarations = '''data Row = Row Int Int Int;
data Rows = End | More Row Rows;
sumRows selector rows = case rows of {
  End -> 0;
  More row rest -> case row of {
    Row five six seven -> addInt (if ltInt selector 0 then five else
      if eqInt selector 0 then six else seven) (sumRows selector rest)
  }
};
'''
        for i in range(1, n + 1):
            declarations += (f'make{i} a b c d e f g = Row '
                             f'(addInt {i} (mulInt (addInt a b) (addInt c (mulInt d e)))) '
                             f'(addInt {i} (mulInt (addInt a b) (addInt (mulInt c d) (mulInt e f)))) '
                             f'(addInt {i} (mulInt (addInt a (mulInt b c)) '
                             f'(addInt (mulInt d e) (mulInt f g))));\n')
        args = ' '.join(['x'] + [f'(addInt x {i})' for i in range(1, 7)])
        rows = ''.join(f'More (make{i} {args}) (' for i in range(1, n + 1)) + 'End' + ')' * n
        expression = f'sumRows x ({rows})'
    elif family == 'captured_thunk_fanout':
        declarations = '''data Row = Row Int Int Int Int;
data Batch = End | More Row Batch;
readRow selector row = case row of {
  Row one two three four -> if ltInt selector 0 then addInt one three else addInt two four
};
readBatch selector batch = case batch of {
  End -> 0;
  More row rest -> addInt (readRow selector row) (readBatch selector rest)
};
'''
        for i in range(1, n + 1):
            declarations += (f'make{i} a b c d = Row (mulInt a {i}) (mulInt a b) '
                             '(mulInt c (addInt a b)) (mulInt (addInt a b) (addInt c d));\n')
        rows = ''.join(f'More (make{i} x b c d) (' for i in range(1, n + 1)) + 'End' + ')' * n
        return (HEADER + declarations + 'entry x = let { b = addInt x 3; c = subInt 9 x; d = mulInt 2 x } '
                f'in readBatch x ({rows});\n' + MAIN)
    elif family == 'repeated_ground_dictionary_demands':
        terms = [f'stringLength "{"s" * (i % 4 + 1)}"' for i in range(n)]
        total = balanced(terms, lambda a, b: f'addInt ({a}) ({b})')
        declarations = f'''next :: Int -> Int;
next x = producer x;
producer x = if ltInt x 0 then next (subInt 0 x) else addInt x ({total});
'''
        expression = '''let {
  run z = producer z;
  choose z = if ltInt z 0 then run z else run (addInt z 1)
} in addInt (choose x) (choose (subInt 0 x))'''
        return HEADER + declarations + f'entry x = {expression};\n' + MAIN
    elif family == 'local_dictionary_branch_fanout':
        definitions = ['level0 z = if ltInt z 0 then stringLength "a" else stringLength "bb"']
        for i in range(1, n + 1):
            definitions.append(f'level{i} z = if ltInt z {i} '
                               f'then level{i-1} (addInt z {i}) else level{i-1} (subInt z {i})')
        return (HEADER + 'hotTransaction start = let {\n' + ';\n'.join(definitions)
                + f'\n}} in level{n} start;\nentry x = hotTransaction x;\n' + MAIN)
    elif family in ('recursive_dictionary_forwarding', 'recursive_dictionary_alias',
                    'closed_dictionary_result'):
        declarations = """data Box a = Box Int a;
data Tag a = Tag Int a;
class Step a where { step :: a -> Int };
instance Step (Box a) where { step (Box value ignored) = value };
instance Step (Tag a) where { step (Tag value ignored) = subInt 0 value };
"""
        terms = [f'(step ({"Box" if i % 2 == 0 else "Tag"} (addInt x {i}) x))' for i in range(n)]
        subtotal = balanced(terms, lambda a, b: f'(addInt {a} {b})') if terms else '0'
        if family == 'closed_dictionary_result':
            return HEADER + declarations + f'worker x = {subtotal};\nentry x = addInt x (worker x);\n' + MAIN
        if family == 'recursive_dictionary_alias':
            return (HEADER + declarations
                    + 'first direction fuel x = if ltInt fuel 1 then '
                    + f'addInt (if direction then x else subInt 0 x) {subtotal} else second (subInt fuel 1) x;\n'
                    + 'bridge = first True;\n'
                    + 'second fuel x = if ltInt fuel 1 then bridge 0 (addInt x 1) else bridge (subInt fuel 1) x;\n'
                    + 'entry x = second 2 x;\n' + MAIN)
        return (HEADER + declarations
                + f'first fuel x = if ltInt fuel 1 then addInt x {subtotal} else second (subInt fuel 1) x;\n'
                + 'second fuel x = if ltInt fuel 1 then first 0 (addInt x 1) else first (subInt fuel 1) x;\n'
                + 'entry x = second 2 x;\n' + MAIN)
    elif family in ('repeated_dictionary_arguments', 'bounded_dictionary_arguments'):
        declarations = """data Box = Box Int;
class Pass a where { pass :: a -> a };
instance Pass Box where { pass (Box x) = Box (addInt x 1) };
"""
        if family == 'bounded_dictionary_arguments':
            body = f'callback x{n}'
            for i in reversed(range(n)):
                body = f'case pass (Box x{i}) of {{ Box x{i+1} -> {body} }}'
            return (HEADER + declarations + f'worker callback x0 = {body};\n'
                    + 'entry x = worker (\\y -> y) x;\n' + MAIN)
        calls = '(pass ' * n + 'x' + ')' * n
        return (HEADER + declarations + f'worker x = {calls};\n'
                + 'entry x = case worker (Box x) of { Box y -> y };\n' + MAIN)
    elif family == 'duplicated_type_arguments':
        # Each call shares its value but uses its type in both result slots.
        expression = 'x'
        for _ in range(n):
            expression = f'(duplicate {expression})'
        for _ in range(n):
            expression = f'(left {expression})'
        declarations = ('data Fork a b = ForkValue a b;\n'
                        'duplicate :: forall a. a -> Fork a a;\n'
                        'duplicate x = ForkValue x x;\n'
                        'left :: forall a b. Fork a b -> a;\n'
                        'left (ForkValue x _) = x;\n')
        return HEADER + declarations + f'entry x = {expression};\n' + MAIN
    elif family == 'polymorphic_import_spine':
        parameters = ''.join(f' unused{i}' for i in range(n))
        operands = ''.join(
            f' ({"ltInt" if i % 2 else "addInt"} x {i})' for i in range(n))
        # Inference gives each ignored argument its own type variable. The
        # caller imports that scheme and successively applies its wide arrow.
        declarations = f'keep seed{parameters} = seed;\n'
        return HEADER + declarations + f'entry x = keep x{operands};\n' + MAIN
    elif family == 'polymorphic_import_fanout':
        declarations = ''.join(f'helper{i} x = x;\n' for i in range(n))
        terms = [f'helper{i} (addInt x {i})' for i in range(n)]
        expression = balanced(terms, lambda left, right: f'addInt ({left}) ({right})')
        return HEADER + declarations + f'entry x = {expression};\n' + MAIN
    elif family == 'inferred_poly_chain':
        declarations = 'f0 step y = step y;\n'
        declarations += ''.join(f'f{i} step y = step (f{i-1} step y);\n' for i in range(1, n))
        integer = f'f{n-1} (\\value -> addInt value 1) x'
        boolean = f'f{n-1} (\\value -> if value then False else True) (ltInt x 0)'
        expression = f'if {boolean} then {integer} else subInt 0 ({integer})'
    elif family == 'inferred_poly_functions':
        bodies = ('y = y', 'y z = y', 'f y = f y', 'f g y = f (g y)')
        declarations = ''.join(f'f{i} {bodies[i % 4]};\n' for i in range(n))
        terms = []
        for i in range(n):
            integer, boolean = f'(addInt x {i})', f'(ltInt x {i})'
            def call(value, ignored):
                args = (value, f'{value} {ignored}', f'(\\v -> v) {value}',
                        f'(\\v -> v) (\\v -> v) {value}')[i % 4]
                return f'f{i} {args}'
            integer_call = call(integer, boolean)
            terms.append(f'if {call(boolean, integer)} then {integer_call} else subInt 0 ({integer_call})')
        expression = balanced(terms, lambda a,b:f'addInt ({a}) ({b})')
    elif family == 'nested_worker_applications':
        if n == 0:
            return HEADER + 'entry :: Int -> Int;\nentry x = 0;\n' + MAIN
        rows = [
            'data Tokens = Stop | Token Bool Tokens;',
            'data Jobs = Done | Direct Int Jobs | Saved Int (Int -> Int) Jobs;',
            'makeTokens :: Int -> Bool -> Tokens;',
            'makeTokens n flag = if ltInt n 1 then Stop else Token flag (makeTokens (subInt n 1) (if flag then False else True));',
            'sumJobs :: Int -> Jobs -> Int;',
            'sumJobs q jobs = case jobs of { Done -> 0; Direct value rest -> addInt value (sumJobs q rest);',
            '  Saved value function rest -> addInt (addInt value (mulInt 2 (function q))) (sumJobs q rest) };',
            'score :: Tokens -> Int -> Int;',
            'score input key =',
        ]
        for i in range(1, n + 1):
            subject = 'input' if i == 1 else f'rest{i-1}'
            rows.append(f'case {subject} of {{ Stop -> 0; Token flag{i} rest{i} ->')
        for i in range(1, n + 1):
            rows.append(f'let {{ work{i} again v = if again then work{i} False 3 else if ltInt v 0 then {i} else v }} in')
        jobs = 'Done'
        for i in reversed(range(1, n + 1)):
            direct = f'(work{i} flag{i} key)'
            if i % 2:
                jobs = f'Saved {direct} (work{i} flag{i}) ({jobs})'
            else:
                jobs = f'Direct {direct} ({jobs})'
        rows.append(f'sumJobs (if ltInt key 0 then 4 else (subInt 0 1)) ({jobs})' + ' }' * n + ';')
        rows.extend(['entry :: Int -> Int;',
                     f'entry x = let {{ key = remInt x 11 }} in score (makeTokens (if eqInt key 6 then {n-1} else {n}) (ltInt key 0)) key;'])
        return HEADER + '\n'.join(rows) + '\n' + MAIN
    elif family == 'state_product_returns':
        declarations = 'data Step = Step !Int !Int;\n'
        calls = []
        for i in range(n):
            declarations += (
                f'fetch{i} :: forall s. STArray s Int -> Int -> Int -> Int -> ST s Step;\n'
                f'fetch{i} table probe slot count = stBind (readSTArray table probe) (\\v ->\n'
                f'  if ltInt v 0 then fetch{i} table (addInt probe 1) slot count else\n'
                f'    stReturn (Step (andInt (addInt slot {i + 1}) 15) (addInt count v)));\n'
                f'walk{i} :: forall s. STArray s Int -> Int -> Int -> Int -> ST s Int;\n'
                f'walk{i} table limit slot count = if ltInt count limit then\n'
                f'  stBind (fetch{i} table slot slot count) (\\step -> case step of {{\n'
                f'    Step next ticks -> walk{i} table limit next ticks }})\n'
                '  else stReturn (addInt (mulInt count 17) slot);\n')
            calls.append(f'(runST (stBind (newSTArray 16 1) (\\table -> '
                         f'stBind (writeSTArray table 0 (subInt 0 1)) (\\_ -> walk{i} table x 0 0))))')
        expression = balanced(calls, lambda a, b: f'(addInt {a} {b})') if calls else '0'
    elif family == 'strict_product_steps':
        declarations = 'data Step = Step !Int !Int;\n'
        calls = []
        for i in range(n):
            declarations += (
                f'walk{i} :: forall s. STArray s Int -> Int -> Int -> Int -> ST s Int;\n'
                f'walk{i} table limit slot count = stBind (readSTArray table slot) (\\value ->\n'
                '  if ltInt value 0 then stReturn value else if ltInt count limit then\n'
                f'    case Step (andInt (addInt slot {i + 1}) 15) (addInt count 1) of {{\n'
                f'      Step nextSlot nextCount -> walk{i} table limit nextSlot nextCount }}\n'
                '  else stReturn (addInt (mulInt slot 31) count));\n')
            calls.append(f'(runST (stBind (newSTArray 16 1) (\\table -> walk{i} table x 0 0)))')
        expression = balanced(calls, lambda a, b: f'(addInt {a} {b})') if calls else '0'
    elif family in ('data_state_actions', 'newtype_state_actions'):
        keyword = 'newtype' if family == 'newtype_state_actions' else 'data'
        declarations = (
            f'{keyword} Action a = Action (Int -> (a, Int));\n'
            'runAction :: forall a. Action a -> Int -> (a, Int);\n'
            'runAction m s = case m of { Action f -> f s };\n'
            'next :: Int -> Action Int;\n'
            'next k = Action (\\s -> (s, addInt s k));\n'
            'bindAction :: forall a b. Action a -> (a -> Action b) -> Action b;\n'
            'bindAction m k = Action (\\s -> case runAction m s of { (a, t) -> runAction (k a) t });\n')
        calls = []
        for i in range(n):
            declarations += (
                f'worker{i} :: Int -> Int;\n'
                f'worker{i} x = case runAction (bindAction (next {i + 1}) '
                f'(\\v -> next (addInt v {i}))) x of {{ (y, z) -> addInt y z }};\n')
            calls.append(f'(worker{i} x)')
        expression = balanced(calls, lambda a, b: f'(addInt {a} {b})') if calls else '0'
    elif family == 'primitive_dictionaries':
        declarations = (
            'data Rules = Rules (Int -> Int -> Int) (Int -> Int -> Int);\n'
            'choose :: Int -> Int -> Rules;\n'
            'choose x y = if ltInt x y then Rules addInt subInt else Rules mulInt addInt;\n')
        calls = []
        for i in range(n):
            declarations += (
                f'worker{i} :: Int -> Int;\n'
                f'worker{i} x = case choose x {i} of {{ Rules f g -> f (g x {i}) {i+2} }};\n')
            calls.append(f'(worker{i} x)')
        expression = balanced(calls, lambda a, b: f'(addInt {a} {b})') if calls else '0'
    elif family == 'patricia_prefix_checks':
        declarations = ''
        terms = []
        for i in range(n):
            declarations += (
                f'outside{i} :: Int -> Int -> Int;\n'
                f'outside{i} k p = if unsignedLtInt 0 '
                '(andInt (xorInt k p) (xorInt p (subInt 0 p))) '
                f'then {i+1} else 0;\n')
            terms.append(f'(outside{i} (addInt x {5*i+3}) (subInt x {i}))')
        expression = balanced(terms, lambda a, b: f'(addInt {a} {b})') if terms else '0'
    elif family == 'masked_int_chains':
        declarations = ''
        terms = []
        for i in range(n):
            factor = 1099511628211 + 2*i
            mask = (1 << (62 - i % 3)) - 1
            declarations += (
                f'mix{i} :: Int -> Int -> Int;\n'
                f'mix{i} h w = andInt (xorInt (mulInt h {factor}) w) {mask};\n')
            terms.append(f'(mix{i} x (addInt x {i+1}))')
        expression = balanced(terms, lambda a, b: f'(addInt {a} {b})') if terms else '0'
    elif family == 'int64_expression_chains':
        # Both input and intermediate values can cross the small-int boundary.
        declarations = ''
        terms = []
        for i in range(n):
            key = 257 + 2*i
            declarations += (
                f'mix{i} :: Int -> Int;\n'
                f'mix{i} a = xorInt (addInt (mulInt a {key}) (subInt a {i})) '
                f'(unsignedShiftRInt (subInt {i+3} (mulInt a 13)) {i % 64});\n')
            terms.append(f'(mix{i} x)')
        expression = balanced(terms, lambda a, b: f'(addInt {a} {b})') if terms else '0'
    elif family == 'local_demand_scalar_loops':
        # Each outer worker enters a contified local loop whose exhaustive case
        # arms and unsigned bound check demand both pkt/seed and loop state
        # while leaving the polymorphic third argument unevaluated.
        declarations = (
            'data Packet = SinglePacket !Int | PairPacket !Int !Int;\n'
            'makePacket :: Int -> Int -> Packet;\n'
            'makePacket v tag = if eqInt (andInt (addInt v tag) 1) 0 '
            'then SinglePacket (addInt v tag) '
            'else PairPacket (subInt v tag) (xorInt v (addInt tag 17));\n')
        terms = []
        for i in range(n):
            k1 = 1099511628211 + 2 * i
            k2 = 294499921 + 2 * i
            sh = (i % 31) + 1
            declarations += (
                f'scan{i} :: forall a. Packet -> Int -> a -> Int;\n'
                f'scan{i} pkt seed unused = let {{\n'
                '  go step acc = case pkt of {\n'
                '    SinglePacket base -> if unsignedLtInt step 64\n'
                f'      then let {{ mixed = xorInt (mulInt acc {k1}) (addInt base step); '
                'folded = addInt (unsignedShiftRInt mixed 31) (andInt mixed 2147483647) } '
                'in seq mixed (seq folded (go (addInt step 1) folded))\n'
                '      else addInt acc base;\n'
                '    PairPacket left right -> if unsignedLtInt step 64\n'
                f'      then let {{ mixed = xorInt (mulInt acc {k2}) (xorInt left (addInt right step)); '
                f'folded = xorInt mixed (unsignedShiftRInt mixed {sh}) }} '
                'in seq mixed (seq folded (go (addInt step 1) folded))\n'
                '      else addInt acc (xorInt left right)\n'
                '  }\n'
                '} in go 0 seed;\n')
            terms.append(f'(scan{i} (makePacket x {i}) (subInt x {i}) (quotInt 1 0))')
        expression = (balanced(terms, lambda a, b: f'(addInt {a} {b})') if terms
                      else 'case makePacket x 0 of { SinglePacket a -> a; PairPacket a _ -> a }')
    elif family == 'forwarded_worker_capture':
        workers = [f'worker{n} v = addInt x v']
        for i in reversed(range(n)):
            workers.append(f'worker{i} v = addInt 1 (if ltInt v 0 then worker{i+1} (subInt 0 v) '
                           f'else worker{i+1} v)')
        declarations = ''
        expression = 'let { ' + '; '.join(workers) + ' } in worker0 x'
    elif family == 'mixed_lookup_workers':
        declarations = (
            'data Entry = Entry Int Int;\n'
            'data Tree = Empty | Tip Entry | Fork Tree Int Tree;\n'
            'tree :: Tree;\n'
            'tree = Fork (Fork Empty 2 (Tip (Entry 2 17))) 5 '
            '(Fork (Tip (Entry 5 41)) 8 (Tip (Entry 8 73)));\n')
        calls = []
        for i in range(n):
            declarations += (
                f'walk{i} :: Int -> Tree -> Int;\n'
                f'walk{i} q t = case t of {{ Empty -> 0; '
                'Tip pair -> case pair of { Entry key value -> if eqInt q key then value else 0 }; '
                f'Fork l pivot r -> if ltInt q pivot then walk{i} q l else walk{i} q r }};\n')
            calls.append(f'(walk{i} (addInt x {i}) tree)')
        expression = balanced(calls, lambda a, b: f'(addInt {a} {b})') if calls else '0'
    elif family in ('recursive_lookup_workers', 'strict_recursive_lookup_workers', 'default_lookup_workers'):
        fields = '!Tree !Int Int !Tree' if family == 'strict_recursive_lookup_workers' else 'Tree Int Int Tree'
        declarations = (
            f'data Tree = Empty | Branch {fields};\n'
            'tree :: Tree;\n'
            'tree = Branch (Branch Empty 2 17 Empty) 5 41 (Branch Empty 8 73 Empty);\n')
        calls = []
        before, after = ('', '; _ -> 0') if family == 'default_lookup_workers' else ('Empty -> 0; ', '')
        for i in range(n):
            declarations += (
                f'walk{i} :: Int -> Tree -> Int;\n'
                f'walk{i} q t = case t of {{ {before}Branch l key value r -> '
                f'if ltInt q key then walk{i} q l else if ltInt key q then walk{i} q r else value{after} }};\n')
            calls.append(f'(walk{i} (addInt x {i}) tree)')
        expression = balanced(calls, lambda a, b: f'(addInt {a} {b})') if calls else '0'
    elif family == 'conditional_field_loads':
        declarations = (
            'data Tree = Empty | Tip !Int Int | Fork !Int !Int !Tree !Tree;\n'
            'data Hit = Absent | Found Int;\n'
            'build :: Int -> Int -> Tree;\n'
            'build lo hi = if ltInt lo hi then if eqInt (subInt hi lo) 1 then '
            'Tip lo (addInt (mulInt lo 3) 1) else let { pivot = unsignedShiftRInt (addInt lo hi) 1 } in '
            'Fork (subInt hi lo) pivot (build lo pivot) (build pivot hi) else Empty;\n'
            'tree :: Tree;\ntree = build 0 64;\n')
        calls = []
        for i in range(n):
            declarations += (
                f'find{i} :: Int -> Tree -> Hit;\n'
                f'find{i} key node = seq key (case node of {{ Empty -> Absent; '
                'Tip old value -> if eqInt key old then Found value else Absent; '
                f'Fork _ pivot left right -> if unsignedLtInt key pivot then find{i} key left else find{i} key right }});\n')
            calls.append(f'(case find{i} (andInt (addInt x {17*i}) 63) tree of {{ Absent -> 0; Found value -> value }})')
        expression = balanced(calls, lambda a, b: f'(addInt {a} {b})') if calls else '0'
    elif family == 'tagged_lookup_workers':
        declarations = (
            'data Tree = Empty | Leaf !Int Int | Fork !Int !Tree !Tree;\n'
            'tree :: Tree;\n'
            'tree = Fork 5 (Fork 2 Empty (Leaf 2 17)) (Fork 8 (Leaf 5 41) (Leaf 8 73));\n')
        calls = []
        for i in range(n):
            declarations += (
                f'walk{i} :: Int -> Tree -> Int;\n'
                f'walk{i} q t = case t of {{ Empty -> 0; '
                'Leaf key value -> if eqInt key q then value else 0; '
                f'Fork key l r -> if ltInt q key then walk{i} q l else walk{i} q r }};\n')
            calls.append(f'(walk{i} (addInt x {i}) tree)')
        expression = balanced(calls, lambda a, b: f'(addInt {a} {b})') if calls else '0'
    elif family == 'stable_recursive_workers':
        rows = [HEADER, 'data Job = End | Job (Int -> Int) Job;',
                'total :: Int -> Job -> Int;',
                'total q list = case list of { End -> 0; Job f rest -> addInt (f q) (total q rest) };']
        for i in range(n):
            rows.extend([f'worker{i} :: Int -> Int;',
                         f'worker{i} x = if ltInt x 1 then {i+1} else addInt '
                         f'(worker{i} (subInt x 1)) (remInt (addInt x {i+1}) 19);'])
        params = [f'a{i}' for i in range(24)]
        state = params[0]
        for param in params[1:]:
            state = f'(remInt (addInt (mulInt {state} 3) {param}) 97)'
        function = '(' + ''.join('\\' + param + ' -> ' for param in params) + state + ')'
        args = ' '.join(f'(remInt (addInt x {i+3}) 31)' for i in range(len(params)))
        jobs = ''.join(f'(Job worker{i} ' for i in range(n)) + 'End' + ')' * n
        rows.extend(['entry :: Int -> Int;', f'entry x = addInt ({function} {args}) '
                     f'(total (remInt x 11) {jobs});', MAIN])
        return '\n'.join(rows)
    elif family == 'retained_curried_job_list':
        return (HEADER + 'import CurryLibrary;\nimport CurryFacade;\n' +
                'entry :: Int -> Int;\nentry x = run x allJobs;\n' + MAIN)
    elif family == 'retained_curried_dependencies':
        jobs = ''.join(f'More job{i} (' for i in range(n)) + 'End' + ')'*n
        return (HEADER + 'import CurryLibrary;\nimport CurryFacade;\n' +
                f'entry x = run x ({jobs});\n' + MAIN)
    elif family == 'bounded_optional_writers':
        declarations = '''data Optional a = Omit | Include a;
data Writers = End | More (Int -> Int) Writers;
writeAll :: Int -> Writers -> Int;
writeAll x writers = case writers of {
  End -> 0;
  More writer rest -> addInt (writer x) (writeAll x rest)
};
'''
        omitted = '"none"'
        included = '(encode value)'
        for word in ('a', 'b', 'c', 'd', 'e', 'f'):
            omitted = f'(concatString "{word}" {omitted})'
        for word in ('u', 'v', 'w', 'x', 'y', 'z'):
            included = f'(concatString "{word}" {included})'
        declarations += f'''formatOptional encode item = case item of {{
  Omit -> {omitted};
  Include value -> {included}
}};
'''
        for index in range(n):
            declarations += f'''write{index} x =
  addInt {index} (stringLength (formatOptional showInt
    (if ltInt x 0 then Omit else Include (addInt x {index}))));
'''
        writers = ''.join(f'(More write{i} ' for i in range(n)) + 'End' + ')' * n
        declarations += f'''entry :: Int -> Int;
entry x = writeAll x {writers};
'''
        return HEADER + declarations + MAIN
    elif family == 'inferred_constructor_writers':
        declarations = '''data Query = Read Int | Reject Int | Stop;
data Decision = Accepted Int | Failed Int;
data Writers = None | More (Query -> Decision) Writers;
writeAll :: Query -> Writers -> Int;
writeAll query writers = case writers of {
  None -> 0;
  More writer rest -> case writer query of {
    Accepted value -> addInt value (writeAll query rest);
    Failed code -> subInt (writeAll query rest) code
  }
};
'''
        for index in range(n):
            declarations += f'''write{index} query = case query of {{
  Read v -> Accepted (addInt (mulInt v {index+1}) {index});
  Reject c -> Failed (addInt c {index});
  Stop -> Accepted (subInt 0 {index+1})
}};
'''
        writers = ''.join(f'(More write{index} ' for index in range(n)) + 'None' + ')' * n
        declarations += f'''entry :: Int -> Int;
entry x = writeAll (if ltInt x 0 then Reject x else if eqInt x 0 then Stop else Read x)
  {writers};
'''
        return HEADER + declarations + MAIN
    elif family == 'mixed_recursive_decoder':
        variants = ''.join(f' | Variant{i} Int' for i in range(n))
        arms = ''.join(f'  Variant{i} payload -> schedule (addInt (mulInt payload {i+2}) 3) rest;\n'
                       for i in range(n))
        choices = ''.join(f'  if eqInt x {i} then Variant{i} (addInt x 2) else\n' for i in range(n))
        return HEADER + f'''data Node = Flush | Invalid{variants};
data Task = End | Open Node Task | AddValue Int Task;
data Outcome = Rejected Int | Value Int;
dispatch :: Node -> Task -> Outcome;
dispatch node rest = case node of {{
  Flush -> schedule 0 rest;
  Invalid -> Rejected 37;
{arms}  }};
schedule value rest = scan (AddValue value rest);
scan :: Task -> Outcome;
scan tasks = case tasks of {{
  End -> Value 0;
  Open node rest -> dispatch node rest;
  AddValue amount rest -> case scan rest of {{
    Rejected code -> Rejected code;
    Value total -> Value (addInt amount total)
  }}
}};
makeNode :: Int -> Node;
makeNode x =
{choices}  if ltInt x 0 then Flush else Invalid;
entry :: Int -> Int;
entry x = case scan (Open (makeNode x) (Open Flush (AddValue 7 End))) of {{
  Rejected code -> subInt 0 code;
  Value total -> total
}};
''' + MAIN
    elif family == 'signed_decoder_selectors':
        declarations = '''data Piece = Missing | Present Int;
data Result e a = Failure e | Success a;
instance forall e. Functor (Result e) where {
  fmap _ (Failure e) = Failure e;
  fmap f (Success a) = Success (f a)
};
instance forall e. Applicative (Result e) where {
  pure a = Success a;
  (<*>) (Failure e) _ = Failure e;
  (<*>) (Success _) (Failure e) = Failure e;
  (<*>) (Success f) (Success a) = Success (f a)
};
instance forall e. Monad (Result e) where {
  (>>=) (Failure e) _ = Failure e;
  (>>=) (Success a) next = next a
};
readPiece :: Piece -> Result Int Int;
readPiece x = case x of { Missing -> Failure 11; Present a -> Success a };
assemble :: Int -> Piece -> Piece -> Result Int Int;
assemble tag left right =
'''
        declarations += ''.join(f'''  if eqInt tag {i} then do {{
    a <- readPiece left; b <- readPiece right;
    pure (addInt (mulInt a {i+1}) (subInt b {i}))
  }} else
''' for i in range(n))
        declarations += '''  Failure 99;
entry :: Int -> Int;
entry x = case assemble x (Present (addInt x 2))
  (if eqInt x 0 then Missing else Present (subInt (mulInt 3 x) 1)) of {
  Failure code -> subInt 0 code; Success value -> value
};
'''
        return HEADER + declarations + MAIN
    elif family == 'escaping_curried_jobs':
        arity = 12
        params = [f'a{j}' for j in range(arity)]
        signature = ' -> '.join(['Int']*(arity+1))
        names = ' '.join(params)
        value = params[0]
        for name in params[1:]:
            value = f'addInt (mulInt 2 ({value})) {name}'
        rows = [f'data Job = Job ({signature});', 'data Jobs = End | More Job Jobs;',
                f'score :: {signature};', f'score {names} = {value};']
        for i in range(n):
            # Each endpoint keeps its own identity, every position is observable.
            args = params[i % arity:] + params[:i % arity]
            rows.extend([f'job{i} :: {signature};',
                         f'job{i} {names} = addInt {i} (score {" ".join(args)});'])
        jobs = ''.join(f'More (Job job{i}) (' for i in reversed(range(n))) + 'End' + ')'*n
        prefix = ' '.join(f'(addInt x {j})' for j in range(1,9))
        positive = ' '.join(f'(addInt x {j})' for j in range(9,13))
        negative = ' '.join(f'(subInt x {j})' for j in range(9,13))
        rows.extend(['run :: Int -> Jobs -> Int;', 'run x End = 0;',
                     f'run x (More (Job f) rest) = let {{ saved = f {prefix} }} in',
                     f'  addInt (addInt (saved {positive}) (saved {negative})) (run x rest);',
                     f'entry x = run x ({jobs});'])
        return HEADER + '\n'.join(rows) + '\n' + MAIN
    elif family == 'captured_application_spines':
        width = 12
        args = [f'v{i}' for i in range(width)]
        arrow = ' -> '.join(['Box']*(width+1))
        rows = ['data Box = Box Int;', f'data Op = Op ({arrow});',
                'data Inputs = Inputs ' + ' '.join(['Box']*width) + ';',
                'unbox (Box v) = v;',
                f'first :: {arrow};', 'first ' + ' '.join(args) + ' = v0;',
                f'last :: {arrow};', 'last ' + ' '.join(args) + f' = v{width-1};',
                'choose :: Int -> Op;',
                'choose x = if ltInt x 0 then Op first else Op last;']
        for i in range(n):
            ordered = [args[(i+j) % width] for j in range(width)]
            # Each call keeps its own result observable with either operator.
            ordered[0] = f'(Box (addInt (unbox {ordered[0]}) {i}))'
            ordered[-1] = f'(Box (subInt (unbox {ordered[-1]}) {i}))'
            rows.extend([f'site{i} :: Op -> Inputs -> Int;',
                         f'site{i} (Op f) (Inputs {" ".join(args)}) = unbox (f {" ".join(ordered)});'])
        seed = ' '.join(f'(Box (addInt x {j}))' for j in range(width))
        uses = [f'site{i} op inputs' for i in range(n)]
        result = balanced(uses, lambda a,b: f'addInt ({a}) ({b})')
        rows.append(f'entry x = let {{ op = choose x; inputs = Inputs {seed} }} in {result};')
        return HEADER + '\n'.join(rows) + '\n' + MAIN
    elif family == 'wide_partial_workers':
        # Save a full prefix of a recursive function, then invoke the
        # same escaped value twice. Mixing weights detects slot swaps.
        names = [f'v{i}' for i in range(1, n)]
        terms = [f'mulInt {name} {i}' for i, name in enumerate(names, 1)]
        total = balanced(terms + ['last'], lambda a, b: f'addInt ({a}) ({b})')
        signature = ' -> '.join(['Int'] * (max(1, n)+2))
        saved = ' '.join(names)
        values = ' '.join(f'(addInt x {i})' for i in range(1, n))
        declarations = f"""data Saved = Saved (Int -> Int);
step :: {signature};
step k {saved} last = if ltInt k 1 then {total} else step (subInt k 1) {saved} last;
save :: Int -> Saved;
save x = Saved (step 2 {values});
use :: Saved -> Int;
use (Saved f) = addInt (f 17) (f 9);
"""
        expression = 'use (save x)'
    elif family == 'curried_environment_prefix':
        variables = [f'arg{i}' for i in range(1, n+1)]
        fields = [f'mulInt (unbox {name}) {i}' for i, name in enumerate(variables, 1)]
        weighted = balanced(fields, lambda left, right: f'addInt ({left}) ({right})')
        signature = ' -> '.join(['Box Int'] * n + ['Int', 'Int', 'Int'])
        actual = ' '.join(f'(Box (addInt start {i}))' for i in range(1, n+1))
        declarations = f"""data Box a = Box a;
unbox :: forall a. Box a -> a;
unbox (Box item) = item;
wide :: {signature};
wide {' '.join(variables)} extra ignored = addInt ({weighted}) extra;
partial start = wide {actual};
entry x = let {{ apply = partial x }} in
  addInt (apply x (panic "unused argument")) (apply (subInt 0 x) (panic "unused argument"));
"""
        return HEADER + declarations + MAIN
    elif family == 'inferred_quantified_tuples':
        # The four inferred variables have a different order in the
        # result. Instantiate every function twice with different types.
        rows = ['data Quad a b c d = Quad a b c d;']
        calls = []
        for i in range(n):
            rows.extend([
                f'mix{i} a b c d = Quad d b a c;',
                f'use{i} :: Int -> Int;',
                f'use{i} x = case mix{i} (addInt x {i}) True "abc" 4 of {{ '
                f'Quad c flag a text -> case mix{i} flag a c text of {{ '
                'Quad u v b w -> if b then addInt v (subInt w (stringLength u)) else 0 } };'])
            calls.append(f'(use{i} x)')
        declarations = '\n'.join(rows) + '\n'
        expression = balanced(calls, lambda a, b: f'(addInt {a} {b})') if calls else '0'
    elif family == 'curried_callback_relay':
        # The callback and the relay share the inferred argument domains.
        # Instantiate both spines against one concrete function at the call.
        names = [f'y{i}' for i in range(n)]
        parameters = ' '.join(names)
        arguments = ' '.join(f'(addInt x {i})' for i in range(n))
        total = balanced(names, lambda a, b: f'(addInt {a} {b})') if names else '0'
        return (HEADER + f'relay f {parameters} = f {parameters};\n'
                f'measure {parameters} = {total};\n'
                f'entry x = relay measure {arguments};\n' + MAIN)
    elif family == 'inferred_branch_parameters':
        # Branches equate independent parameter types before instantiation.
        def choose(lo, hi):
            if lo == hi:
                return f'y{lo}'
            mid = (lo + hi + 1) // 2
            return f'if ltInt key {mid} then ({choose(lo, mid-1)}) else ({choose(mid, hi)})'
        parameters = ' '.join(f'y{i}' for i in range(n+1))
        arguments = ' '.join(f'(addInt x {i})' for i in range(n+1))
        declarations = f'choose key {parameters} = {choose(0,n)};\n'
        expression = f'choose x {arguments}'
    elif family == 'polymorphic_fanout':
        terms = [f'apply (apply measure value) (addInt base {i})' for i in range(n)]
        total = balanced(terms, lambda left, right: f'addInt ({left}) ({right})')
        declarations = f'apply f value = f value;\nfanout measure value base = {total};\n'
        expression = ('addInt (fanout addInt x x) '
                      '(fanout (\\flag offset -> if flag then offset else subInt 0 offset) (ltInt x 0) x)')
    elif family == 'polymorphic_box_fanout':
        declarations = '''data Box a = Box a;
step :: forall a. Box a -> (a -> Int) -> Int;
step (Box item) next = next item;
'''
        terms = [f'step box (\\item -> measure item {i})' for i in range(n)]
        total = balanced(terms, lambda left, right: f'addInt ({left}) ({right})')
        expression = ('addInt (fanout addInt (Box x)) '
                      '(fanout (\\flag offset -> if flag then offset else subInt 0 offset) (Box (ltInt x 0)))')
        return HEADER + declarations + f'fanout measure box = {total};\nentry x = {expression};\n' + MAIN
    elif family == 'inferred_dictionary_prefix':
        cases = '\n'.join(f'    {i} -> punct "mark{i}";' for i in range(n))
        declarations = f'''loop consume fuel code state = if ltInt fuel 1 then state else let {{
  punct text = loop consume (subInt fuel 1) code (consume state text)
}} in case code of {{
{cases}
    _ -> punct "default"
  }};
'''
        expression = rf'loop (\state text -> addInt state (stringLength text)) 2 (remInt x {n}) x'
        return HEADER + declarations + f'entry x = {expression};\n' + MAIN
    elif family == 'polymorphic_scanner_cases':
        cases = '\n'.join(f'      {200 + i} -> punct "mark{i}";' for i in range(n))
        declarations = r'''data Token = Token String Int Int Int Int;
data Cursor = Cursor Int Int Int;
data Checked a b = Failed a | Succeeded b;
data Spelling = Spelling String NameTable;
data Scanned = Scanned Int Token;
data NameTable = Names Int;
data TokenOutput h = TokenOutput (Int -> Token -> h -> h) (Int -> Token -> h -> h)
  (Token -> h -> h) (Token -> h -> h) (h -> Token -> Checked String Scanned);
spellingAt :: String -> Int -> NameTable -> Spelling;
spellingAt source i names = Spelling (stringSlice source i 1) names;
skip :: String -> String -> Int -> Cursor -> Checked String Cursor;
skip file source size cursor = Succeeded cursor;
collect output@(TokenOutput word number punctuation _ finish) skipQuoted file source size known seen (Cursor start row column) = let {
  loop i line col names history =
    if i >= size then finish history (Token "" line col line col) else let {
      c = stringCodeAt source i;
      next = i + 1;
      slow = resume output skipQuoted file source size names history (Cursor i line col);
      emit save scalar end table spelling = let {
        lastColumn = col + (end - i);
        token = Token spelling line col line lastColumn;
        more = save scalar token history
      } in seq lastColumn (seq more (loop end line lastColumn table more));
      punctuationAt _ token prefix = punctuation token prefix;
      punct spelling = emit punctuationAt c next names spelling
    } in case c of {
      32 -> loop next line (col + 1) names history;
      40 -> punct "(";
      41 -> punct ")";
      65 -> emit word c next names "A";
      57 -> emit number c next names "9";
''' + cases + r'''
      _ -> slow
    }
} in loop start row column known seen;
resume output@(TokenOutput _ _ _ save finish) skipQuoted file source size names seen cursor =
  case skipQuoted file source size cursor of {
    Failed reason -> Failed reason;
    Succeeded (Cursor i row col) -> if i >= size then finish seen (Token "" row col row col)
      else case spellingAt source i names of {
        Spelling spelling nextNames -> let {
          token = Token spelling row col row (col + 1);
          more = save token seen
        } in seq more (collect output skipQuoted file source size nextNames more (Cursor (i + 1) row (col + 1)))
      }
  };
result value = case value of { Failed _ -> subInt 0 1; Succeeded (Scanned count _) -> count };
'''
        expression = rf'''let {{
  measure (Token text _ _ _ _) count = addInt count (stringLength text);
  step _ token count = measure token count;
  finish count token = Succeeded (Scanned count token);
  input = concatString "A(9)" (if ltInt x 0 then "#" else stringFromCode (addInt 200 (remInt x {n})))
}} in result (collect (TokenOutput step step measure measure finish) skip "" input
  (stringLength input) (Names 0) x (Cursor 0 1 1))'''
    elif family == 'strict_constructor_spines':
        # Keep each chain live until it spans multiple nursery blocks, even
        # at 16 KiB per block. Demand the cells before the consumer runs.
        declarations = '''data Chain = End | Cell !Int !Chain;
grow :: Int -> Int -> Chain -> Chain;
grow k seed xs = if ltInt k 1 then xs else
  let { ys = Cell (addInt seed k) xs } in seq ys (grow (subInt k 1) seed ys);
consume :: Int -> Chain -> Int;
consume acc xs = case xs of {
  End -> acc;
  Cell y ys -> let { next = addInt acc y } in seq next (consume next ys)
};
'''
        calls = [f'(consume 0 (grow 1025 (addInt x {i}) End))' for i in range(n)]
        expression = balanced(calls, lambda a, b: f'(addInt {a} {b})') if calls else '0'
    elif family == 'polymorphic_tree_fold':
        declarations = '''data Tree a = Leaf a | Branch (Tree a) (Tree a);
foldTree :: forall a b. (a -> b -> b) -> b -> Tree a -> b;
foldTree step seed tree = case tree of {
  Leaf value -> step value seed;
  Branch left right -> foldTree step (foldTree step seed right) left
};
foldPair step seed left right = foldTree step seed (Branch (Leaf left) (Leaf right));
'''
        calls = [f'foldPair addInt x (addInt x {i}) x' for i in range(n)]
        total = balanced(calls, lambda left, right: f'addInt ({left}) ({right})')
        return HEADER + declarations + f'entry x = {total};\n' + MAIN
    elif family == 'local_recursive_checks':
        return local_recursive_checks(n)
    elif family in ('local_monadic_dictionary_uses', 'ground_monadic_dictionary_uses', 'checked_groups_then_dictionary'):
        # A concrete first action fixes the monad throughout the same do block.
        first_action = ('(case start of { Done value -> Done value })'
                        if family == 'ground_monadic_dictionary_uses' else 'start')
        steps = '\n'.join(f'    a{i} <- twice (pure (addInt a{i-1} {i}));'
                          for i in range(1, n + 1))
        declarations = f"""data Work a = Done a;
instance Functor Work where {{ fmap f (Done x) = Done (f x) }};
instance Applicative Work where {{ pure x = Done x; (<*>) (Done f) (Done x) = Done (f x) }};
instance Monad Work where {{ (>>=) (Done x) next = next x }};
walk start = let {{
  step action = do {{ value <- action; return (addInt value 1) }};
  twice action = step (step action)
}} in do {{
    a0 <- {first_action};
{steps}
    return a{n}
}};
"""
        if family == 'checked_groups_then_dictionary':
            arms = 12
            rows = ['data CheckedInput = ' + ' | '.join(f'Field{j} Int' for j in range(arms)) + ';']
            for j in range(2*arms):
                rows.extend([f'offset{j} :: Int -> Int;', f'offset{j} v = addInt v {j+1};'])
            for i in range(4*n):
                alts = [f'Field{j} v -> if ltInt v {i+j} then addInt (offset{2*j} (mulInt v {j+1})) {i} '
                        f'else subInt (offset{2*j+1} (addInt v {j})) {i}' for j in range(arms)]
                rows.extend([f'checked{i} :: CheckedInput -> Int;',
                             f'checked{i} input = case input of {{ ' + '; '.join(alts) + ' };'])
            values = [f'checked{i} input' for i in range(4*n)]
            total = balanced(values, lambda a, b: f'addInt ({a}) ({b})') if values else 'x'
            select = ''.join(f'if eqInt key {j} then Field{j} x else ' for j in range(arms-1)) + f'Field{arms-1} x'
            rows.append(f'checkedPrefix :: Int -> Int;\ncheckedPrefix x = let {{ '
                        f'key = remInt (addInt {arms} (remInt x {arms})) {arms}; input = {select} }} in {total};')
            declarations = '\n'.join(rows) + '\n' + declarations.replace(
                'a0 <- start;', 'seed <- start; a0 <- pure (checkedPrefix seed);')
        expression = 'case walk (Done x) of { Done y -> y }'
    elif family == 'pattern_argument_endings':
        steps = ['data Box = Box Int;', 'step0 :: Box -> Int;', 'step0 (Box x) = x;']
        for i in range(1, n + 1):
            steps.extend([f'step{i} :: Box -> Int;',
                          f'step{i} (Box x) = case Box x of {{ Box y -> '
                          f'(\\z -> step{i-1} (Box (addInt z {i}))) y }};'])
        declarations = '\n'.join(steps) + '\n'
        expression = f'step{n} (Box x)'
    elif family == 'single_token_infix_sites':
        steps = ['step0 :: Int -> Int;', 'step0 value = value;']
        for i in range(1, n + 1):
            steps.extend([f'step{i} :: Int -> Int;',
                          f'step{i} value = step{i - 1} value + 1;'])
        declarations = '\n'.join(steps) + '\n'
        expression = f'step{n} x'
    elif family in ('recursive_monad_peers', 'nested_recursive_monad_peers'):
        preamble = HEADER + '''data Check a = Failed | Good a;
instance Functor Check where { fmap f value = case value of { Failed -> Failed; Good x -> Good (f x) } };
instance Applicative Check where { pure = Good; (<*>) vf vx = case vf of { Failed -> Failed; Good f -> fmap f vx } };
instance Monad Check where { (>>=) value next = case value of { Failed -> Failed; Good x -> next x } };
tick :: Int -> Check Int;
tick x = Good (addInt x 1);
'''
        steps = ''.join(f'  x{i+1} <- tick x{i};\n' for i in range(n))
        if family == 'nested_recursive_monad_peers':
            def nested_peer(i):
                following = (i + 1) % 4
                return (f'walk{i} remaining x0 = let {{\n'
                        f'  local k arg = if ltInt k 1 then walk{following} (subInt remaining 1) '
                        f'(addInt arg {i+1}) else do {{ next <- tick arg; local (subInt k 1) next }}\n'
                        f'}} in if ltInt remaining 1 then Good x0 else do {{\n'
                        + steps + f'  local 1 x{n}\n}};\n')

            peers = ''.join(nested_peer(i) for i in range(4))
            return preamble + peers + 'entry x = case walk0 4 x of { Failed -> 0; Good answer -> answer };\n' + MAIN

        def peer(name, other, offset):
            return (f'{name} remaining x0 = if ltInt remaining 1 then Good x0 else do {{\n'
                    + steps + f'  {other} (subInt remaining 1) (addInt x{n} {offset})\n}};\n')

        return preamble + peer('leftPeer', 'rightPeer', 2) + peer('rightPeer', 'leftPeer', 3) + '''
entry x = case leftPeer 4 x of { Failed -> 0; Good answer -> answer };
''' + MAIN
    elif family == 'inferred_monadic_recursion':
        steps = '\n'.join(f'    a{i+1} <- pure (addInt a{i} x);' for i in range(n))
        declarations = f'''data Work a = Done a;
instance Functor Work where {{ fmap f (Done x) = Done (f x) }};
instance Applicative Work where {{ pure x = Done x; (<*>) (Done f) (Done x) = Done (f x) }};
instance Monad Work where {{ (>>=) (Done x) next = next x }};
data Tree = Leaf Int | Branch Tree Int;
core :: Tree -> Work Int;
core tree = work tree;
work tree = case tree of {{
  Leaf y -> return y;
  Branch body x -> do {{
    a0 <- core body;
{steps}
    return a{n}
  }}
}};
'''
        expression = 'case core (Branch (Leaf x) x) of { Done a -> a }'
    elif family == 'recursive_choice_chain':
        branches = []
        previous = 'left'
        for i in range(1, n+1):
            branch = 'right' if i % 2 else 'left'
            branches.append(f'choice{i} = if ltInt x {i} then {previous} else {branch}')
            previous = f'choice{i}'
        chain = 'let {\n' + ';\n'.join(branches) + '\n} in ' if branches else ''
        declarations = ('choose x left right = if ltInt x 0 then choose 0 left right else ' +
                        chain + f'addInt {previous} x;\n')
        expression = 'choose x (addInt x 1) (subInt x 1)'
    elif family == 'word_rotation_pipeline':
        declarations = ''
        bindings = ['r0 = andInt x 65535']
        for i in range(1, n+1):
            prev = f'r{i-1}'
            bindings.append(f'r{i} = orInt (andInt (shiftLInt {prev} 5) 65535) '
                            f'(unsignedShiftRInt {prev} 11)')
        expression = 'let { ' + ';\n  '.join(bindings) + f' }} in r{n}'
    elif family == 'joined_integer_tests':
        declarations = ''
        bindings = ['v0 = andInt x 65535']
        for i in range(1, n+1):
            prior = f'v{i-1}'
            bindings.append(f'v{i} = if ltInt {prior} 0 then subInt 0 {prior} '
                            f'else subInt 0 (addInt {prior} {i})')
        expression = 'let { ' + ';\n  '.join(bindings) + f' }} in v{n}'
    elif family == 'guarded_modular_sums':
        # Each arm has its own checked arithmetic and fallback edge.
        declarations = ''
        bindings = ['r0 = andInt x 4095']
        for i in range(1, n+1):
            add = i % 4096
            bindings.append(f'r{i} = if ltInt r0 {4096-add} then addInt r0 {add} '
                            f'else subInt r0 {4096-add}')
        total = balanced([f'r{i}' for i in range(1, n+1)], lambda a, b: f'(addInt {a} {b})') if n else '0'
        expression = 'let { ' + ';\n  '.join(bindings) + ' } in ' + total
    elif family == 'quotient_let_chain':
        declarations = ''
        expression = 'addInt x q' + str(n)
        for i in reversed(range(1, n + 1)):
            expression = f'let {{ q{i} = quotInt q{i-1} q{i-1} }} in {expression}'
        expression = f'let {{ q0 = if eqInt x 0 then 1 else x }} in {expression}'
    elif family == 'wide_equation_rows':
        params = ' '.join(f'p{i}' for i in range(n))
        declarations = (f"pick :: {'Int -> ' * n}Bool -> Int;\n"
                        f'pick {params} True = p0;\n'
                        f'pick {params} False = p{n-1};\n')
        args = ' '.join(f'(addInt x {i})' for i in range(n))
        expression = f'pick {args} (ltInt x 0)'
    elif family in ('shared_callback_let_chain', 'queued_callback_let_chain'):
        bindings = []
        previous = 'x'
        for i in range(n):
            rule, state = f'rule{i}', f'state{i}'
            operand = f'(mulInt {previous} y)' if family == 'shared_callback_let_chain' else 'y'
            bindings.append(f'{rule} y = remInt (addInt {previous} {operand}) 251')
            bindings.append(f'{state} = if ltInt x {i} then {rule} x else {rule} (addInt x 1)')
            previous = state
        return HEADER + 'entry :: Int -> Int;\nentry x = let {\n' + ';\n'.join(bindings) + f'\n}} in {previous};\n' + MAIN
    elif family == 'deferred_constructor_spine':
        pattern = '(Link _ ' * (n - 1) + '(Link here _)' + ')' * (n - 1)
        declarations = f'''data Chain = End | Link Int Chain;
make :: Int -> Int -> Chain;
make remaining value = if ltInt remaining 1 then End
  else Link value (make (subInt remaining 1) (addInt value 1));
inspect :: Chain -> Int;
inspect value = case value of {{ {pattern} -> here; _ -> 0 }};
'''
        expression = f'inspect (make (if ltInt x 0 then {n - 1} else {n}) x)'
    elif family == 'repeated_thunk_code':
        declarations = (
            'data Choice = Choice Int Int Int;\n'
            'pick :: Int -> Choice -> Int;\n'
            'pick k row = case row of { Choice left right bias -> '
            'addInt bias (if ltInt k 0 then left else right) };\n')
        terms = []
        for i in range(n):
            declarations += (
                f'make{i} :: Int -> Int -> Int -> Choice;\n'
                f'make{i} k a b = if ltInt k 1 then Choice (subInt a b) (subInt b a) {i} '
                f'else make{i} (subInt k 1) a b;\n')
            terms.append(f'(pick x (make{i} 3 (addInt x {i}) {2*i+1}))')
        expression = balanced(terms, lambda a, b: f'(addInt {a} {b})') if terms else '0'
    elif family == 'strict_product_arguments':
        declarations = 'data Cursor = Cursor !Int !Int;\n'
        calls = []
        for i in range(n):
            declarations += (
                f'walk{i} :: Int -> Cursor -> Int;\n'
                f'walk{i} limit cursor = case cursor of {{ Cursor slot count ->\n'
                f'  if ltInt count limit then walk{i} limit '
                f'(Cursor (andInt (addInt slot {i + 1}) 15) (addInt count 1))\n'
                f'  else addInt (mulInt slot 31) count }};\n')
            calls.append(f'(walk{i} x (Cursor 0 0))')
        expression = balanced(calls, lambda a, b: f'(addInt {a} {b})') if calls else '0'
    elif family == 'worker_result_cases':
        declarations = 'data Output = Miss | Hit Int;\ndata Stored = Stored Int Int;\n'
        calls = []
        for i in range(n):
            declarations += (
                f'pack{i} :: Int -> Int -> Stored;\n'
                f'pack{i} k v = if ltInt k 1 then Stored (addInt v {i}) (subInt v {i}) '
                f'else pack{i} (subInt k 1) v;\n'
                f'probe{i} :: Int -> Int -> Output;\n'
                f'probe{i} k v = if ltInt k 1 then (if ltInt v {i} then Miss else Hit (subInt v {i})) '
                f'else probe{i} (subInt k 1) v;\n'
                f'use{i} :: Int -> Int;\n'
                f'use{i} v = case pack{i} 6 v of {{ Stored a b -> '
                f'case probe{i} 3 v of {{ Miss -> b; Hit y -> addInt a y }} }};\n')
            calls.append(f'(use{i} x)')
        expression = balanced(calls, lambda a, b: f'(addInt {a} {b})') if calls else '0'
    elif family == 'checked_constructor_dispatch':
        declarations = (
            'data Wrapped = Wrapped Int (Int -> Step);\n'
            'data Step = Leaf Int | More Wrapped;\n'
            'make :: Int -> Wrapped;\n'
            'make value = Wrapped value (\\key -> if ltInt key 1 then Leaf key else More (make (subInt key 1)));\n'
            'walk0 :: Wrapped -> Int;\n'
            'walk0 wrapped = case wrapped of { Wrapped value advance -> value };\n'
        )
        for i in range(1, n + 1):
            declarations += (
                f'walk{i} :: Wrapped -> Int;\n'
                f'walk{i} wrapped = case wrapped of {{ Wrapped value advance -> case advance value of '
                f'{{ Leaf key -> key; More next -> addInt value (walk{i-1} next) }} }};\n'
            )
        expression = f'walk{n} (make x)'
    elif family == 'signed_constructor_cases':
        declarations = '''data Path a = End | Step a (Path a);
build :: Int -> Int -> Path Int;
build count base = if ltInt count 1 then End else
  Step (addInt base count) (build (subInt count 1) base);
'''
        for i in range(n):
            value = 'item' if i == 0 else f'f{i-1} item rest'
            declarations += (f'f{i} :: forall a. a -> Path a -> a;\n'
                             f'f{i} prior path = case path of {{ End -> prior; Step item rest -> {value} }};\n')
        expression = f'f{n-1} x (build (if ltInt x 0 then {n//2} else {n}) x)'
    elif family == 'local_recursive_pairs':
        declarations = ''.join(
            f'step{i} y = let {{ first k = if ltInt k 1 then y else second (subInt k 1); '
            f'second k = if ltInt k 1 then addInt y {i+1} else first (subInt k 1) }} '
            f'in first {i % 6};\n'
            for i in range(n))
        expression = balanced([f'step{i} x' for i in range(n)], lambda a,b: f'addInt ({a}) ({b})') if n else '0'
    elif family == 'ascending_constructor_index':
        # One increasing constructor run, including decimal width boundaries.
        width = len(str(n))
        names = [f'Slot{i:0{width}d}' for i in range(n + 1)]
        rows = ' | '.join(f'{name} Int' for name in names)
        arms = '; '.join(f'{name} v -> addInt v {i}' for i, name in enumerate(names))
        declarations = (f'data Slot = {rows};\nreadSlot :: Slot -> Int;\n'
                        f'readSlot s = case s of {{ {arms} }};\n')
        terms = [f'readSlot ({name} x)' for name in names]
        expression = balanced(terms, lambda a, b: f'addInt ({a}) ({b})')
    elif family == 'independent_fragment_roots':
        declarations = ''.join(
            f'part{i} :: Int -> Int;\npart{i} x = mulInt (addInt x {i}) {i};\n'
            for i in range(1, n+1))
        terms = ['x'] + [f'part{i} x' for i in range(1, n+1)]
        expression = balanced(terms, lambda a, b: f'addInt ({a}) ({b})')
    elif family == 'postorder_spines':
        declarations = (
            'data Term = Atom Int | Unary Term | Fork Term Term;\n'
            'data Pending = Done | Bump Pending | Visit Term Pending | Close Int Pending;\n'
            'walk :: Term -> Pending -> Int;\n'
            'walk term rest = case term of { Atom key -> finish key rest; '
            'Unary child -> walk child (Bump rest); '
            'Fork a b -> walk a (Visit b rest) };\n'
            'finish :: Int -> Pending -> Int;\n'
            'finish key rest = case rest of { Done -> key; Bump k -> finish (addInt key 1) k; '
            'Visit right k -> walk right (Close key k); '
            'Close left k -> finish (addInt left (mulInt key 3)) k };\n'
            'spine0 :: Int -> Term;\nspine0 x = Atom x;\n')
        for i in range(1, n+1):
            declarations += (f'spine{i} :: Int -> Term;\n'
                             f'spine{i} x = Fork (Unary (spine{i-1} x)) (Atom (addInt x {i}));\n')
        expression = f'walk (spine{n} x) Done'
    elif family == 'mixed_closed_components':
        first = 'step0' if n else 'drive'
        declarations = ('drive :: Int -> Int -> Int;\n'
                        f'drive count y = if ltInt count 1 then y else {first} (subInt count 1) y;\n')
        for i in range(n):
            next_step = f'step{i+1}' if i+1 < n else 'drive'
            declarations += f'step{i} count y = {next_step} count (addInt y {i+1});\n'
        expression = 'drive 2 x'
    elif family == 'mixed_self_recursion':
        declarations = ''.join(
            f'drive{i} :: Int -> Int -> Int;\n'
            f'drive{i} count y = if ltInt count 1 then y else step{i} count y;\n'
            f'step{i} count y = if ltInt count 2 then drive{i} 0 (addInt y {i+1}) '
            f'else step{i} (subInt count 1) (addInt y {i+1});\n' for i in range(n))
        terms = [f'drive{i} 2 x' for i in range(n)]
        expression = balanced(terms, lambda a,b: f'addInt ({a}) ({b})') if n else '0'
    elif family == 'inferred_self_recursion':
        declarations = ''.join(
            f'step{i} count y = if ltInt count 1 then y '
            f'else step{i} (subInt count 1) (addInt y {i+1});\n' for i in range(n))
        terms = [f'step{i} 2 x' for i in range(n)]
        expression = balanced(terms, lambda a,b: f'addInt ({a}) ({b})') if n else '0'
    elif family == 'inferred_recursive_bindings':
        width = max(n, 1)
        declarations = ''.join(
            f'step{i} count y = let {{ ident v = v }} in '
            f'if ident (ltInt count 1) then ident (addInt y {i}) '
            f'else step{(i+1)%width} (subInt count 1) y;\n'
            for i in range(width))
        expression = f'step0 (remInt x {width + 1}) x'
    elif family == 'recursive_ring':
        declarations = ''.join(f'f{i} :: Int -> Int;\nf{i} x = if ltInt x 1 then {i} else f{(i+1)%n} (subInt x 1);\n' for i in range(n))
        expression = 'f0 x'
    elif family == 'mixed_parser_recursion':
        declarations = r'''data Reply a = Stop | Next a Int;
data Parser a = Parser (Int -> Reply a);
run :: forall a. Parser a -> Int -> Reply a;
run (Parser f) state = f state;
pureP :: forall a. a -> Parser a;
pureP x = Parser (\state -> Next x state);
mapP :: forall a b. (a -> b) -> Parser a -> Parser b;
mapP f p = Parser (\state -> case run p state of { Stop -> Stop; Next x s -> Next (f x) s });
bindP :: forall a b. Parser a -> (a -> Parser b) -> Parser b;
bindP p f = Parser (\state -> case run p state of { Stop -> Stop; Next x s -> run (f x) s });
choice :: forall a. Parser a -> Parser a -> Parser a;
choice p q = Parser (\s -> case run p s of { Stop -> run q s; hit -> hit });
tick :: Parser Int;
tick = Parser (\s -> if ltInt s 1 then Stop else Next s (subInt s 1));
'''
        declarations += ''.join(
            f'rule{i} :: Parser Int;\n'
            f'rule{i} = choice (bindP tick (\\_ -> tail{i} {i})) (pureP {i});\n'
            f'tail{i} first = mapP (addInt (addInt first 1)) rule{(i+1)%n};\n'
            for i in range(n))
        expression = 'case run rule0 x of { Next value _ -> value; Stop -> (-1) }'
    elif family in ('mono_calls', 'poly_calls'):
        ty = 'Int' if family == 'mono_calls' else 'a'
        quantified = 'forall a. ' if family == 'poly_calls' else ''
        declarations = f'data Box a = Box a;\nhold :: {quantified}{ty} -> Box {ty};\nhold y = Box y;\nunbox :: {quantified}Box {ty} -> {ty};\nunbox b = case b of {{ Box y -> y }};\n'
        expression = balanced([f'unbox (hold (addInt x {i}))' for i in range(n)], lambda a,b:f'addInt ({a}) ({b})')
    elif family in ('tree_chain', 'balanced_tree'):
        declarations = 'data Tree = Leaf Int | Branch Tree Tree;\nscore :: Tree -> Int;\nscore t = case t of { Leaf y -> y; Branch a b -> addInt (score a) (score b) };\n'
        leaves = [f'Leaf (addInt x {i})' for i in range(n)]
        if family == 'balanced_tree':
            tree = balanced(leaves, lambda a,b:f'Branch ({a}) ({b})')
        else:
            tree = leaves[-1]
            for leaf in reversed(leaves[:-1]):
                tree = f'Branch ({leaf}) ({tree})'
        expression = f'score ({tree})'
    elif family == 'wide_case':
        tags = ' | '.join(f'Tag{i}' for i in range(n))
        arms = '; '.join(f'Tag{i} -> {2*i+1}' for i in range(n))
        declarations = (f'data Tag = {tags};\npick :: Int -> Tag;\npick x = {tag_selector(0, n-1)};\n'
                        f'score :: Tag -> Int;\nscore tag = case tag of {{ {arms} }};\n')
        return (HEADER + declarations
                + 'selectedScore :: Int -> Int;\nselectedScore i = score (pick i);\n'
                + 'entry :: Int -> Int;\nentry x = addInt x (selectedScore x);\n'
                + 'printAll :: Int -> IO ();\n'
                + f'printAll i = if eqInt i {n} then ioReturn () '
                + 'else ioBind (printInt (selectedScore i)) (\\_ -> printAll (addInt i 1));\n'
                + 'main :: IO ();\nmain = ioBind (getArg 0) (\\text -> if eqString text "--all" '
                + 'then printAll 0 else printInt (entry (readInt text)))\n}\n')
    elif family == 'repeated_constraint_telescope':
        parameters = ' '.join(f'a{i}' for i in range(n))
        context = ', '.join(f'Score a{i}' for i in range(n))
        fields = ' '.join(f'x{i}' for i in range(n))
        arguments = ' '.join(f'(addInt x {i})' for i in range(n))
        total = balanced([f'score x{i}' for i in range(n)], lambda a,b:f'addInt ({a}) ({b})')
        declarations = (f'data Product {parameters} = Pack {parameters};\n'
                        'class Score a where { score :: a -> Int };\n'
                        'instance Score Int where { score v = addInt v 1 };\n'
                        f'instance ({context}) => Score (Product {parameters}) where '
                        f'{{ score (Pack {fields}) = {total} }};\n')
        expression = f'score (Pack {arguments})'
    elif family == 'ground_evidence_telescope':
        parameters = [f'p{i}' for i in range(2*n)]
        binders = [f'a{i}' for i in range(n)]
        def witness(args):
            return ' '.join(['Witness', *args])
        declarations = (f'data {witness(parameters)} = WitnessValue Int;\n'
                        'class Score a where { score :: a -> Int };\n'
                        f'instance Score ({witness(binders + binders)}) where '
                        '{ score (WitnessValue value) = addInt value 1 };\n')
        expression = f'score (WitnessValue x :: {witness(["Int"] * (2*n))})'
    elif family == 'metadata_import_fanout':
        if n == 0:
            return HEADER + 'entry :: Int -> Int;\nentry x = x;\n' + MAIN
        imports = 'import Seed;\n' + ''.join(f'import Branch{i};\n' for i in range(1,n+1))
        terms = ['seed x'] + [f'branch{i} x' for i in range(1,n+1)]
        total = balanced(terms, lambda a,b: f'addInt ({a}) ({b})')
        return HEADER + imports + f'entry :: Int -> Int;\nentry x = {total};\n' + MAIN
    elif family == 'imported_contract_reference_fanin':
        if n == 0:
            return HEADER + 'entry :: Int -> Int;\nentry x = x;\n' + MAIN
        fan = min(n, 16)
        decls = 'import FanProvider;\n'
        for i in range(n):
            terms = [f'prov{j} (addInt y {i})' for j in range(fan)]
            body = balanced(terms, lambda a, b: f'addInt ({a}) ({b})')
            decls += f'use{i} :: Int -> Int;\nuse{i} y = {body};\n'
        total = balanced([f'use{i} x' for i in range(n)], lambda a, b: f'addInt ({a}) ({b})')
        return HEADER + decls + f'entry :: Int -> Int;\nentry x = {total};\n' + MAIN
    elif family == 'interleaved_scoped_evidence':
        declarations = ('data TagA = TagA Int;\ndata TagB = TagB Int;\n'
                        'class ScoreA a where { scoreA :: a -> Int };\n'
                        'class ScoreB a where { scoreB :: a -> Int };\n'
                        'instance ScoreA TagA where { scoreA (TagA v) = addInt v 1 };\n'
                        'instance ScoreA Int where { scoreA v = addInt v 2 };\n'
                        'instance ScoreB TagB where { scoreB (TagB v) = addInt v 3 };\n'
                        'instance ScoreB Int where { scoreB v = addInt v 4 };\n')
        for i in range(n):
            if i % 2 == 0:
                declarations += (f'step{i} :: Int -> Int;\n'
                                 f'step{i} y = addInt (scoreA (TagA (addInt y {i}))) (scoreA y);\n')
            else:
                declarations += (f'step{i} :: Int -> Int;\n'
                                 f'step{i} y = addInt (scoreB (TagB (addInt y {i}))) (scoreB y);\n')
        expression = balanced([f'step{i} x' for i in range(n)], lambda a, b: f'addInt ({a}) ({b})') if n else '0'
    elif family == 'scoped_ground_method_calls':
        declarations = ('data Token = Token Int;\n'
                        'class Score a where { score :: a -> Int };\n'
                        'instance Score Token where { score (Token value) = value };\n')
        calls = [f'score (Token (addInt x {i}))' for i in range(n)]
        expression = balanced(calls, lambda a, b: f'addInt ({a}) ({b})') if calls else '0'
    elif family == 'repeated_evidence_scopes':
        declarations = ('data Token = Token Int;\n'
                        'class Score a where { score :: a -> Int };\n'
                        'instance Score Token where { score (Token value) = addInt value 1 };\n')
        declarations += ''.join(f'step{i} :: Int -> Int;\nstep{i} y = if eqString (showInt y) "0" then {i} else score (Token (addInt y {i}));\n'
                                for i in range(n))
        expression = balanced([f'step{i} x' for i in range(n)], lambda a,b: f'addInt ({a}) ({b})') if n else '0'
    elif family == 'visible_instance_inventory':
        rows = ['class Score a where { score :: a -> Int };',
                'instance Score Int where { score x = x };']
        for i in range(n):
            rows.extend((f'data Box{i} a = B{i} a;',
                         f'instance Score a => Score (Box{i} a) where '
                         f'{{ score (B{i} v) = addInt (score v) {7*(i+1)} }};'))
        declarations = '\n'.join(rows) + '\n'
        # All instances are in scope at the two calls, including the unused middle ones.
        first = '(B0 y)' if n else 'y'
        last = f'(B{n-1} y)' if n else 'y'
        expression = ('let { ident a = a; b = ident (ltInt x 0); y = ident x } '
                      f'in if b then score {first} else score {last}')
    elif family == 'dictionary_callback_domains':
        declarations = ('class Score a where { score :: a -> Int };\n'
                        'instance Score Int where { score y = y };\n'
                        'same :: Int -> Int;\nsame y = y;\n')
        for i in range(n):
            values = [f'score (addInt bias {j+i})' for j in range(16)]
            amount = balanced(values, lambda a,b: f'addInt ({a}) ({b})')
            declarations += f'step{i} bias f v = addInt (f v) ({amount});\n'
        terms = [f'step{i} x same x' for i in range(n)]
        expression = balanced(terms, lambda a,b: f'addInt ({a}) ({b})') if n else '0'
    elif family == 'inferred_callback_domains':
        declarations = ('fromInt :: Int -> Int;\nfromInt v = addInt v 1;\n'
                        'fromFlag :: Bool -> Int;\nfromFlag b = if b then 1 else 2;\n')
        declarations += ''.join(f'step{i} bias f v = addInt (subInt bias {i}) (f v);\n'
                                for i in range(n))
        terms = [f'addInt (step{i} x fromInt x) (step{i} x fromFlag (ltInt x 0))' for i in range(n)]
        expression = balanced(terms, lambda a,b: f'addInt ({a}) ({b})') if n else '0'
    elif family == 'inferred_selector_arguments':
        declarations = ('data Cell a = Cell a;\n'
                        'pick (Cell value) ignored = value;\n'
                        'apply :: (Cell Int -> Bool -> Int) -> Int -> Int;\n'
                        'apply f y = f (Cell y) True;\n')
        declarations += ''.join(f'step{i} y = apply pick (addInt y {i});\n' for i in range(n))
        expression = balanced([f'step{i} x' for i in range(n)], lambda a,b: f'addInt ({a}) ({b})') if n else '0'
    elif family == 'inferred_constructor_applications':
        declarations = ('data Cell a = Cell a;\n'
                        'keep :: forall (f :: * -> *) a. f a -> f a;\n'
                        'keep y = y;\n')
        declarations += ''.join(f'apply{i} y = case keep (Cell (subInt y {i})) of {{ Cell z -> z }};\n'
                                for i in range(n))
        expression = balanced([f'apply{i} x' for i in range(n)], lambda a,b: f'addInt ({a}) ({b})') if n else '0'
    elif family in ('inferred_local_identity', 'signed_local_identity'):
        signature = 'apply{} :: Int -> Int;\n' if family == 'signed_local_identity' else ''
        declarations = ''.join(
            signature.format(i) + f'apply{i} y = let {{ ident value = value }} in '
            f'if ident (ltInt y 0) then ident (subInt y {i+1}) else ident (addInt y {i+1});\n'
            for i in range(n))
        expression = balanced([f'apply{i} x' for i in range(n)], lambda a,b: f'addInt ({a}) ({b})') if n else '0'
    elif family == 'unsigned_evidence_scopes':
        # Each unsigned group must compare its visible evidence with its own
        # ambient imports. Only the matching dictionary may enter the proof.
        declarations = ('class Score a where { score :: a -> Int };\n'
                        'instance Score Int where { score y = addInt y 1 };\n')
        declarations += ''.join(f'data Box{i} = Box{i} Int;\n'
                                f'instance Score Box{i} where {{ score (Box{i} y) = subInt y {i+1} }};\n'
                                for i in range(n))
        declarations += ''.join(f'apply{i} y = score (addInt y {i});\n' for i in range(n))
        expression = balanced([f'apply{i} x' for i in range(n)], lambda a,b: f'addInt ({a}) ({b})') if n else '0'
    elif family == 'polymorphic_instance_helpers':
        return polymorphic_instance_helpers(n)
    elif family == 'class_instances':
        declarations = ('class Score a where { score :: a -> Int };\n'
                        'measure :: forall a. Score a => a -> Int;\nmeasure value = score value;\n')
        instances = [f'data Box{i} = Box{i} Int;\n'
                     f'instance Score Box{i} where {{ score (Box{i} y) = mulInt y {i+1} }};\n'
                     for i in range(n)]
        declarations += ''.join(instances)
        terms = [f'measure (Box{i} (addInt x {i}))' for i in range(n)]
        expression = balanced(terms, lambda a,b: f'addInt ({a}) ({b})')
    elif family == 'dependency_diamonds':
        layers = ['start :: Bool -> Int -> Int;\nstart flag x = x;\n']
        previous = 'start'
        for i in range(n):
            layers.append(f'left{i} :: Bool -> Int -> Int;\nleft{i} flag x = addInt ({previous} flag x) {i+1};\n'
                          f'right{i} :: Bool -> Int -> Int;\nright{i} flag x = subInt ({previous} flag x) {i+1};\n'
                          f'join{i} :: Bool -> Int -> Int;\njoin{i} flag x = if flag then left{i} flag x else right{i} flag x;\n')
            previous = f'join{i}'
        declarations = ''.join(layers)
        expression = f'{previous} (ltInt x 0) x'
    elif family == 'captured_closures':
        leaves = [
            f'let {{ saved = subInt x {i} }} in Closure {i} (\\arg -> mulInt saved arg)'
            for i in range(1, n + 1)
        ]
        tree = balanced(leaves, lambda a, b: f'Both ({a}) ({b})')
        declarations = (
            'data Closures = Closure Int (Int -> Int) | Both Closures Closures;\n'
            'makeClosures :: Int -> Closures;\n'
            f'makeClosures x = {tree};\n'
            'applyClosures :: Closures -> Int;\n'
            'applyClosures cs = case cs of { Closure arg f -> f arg; '
            'Both l r -> addInt (applyClosures l) (applyClosures r) };\n'
        )
        expression = 'applyClosures (makeClosures x)'

    elif family == 'closed_field_projection':
        declarations = '''data Graph = Graph Int Int Int;
project :: Graph -> Int;
project graph = case graph of { Graph first second field -> field };
makeGraph :: Int -> Graph;
makeGraph x = if ltInt x 0 then Graph x (subInt x 1) (addInt (mulInt x 2) 1)
              else Graph (addInt x 1) x (addInt (mulInt x 3) 2);
'''
        if n == 0:
            entry = 'let { small = remInt value 11; graph = makeGraph small } in small'
        else:
            indices = range(1, n + 1)
            fields = [f'field{i}' for i in indices]
            types = ' '.join(['Int'] * n)
            pattern = ' '.join(fields)
            added = ' '.join(f'(addInt x {i})' for i in indices)
            subtracted = ' '.join(f'(subInt x {i})' for i in indices)
            terms = [f'addInt (project graph) {field}' for field in fields]
            total = balanced(terms, lambda a, b: f'addInt ({a}) ({b})')
            declarations += (f'data Inputs = Inputs {types};\n'
                             'makeInputs :: Int -> Inputs;\n'
                             f'makeInputs x = if ltInt x 0 then Inputs {added} else Inputs {subtracted};\n'
                             'score :: Graph -> Inputs -> Int;\n'
                             f'score graph inputs = case inputs of {{ Inputs {pattern} -> {total} }};\n')
            entry = 'let { small = remInt value 11 } in score (makeGraph small) (makeInputs small)'
        return HEADER + declarations + f'entry :: Int -> Int;\nentry value = {entry};\n' + MAIN
    elif family == 'wide_product':
        indices = range(1, n + 1)
        types = ' '.join(['Int'] * n)
        binders = ' '.join(f'v{i}' for i in indices)
        fields = ' '.join(f'(addInt x {i})' for i in indices)
        terms = [f'mulInt v{i} {n + 1 - i}' for i in indices]
        total = balanced(terms, lambda a, b: f'addInt ({a}) ({b})')
        declarations = (
            f'data Product = Product {types};\n'
            'weigh :: Product -> Int;\n'
            f'weigh p = case p of {{ Product {binders} -> {total} }};\n'
        )
        expression = f'weigh (Product {fields})'
    elif family == 'rank2_arguments':
        declarations = (
            'probe :: (forall a. a -> a -> a) -> Int -> Int -> Int;\n'
            'probe pick x offset = let { value = pick (addInt x offset) '
            '(addInt (mulInt 2 x) offset) } in '
            'if pick (ltInt x 0) (ltInt 0 x) then addInt value 1 else value;\n'
        )
        terms = []
        for i in range(n):
            selected = 'left' if i % 2 == 0 else 'right'
            terms.append(f'probe (\\left right -> {selected}) x {i}')
        expression = balanced(terms, lambda a, b: f'addInt ({a}) ({b})')
    elif family in ('irregular_literal_table', 'decoder_pipeline'):
        declarations, expression = data_shapes.program_body(family, n)
    elif family in ('nested_poly_types', 'rank2_callbacks'):
        declarations, expression = rank_shapes.program_body(family, n, balanced)
    elif family == 'chained_array_scans':
        workers = []
        for i in range(1, n + 1):
            workers.append(
                f'scan{i} :: IntArray -> Int -> Int -> IO Int;\n'
                f'scan{i} a k z = if ltInt k 1 then ioReturn z else do {{\n'
                f'  x <- readIntArray a (subInt k 1);\n'
                f'  scan{i} a (subInt k 1) (addInt z (addInt x {i})) }};\n')
        start = '0'
        calls = []
        for i in range(1, n + 1):
            calls.append(f'  z{i} <- scan{i} a 3 {start};\n')
            start = f'z{i}'
        return (HEADER + ''.join(workers)
                + 'entry :: Int -> IO Int;\n'
                + 'entry x = do { a <- newIntArray 3 x;\n'
                + ''.join(calls) + f'  ioReturn {start} }};\n'
                + 'main :: IO ();\nmain = ioBind (getArg 0) (\\text -> ioBind (entry (readInt text)) printInt)\n}\n')
    elif family == 'state_updates':
        updates = ''.join(f'v{i} <- readIntArray cell 0; writeIntArray cell 0 (subInt {i} v{i});\n'
                          for i in range(n))
        return (HEADER + 'entry :: Int -> IO Int;\nentry x = do { cell <- newIntArray 1 x;\n'
                + updates + 'readIntArray cell 0 };\n'
                + 'main :: IO ();\nmain = ioBind (getArg 0) (\\text -> ioBind (entry (readInt text)) printInt)\n}\n')
    elif family == 'literal_table':
        table = 'Nil'
        for i in reversed(range(n)):
            table = f'Cons (Item {i} {i+1}) ({table})'
        declarations = ('data Item = Item Int Int;\ndata Items = Nil | Cons Item Items;\n'
            'score :: Int -> Items -> Int;\nscore factor values = case values of { Nil -> 0; Cons item rest -> case item of { Item a b -> addInt (addInt (mulInt factor a) b) (score factor rest) } };\n'
            f'table :: Items;\ntable = {table};\n')
        expression = 'score x table'
    elif family == 'nested_let_bodies':
        declarations = ''
        parts = []
        previous = 'x'
        for i in range(1, n+1):
            parts.append(f'let {{ value{i} = addInt {previous} {i} }} in ')
            previous = f'value{i}'
        expression = ''.join(parts) + previous
    elif family == 'deep_application_proof':
        declarations = ('apply2 :: forall a b c. (a -> b -> c) -> a -> b -> c;\n'
                        'apply2 f a b = f a b;\n')
        operand = 'addInt (' * n + 'x' + ') 1' * n
        expression = f'apply2 addInt x ({operand})'
    elif family == 'higher_order_chain':
        declarations = 'compose :: forall a b c. (b -> c) -> (a -> b) -> a -> c;\ncompose f g y = f (g y);\nstep :: Int -> Int;\nstep y = addInt y 1;\nidentity :: forall a. a -> a;\nidentity y = y;\n'
        expression = 'identity'
        for _ in range(n):
            expression = f'compose step ({expression})'
        expression = f'({expression}) x'
    else:
        raise ValueError(family)
    return HEADER + declarations + f'entry :: Int -> Int;\nentry x = {expression};\n' + MAIN


def cold_curried_library(n):
    header = HEADER.replace('module Main (main)', 'module CurryLibrary')
    rows = ['data Payload = Payload Int Int Int Int Int Int Int;',
            'data Job = Job (Int -> Int -> Int -> Int -> Int -> Int -> Payload);',
            'data Jobs = End | More Job Jobs;']
    for i in range(n):
        rows += [f'job{i} :: Job;', f'job{i} = Job (\\a -> \\b -> \\c -> \\d -> \\e -> \\f -> Payload {i+1} a b c d e f);']
    return header + '\n'.join(rows) + '\n}\n'


def cold_curried_job_list(n):
    prefix = cold_curried_library(0).removesuffix('\n}\n') + '\n'
    jobs = ''.join(f'More (Job (\\a -> \\b -> \\c -> \\d -> \\e -> \\f -> Payload {i+1} a b c d e f)) ('
                   for i in range(n)) + 'rest' + ')'*n
    return (prefix + f'jobs :: Jobs -> Jobs; jobs rest = {jobs};\n' +
            'allJobs :: Jobs; allJobs = jobs End\n}\n')


def cold_curried_facade():
    header = HEADER.replace('module Main (main)', 'module CurryFacade')
    return header + '''import CurryLibrary;
value :: Payload -> Int;
value (Payload tag a b c d e f) =
  addInt tag (addInt a (addInt (mulInt 2 b) (addInt (mulInt 3 c)
    (addInt (mulInt 4 d) (addInt (mulInt 5 e) (mulInt 6 f))))));
run :: Int -> Jobs -> Int;
run x End = 0;
run x (More (Job worker) rest) = let { saved = worker x (addInt x 1) } in
  addInt (value (saved (addInt x 2) (addInt x 3) (addInt x 4) (addInt x 5)))
    (addInt (value (saved (subInt x 4) (subInt x 9) (subInt x 16) (subInt x 25))) (run x rest))
}
'''


def expected(family, n, x):
    """Closed-form specifications; no compiled results or generated helpers used."""
    if family == 'shared_profile_comments':
        return x
    if family == 'imported_closed_functions':
        return n * (x + 512 * (x - 2))
    if family == 'imported_instruction_index':
        # Only the requested program counter is observable, independent of the other exported operations.
        return {0: 17, 1: 43, 2: 97}.get(x, -1)
    if family == 'imported_predicates':
        return sum(i < x <= 2048 + i for i in range(n))
    if family == 'imported_primitive_functions':
        value = n * x * (1 + 3 * 1024)
        return (value + 2**63) % 2**64 - 2**63
    if family == 'tail_forwarding_import':
        return n * (x + 1)
    if family == 'partial_recursive_alias':
        return int(0 <= x < n)
    if family == 'call_live_workers':
        k = -(abs(x) % 17) if x < 0 else x % 17
        offsets = n * (n - 1) // 2
        if k < 0:
            return n * (k + 1) - offsets
        return n * ((4*k + 1) % 13 + (k + 2) * 2**(k % 4) + 6*k + 33) + offsets
    if family == 'ordinary_monadic_fold':
        return -x if 1 <= x <= n else int(n > 0)
    if family == 'qualified_constructor_kinds':
        return (n*x + n*(n-1)//2 + 2**63) % 2**64 - 2**63
    if family == 'constructor_alias_spine':
        return (x + 2 + 2 * (n // 7) + 2**63) % 2**64 - 2**63
    if family == 'distinct_string_rows':
        return 23 if x < 0 or not n else x % n + 1
    if family == 'nested_string_fallthrough':
        return 23 if x < 0 else 17 if x == 0 else x % n if n else 23
    if family == 'local_worker_demand_chain':
        circuit = n*(n+1)//2
        result = 1 + (2*circuit if x < 0 else x + circuit)
        return (result + 2**63) % 2**64 - 2**63
    if family == 'managed_signature_spans':
        result = n*x + n*(n+1)//2 if n else x
        return (result + 2**63) % 2**64 - 2**63
    if family == 'metadata_import_fanout':
        result = (n+1)*(x+1) + n*(n+1)//2 if n else x
        return (result + 2**63) % 2**64 - 2**63
    if family == 'repeated_constraint_telescope':
        return (n*x + n*(n+1)//2 + 2**63) % 2**64 - 2**63
    if family == 'ground_evidence_telescope':
        return (x + 1 + 2**63) % 2**64 - 2**63
    if family == 'demand_forwarding_chain':
        return (2*x + 2**63) % 2**64 - 2**63
    if family == 'independent_wide_recursive_groups':
        return (n*(16*x + 120) + n*(n-1)//2 + 2**63) % 2**64 - 2**63
    if family == 'recursive_checker_alternatives':
        if not n:
            return x
        return 0 if x < 0 else x + min(x, n - 1) + 1
    if family == 'guarded_boxed_results':
        above = max(0, min(n, x+1))
        value = n*x + above*(above-1) - n*(n-1)//2
        return (value + 2**63) % 2**64 - 2**63
    if family == 'recursive_worker_callbacks':
        return n * (x + n) if n else x
    if family == 'literal_char_spines':
        # Unicode scalar sums independent of UTF-8 width and the generated traversal.
        sums = [0, 294, 955, 20013 + 128512, 3630 + 97 + 955, 3993]
        return sum(i if x < i else sums[i % 6] for i in range(n))
    if family == 'overloaded_literal_chunks':
        index = n if x < 0 else x % (n + 1)
        return (n + 1) * 257 + (33 if index == n else 65 + index % 26)
    if family == 'shared_list_spines':
        # Exactly min(n, max(0, x)) thresholds contribute a second cell.
        depth = n + min(n, max(0, x))
        pos = depth if x < 0 else x % (depth + 1)
        code = ord(str(x)[0]) if pos == depth else (65 if x < depth - pos else 30028)
        return (2 * (depth + len(str(x))) + 1) * 257 + 2 * code
    if family == 'shared_string_suffixes':
        first = ord(str(x)[0])
        marks = 65 + 30028 if n else first * 2
        return (260 + len(str(x)) + n) * 514 + first + marks
    if family == 'repeated_interval_boundaries':
        # Sentinels always exist. The first literal adds two points and the
        # adjacent second literal only adds its upper boundary.
        points = [0, 1114112]
        if n:
            points += [126, 127]
        if n > 1:
            points += [128]
        return sum(x >= point for point in points)
    if family == 'nullable_loop_exits':
        # Two visits per fresh loop lead to one terminal check. Subsequent
        # queued exits have lengths 1, 2, ..., n including that check.
        exits = n if x < 0 else min(x, n)
        return 2*n + 1 + exits*(exits + 1)//2
    if family == 'reversed_string_slices':
        # There are two scalar positions per slice and a final dollar sign.
        at = 0 if x < 0 else x % (2*n + 1)
        if at == 2*n:
            code = ord('$')
        elif at % 2:
            code = ord('!')
        else:
            code = ord(('αβ' if x < 0 else 'AB')[at // 2 % 2])
        return (2*n + 1) * 257 + code
    if family == 'module_string_literals':
        if not n:
            return x
        i = min(max(x, 0), n - 1)
        size, last = [(6, 101), (7, 101), (4, 108), (69, 120),
                      (62 + len(str(i)), 48 + i % 10)][i % 5]
        return size * 257 + last
    if family == 'escaped_string_runs':
        size = 13 * n + 1
        index = size - 1 if x < 0 else x % size
        codes = [112, 108, 97, 105, 110, 65, 55, 955, 66, 63, 34, 92, 10]
        return size * 257 + (33 if index == size - 1 else codes[index % 13])
    if family == 'mixed_unicode_literal':
        last = 16 * n + 1
        index = 0 if x < 0 else last if x == 0 else x % last
        code = ord('λ') if index == 0 else ord('界') if index == last else ord('a') + (index - 1) % 16
        return last + 1 + code
    if family == 'baseline':
        return x
    if family == 'ordered_worker_demands':
        if not n:
            return x
        total = n*x + (1 if x < 0 else -1)*n*(n+1)//2
        return (total + 2**63) % 2**64 - 2**63
    if family == 'parenthesized_operator_sites':
        return (x + n + 2**63) % 2**64 - 2**63
    if family == 'sparse_pattern_binders':
        weights = n * (n + 1) // 2
        if x < 0:
            delta = weights * x + n * (x + 3)
        elif x > 0:
            delta = weights * (x - 5) - n * x
        else:
            delta = weights
        return (x + delta + 2**63) % 2**64 - 2**63
    if family == 'wide_pattern_rows':
        if not n:
            return x
        # Independently sum the odd 1-based columns, including each weight.
        total = sum((x + column) * column for column in range(1, n+1, 2))
        result = total if x < 0 else -total
        return (result + 2**63) % 2**64 - 2**63
    if family in ('polymorphic_import_spine', 'duplicated_type_arguments'):
        return x
    if family == 'closed_dictionary_result':
        total = x - n // 2 + (x + n - 1 if n % 2 else 0)
        return (total + 2**63) % 2**64 - 2**63
    if family in ('recursive_dictionary_forwarding', 'recursive_dictionary_alias'):
        # Each Box/Tag pair contributes -1. An unpaired Box contributes seed + n - 1.
        seed = x + 1
        total = seed - n // 2 + (seed + n - 1 if n % 2 else 0)
        return (total + 2**63) % 2**64 - 2**63
    if family in ('repeated_dictionary_arguments', 'bounded_dictionary_arguments'):
        return (x + n + 2**63) % 2**64 - 2**63
    if family == 'captured_parameter_uses':
        total = n*x + n*(n+1)//2
        return (total + 2**63) % 2**64 - 2**63
    if family in ('flat_functions', 'inferred_functions', 'local_functions', 'mono_calls', 'poly_calls',
                  'class_declaration_reservations',
                  'tree_chain', 'balanced_tree', 'polymorphic_import_fanout'):
        return n*x + n*(n-1)//2
    if family == 'forward_nominal_fields':
        result = n*x + n*(n-1)//2 if n else x
        return (result + 2**63) % 2**64 - 2**63
    if family == 'datatype_validation_fanout':
        return x if n == 1 else n*max(0, x) + n*(n-1)//2
    if family == 'shared_datatype_fragments':
        return n*max(0, x) + n*(n-1)//2
    if family == 'boxed_closure_factory':
        offsets = n*(n+1)//2
        return x*(offsets + n) if x < 0 else n*(x + x*x) - offsets
    if family in ('delayed_packet_fanout', 'retained_packet_dependency'):
        offsets = n*(n-1)//2
        if x == 0:
            return offsets
        right_count = min(n, max(0, x + 4))
        right_offsets = right_count*(right_count-1)//2
        return right_count*(3-x) + (n-right_count)*(x+3) + offsets - 2*right_offsets
    if family == 'wide_thunk_captures':
        offsets = n * (n + 1) // 2
        if x < 0:
            # Four adjacent products expand to 4*x^2 + 28*x + 68.
            return n * (4*x*x + 28*x + 68) + offsets
        return n*x - offsets
    if family == 'nested_thunk_frames':
        # The left tree takes its first arm twice, the right its second twice.
        return (n*(n+1)*x + 2*n*(n-1)*(n+1)//3 + 36 + 2**63) % 2**64 - 2**63
    if family == 'overlapping_callback_captures':
        rounds = x & 15
        return (4 * n * n + 4) * rounds * (rounds + 1) // 2 + (4 * n * (n - 1) + 22) * rounds
    if family == 'shared_unit_captures':
        # Cell i contains 2*i+1. The first n odd numbers sum to n squared.
        return x + ((x & 31) + 1) * n * n
    if family == 'wide_private_and_shared_captures':
        return 4 * (n * x + n * (n - 1) // 2) + 3
    if family == 'medium_thunk_captures':
        a, b, c, d, e, f, g = range(x, x + 7)
        if x < 0:
            value = (a + b) * (c + d * e)
        elif x == 0:
            value = (a + b) * (c * d + e * f)
        else:
            value = (a + b * c) * (d * e + f * g)
        return n * value + n * (n + 1) // 2
    if family == 'captured_thunk_fanout':
        if x < 0:
            return x*n*(n+1)//2 + n*(9-x)*(2*x+3)
        return n*(x*(x+3) + (2*x+3)*(9+x))
    if family == 'repeated_ground_dictionary_demands':
        turns, rest = divmod(n, 4)
        lengths = 10 * turns + rest * (rest + 1) // 2
        return 2 * (abs(x) + lengths) + (2 if x == 0 else 1)
    if family == 'local_dictionary_branch_fanout':
        for threshold in range(n, 0, -1):
            x += threshold if x < threshold else -threshold
        return 1 if x < 0 else 2
    if family == 'nested_let_bodies':
        return (x + n*(n+1)//2 + 2**63) % 2**64 - 2**63
    if family == 'deep_application_proof':
        return (2*x + n + 2**63) % 2**64 - 2**63
    if family in ('dependency_chain', 'inferred_chain', 'higher_order_chain'):
        return x+n
    if family == 'inferred_poly_chain':
        positive = (x < 0) != (n % 2 == 1)
        return x+n if positive else -(x+n)
    if family == 'inferred_poly_functions':
        negative = max(0, min(n, x + 1))
        return n*x + n*(n-1)//2 - 2*(negative*x + negative*(negative-1)//2)
    if family == 'nested_worker_applications':
        key = x % 11 if x >= 0 else -((-x) % 11)
        if key == 6:
            return 0
        odd, even = (n + 1) // 2, n // 2
        # Alternating flags make odd rows return 3 twice for a negative key.
        # For a nonnegative key their saved calls contribute the sum of odd indices.
        result = 9*odd + even*(even+1) if key < 0 else odd*key + 2*odd*odd + 3*even
        return (result + 2**63) % 2**64 - 2**63
    if family == 'state_product_returns':
        # Only slot zero needs a retry. Every successful probe reads one.
        steps = max(x, 0)
        return 17*n*steps + sum((stride*steps) % 16 for stride in range(1, n + 1))
    if family == 'strict_product_steps':
        # No slot is negative. Compute the final positions without walking the arrays.
        steps = max(0, x)
        return n * steps + 31 * sum((stride * steps) % 16 for stride in range(1, n + 1))
    if family in ('data_state_actions', 'newtype_state_actions'):
        # Worker i returns (x+i+1) + (2x+2i+1). Sum the arithmetic progression.
        return (n * (3*x + 2) + 3*n*(n-1)//2 + 2**63) % 2**64 - 2**63
    if family == 'primitive_dictionaries':
        # The first branch cancels its offset. The second distributes a product.
        total = sum(x + 2 if x < i else (x+i)*(i+2) for i in range(n))
        return (total + 2**63) % 2**64 - 2**63
    if family == 'patricia_prefix_checks':
        # In unsigned order a split point is the midpoint of a range
        # twice as wide as the largest power of two dividing it.
        total = 0
        for i in range(n):
            key, midpoint = (x + 5*i + 3) % 2**64, (x - i) % 2**64
            if midpoint:
                half = 1
                while midpoint % (2 * half) == 0:
                    half *= 2
                if not midpoint - half <= key < midpoint + half:
                    total += i + 1
        return (total + 2**63) % 2**64 - 2**63
    if family == 'masked_int_chains':
        # Work directly in the retained low bits. The product may wrap at
        # 64 bits, and neither the product nor its XOR needs to fit a tag.
        total = 0
        for i in range(n):
            modulus = 2 ** (62 - i % 3)
            a = ((x << 40) + x * (435 + 2*i)) % modulus
            b = (x + i + 1) % modulus
            total += a + b - 2 * (a & b)
        return (total + 2**63) % 2**64 - 2**63
    if family == 'int64_expression_chains':
        modulus = 2**64
        total = 0
        for i in range(n):
            left = (x * (258 + 2*i) - i) % modulus
            right = (i + 3 - 13*x) % modulus
            total += left ^ (right >> (i % 64))
        return (total + 2**63) % modulus - 2**63
    if family == 'local_demand_scalar_loops':
        mask64 = (1 << 64) - 1
        if not n:
            return ((x & mask64) + 2**63) % 2**64 - 2**63
        total = 0
        ux = x & mask64
        for i in range(n):
            acc = (ux - i) & mask64
            if ((ux + i) & 1) == 0:
                base = (ux + i) & mask64
                factor = 1099511628211 + 2 * i
                for step in range(64):
                    mixed = ((acc * factor) ^ ((base + step) & mask64)) & mask64
                    acc = ((mixed >> 31) + (mixed & 2147483647)) & mask64
                total = (total + acc + base) & mask64
            else:
                left = (ux - i) & mask64
                right = (ux ^ (i + 17)) & mask64
                factor = 294499921 + 2 * i
                shift = (i % 31) + 1
                for step in range(64):
                    mixed = ((acc * factor) ^ (left ^ ((right + step) & mask64))) & mask64
                    acc = (mixed ^ (mixed >> shift)) & mask64
                total = (total + acc + (left ^ right)) & mask64
        return ((total & mask64) + 2**63) % 2**64 - 2**63
    if family == 'forwarded_worker_capture':
        argument = abs(x) if n else x
        return (x + argument + n + 2**63) % 2**64 - 2**63
    if family == 'conditional_field_loads':
        # All 64 keys have one leaf. Count each full permutation directly.
        cycles, tail = divmod(n, 64)
        return cycles * sum(3*k + 1 for k in range(64)) + sum(3 * ((x + 17*i) % 64) + 1 for i in range(tail))
    if family in ('recursive_lookup_workers', 'strict_recursive_lookup_workers', 'default_lookup_workers',
                  'mixed_lookup_workers', 'tagged_lookup_workers'):
        # Each stored key contributes once if its signed Int64 offset is visited.
        modulus = 2**64
        return sum(value for key, value in ((2, 17), (5, 41), (8, 73)) if (key - x) % modulus < n)
    if family == 'stable_recursive_workers':
        def remainder(number, divisor):
            return number % divisor if number >= 0 else -((-number) % divisor)

        # readInt and addInt operate on signed 64-bit words. Truncating
        # remainder keeps the sign of each input to the 24-argument function.
        score = 0
        for offset in range(3, 27):
            value = (x + offset + 2**63) % 2**64 - 2**63
            score = remainder(3*score + remainder(value, 31), 97)
        # Sum each recursion level across the table. Every 19 workers use
        # every residue exactly once, regardless of the starting position.
        cycles, rest = divmod(n, 19)
        total = n*(n+1)//2 + score
        for level in range(1, remainder(x, 11)+1):
            total += cycles*(18*19//2) + sum((level+i) % 19 for i in range(1, rest+1))
        return (total + 2**63) % 2**64 - 2**63
    if family in ('retained_curried_dependencies','retained_curried_job_list'):
        # Each tag is observed twice. The two weighted suffixes contribute
        # offsets 0, 4, -6, -24, -60 and -120 to each job.
        total = n * (42 * x - 206) + n * (n + 1)
        return (total + 2**63) % 2**64 - 2**63
    if family == 'escaping_curried_jobs':
        # The suffix offsets cancel in their original positions. Each endpoint
        # rotates the coefficients of the independently computed positional sum.
        total = n*(n-1)
        for endpoint in range(n):
            for position in range(12):
                field = (endpoint+position) % 12
                pair = 2*(x + field+1) if field < 8 else 2*x
                total += (1 << (11-position))*pair
        return (total + 2**63) % 2**64 - 2**63
    if family == 'captured_application_spines':
        if x < 0:
            total = n*x + sum(i % 12 for i in range(n)) + n*(n-1)//2
        else:
            total = n*x + sum((i-1) % 12 for i in range(n)) - n*(n-1)//2
        return (total + 2**63) % 2**64 - 2**63
    if family == 'wide_partial_workers':
        linear = n*(n-1)//2
        quadratic = n*(n-1)*(2*n-1)//6
        return (2*(x*linear + quadratic) + 26 + 2**63) % 2**64 - 2**63
    if family == 'curried_environment_prefix':
        linear = n*(n+1)//2
        quadratic = n*(n+1)*(2*n+1)//6
        total = 2*(x*linear + quadratic)
        return (total + 2**63) % 2**64 - 2**63
    if family == 'inferred_quantified_tuples':
        return (n*x + n*(n+1)//2 + 2**63) % 2**64 - 2**63
    if family == 'curried_callback_relay':
        return (n*x + n*(n-1)//2 + 2**63) % 2**64 - 2**63
    if family == 'inferred_branch_parameters':
        return (x + min(n, max(0, x)) + 2**63) % 2**64 - 2**63
    if family == 'polymorphic_fanout':
        offsets = n*x + n*(n-1)//2
        return n*x + offsets + (offsets if x < 0 else -offsets)
    if family == 'polymorphic_box_fanout':
        return n*x + (n*(n-1) if x < 0 else 0)
    if family == 'inferred_dictionary_prefix':
        label_length = len(str(x % n)) + 4 if x >= 0 else (7 if x % n else 5)
        return x + 2 * label_length
    if family == 'polymorphic_scanner_cases':
        return x + 4 + (1 if x < 0 else len(f'mark{x % n}'))
    if family == 'strict_constructor_spines':
        total = 1025 * (n * (x + 513) + n * (n - 1) // 2)
        return (total + 2**63) % 2**64 - 2**63
    if family == 'polymorphic_tree_fold':
        total = 3*n*x + n*(n-1)//2
        return (total + 2**63) % 2**64 - 2**63
    if family == 'pattern_argument_endings':
        total = x + n * (n + 1) // 2
        return (total + 2**63) % 2**64 - 2**63
    if family == 'single_token_infix_sites':
        return x + n
    if family == 'nested_recursive_monad_peers':
        # Each of four peers takes n ticks plus one local tick. The peer
        # offsets add 1 + 2 + 3 + 4 during the complete circuit.
        return x + 4*n + 14
    if family == 'recursive_monad_peers':
        return x + 4*n + 10
    if family == 'local_recursive_checks':
        # The outer choices visit one complete ring. The three leaves are
        # two levels below the root, and the left choice falls back at depth one.
        count = max(n, 1)
        return x + 11 + n * (n - 1) // 2 + 3 * (2 % count) + 1 % count
    if family == 'checked_groups_then_dictionary':
        count = 4 * n
        arm = x % 12
        prefix = sum(x*(arm+1) + i + 2*arm+1 if x < i+arm else x+3*arm+2-i for i in range(count)) if count else x
        return prefix + n * (n + 1) // 2 + 2 * n
    if family in ('local_monadic_dictionary_uses', 'ground_monadic_dictionary_uses'):
        return x + n*(n+1)//2 + 2*n
    if family == 'inferred_monadic_recursion':
        return ((n + 1)*x + 2**63) % 2**64 - 2**63
    if family == 'bounded_optional_writers':
        offsets = n * (n - 1) // 2
        if x < 0:
            return 10 * n + offsets
        def wrap(i):
            return (i + 2**63) % 2**64 - 2**63
        return offsets + 6*n + sum(len(str(wrap(x+i))) for i in range(n))
    if family == 'inferred_constructor_writers':
        count = n * (n + 1) // 2
        offsets = count - n
        value = (x * count + offsets) if x > 0 else (-n * x - offsets) if x < 0 else -count
        return (value + 2**63) % 2**64 - 2**63
    if family == 'mixed_recursive_decoder':
        if x < 0:
            return 7
        if x >= n:
            return -37
        return (x + 2) ** 2 + 10
    if family == 'signed_decoder_selectors':
        if x < 0 or x >= n:
            return -99
        return -11 if x == 0 else (x + 2) * (x + 1) + 2 * x - 1
    if family == 'recursive_choice_chain':
        # The last reached threshold determines which argument survives.
        index = max(0, x)
        total = x + index + (1 if min(n, index) % 2 == 0 else -1)
        return (total + 2**63) % 2**64 - 2**63
    if family == 'word_rotation_pipeline':
        # Rotation multiplies by two modulo 2^16 - 1 for each bit moved.
        # Preserve the all-ones word, the second representation of zero.
        word = x % 65536
        return word if word == 65535 else word * pow(2, 5*n, 65535) % 65535
    if family == 'joined_integer_tests':
        # Odd steps add the next odd number to the magnitude. Even steps
        # restore its sign, so each pair adds one more term of a square.
        magnitude = (x & 65535) + ((n+1)//2)**2
        return -magnitude if n % 2 else magnitude
    if family == 'guarded_modular_sums':
        return sum((x + i) % 4096 for i in range(1, n+1))
    if family == 'quotient_let_chain':
        return x + 1
    if family == 'utf8_word_order':
        # The first min(n, max(0, x)) pairs contribute their negative weight.
        negative = min(n, max(0, x))
        return n * (n + 1) // 2 - negative * (negative + 1)
    if family == 'overlapping_string_rows':
        return x + 1 if 0 <= x < n else 0
    if family == 'wide_equation_rows':
        return x if x < 0 else x + n - 1
    if family == 'shared_callback_let_chain':
        computed = max(0, min(n, x+1))
        magnitude = abs(x) * pow(abs(x+2), computed, 251) * pow(abs(x+1), n-computed, 251) % 251
        return -magnitude if x < 0 and n % 2 == 0 else magnitude
    if family == 'queued_callback_let_chain':
        value = (n+1)*x + max(0, min(n, x+1))
        return -(abs(value) % 251) if value < 0 else value % 251
    if family == 'deferred_constructor_spine':
        return 0 if x < 0 else x+n-1
    if family == 'repeated_thunk_code':
        return n * (x - 1) if x < 0 else n * (n - x)
    if family == 'strict_product_arguments':
        # Each worker wraps its first field modulo 16, independently of the clock.
        steps = max(0, x)
        return n*steps + 31*sum((steps*stride) % 16 for stride in range(1, n + 1))
    if family == 'worker_result_cases':
        return sum(x-i if x < i else 2*x for i in range(n))
    if family == 'checked_constructor_dispatch':
        steps = min(max(x, 0), n)
        return (steps + 1) * (2*x - steps) // 2
    if family == 'signed_constructor_cases':
        return x + int(x >= 0 or n >= 2)
    if family == 'local_recursive_pairs':
        # Each odd depth terminates in second, contributing 2, 4, ..., 2*floor(n/2).
        pairs = n // 2
        return (n*x + pairs*(pairs+1) + 2**63) % 2**64 - 2**63
    if family == 'ascending_constructor_index':
        total = (n + 1) * x + n * (n + 1) // 2
        return (total + 2**63) % 2**64 - 2**63
    if family == 'independent_fragment_roots':
        # The linear coefficient sums the ordinals. The offset is the sum of squares.
        total = x * (1 + n*(n+1)//2) + n*(n+1)*(2*n+1)//6
        return (total + 2**63) % 2**64 - 2**63
    if family == 'postorder_spines':
        # Each fork increments its left result and adds thrice its right ordinal.
        return ((3*n+1)*x + n + 3*n*(n+1)//2 + 2**63) % 2**64 - 2**63
    if family in ('inferred_self_recursion', 'mixed_self_recursion', 'mixed_closed_components'):
        initial = x if family == 'mixed_closed_components' else n*x
        return (initial + n*(n+1) + 2**63) % 2**64 - 2**63
    if family == 'inferred_recursive_bindings':
        width = max(n, 1)
        offset = max(0, x) % (width + 1) % width
        return (x + offset + 2**63) % 2**64 - 2**63
    if family == 'recursive_ring':
        return max(0,x) % n
    if family == 'mixed_parser_recursion':
        cycles, remainder = divmod(max(0, x), n)
        # Each full circuit adds 1 through n. The stopping rule returns its index.
        return cycles * n * (n + 1) // 2 + remainder * (remainder + 1) // 2 + remainder
    if family == 'wide_case':
        return x + 2 * max(0, min(x, n-1)) + 1
    if family == 'scoped_ground_method_calls':
        return (n * x + n * (n - 1) // 2 + 2**63) % 2**64 - 2**63
    if family == 'repeated_evidence_scopes':
        return (n*x + n*(n-1)//2 + (n if x else 0) + 2**63) % 2**64 - 2**63
    if family == 'imported_contract_reference_fanin':
        if n == 0:
            return (x + 2**63) % 2**64 - 2**63
        fan = min(n, 16)
        # prov_j(z) = z + j + 1; sum_{i=0..n-1} sum_{j=0..fan-1} (x + i + j + 1)
        total = n * fan * x + fan * (n * (n - 1) // 2) + n * (fan * (fan + 1) // 2)
        return (total + 2**63) % 2**64 - 2**63
    if family == 'interleaved_scoped_evidence':
        # even i: (x + i + 1) + (x + 2) = 2x + i + 3
        # odd  i: (x + i + 3) + (x + 4) = 2x + i + 7
        even_cnt = (n + 1) // 2
        odd_cnt = n // 2
        total = 2 * n * x + (n * (n - 1) // 2) + 3 * even_cnt + 7 * odd_cnt
        return (total + 2**63) % 2**64 - 2**63
    if family == 'visible_instance_inventory':
        selected = min(1, n) if x < 0 else n
        return (x + 7*selected + 2**63) % 2**64 - 2**63
    if family == 'dictionary_callback_domains':
        return (n*(17*x+120) + 8*n*(n-1) + 2**63) % 2**64 - 2**63
    if family == 'inferred_callback_domains':
        per_call = 3*x + (2 if x < 0 else 3)
        return (n*per_call - n*(n-1) + 2**63) % 2**64 - 2**63
    if family == 'inferred_selector_arguments':
        return (n*x + n*(n-1)//2 + 2**63) % 2**64 - 2**63
    if family == 'inferred_constructor_applications':
        return (n*x - n*(n-1)//2 + 2**63) % 2**64 - 2**63
    if family in ('inferred_local_identity', 'signed_local_identity'):
        offset = n*(n+1)//2
        return (n*x + (-offset if x < 0 else offset) + 2**63) % 2**64 - 2**63
    if family == 'unsigned_evidence_scopes':
        return (n*x + n*(n+1)//2 + 2**63) % 2**64 - 2**63
    if family == 'polymorphic_instance_helpers':
        # Every payload reaches its filled branch. The offsets form 1..n.
        total = n*x + n*(n+1)//2
        return (total + 2**63) % 2**64 - 2**63
    if family == 'class_instances':
        return x*n*(n+1)//2 + n*(n-1)*(n+1)//3
    if family == 'dependency_diamonds':
        change = n*(n+1)//2
        return x + change if x < 0 else x - change
    if family == 'captured_closures':
        return x * n * (n + 1) // 2 - n * (n + 1) * (2 * n + 1) // 6
    if family == 'closed_field_projection':
        small = -(abs(x) % 11) if x < 0 else x % 11
        if n == 0:
            return small
        offsets = n * (n + 1) // 2
        return n * (3 * small + 1) + offsets if small < 0 else n * (4 * small + 2) - offsets
    if family == 'wide_product':
        return x * n * (n + 1) // 2 + n * (n + 1) * (n + 2) // 6
    if family == 'rank2_arguments':
        right_sites = n // 2
        left_sites = n - right_sites
        increments = (left_sites if x < 0 else 0) + (right_sites if x > 0 else 0)
        return (left_sites + 2 * right_sites) * x + n * (n - 1) // 2 + increments
    if family in ('irregular_literal_table', 'decoder_pipeline'):
        return data_shapes.expected(family, n, x)
    if family in ('nested_poly_types', 'rank2_callbacks'):
        return rank_shapes.expected(family, n, x)
    if family == 'chained_array_scans':
        # Each array element contributes once at each of the n levels.
        return 3 * (n * x + n * (n + 1) // 2)
    if family == 'state_updates':
        return n//2 - x if n % 2 else x + n//2
    if family == 'literal_table':
        return x*n*(n-1)//2 + n*(n+1)//2
    raise ValueError(family)


def expected_output(family, size, argument):
    if family == 'wide_case' and argument == '--all':
        return ''.join(f'{2*i+1}\n' for i in range(size))
    return f'{expected(family, size, argument)}\n'


def coordinates(sizes=None, families=None, baseline_family=None):
    if sizes is None:
        sizes = REGISTRY['matrices']['default']['sizes']
    selected = REGISTRY['matrices']['default']['families'] if families is None else list(families)
    unknown = [f for f in selected if f != 'baseline' and f not in FAMILIES]
    if unknown:
        raise ValueError('unknown families: ' + ', '.join(unknown))
    cells = [(family, n) for family in selected for n in ((0,) if family == 'baseline' else sizes)]
    if baseline_family is not None and (
        not REGISTRY['families'].get(baseline_family, {}).get('matched_zero') or
        {family for family, _ in cells} != {'baseline', baseline_family}
    ):
        raise ValueError('a matched baseline requires the zero cell and exactly its growing family')
    return cells


def generate(out, sizes=None, families=None, baseline_family=None):
    return generate_cells(out, coordinates(sizes, families, baseline_family), baseline_family)


def generate_cells(out, cells, baseline_family=None):
    """Write the selected coordinates, retaining the full request's zero-size workload."""
    out = Path(out)
    out.mkdir(parents=True, exist_ok=False)
    cases = []
    for family, n in cells:
        source_family = baseline_family if family == 'baseline' and baseline_family else family
        identity = f'{family}-{n}'
        directory = out/identity; directory.mkdir()
        source = directory/'Main.hs'; source.write_text(program(source_family,n))
        inputs = [-1,0,n+3] if family == 'recursive_ring' else [-1,0,7]
        if family == 'literal_char_spines':
            inputs = [-1, n//2, n]
        elif family == 'shared_list_spines':
            inputs = list(dict.fromkeys([-1, 0, n // 2, n - 1, n, n + 1, 2 * n, 2 * n + 1]))
        elif family == 'overloaded_literal_chunks':
            inputs = list(dict.fromkeys([-1, 0, 25, 26, n - 1, n, n + 1]))
        elif source_family == 'imported_instruction_index':
            inputs = [-1, 0, 1, 2, 3, 7]
        elif source_family == 'repeated_interval_boundaries':
            inputs = [-1, 0, 125, 126, 127, 128, 1114111, 1114112]
        elif source_family == 'nullable_loop_exits':
            inputs = list(dict.fromkeys([-1, 0, 1, n//2, n - 1, n, n + 1]))
        elif family == 'reversed_string_slices':
            inputs = list(dict.fromkeys([-1, 0, 1, 2, 2*n-2, 2*n-1, 2*n, 2*n+1]))
        elif family == 'escaped_string_runs':
            inputs = list(dict.fromkeys([-1, 0, 5, 6, 7, 9, 10, 11, 12, 13 * n]))
        elif family == 'module_string_literals':
            inputs = list(dict.fromkeys([-1, 0, 1, 2, 3, 4, n//2, n-1, n+1]))
        elif family == 'recursive_checker_alternatives':
            inputs = list(dict.fromkeys([-1, 0, n // 2, n - 1, n + 1]))
        elif family == 'call_live_workers':
            inputs = [-18, -1, 0, 1, 2, 7, 16, 17]
        elif family == 'wide_case':
            inputs = [-1, n//2, n, '--all']
        elif family in ('sparse_pattern_binders', 'visible_instance_inventory', 'repeated_evidence_scopes'):
            inputs = [-2**63, -1, 0, 7, 2**63-1]
        elif family == 'closed_field_projection':
            inputs = [-2**63, -57, -1, 0, 1, 7, 12, 2**63-1]
        elif family == 'state_product_returns':
            inputs = [-1, 0, 1, 15, 16, 17, 513]
        elif family == 'strict_product_steps':
            inputs = [-1, 0, 1, 15, 16, 17, 257]
        elif family == 'primitive_dictionaries':
            inputs = [-3, 0, n//2, n + 1, 2**62 - 1]
        elif source_family in ('int64_expression_chains', 'masked_int_chains', 'patricia_prefix_checks',
                               'local_demand_scalar_loops'):
            inputs = [-2**63, -2**62-1, -2**62, -1, 0, 1, 2**62-1, 2**62, 2**63-1]
        elif family in ('nested_worker_applications', 'wide_partial_workers'):
            inputs = [-2**63, -7, -1, 0, 6, 7, 17, 2**63-1]
        elif family == 'conditional_field_loads':
            inputs = [-2**63, -1, 0, 31, 32, 63, 2**63-1]
        elif family == 'tagged_lookup_workers':
            inputs = list(dict.fromkeys([-n, 3 - n, 5 - n//2, 8, 9]))
        elif family in ('recursive_lookup_workers', 'strict_recursive_lookup_workers', 'default_lookup_workers', 'mixed_lookup_workers'):
            inputs = [3 - n, 5 - n//2, 8, 9]
        elif family == 'decoder_pipeline':
            inputs = data_shapes.inputs(family, n)
        elif family == 'rank2_callbacks':
            inputs = [-1, n//2, n]
        elif family == 'inferred_dictionary_prefix':
            inputs = [-n-1, -n, n-1]
        elif family == 'strict_product_arguments':
            inputs = [-1, 0, 1, 15, 16, 17, 257]
        elif family in ('worker_result_cases', 'checked_constructor_dispatch', 'repeated_thunk_code'):
            inputs = [-1, 0, n//2, 2*n+3]
        elif source_family == 'bounded_optional_writers':
            inputs = [-9, 0, 9, 99, 2**63-1]
        elif source_family == 'inferred_constructor_writers':
            inputs = [-9, -1, 0, 3, 17]
        elif source_family == 'mixed_recursive_decoder':
            inputs = [-5, 0, n//2, n-1, n+2] if n >= 3 else [-5, -1, 0, 1, 2]
        elif source_family == 'signed_decoder_selectors':
            inputs = [-1, 0, n//2, n-1, n+1] if n >= 3 else [-2, -1, 0, 1, 7]
        elif family == 'mixed_parser_recursion':
            inputs = [-1, 0, n-1, n, 2*n+1]
        elif family == 'local_dictionary_branch_fanout':
            limit = n*(n+1)//2 + 1
            inputs = [-limit, 0, limit]
        elif family == 'recursive_choice_chain':
            inputs = sorted({-1, 0, 1, n-1, n, n+1})
        elif family in ('shared_callback_let_chain', 'queued_callback_let_chain'):
            inputs = [1, 7, 19]
        elif family in ('captured_closures', 'wide_product'):
            inputs = [-n-1, 0, n+1]
        case = {'id':identity,'family':family,'size':n,'source':str(source.resolve()),
            'source_sha256':hashlib.sha256(source.read_bytes()).hexdigest(),'source_bytes':source.stat().st_size,
            'inputs':inputs, 'expected_stdout':[expected_output(source_family,n,x) for x in inputs],
            'syntax':'shared-haskell-v1; identical source bytes for GHC and MLF',
            'route':'one Main module, imports fixed MLF.Primitive; main reads runtime argv'}
        if family == 'retained_packet_dependency':
            library=directory/'PacketLibrary.hs'
            library.write_text(HEADER.replace('module Main (main)', 'module PacketLibrary') +
                               packet_declarations(n) + '}\n')
            case.update(dependency={'source':str(library.resolve()),
                         'module':'PacketLibrary','sha256':hashlib.sha256(library.read_bytes()).hexdigest()},
                        route='PacketLibrary and Main both start from source')
        libraries = []
        if source_family in ('retained_curried_dependencies','retained_curried_job_list'):
            library = (cold_curried_job_list(n) if source_family == 'retained_curried_job_list'
                       else cold_curried_library(n))
            libraries = [('CurryLibrary', library, None), ('CurryFacade', cold_curried_facade(), None)]
            case['route'] = 'CurryLibrary, CurryFacade and Main all start from source'
        elif source_family == 'imported_closed_functions':
            # Each tail forwarder causes its provider's pinned object to be opened.
            select = ('select :: forall a. Bool -> a -> a -> a;\n'
                      'select condition yes no = if condition then yes else no\n}\n')
            up = HEADER.replace('module Main (main)', 'module Increase')
            up += ('shift :: Int -> Int;\nshift x = addInt x 5;\n'
                   'keep :: Int -> Int -> Int;\nkeep x ignored = x;\n') + select
            down = HEADER.replace('module Main (main)', 'module Decrease')
            down += 'shift :: Int -> Int;\nshift x = subInt x 7;\n' + select
            steps = HEADER.replace('module Main (main)', 'module ImportedSteps')
            steps += 'import qualified Increase as Up;\nimport qualified Decrease as Down;\n'
            for i in range(n):
                provider = 'Up' if i % 2 == 0 else 'Down'
                steps += (f'loop{i} :: Int -> Int -> Int -> Int;\n'
                          f'loop{i} x remaining acc = {provider}.select (ltInt remaining 1) acc '
                          f'(loop{i} x (subInt remaining 1) '
                          '(Up.keep (addInt (Up.shift acc) (Down.shift x)) (quotInt 1 0)));\n')
            calls = [f'(loop{i} x 512 x)' for i in range(n)]
            total = balanced(calls, lambda a, b: f'(addInt {a} {b})') if calls else '0'
            steps += f'runSteps :: Int -> Int;\nrunSteps x = {total}\n}}\n'
            libraries = [('Increase', up, []), ('Decrease', down, []),
                         ('ImportedSteps', steps, ['Increase', 'Decrease'])]
            case['route'] = 'A consumer calls distinct qualified providers and drops an unevaluated argument'
        elif source_family == 'imported_instruction_index':
            # The consumer needs one projection from a library with a growing public interface.
            index = HEADER.replace('module Main (main)', 'module InstructionIndex')
            index += ('data Code = Stop | Cell Int Code;\n'
                      'fetch :: Code -> Int -> Int;\n'
                      'fetch code pc = case code of { Stop -> subInt 0 1; Cell word rest -> '
                      'if eqInt pc 0 then word else fetch rest (subInt pc 1) };\n')
            for i in range(n):
                index += (f'patch{i} :: Code -> Code;\n'
                          f'patch{i} code = case code of {{ Stop -> Stop; Cell word rest -> '
                          f'Cell (addInt word {i+1}) rest }};\n')
            libraries = [('InstructionIndex', index + '}\n', [])]
            case['route'] = 'One instruction lookup from a cold provider with n other public operations'
        elif source_family == 'imported_predicates':
            search = HEADER.replace('module Main (main)', 'module Search')
            search += ('exists :: (Int -> Bool) -> Int -> Bool;\n'
                       'exists f n = if ltInt n 1 then False else '
                       'if f n then True else exists f (subInt n 1)\n}\n')
            consumer = HEADER.replace('module Main (main)', 'module Searches') + 'import Search;\n'
            for i in range(n):
                consumer += (f'probe{i} :: Int -> Int;\n'
                             f'probe{i} x = if exists (\\k -> eqInt x (addInt k {i})) 2048 '
                             'then 1 else 0;\n')
            calls = [f'(probe{i} x)' for i in range(n)]
            total = balanced(calls, lambda a, b: f'(addInt {a} {b})') if calls else '0'
            consumer += f'hits :: Int -> Int;\nhits x = {total}\n}}\n'
            libraries = [('Search', search, []), ('Searches', consumer, ['Search'])]
            case['route'] = 'Recursive search crosses a crate boundary with captured predicates'
        elif source_family == 'imported_primitive_functions':
            ops = HEADER.replace('module Main (main)', 'module Operations')
            ops += ('plus :: Int -> Int -> Int;\nplus = addInt;\n'
                    'times :: Int -> Int -> Int;\ntimes = mulInt;\n'
                    'select :: forall a. Bool -> a -> a -> a;\n'
                    'select condition yes no = if condition then yes else no\n}\n')
            accum = HEADER.replace('module Main (main)', 'module Accumulators') + 'import Operations;\n'
            for i in range(n):
                accum += (f'loop{i} :: Int -> Int -> Int -> Int;\n'
                          f'loop{i} x remaining value = select (ltInt remaining 1) value '
                          f'(loop{i} x (subInt remaining 1) (plus value (times x 3)));\n')
            calls = [f'(loop{i} x 1024 x)' for i in range(n)]
            total = balanced(calls, lambda a, b: f'(addInt {a} {b})') if calls else '0'
            accum += f'total :: Int -> Int;\ntotal x = {total}\n}}\n'
            libraries = [('Operations', ops, []), ('Accumulators', accum, ['Operations'])]
            case['route'] = 'Accumulators calls primitive aliases from the checked Operations crate'
        elif source_family == 'tail_forwarding_import':
            branch = HEADER.replace('module Main (main)', 'module Branch')
            branch += 'chooseBranch :: forall a. Bool -> a -> a -> a;\nchooseBranch p x y = if p then x else y\n}\n'
            walker = HEADER.replace('module Main (main)', 'module ForwardWalk') + 'import Branch;\n'
            for i in range(n):
                walker += (f'walk{i} :: Int -> Int -> Int;\n'
                           f'walk{i} seed k = chooseBranch (ltInt 0 k) (walk{i} seed (subInt k 1)) '
                           f'(chooseBranch (eqInt k 0) (addInt seed 1) (quotInt 1 k));\n')
            calls = [f'(walk{i} x 50000)' for i in range(n)]
            total = balanced(calls, lambda a, b: f'(addInt {a} {b})') if calls else '0'
            walker += f'runWalks :: Int -> Int;\nrunWalks x = {total}\n}}\n'
            libraries = [('Branch', branch, []), ('ForwardWalk', walker, ['Branch'])]
            case['route'] = 'Main uses the recursive ForwardWalk crate, which imports the polymorphic Branch crate'
        elif source_family == 'metadata_import_fanout' and n:
            seed = HEADER.replace('module Main (main)', 'module Seed')
            libraries = [('Seed', seed + 'seed :: Int -> Int;\nseed x = addInt x 1\n}\n', [])]
            for i in range(1,n+1):
                module = f'Branch{i}'
                header = HEADER.replace('module Main (main)', 'module '+module)
                contents = header + f'import Seed;\nbranch{i} :: Int -> Int;\nbranch{i} x = addInt (seed x) {i}\n}}\n'
                libraries.append((module, contents, ['Seed']))
            case['route'] = 'Main imports every branch and their shared Seed crate from source'
        elif source_family == 'imported_contract_reference_fanin' and n:
            fan = min(n, 16)
            prov = HEADER.replace('module Main (main)', 'module FanProvider')
            prov_decls = ''.join(f'prov{j} :: Int -> Int;\nprov{j} z = addInt z {j + 1};\n' for j in range(fan))
            # Add extra unused exported declarations to exercise on-demand ParameterInventory.
            extra_decls = ''.join(f'unused{j} :: Int -> Int;\nunused{j} z = addInt z {j + 100};\n' for j in range(fan))
            libraries = [('FanProvider', prov + prov_decls + extra_decls + 'dummy :: Int;\ndummy = 0\n}\n', [])]
            case['route'] = 'Main consumes dense fan-in of imported typed contracts from FanProvider'
        if libraries:
            dependencies = []
            for module, contents, imports in libraries:
                dep = directory/(module+'.hs')
                dep.write_text(contents)
                row = {'source':str(dep.resolve()),'module':module,
                       'sha256':hashlib.sha256(dep.read_bytes()).hexdigest()}
                if imports is not None:
                    row['imports'] = imports
                dependencies.append(row)
            case['dependencies'] = dependencies
        if source_family != family:
            case['matched_baseline_for'] = source_family
        cases.append(case)
    (out/'cases.json').write_text(json.dumps(cases,indent=2)+'\n')
    return cases
