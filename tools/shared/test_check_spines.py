"""Exercise the independent X checker on 2 and 8 MiB OS stacks.

python3 -B tools/shared/test_check_spines.py --build-receipt .mlf-build/shared-ghc/receipt.json
"""

if __name__ == '__main__':
    # This standalone invocation uses the same packages, authenticated
    # producer and per-process stack limits as the traversal regression.
    import test_traversal_stack as stack

    stack.FIXTURE = stack.FIXTURE.with_name('CheckSpines.hs')
    stack.CASES = (
        'abs let type-app arg case alt rec rhs proof left steps variable direct mixed '
        'bad-arg bad-fn bad-step bad-var bad-kind bad-body cached spine '
        'bad-row bad-arity bad-bound bad-rec rows'
    ).split()
    stack.main()
