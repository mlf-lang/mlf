"""Build the source overlay for the per-group cache mutation control."""
import re


def add_unit_constructor(source):
    # Match the singleton declaration across layout changes. Leave the closing
    # bracket and all surrounding source in place.
    unit = re.compile(
        r'^unitDeclaration\s*=\s*DataDecl\s+"MLFLegacyUnit"\s*\[\s*\]\s*'
        r'\[\s*ConstructorDecl\s+"MLFLegacyUnit"\s*\[\s*\](?=\s*\])', re.MULTILINE)
    changed, count = unit.subn(r'\g<0>, ConstructorDecl "ExtraUnit" []', source)
    if count != 1 or '"ExtraUnit"' in source:
        raise ValueError('expected one unitDeclaration and no existing ExtraUnit')
    return changed
