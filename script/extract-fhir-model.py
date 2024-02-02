#!/usr/bin/env python3
# SPDX-License-Identifier: AGPL-3.0-or-later
"""Extract the compact FHIR model tables used by schematicl-fhirpath.

usage: extract-fhir-model.py [r4|r5]

Downloads the official FHIR spec bundles for the given release (cached
in --cache-dir) and writes:

  source/fhirpath/model/<release>.json
      elements: path -> [sorted type codes, min, max]
                (contentReference targets as "#Path", FHIRPath system
                types as "System.X")
      target-profiles: path -> [sorted targetProfile canonicals]
                (reference elements only, the union over the element's
                type entries)
      bases: type name -> base type name (subsumption chain)
      primitives / complex / resources: kind membership
      constraints: key -> [severity, expression, human]
      path-constraints: path -> [keys] (root paths included)
      primitive-regex: primitive type -> value regex
                       (from the regex extension on <type>.value)
      bindings: path -> [strength, valueSet URL]
                (required/extensible only)

  source/fhirpath/model/<release>-terminology.json
      codesystems: url -> [codes...] (content=complete only, nested
                   concepts flattened)
      valuesets: url -> {include, exclude, open} — compose clauses with
                 system/codes/import; any filter clause marks the
                 expansion open

Sources from https://hl7.org/fhir/<RELEASE>/: profiles-types.json,
profiles-resources.json, valuesets.json, plus (R4 only — R5 moved them
to the hl7.terminology package) v3-codesystems.json and v2-tables.json.

Stdlib only. Re-running is idempotent given the same spec downloads.
"""
import argparse
import json
import os
import urllib.request

PROFILE_SOURCES = ['profiles-types.json', 'profiles-resources.json']
TERMINOLOGY_SOURCES = {
    'r4': ['valuesets.json', 'v3-codesystems.json', 'v2-tables.json'],
    'r5': ['valuesets.json'],
}
REGEX_EXT = 'http://hl7.org/fhir/StructureDefinition/regex'
KINDS = ('primitive-type', 'complex-type', 'resource')


def fetch(base_url, cache_dir, name):
    path = os.path.join(cache_dir, name)
    if not os.path.exists(path):
        print('downloading', base_url + name)
        urllib.request.urlretrieve(base_url + name, path)
    return json.load(open(path))


def structure_definitions(bundle):
    for entry in bundle['entry']:
        sd = entry['resource']
        if (sd.get('resourceType') == 'StructureDefinition'
                and sd.get('derivation') != 'constraint'
                and sd.get('kind') in KINDS):
            yield sd


def extract_model(bundles):
    elements = {}
    target_profiles = {}
    bases = {}
    kinds = {k: [] for k in KINDS}
    constraints = {}
    path_constraints = {}
    primitive_regex = {}
    bindings = {}

    for bundle in bundles:
        # bases come from every StructureDefinition, even constraints
        for entry in bundle['entry']:
            sd = entry['resource']
            if sd.get('resourceType') != 'StructureDefinition':
                continue
            base = sd.get('baseDefinition', '')
            if base.startswith('http://hl7.org/fhir/StructureDefinition/'):
                bases[sd['name']] = base.rsplit('/', 1)[1]
        for sd in structure_definitions(bundle):
            kind = sd['kind']
            name = sd['name']
            kinds[kind].append(name)
            for element in sd.get('snapshot', {}).get('element', []):
                path = element['path']
                if '.' in path:
                    types = []
                    targets = []
                    if 'contentReference' in element:
                        types = ['#' + element['contentReference'].lstrip('#')]
                    else:
                        for t in element.get('type', []):
                            code = t.get('code', '')
                            if code.startswith('http://hl7.org/fhirpath/System.'):
                                code = 'System.' + code.rsplit('.', 1)[1]
                            types.append(code)
                            targets.extend(t.get('targetProfile', []))
                            if kind == 'primitive-type' and path.endswith('.value'):
                                for ext in t.get('extension', []):
                                    if ext.get('url') == REGEX_EXT:
                                        primitive_regex[name] = ext.get('valueString')
                    if types:
                        elements[path] = [sorted(set(types)),
                                          element.get('min', 0),
                                          element.get('max', '*')]
                    if targets:
                        target_profiles[path] = sorted(set(targets))
                keys = []
                for constraint in element.get('constraint', []):
                    key = constraint.get('key')
                    expression = constraint.get('expression')
                    if not (key and expression):
                        continue
                    constraints.setdefault(
                        key, [constraint.get('severity', 'error'), expression,
                              constraint.get('human', '')])
                    keys.append(key)
                if keys:
                    path_constraints[path] = sorted(set(keys))
                binding = element.get('binding')
                if binding and binding.get('valueSet'):
                    strength = binding.get('strength')
                    if strength in ('required', 'extensible'):
                        bindings[path] = [strength,
                                          binding['valueSet'].split('|')[0]]

    return {'elements': elements, 'target-profiles': target_profiles,
            'bases': bases,
            'primitives': sorted(kinds['primitive-type']),
            'complex': sorted(kinds['complex-type']),
            'resources': sorted(kinds['resource']),
            'constraints': constraints,
            'path-constraints': path_constraints,
            'primitive-regex': primitive_regex,
            'bindings': bindings}


def collect_codes(concepts, out):
    for concept in concepts:
        code = concept.get('code')
        if code is not None:
            out.append(code)
        collect_codes(concept.get('concept', []), out)


def extract_terminology(bundles):
    codesystems = {}
    valuesets = {}
    for bundle in bundles:
        for entry in bundle['entry']:
            resource = entry['resource']
            if resource['resourceType'] == 'CodeSystem':
                if resource.get('content') == 'complete':
                    codes = []
                    collect_codes(resource.get('concept', []), codes)
                    if codes and resource['url'] not in codesystems:
                        codesystems[resource['url']] = codes
            elif resource['resourceType'] == 'ValueSet':
                compose = resource.get('compose')
                if not compose or resource['url'] in valuesets:
                    continue
                is_open = [False]

                def convert(clauses):
                    result = []
                    for clause in clauses or []:
                        if clause.get('filter'):
                            is_open[0] = True
                            continue
                        e = {}
                        if 'system' in clause:
                            e['system'] = clause['system']
                        if 'concept' in clause:
                            e['codes'] = [c['code'] for c in clause['concept']]
                        if 'valueSet' in clause:
                            e['import'] = [u.split('|')[0]
                                           for u in clause['valueSet']]
                        result.append(e)
                    return result

                valuesets[resource['url']] = {
                    'include': convert(compose.get('include')),
                    'exclude': convert(compose.get('exclude')),
                    'open': is_open[0]}
    return {'codesystems': codesystems, 'valuesets': valuesets}


def main():
    root = os.path.dirname(os.path.dirname(os.path.abspath(__file__)))
    parser = argparse.ArgumentParser(description=__doc__.splitlines()[0])
    parser.add_argument('release', nargs='?', default='r4',
                        choices=sorted(TERMINOLOGY_SOURCES),
                        help='FHIR release (default: r4)')
    parser.add_argument('--cache-dir',
                        help='where downloaded spec bundles are cached '
                             '(default: vendor/fhir-spec/<release>)')
    parser.add_argument('--model-dir',
                        default=os.path.join(root, 'source', 'fhirpath', 'model'),
                        help='output directory')
    args = parser.parse_args()
    release = args.release
    base_url = f'https://hl7.org/fhir/{release.upper()}/'
    cache_dir = args.cache_dir or os.path.join(
        root, 'vendor', 'fhir-spec', release)
    os.makedirs(cache_dir, exist_ok=True)
    os.makedirs(args.model_dir, exist_ok=True)

    model = extract_model(fetch(base_url, cache_dir, n)
                          for n in PROFILE_SOURCES)
    out = os.path.join(args.model_dir, f'{release}.json')
    json.dump(model, open(out, 'w'), separators=(',', ':'))
    print(f'{release}.json: elements:', len(model['elements']),
          '| reference-elements:', len(model['target-profiles']),
          '| constraints:', len(model['constraints']),
          '| paths-with-constraints:', len(model['path-constraints']),
          '| regexes:', len(model['primitive-regex']),
          '| bindings:', len(model['bindings']),
          '| size:', os.path.getsize(out))

    term = extract_terminology(fetch(base_url, cache_dir, n)
                               for n in TERMINOLOGY_SOURCES[release])
    out = os.path.join(args.model_dir, f'{release}-terminology.json')
    json.dump(term, open(out, 'w'), separators=(',', ':'))
    print(f'{release}-terminology.json: codesystems:', len(term['codesystems']),
          '| valuesets:', len(term['valuesets']),
          '| size:', os.path.getsize(out))


if __name__ == '__main__':
    main()
