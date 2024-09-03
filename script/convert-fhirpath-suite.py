#!/usr/bin/env python3
# SPDX-License-Identifier: AGPL-3.0-or-later
import json
import os
import xml.etree.ElementTree as ET

root_dir = os.path.dirname(os.path.dirname(os.path.abspath(__file__)))
fixture_dir = os.path.join(root_dir, 'vendor', 'fhirpath')

tree = ET.parse(os.path.join(fixture_dir, 'tests-fhir-r4.xml'))
out = []
for group in tree.getroot().findall('group'):
    gname = group.get('name')
    for test in group.findall('test'):
        expr = test.find('expression')
        out.append({
            'group': gname,
            'mode': group.get('mode'),           # semantic | custom
            'name': test.get('name'),
            'inputfile': test.get('inputfile'),
            'context': test.get('context'),
            'expression': expr.text,
            'invalid': expr.get('invalid'),      # true | semantic | execution
            'predicate': test.get('predicate') == 'true',
            'ordered': test.get('ordered') == 'true',
            'outputs': [{'type': o.get('type'),
                         'value': o.text if o.text is not None else ''}
                        for o in test.findall('output')],
        })
json.dump(out, open(os.path.join(fixture_dir, 'tests-fhir-r4.json'), 'w'),
          indent=0)
print('tests:', len(out))
