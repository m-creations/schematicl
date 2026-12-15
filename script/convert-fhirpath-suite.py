#!/usr/bin/env python3
# SPDX-FileCopyrightText: © 2024 m-creations GmbH
# SPDX-License-Identifier: AGPL-3.0-or-later
import json
import os
import xml.etree.ElementTree as ET

root_dir = os.path.dirname(os.path.dirname(os.path.abspath(__file__)))
fixture_dir = os.path.join(root_dir, 'vendor', 'fhirpath')

def convert(directory, release):
    tree = ET.parse(os.path.join(directory, f'tests-fhir-{release}.xml'))
    # the release 5 file declares a namespace, the release 4 file none
    for element in tree.iter():
        element.tag = element.tag.rsplit('}', 1)[-1]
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
    json.dump(out, open(os.path.join(directory, f'tests-fhir-{release}.json'),
                        'w'), indent=0)
    print(release, 'tests:', len(out))


convert(fixture_dir, 'r4')
convert(os.path.join(fixture_dir, 'r5'), 'r5')
