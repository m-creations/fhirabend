#!/usr/bin/env python3
# SPDX-FileCopyrightText: © 2024 m-creations GmbH
# SPDX-License-Identifier: AGPL-3.0-or-later
import json, subprocess, urllib.parse, collections, io, sys, os

os.chdir(os.path.dirname(os.path.abspath(__file__)))
BASE = sys.argv[1] if len(sys.argv) > 1 else "http://127.0.0.1:8888/fhir"

def load(p): return json.load(io.open(p, encoding='utf-8-sig'))
def curl(method, url, body=None):
    cmd = ["curl", "-s", "-w", "\n%{http_code}", "-X", method, url]
    if body: cmd += ["-H", "Content-Type: application/fhir+json",
                     "--data-binary", body]
    out = subprocess.run(cmd, capture_output=True, text=True).stdout
    b, _, code = out.rpartition("\n")
    return int(code), b
def params(res): return {p['name']: p for p in res.get('parameter', [])}

known_failures = set()
if os.path.exists('known-failures.txt'):
    known_failures = {l.strip() for l in open('known-failures.txt')
                      if l.strip() and not l.startswith('#')}

j = load('test-cases.json')
results = collections.Counter(); failed = []
for suite in j['suites']:
    created = []
    for f in suite['setup']:
        r = load(f)
        code, body = curl("POST", f"{BASE}/{r['resourceType']}", json.dumps(r))
        if code != 201:
            print(json.dumps({"error": f"setup {f} -> {code}"})); sys.exit(2)
        created.append((r['resourceType'], json.loads(body).get('id')))
    for t in suite['tests']:
        req = load(t['request']); exp = load(t['response'])
        p = params(req)
        if 'codeableConcept' in p or 'valueSet' in p:
            results['skip-unsupported-param'] += 1; continue
        q = []
        url = p['url']['valueUri']
        if 'valueSetVersion' in p:
            url += '|' + p['valueSetVersion']['valueString']
        q.append(('url', url))
        if 'default-valueset-version' in p:
            q.append(('default-valueset-version',
                      p['default-valueset-version']['valueCanonical']))
        if 'profile' in t:
            for pp in load(t['profile']).get('parameter', []):
                if pp['name'] in ('system-version', 'check-system-version',
                                  'force-system-version'):
                    q.append((pp['name'], pp['valueCanonical']))
        if t.get('operation') == 'expand':
            code, body = curl("GET", f"{BASE}/ValueSet/$expand?"
                              + urllib.parse.urlencode(q))
            if exp.get('resourceType') == 'OperationOutcome':
                ok = code >= 400
            elif code != 200:
                ok = False
            else:
                want = sorted((c['system'], c['code'])
                              for c in exp.get('expansion', {}).get('contains', []))
                got = sorted((c['system'], c['code'])
                             for c in json.loads(body).get('expansion', {}).get('contains', []))
                ok = got == want
        else:
            if 'coding' in p:
                c = p['coding']['valueCoding']
                system, vcode, sver = c.get('system'), c.get('code'), c.get('version')
            else:
                system = p.get('system', {}).get('valueCanonical')
                vcode = p.get('code', {}).get('valueCode')
                sver = (p['systemVersion'].get('valueString') or p['systemVersion'].get('valueCanonical')
                        if 'systemVersion' in p else None)
            if not system or not vcode:
                results['skip-no-system-code'] += 1; continue
            want_result = params(exp).get('result', {}).get('valueBoolean')
            if want_result is None:
                results['skip-no-expected-result'] += 1; continue
            q.append(('system', system + ('|' + sver if sver else '')))
            q.append(('code', vcode))
            code, body = curl("GET", f"{BASE}/ValueSet/$validate-code?"
                              + urllib.parse.urlencode(q))
            got_result = (params(json.loads(body)).get('result', {}).get('valueBoolean')
                          if code == 200 else None)
            ok = got_result == want_result
        results['pass' if ok else 'fail'] += 1
        if not ok: failed.append(t['name'])
    for rt, rid in created:
        if rid: curl("DELETE", f"{BASE}/{rt}/{rid}")

new = [f for f in failed if f not in known_failures]
fixed = [f for f in known_failures if f not in failed]
print(json.dumps({"pass": results['pass'], "fail": failed,
                  "new-failures": new, "fixed-known-failures": fixed,
                  "skip": {k: v for k, v in results.items()
                           if k.startswith('skip')}}))
sys.exit(1 if new else 0)
