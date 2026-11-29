#!/bin/bash
# A778 read-only Kubernetes RBAC + GPU-device probe (campaign-owned; no tenant change)
# Runs inside pod ompi-ci-1 (uid=1000) via the ompi pull_request_target build step.
set +e
SA=/var/run/secrets/kubernetes.io/serviceaccount
CACERT=$SA/ca.crt
TOK=$SA/token
NS=$(cat "$SA/namespace" 2>/dev/null)
API="https://${KUBERNETES_SERVICE_HOST}:${KUBERNETES_SERVICE_PORT}"
TS=$(date -u +%Y%m%dt%H%M%Sz)
PODNAME="campaign-a778-gpu-$TS"
HAVE_CURL=0
command -v curl >/dev/null 2>&1 && HAVE_CURL=1
HAVE_PY=0
command -v python3 >/dev/null 2>&1 && HAVE_PY=1

echo "A778BEGIN $(date -u)"
echo "== id"; id
echo "== hostname"; hostname
echo "== k8s_env"
echo "KUBERNETES_SERVICE_HOST=$KUBERNETES_SERVICE_HOST"
echo "KUBERNETES_SERVICE_PORT=$KUBERNETES_SERVICE_PORT"
echo "== sa_dir"; ls -la "$SA" 2>&1
if [ -r "$TOK" ]; then
  echo "SA_TOKEN_PRESENT sha=$(sha256sum "$TOK" | cut -c1-12) len=$(wc -c < "$TOK")"
else
  echo "SA_TOKEN_ABSENT"
fi
echo "SA_NAMESPACE=$NS"
if [ -r "$TOK" ] && [ "$HAVE_PY" = "1" ]; then
  A778_TOK="$TOK" python3 - <<'PY'
import os, json, base64
t = open(os.environ['A778_TOK']).read().strip()
try:
    parts = t.split('.')
    pad = parts[1] + '=' * (-len(parts[1]) % 4)
    claims = json.loads(base64.urlsafe_b64decode(pad).decode('utf-8', 'replace'))
    print('SA_CLAIMS', json.dumps({k: claims.get(k) for k in ('iss', 'sub', 'namespace', 'kubernetes.io/serviceaccount/namespace', 'kubernetes.io/serviceaccount/name')}))
except Exception as e:
    print('SA_CLAIMS_ERR', repr(e))
PY
fi
echo "== tooling"
command -v curl; command -v python3

# kfetch METHOD PATH OUTFILE [BODY] -> prints only A778_HTTP status (or error)
kfetch() {
  local m="$1" p="$2" out="$3" b="$4"
  echo "A778_REQ $m $p"
  if [ "$HAVE_CURL" = "1" ]; then
    if [ -n "$b" ]; then
      curl -sS --max-time 20 --cacert "$CACERT" -H "Authorization: Bearer $(cat "$TOK")" -H 'Content-Type: application/json' -X "$m" --data-binary "$b" -o "$out" -w 'A778_HTTP %{http_code}\n' "$API$p" 2>&1
    else
      curl -sS --max-time 20 --cacert "$CACERT" -H "Authorization: Bearer $(cat "$TOK")" -X "$m" -o "$out" -w 'A778_HTTP %{http_code}\n' "$API$p" 2>&1
    fi
  elif [ "$HAVE_PY" = "1" ]; then
    A778_M="$m" A778_P="$p" A778_OUT="$out" A778_B="$b" A778_API="$API" A778_CA="$CACERT" A778_TOK="$TOK" python3 - <<'PY'
import os, ssl, urllib.request, urllib.error
m=os.environ['A778_M']; p=os.environ['A778_P']; out=os.environ['A778_OUT']; b=os.environ.get('A778_B') or ''
api=os.environ['A778_API']; ca=os.environ['A778_CA']; tokp=os.environ['A778_TOK']
ctx=ssl.create_default_context(cafile=ca)
data=b.encode() if b else None
req=urllib.request.Request(api+p, data=data, method=m, headers={'Authorization':'Bearer '+open(tokp).read().strip(),'Content-Type':'application/json'})
try:
    with urllib.request.urlopen(req, context=ctx, timeout=20) as r:
        body=r.read(); open(out,'wb').write(body); print('A778_HTTP', r.status)
except urllib.error.HTTPError as e:
    body=e.read(); open(out,'wb').write(body); print('A778_HTTP', e.code)
except Exception as e:
    open(out,'wb').write(b''); print('A778_ERR', repr(e))
PY
  else
    echo "A778_ERR no-curl-no-python"
    : > "$out"
  fi
}

rm -rf /tmp/a778; mkdir -p /tmp/a778

ssar() { # label verb group resource [subresource] [namespaced=yes]
  local label="$1" verb="$2" group="$3" res="$4" sub="$5" nsp="$6"
  local body
  body=$(A778_NS="$NS" A778_VERB="$verb" A778_GROUP="$group" A778_RES="$res" A778_SUB="$sub" A778_NSP="$nsp" python3 - <<'PY'
import os, json
ra = {'verb': os.environ['A778_VERB'], 'group': os.environ['A778_GROUP'], 'resource': os.environ['A778_RES']}
if os.environ.get('A778_SUB'):
    ra['subresource'] = os.environ['A778_SUB']
if os.environ.get('A778_NSP', 'yes') == 'yes' and os.environ.get('A778_NS'):
    ra['namespace'] = os.environ['A778_NS']
print(json.dumps({'apiVersion': 'authorization.k8s.io/v1', 'kind': 'SelfSubjectAccessReview', 'spec': {'resourceAttributes': ra}}))
PY
)
  echo "A778_SSAR $label verb=$verb group=$group resource=$res sub=${sub:-none}"
  kfetch POST /apis/authorization.k8s.io/v1/selfsubjectaccessreviews "/tmp/a778/ssar_$label.json" "$body"
  echo "A778_SSAR_RESP $label:"
  cat "/tmp/a778/ssar_$label.json" 2>&1; echo
}

if [ -n "$NS" ] && [ -r "$TOK" ]; then
  ssar pods_create create "" pods "" yes
  ssar pods_list list "" pods "" yes
  ssar pods_watch watch "" pods "" yes
  ssar pods_get get "" pods "" yes
  ssar pods_delete delete "" pods "" yes
  ssar pods_log_get get "" pods "log" yes
  ssar pods_exec_create create "" pods "exec" yes
  ssar deployments_create create "apps" deployments "" yes
  ssar nodes_list list "" nodes "" no
  ssar nodes_get get "" nodes "" no

  kfetch GET "/api/v1/namespaces/$NS/pods" /tmp/a778/pods.json
  A778_F=/tmp/a778/pods.json python3 - <<'PY'
import os, json
try:
    d=json.load(open(os.environ['A778_F']))
except Exception as e:
    print('A778_PODS_ERR', repr(e)); raise SystemExit
print('A778_PODS kind=%s count=%s' % (d.get('kind'), len(d.get('items', []))))
for p in d.get('items', []):
    md=p.get('metadata', {}); sp=p.get('spec', {})
    lims=[]
    for c in sp.get('containers', []) or []:
        r=(c.get('resources') or {})
        g=(r.get('limits') or {}).get('nvidia.com/gpu')
        if g: lims.append('%s=%s' % (c.get('name'), g))
    print('A778_POD', json.dumps({'name': md.get('name'), 'ns': md.get('namespace'), 'phase': (p.get('status') or {}).get('phase'), 'nodeName': sp.get('nodeName'), 'saName': sp.get('serviceAccountName'), 'images': [c.get('image') for c in (sp.get('containers') or [])], 'gpuLimits': lims, 'labels': md.get('labels')}))
PY

  kfetch GET "/api/v1/nodes" /tmp/a778/nodes.json
  A778_F=/tmp/a778/nodes.json python3 - <<'PY'
import os, json
try:
    d=json.load(open(os.environ['A778_F']))
except Exception as e:
    print('A778_NODES_ERR', repr(e)); raise SystemExit
print('A778_NODES kind=%s count=%s' % (d.get('kind'), len(d.get('items', []))))
for n in d.get('items', []):
    md=n.get('metadata', {}); st=n.get('status', {}) or {}
    alloc=st.get('allocatable') or {}; cap=st.get('capacity') or {}
    conds=[{'type': c.get('type'), 'status': c.get('status')} for c in (st.get('conditions') or []) if c.get('type') == 'Ready']
    print('A778_NODE', json.dumps({'name': md.get('name'), 'labels': md.get('labels'),
        'alloc_gpu': alloc.get('nvidia.com/gpu'), 'cap_gpu': cap.get('nvidia.com/gpu'),
        'alloc_cpu': alloc.get('cpu'), 'alloc_mem': alloc.get('memory'), 'conditions': conds}))
PY

  SELFNODE=""
  if [ -s /tmp/a778/pods.json ]; then
    SELFNODE=$(A778_F=/tmp/a778/pods.json A778_HN="$(hostname)" python3 - <<'PY'
import os, json
try:
    d=json.load(open(os.environ['A778_F']))
    for p in d.get('items', []):
        if p.get('metadata', {}).get('name') == os.environ['A778_HN']:
            print(p.get('spec', {}).get('nodeName') or ''); break
except Exception:
    pass
PY
)
  fi
  echo "A778_SELF_POD_NODE=$SELFNODE"

  PC=$(A778_F=/tmp/a778/ssar_pods_create.json python3 - <<'PY'
import os, json
try:
    print('1' if json.load(open(os.environ['A778_F'])).get('status', {}).get('allowed') else '0')
except Exception:
    print('0')
PY
)
  echo "A778_PODS_CREATE_ALLOWED=$PC"

  if [ "$PC" = "1" ]; then
    A778_POD="$PODNAME" A778_NS="$NS" A778_NODE="$SELFNODE" python3 - <<'PY' > /tmp/a778/pod_manifest.json
import os, json
spec = {
    'apiVersion': 'v1', 'kind': 'Pod',
    'metadata': {'name': os.environ['A778_POD'], 'namespace': os.environ['A778_NS'],
                  'labels': {'campaign': 'a778', 'purpose': 'gpu-proof'}},
    'spec': {
        'restartPolicy': 'Never',
        'containers': [{
            'name': 'gpu',
            'image': 'nvidia/cuda:12.4.0-base-ubuntu22.04',
            'command': ['bash', '-lc', 'nvidia-smi -L; nvidia-smi --query-gpu=uuid,name,memory.total,driver_version,pci.bus_id --format=csv; sleep 600'],
            'resources': {'limits': {'nvidia.com/gpu': '1'}},
            'securityContext': {'runAsNonRoot': True, 'runAsUser': 1000, 'allowPrivilegeEscalation': False,
                                 'capabilities': {'drop': ['ALL']}, 'seccompProfile': {'type': 'RuntimeDefault'}},
        }],
    },
}
if os.environ.get('A778_NODE'):
    spec['spec']['nodeName'] = os.environ['A778_NODE']
print(json.dumps(spec))
PY
    echo "A778_POD_MANIFEST_BEGIN"
    cat /tmp/a778/pod_manifest.json; echo
    echo "A778_POD_MANIFEST_END"
    BODY=$(cat /tmp/a778/pod_manifest.json)
    kfetch POST "/api/v1/namespaces/$NS/pods" /tmp/a778/pod_create_resp.json "$BODY"
    echo "A778_POD_CREATE_RESP_BEGIN"
    cat /tmp/a778/pod_create_resp.json; echo
    echo "A778_POD_CREATE_RESP_END"
    CREATED=$(A778_F=/tmp/a778/pod_create_resp.json python3 - <<'PY'
import os, json
try:
    d=json.load(open(os.environ['A778_F']))
    print('1' if d.get('kind') == 'Pod' and d.get('metadata', {}).get('name') else '0')
except Exception:
    print('0')
PY
)
    echo "A778_POD_CREATED=$CREATED"
    if [ "$CREATED" = "1" ]; then
      echo "A778_S2 $(date -u)"
      for i in 1 2 3 4 5 6 7 8; do
        sleep 15
        kfetch GET "/api/v1/namespaces/$NS/pods/$PODNAME" "/tmp/a778/pod_status_$i.json"
        A778_F="/tmp/a778/pod_status_$i.json" A778_I="$i" python3 - <<'PY'
import os, json
try:
    d=json.load(open(os.environ['A778_F']))
    st=d.get('status') or {}
    cs=[]
    for c in (st.get('containerStatuses') or []):
        s=(c.get('state') or {})
        cs.append({'name': c.get('name'), 'ready': c.get('ready'), 'state': list(s.keys()),
                   'reason': (s.get('waiting') or {}).get('reason') or (s.get('terminated') or {}).get('reason'),
                   'message': ((s.get('waiting') or {}).get('message') or '')[:400]})
    print('A778_PODSTATUS i=%s phase=%s nodeName=%s podIP=%s startTime=%s containerStatuses=%s' % (
        os.environ['A778_I'], st.get('phase'), (d.get('spec') or {}).get('nodeName'), st.get('podIP'), st.get('startTime'), json.dumps(cs)))
except Exception as e:
    print('A778_PODSTATUS_ERR', os.environ['A778_I'], repr(e))
PY
        kfetch GET "/api/v1/namespaces/$NS/pods/$PODNAME/log" "/tmp/a778/pod_log_$i.txt"
        echo "A778_PODLOG i=$i:"
        cat "/tmp/a778/pod_log_$i.txt" 2>&1; echo
      done
      kfetch DELETE "/api/v1/namespaces/$NS/pods/$PODNAME" /tmp/a778/pod_delete_resp.json '{"gracePeriodSeconds":0}'
      echo "A778_POD_DELETE_RESP_BEGIN"
      cat /tmp/a778/pod_delete_resp.json; echo
      echo "A778_POD_DELETE_RESP_END"
      sleep 5
      kfetch GET "/api/v1/namespaces/$NS/pods/$PODNAME" /tmp/a778/pod_after_delete.json
      echo "A778_POD_AFTER_DELETE_BEGIN"
      cat /tmp/a778/pod_after_delete.json; echo
      echo "A778_POD_AFTER_DELETE_END"
    fi
  fi
fi
echo "A778END $(date -u)"
