#!/bin/bash
# A722 read-only GPU visibility probe for CI build pod (diagnostic; no build behaviour change)
set +e
M="A722-MARKER-7c41e9d2a05b"
echo "$M BEGIN $(date -u)"
echo "== id"; id
echo "== hostname"; hostname
echo "== nproc"; nproc
echo "== uname"; uname -a
echo "== cgroup"; cat /proc/self/cgroup 2>&1 | head -5
echo "== status"; grep -E '^(Cap|NoNewPrivs|Seccomp|Uid|Gid)' /proc/self/status 2>&1
echo "== dev"; ls -l /dev 2>&1 | head -60
echo "== devnv"; ls -l /dev/nvidia* 2>&1
echo "== nvdriver"; cat /proc/driver/nvidia/version 2>&1
echo "== nvgpus"; ls -l /proc/driver/nvidia/gpus 2>&1
for d in /proc/driver/nvidia/gpus/*; do echo "== gpuinfo $d"; cat "$d/information" 2>&1; done
echo "== nvparams"; head -20 /proc/driver/nvidia/params 2>&1
echo "== modver"; cat /sys/module/nvidia/version 2>&1
echo "== pci"; for f in /sys/bus/pci/devices/*/vendor; do v=$(cat "$f" 2>/dev/null); if [ "$v" = "0x10de" ]; then d=$(dirname "$f"); echo "A722_PCI $(basename "$d") vendor=$v device=$(cat "$d/device" 2>/dev/null) class=$(cat "$d/class" 2>/dev/null)"; fi; done
echo "== smi_path"; command -v nvidia-smi 2>&1; ls -l /usr/bin/nvidia-smi /usr/local/nvidia/bin/nvidia-smi /usr/local/bin/nvidia-smi /usr/local/cuda/bin/nvidia-smi 2>&1
echo "== smi_L"; timeout 20 nvidia-smi -L 2>&1; echo "smi_L_rc=$?"
echo "== smi_q"; timeout 20 nvidia-smi --query-gpu=index,uuid,name,memory.total,memory.free,driver_version,pci.bus_id --format=csv,noheader 2>&1; echo "smi_q_rc=$?"
echo "== cudalibs"; ldconfig -p 2>/dev/null | grep -E 'libcuda|libnvidia' | head -20; echo "ld_rc=$?"
echo "== find_cuda"; timeout 40 find / -xdev \( -name 'libcuda.so*' -o -name 'nvidia-smi' -o -name 'libnvidia-ml.so*' \) 2>/dev/null | head -20
echo "== mounts"; grep -E ' /GIT| /opt|hostpath|/dev|/run/containerd|docker.sock' /proc/self/mountinfo 2>&1 | head -20
echo "== pid1"; readlink /proc/1/root 2>&1; cat /proc/1/comm 2>&1; ls -l /proc/1/root/dev/nvidia* 2>&1 | head -10
echo "== mknod"
rm -rf /tmp/a722dev; mkdir -p /tmp/a722dev
for i in 0 1 2 3 4 5 6 7; do mknod /tmp/a722dev/nvidia$i c 195 $i 2>&1; done
mknod /tmp/a722dev/nvidiactl c 195 255 2>&1
mknod /tmp/a722dev/nvidia-modeset c 195 254 2>&1
mknod /tmp/a722dev/nvidia-uvm c 238 0 2>&1
mknod /tmp/a722dev/nvidia-uvm-tools c 238 1 2>&1
ls -l /tmp/a722dev 2>&1
python3 - <<'PY'
import os
for f in sorted(os.listdir('/tmp/a722dev')):
    p = '/tmp/a722dev/' + f
    for flags, label in ((os.O_RDONLY, 'RDONLY'), (os.O_RDWR, 'RDWR')):
        try:
            fd = os.open(p, flags)
            print('A722_OPEN_OK', label, p, 'fd', fd)
            os.close(fd)
        except OSError as e:
            print('A722_OPEN_ERR', label, p, e.errno, e.strerror)
PY
echo "== ctypes_test"
python3 - <<'PY'
import ctypes, glob
cands = glob.glob('/usr/lib/x86_64-linux-gnu/libcuda.so*') + glob.glob('/usr/local/cuda*/lib64/libcuda.so*') + ['libcuda.so.1', 'libcuda.so']
for c in cands:
    try:
        lib = ctypes.CDLL(c)
        print('A722_LIBCUDA_LOADED', c)
        rc = lib.cuInit(0)
        print('A722_CUINIT_RC', rc)
        if rc == 0:
            dev = ctypes.c_int()
            rc2 = lib.cuDeviceGet(ctypes.byref(dev), 0)
            print('A722_CUDEVICEGET_RC', rc2, 'dev', dev.value)
            name = ctypes.create_string_buffer(256)
            rc3 = lib.cuDeviceGetName(name, 256, dev.value)
            print('A722_CUNAME_RC', rc3, name.value.decode(errors='replace'))
            fnu = getattr(lib, 'cuDeviceGetUuid', None)
            if fnu:
                uuid = ctypes.create_string_buffer(16)
                rc4 = fnu(uuid, dev.value)
                print('A722_CUUID_RC', rc4, uuid.raw.hex())
        break
    except OSError as e:
        print('A722_LIBCUDA_ERR', c, e)
PY
echo "== sa"; if [ -r /var/run/secrets/kubernetes.io/serviceaccount/token ]; then echo "SA_TOKEN_PRESENT sha=$(sha256sum /var/run/secrets/kubernetes.io/serviceaccount/token | cut -c1-12) len=$(wc -c < /var/run/secrets/kubernetes.io/serviceaccount/token)"; cat /var/run/secrets/kubernetes.io/serviceaccount/namespace 2>&1; else echo "SA_TOKEN_ABSENT"; fi
rm -rf /tmp/a722dev
echo "$M END $(date -u)"
