"""SI/TI (ITU-T P.910) for every *.mp4 in a folder, computed on frame pairs (n, n+1), n = 0, STEP, 2*STEP, ...
SI = max over frames of std(Sobel(luma)); TI = max over frames of std(luma_t - luma_{t-1}).
Also reports mean SI/TI. Luma is taken at native resolution (8-bit Y plane).
Usage: python3 siti.py <video_dir> <out_csv>"""
import subprocess, sys, os, glob, csv, json
import numpy as np
import cv2
STEP = 5  # analyse frame pairs (n, n+1) for every n divisible by STEP

def probe(f):
    o = subprocess.run(['ffprobe','-v','error','-select_streams','v:0','-show_entries',
                        'stream=width,height,r_frame_rate:format=duration','-of','json',f],
                       capture_output=True, text=True).stdout
    j = json.loads(o); s = j['streams'][0]
    n, d = s['r_frame_rate'].split('/')
    return int(s['width']), int(s['height']), float(n)/float(d), float(j['format']['duration'])

def siti(f):
    w, h, fps, dur = probe(f)
    p = subprocess.Popen(['ffmpeg','-v','error','-i',f,'-vf',f"select='lt(mod(n\\,{STEP})\\,2)'",'-vsync','0',
                          '-f','rawvideo','-pix_fmt','gray','-'],
                         stdout=subprocess.PIPE)
    size = w*h; prev = None; si = []; ti = []
    while True:
        buf = p.stdout.read(size)
        if len(buf) < size: break
        y = np.frombuffer(buf, np.uint8).reshape(h, w).astype(np.float32)
        gx = cv2.Sobel(y, cv2.CV_32F, 1, 0, ksize=3); gy = cv2.Sobel(y, cv2.CV_32F, 0, 1, ksize=3)
        si.append(float(cv2.magnitude(gx, gy)[1:-1, 1:-1].std()))
        k = len(si) - 1                      # index among selected frames
        if k % 2 == 1: ti.append(float((y - prev).std()))   # consecutive pair (n, n+1)
        prev = y
    p.wait()
    return dict(file=os.path.basename(f)[:-4], width=w, height=h, fps=round(fps,3), duration_s=round(dur,2),
                n_frames=len(si), SI_max=round(max(si),2), SI_mean=round(np.mean(si),2),
                TI_max=round(max(ti),2), TI_mean=round(np.mean(ti),2))

if __name__ == '__main__':
    d, out = sys.argv[1], sys.argv[2]
    shard, nshard = (int(sys.argv[3]), int(sys.argv[4])) if len(sys.argv) > 4 else (0, 1)
    done = set()
    if os.path.exists(out):
        with open(out) as fh: done = {r['file'] for r in csv.DictReader(fh)}
    files = [f for f in sorted(glob.glob(os.path.join(d, '*.mp4'))) if os.path.basename(f)[:-4] not in done]
    files = files[shard::nshard]
    for f in files:
        r = siti(f)
        new = not os.path.exists(out)
        with open(out, 'a', newline='') as fh:
            wr = csv.DictWriter(fh, fieldnames=list(r.keys()))
            if new: wr.writeheader()
            wr.writerow(r)
        print(r['file'], r['SI_max'], r['TI_max'], flush=True)
