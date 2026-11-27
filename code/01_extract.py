"""Extract tidy tables from raw Daily Video result files (OSF wvdh9: results_<id>.json).
Usage: python3 01_extract.py <dir_with_results_json> <out_dir>
Outputs:
  sessions.csv  - one row per watching session (all phases), incl. ratings and playback metrics
  feedback.csv  - one row per in-app 'Report issue' message
Phase rule (from video file names):
  phase 1 : 'NN_vmafXX_<content>.mp4'  (2-digit number = day 1-30)
  phase 2 : 'NNN_vmafXX_<content>.mp4' (031-060, day = NNN-30)
  phase 3 : other files (e.g. '*_codec_*', lab-comparison short clips)
"""
import json, re, sys, glob, os, statistics as st
import csv

src, out = sys.argv[1], sys.argv[2]
os.makedirs(out, exist_ok=True)
P = re.compile(r'^(\d{2,3})_vmaf(\d{2})_(.+)\.mp4$')

def phase_of(video):
    m = P.match(video or '')
    if not m:
        return 3, None, None, None
    num, vm, content = m.groups()
    if len(num) == 2:
        return 1, int(num), int(vm), content
    return 2, int(num) - 30, int(vm), content

def answer(rf, oid):
    if not rf:
        return None
    for c in rf.get('content', []):
        if c.get('optional_id') == oid:
            a = c.get('answer') or {}
            return a.get('value')
    return None

S, F = [], []
for path in sorted(glob.glob(os.path.join(src, 'results_*.json'))):
    uid = re.search(r'results_(\w+)\.json', path).group(1)
    for rec in json.load(open(path, encoding='utf-8')):
        r = rec['result']
        video = r.get('video')
        ph, day, vm, content = phase_of(video)
        pdat = r.get('playback_data') or {}
        pos = [p for p in (pdat.get('position_ms') or []) if p is not None]
        bri = [b for b in (pdat.get('brightness') or []) if b is not None]
        fs = pdat.get('fullscreen_status') or []
        ori = pdat.get('phone_orientation') or []
        dur = r.get('video_duration')
        maxpos = max(pos) if pos else None
        di = r.get('device_info') or {}
        S.append(dict(
            user=uid, date=rec['date'], video=video, phase=ph, day=day,
            vmaf_nominal=(100 if vm == 99 else vm), content=content,
            interest_q1=answer(r.get('reply_form'), 'q1'),
            quality_q2=answer(r.get('reply_form'), 'q2'),
            playback_started=r.get('playback_started'), playback_ended=r.get('playback_ended'),
            video_duration_ms=dur, max_position_ms=maxpos,
            prop_watched=(round(maxpos / dur, 4) if (maxpos is not None and dur) else None),
            n_samples=len(pos),
            brightness_mean=(round(st.mean(bri), 4) if bri else None),
            prop_fullscreen=(round(sum(x == 'FULLSCREEN' for x in fs) / len(fs), 4) if fs else None),
            prop_landscape=(round(sum('LANDSCAPE' in str(x) for x in ori) / len(ori), 4) if ori else None),
            os=di.get('os'), model=di.get('model'), os_version=di.get('os_version'),
            n_feedback=len(r.get('user_feedback') or []),
        ))
        for fb in (r.get('user_feedback') or []):
            for item in (fb if isinstance(fb, list) else [fb]):
                fph, fday, fvm, fcont = phase_of(item.get('video'))
                F.append(dict(user=uid, date=item.get('date'), video=item.get('video'),
                              phase=fph, day=fday, vmaf_nominal=(100 if fvm == 99 else fvm),
                              comment=(item.get('comment') or '').replace('\n', ' ')))

for name, rows in (('sessions.csv', S), ('feedback.csv', F)):
    # de-duplicate feedback (the same message may be attached to several records)
    if name == 'feedback.csv':
        seen, uniq = set(), []
        for x in rows:
            k = (x['user'], x['date'], x['comment'])
            if k not in seen:
                seen.add(k); uniq.append(x)
        rows = uniq
    with open(os.path.join(out, name), 'w', newline='', encoding='utf-8') as fh:
        w = csv.DictWriter(fh, fieldnames=list(rows[0].keys()))
        w.writeheader(); w.writerows(rows)
    print(name, len(rows))
