# Zoom R4 recorder

> **You can reach the Zoom from a phone.** Plug the Zoom R4 into phone1 over USB
> and turn on its file-transfer mode. With phone1's ssh tunnel up, Zone can read
> the recorder's SD card and copy recordings, with no laptop in between. First done
> on 2026-12-04. The steps are in the next section.

## From a phone (phone1, Termux, no root)

1. Connect the R4 to phone1 by USB and put the recorder in its file-transfer (card
   reader) mode. Android mounts the card as a public volume (exFAT).
2. Start phone1's reverse tunnel (`futon0/README-termux.md`). Zone then reaches the
   phone as `ssh -p 2222 u0_a61@localhost`.
3. Find the volume. `sm list-volumes all` shows it, for example
   `public:8,81 mounted 6970-2CEF`.
4. **Read it under `/mnt/media_rw/<uuid>`, not `/storage/<uuid>`.** Termux gets
   "No such file or directory" at `/storage/6970-2CEF`, but
   `/mnt/media_rw/6970-2CEF` is readable. The recordings are in `R4_Project/<yyyymmdd_nnn>/`,
   along with `TITLES.TXT` at the top of the card.

```bash
P="ssh -p 2222 u0_a61@localhost"
$P 'sm list-volumes all'
$P 'ls /mnt/media_rw/6970-2CEF/R4_Project | tail'

# copy one project to Zone and check it arrived intact
D=~/storage/zoomr4/incoming/2026/12-04; mkdir -p $D
scp -P 2222 -p 'u0_a61@localhost:/mnt/media_rw/6970-2CEF/R4_Project/20261204_001/*' $D/
(cd $D && sha256sum *) | diff - <($P 'cd /mnt/media_rw/6970-2CEF/R4_Project/20261204_001 && sha256sum *')
```

Notes:
- The volume UUID (`6970-2CEF`) belongs to this SD card. A different card gets a
  different one, so check `sm list-volumes all` first.
- `scripts/zoom_sync.py` expects the card mounted locally (`--source /media/...`).
  It also **writes to the card**: it renames tracks, rewrites `TITLES.TXT`, and
  deletes files when given `--delete-from-recorder`. It has not been run against the
  phone mount. The safe route is to copy read-only to Zone, as above, and work on the copy.
- Termux home on phone1 has its own `~/downloads`, separate from Android's shared
  Download folder (`~/storage/downloads`). Files that should open in Android apps
  go in the second one.
- Zone has had `ffmpeg` since 2026-12-04 (Ubuntu package). phone1 does not have it.

### Mixing a multitrack project to one MP3

R4 tracks are mono 32-bit float WAV at 48 kHz. An equal-level mix, with gain
set so that the peak lands at -1 dB:

```bash
cd ~/storage/zoomr4/incoming/2026/12-04
ffmpeg -i TRACK1_01.WAV -i TRACK2_01.WAV -i TRACK3_01.WAV -i TRACK4_01.WAV \
  -filter_complex "amix=inputs=4:duration=longest:normalize=0,volumedetect" -f null -
# then volume = (-1 - max_volume) dB, e.g. 8.8dB when max_volume is -9.8
ffmpeg -i TRACK1_01.WAV -i TRACK2_01.WAV -i TRACK3_01.WAV -i TRACK4_01.WAV \
  -filter_complex "amix=inputs=4:duration=longest:normalize=0,volume=8.8dB" \
  -codec:a libmp3lame -qscale:a 2 ~/downloads/4track.mp3
```

This mix ignores the fader and pan settings stored in `R4PRJDATA.r4prj`, so it
will not match the recorder's own bounce.

## From a local mount (laptop)

See "Zoom R4 ingest" and "Zoom R4 transcription" in `README.md` for
`scripts/zoom_sync.py` (catalog, titles, status, MP3 conversion) and
`scripts/zoom_transcribe.py`.
