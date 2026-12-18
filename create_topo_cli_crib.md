# `create_topo.py` command-line crib sheet
### branch `jtbDevelBranch-fire`, 30 November 2026

Every option is optional. When one is omitted, `create_topo.py` leaves it off the
`cube_to_target` command line entirely and the **Fortran default** applies. The
defaults below are the Fortran values, not `None`.

Case names are built as

```
{ogrid}_Sco{smoothing_scale}{_Sfi##}{_Rw###}{_It##}{_Aw##}{_Wm#}{_Yn##}{_Px##}{_Gs##}{_Ws##}{_Cp##}{_Pt##}_{tag}
```

Some fragments appear only when the value is non-default. `_Rw###` and the
last six are **always** emitted, so a default run shows
`_Rw100_Yn10_Px20_Gs05_Ws10_Cp90_Pt00`.

**Changed 18 Dec 2026:** `_Rw###` used to be omitted when the ratio was 1.0.
Case names from before that date have no `_Rw` fragment at `Rw100`.

---

## 1. Required in practice

| option | type | what it does |
|---|---|---|
| `--ogrid` | str | Output grid, e.g. `ne30pg3`. Selects the SCRIP file and target grid. |
| `--smoothing_scale` | int | Laplacian smoothing scale, km. Appears as `_Sco###`. |
| `--tag` | str | Free-text case label, appended last. |

## 2. Case management

| option | default | what it does |
|---|---|---|
| `--config` | `create_topo.yaml` | YAML file supplying any of these as defaults. CLI wins. |
| `--clean_case` | off | Delete the existing case directory first. |
| `--setup_only` | off | Stage the case directory and stop — no compile, no run. For editing sources before building. |

---

## 3. Smoothing and the scale ladder

### `--fine_smoothing_scale` (float, km) — tag `_Sfi##`
Band-pass: additionally low-pass `terr_dev` at this scale. Must be smaller than
`smoothing_scale`. `<= 0` or omitted disables it; `-1` is the usual "off".

### `--gauss_scales` (comma list, km) — no tag
The Gaussian ridge-scale ladder, e.g. `6,7.5,9,12,18,25,37,50,75`. Required for
`--adaptive_window`. Produces `gauss_scale_km` in `topo_smooth_*.nc`.

### `--gauss_smooth` (int cells, default **5**) — tag `_Gs##`
Box width for the log-mean smoothing of `gauss_scale_km`, done as two separable
1-D passes in the log. Zeros are excluded and preserved (0 = never ridge-like);
edges replicate per panel face, no cross-panel exchange. `< 3` turns it off.

**Note** the smoothed field is continuous, not on the ladder rungs: raw values
are quantised onto `--gauss_scales`, but smoothing returns `EXP(lg/vv)`.

---

## 4. The ridge analysis window

### `--ridge_window_ratio` (float, default **1.0**) — tag `_Rw###`
Scale factor on the analysis window half-width `nsw`. At `ncube=3000`,
`Rw100 -> nsw=42`, `Rw050 -> nsw=21`. Always emitted since 18 Dec 2026.

**It also sets the seed spacing**, which is not obvious. Seeds are not
independent local maxima: the domain is tiled into blocks of side
`bloc = MAX(4, NINT(nsw/8))` and the highest cell in each block becomes a seed.
So `Rw050` gives 41% MORE seeds than `Rw100` (461,489 vs 327,025 at ne30pg3).
The `MAX(4,...)` floor binds below `nsw = 32`, so reducing the ratio further
shrinks the window without adding seeds.

### `--adaptive_window` (float or comma list, default **off**) — tag `_Aw##`
Window from the local ridge scale: `nswx = MAX(4, MIN(nsw, NINT(c*sigma/dx)))`,
where `c` is this value and `dx = grid_length_scale = 3.3358478 km`. So `c = 5`
makes the window HALF-width 5 sigma; the full window is about 10 sigma.
Requires `--gauss_scales`.

Takes one value per pass, the last repeating: `--adaptive_window=5.0,4.0` tags
as `_Aw50-40`.

**The `MIN(nsw,...)` cap bites at sigma >= `nsw*dx/c`** — 28.0 km for
`c=5, nsw=42`, which is 9.9% of ridgelets. The 37/50/75 km rungs are all past
it and are NOT sized adaptively.

**This is the lever on competition #1.** Halving `c` from 5 to 2.5 halves the
median `hwdth` (14 -> 7 cells) and so halves the suppression band `hwdth/4`
(±3 -> ±1 cells). `--ridge_window_ratio` does not do this: `hwdth` is set by
where the wedge feet land, not by `nsw`.

---

## 5. The peak-finding iteration

### `--ridge_iter` (int, default **1**) — tag `_It##`
Maximum passes of the per-peak analysis, each re-centred on the crest found by
the last. `1` = single pass, no iteration.

Measured: raising 2 -> 3 lifted `istop = 1` from 46.6% to 66.0% but did NOT
improve the reconstruction metric (`wedgo` 178.59 -> 178.91). Two-cycle
ridgelets rose to 6.5% — those oscillate between two centres and never
converge however many passes you allow.

### `--ridge_pshift_tol` (float cells, default **0 = off**) — tag `_Pt##`
Changes WHAT the loop converges on. Off, it exits when the centre stops moving
(`icnx == icen`). On, it continues while `|pshift|` — the distance from the
crest line to the peak of the profile just rebuilt — exceeds the tolerance.
`--ridge_iter` stays the hard cap.

The two tests disagree badly: at Rw050/Aw50, **80%** of ridgelets have
`|pshift| <= 0.5` while only **49%** report `istop = 1`. `pshift` is the
quantity `paintridge2cube` actually depends on, since it paints the crest line
at `NINT(xspk)` and assumes the profile peaks there.

Use **2.0 or more**. `xmn` is a half-integer for odd `nswx`, so `|pshift|` can
be 0.5 at perfect convergence, and `NINT` adds another 0.5 — a tolerance of 1.0
chases quantisation noise.

Cheaper than raising `ridge_iter`: only ~9% exceed 2 cells after two passes, so
the extra work is confined to the ridgelets that are misplaced.

New `istop_rdg` codes when on: **5** profile-edge maximum (monotonic terrain, no
interior peak, can never converge, ~2%), **6** stalled (centre not moving but
still over tolerance).

### `--ynudge` (float, default **1.0**) — tag `_Yn##`
Damping on the along-crest (shift B) move in `ridgescales`, which jumps the peak
to the centroid of the crest silhouette. `1.0` = full jump, `0.0` = off.

Measured: `ynudge=0` is the best of the three settings tried and recovers
coverage (14.7% -> 17.0%) — shift B collapses ridgelets onto cells already
claimed.

---

## 6. The wedge

### `--wedge_method` (int 1 or 2, default **2**) — tag `_Wm#`
How the 3-point wedge is fitted: `1` = original node-based search, `2` =
`rms_wedge`, a best-fit 5-point polyline.

Now a near-dead switch. It still sets `mxdis`, `hwdth`, `riseq`, `fallq`, but
the *painted* wedge comes from `ANISO_ANA_3`'s lowest-foot wedge, and `MXDIS`
in the tiles comes from the layered painting.

### `--profile_extend` (float, default **2.0**) — tag `_Px##`
How far in x the ANISO_ANA_3 touch-up profile reaches, as a multiple of `nswx`.
The y-average stays at `nswx+1` rows — only the x reach widens.

Capped at `PSW = NINT(1.5*nsw)` = 63 at `nsw=42`, so the full 2x is honoured for
`nswx <= 31`; measured, 81.4% get the full 2x and 18.6% are capped.

**`<= 1` disables the whole pass**, which loses `rdg_profiles_x`, the lowest-foot
wedge (`xwedge3_list`/`hwedge3_list`/`feet3_info`), the refined `nodos` and
everything built on them.

### `--wedge_search` (float, default **1.0**) — tag `_Ws##`
Limits the lowest-foot search in ANISO_ANA_3 to `+/- wedge_search*nswx` cells,
carrying the window's end cells as nodes so a side with no node of its own still
has somewhere to stop (`reason = end`). `<= 0` restores the unrestricted search.

Halved the step-1 height inflation: ratio `> 2` fell 8.94% -> 3.71%.

---

## 7. The crest competition

### `--crest_perp_angle` (float degrees, default **90 = off**) — tag `_Cp##`
`paintridge2cube` claims a box `clngth` long by `hwdth/2` wide and suppresses
everything in it except the winner's own one-pixel crest line, on a bare
comparison of `mxdis` with no orientation term — so a ridge crossing at 90
degrees is deleted exactly like a parallel duplicate.

With this set, when the incumbent's ridge axis differs by MORE than the angle,
the newcomer no longer suppresses the box: it claims only the cells its own
crest passes through, and only where taller, so a genuine crossing is won by the
taller crest.

Costs one extra haloed cube array (~482 MB), allocated only when on.

Measured at `Cp45`: survival gain by angle to the nearest taller neighbour, at
matched distance, is +0.67 / +1.02 / +5.09 / +10.13 points across
0-15 / 15-45 / 45-75 / 75-90 degrees at Rw100, about half that at Rw050. Crest
web grows ~3%. The reconstruction metric moves 0.35% — the mechanism works, the
aggregate does not notice.

---

## 8. Settings that are NOT on the command line

Module variables in `ridge_ana`, edited and rebuilt:

| name | default | what |
|---|---|---|
| `layer_wedges` | `.TRUE.` | layered painting; `.FALSE.` restores max-wins and the old tiles |
| `paint_wedge3` | `.TRUE.` | ANISO_ANA_3 rebuilds the painted wedge shapes |
| `refine_nodos` | `.TRUE.` | `nodos` from the refined node list |
| `danakil_span` | `50.0` m | Danakil filter: if the profile spans less than this over `+/-danakil_cells`, cap the foot search at `danakil_cells` whatever `gauss_scale` said |
| `danakil_cells` | `20` | the half-width for that test and cap |
| `paint_reach_crest` | `1.0` | reach multiplier in `paintridge2cube` |
| `paint_reach_wedge` | `1.0` | reach multiplier in the wedge painting |
| `feet_flat_frac`, `feet_stop_at_higher` | — | `find_feet` behaviour (in `ridge_utils`) |

---

## 9. A worked example

```
./create_topo.py --ogrid=ne30pg3 --smoothing_scale=100 \
                 --fine_smoothing_scale=-1 \
                 --gauss_scales=6,7.5,9,12,18,25,37,50,75 \
                 --ridge_window_ratio=0.50 \
                 --adaptive_window=5.0 \
                 --ridge_iter=2 \
                 --ynudge=0.0 \
                 --crest_perp_angle=45 \
                 --wedge_method=1 \
                 --wedge_search=1.0 \
                 --tag=scale_pnt_v311_e01
```

gives

```
ne30pg3_Sco100_Rw050_It02_Aw50_Wm1_Yn00_Px20_Gs05_Ws10_Cp45_Pt00_scale_pnt_v311_e01
```

Reading it back: Laplacian 100 km, half-size windows (`nsw=21`), 2 passes,
adaptive `c=5`, old wedge method, shift B off, ANISO_ANA_3 reach 2x, 5x5
gauss_scale smoothing, foot search limited to 1x`nswx`, 45-degree orientation
rule on, pshift convergence off.
