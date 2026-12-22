#define ROTATEBRUSH
#define DETGDEP
#define DEBUGOUTPUT
module ridge_ana

use rotation, only : rotbyx => rotby4
USE reconstruct
use shr_kind_mod, only: rpx => shr_kind_r8
use shr_kind_mod, only: r8 => shr_kind_r8
use ridge_utils
use smooth_topo_cube_sph, only : gauss_scale_km   ! ++jtb Nov 2026: adaptive ridge window
use smooth_topo_cube_sph, only : gauss_blur_cube  ! ++jtb Dec 19 2026: coarse seed field
use smooth_topo_cube_sph, only : geoloc_smooth, geoloc_topo_dev  ! ++jtb Dec 22 2026

IMPLICIT NONE
private


public find_local_maxes
public find_ridges
public remapridge2target
public remapridge2cube
public remapridge2tiles
public residual

public anglx_target,aniso_target,mxdis_target,hwdth_target
public mxvrx_target,mxvry_target,bsvar_target,wghts_target,riseq_target
public ang22_target,anixy_target,clngt_target,cwght_target,count_target
public nsubr,grid_length_scale,fallq_target,isoht_target,isowd_target
public paint_reach_crest,paint_reach_wedge
public isovar_target,isowgt_target

! Tile-based ridge quantities, produced by remapridge2tiles and consumed by
! wrtncdf_ridge_tiles. Dimensioned (ntarget,maxtiles); ntiles_out = maxtiles.
public mxdis_tiles,aniso_tiles,anglx_tiles,angll_tiles
public mxdlfw_tiles, hwdlfw_tiles, rislfw_tiles, fallfw_tiles   ! ++jtb Dec 20 2026
public mxdeff_tiles, riseff_tiles, faleff_tiles                 ! ++jtb Dec 20 2026
public mxdis_lfw, hwdth_lfw, riseq_lfw, fallq_lfw   ! ++jtb Dec 20 2026
public hwdth_tiles,clngt_tiles
public hwdeff_tiles,hwdefr_tiles,hwdeff_tiles_fall
public anixy_tiles,wghts_tiles,riseq_tiles,fallq_tiles
public clnin_tiles
public latc_tiles,lonc_tiles
public uniqid_tiles
public ntiles_out
public lsort_tiles
public ridge_iter
public profile_extend
public wedge_search          ! ++jtb Nov 22 2026
public crest_perp_angle      ! ++jtb Nov 26 2026
public ridge_pshift_tol      ! ++jtb Nov 30 2026
public coarse_seed_scale, coarse_seed_block, sigma_floor   ! ++jtb Dec 19 2026
public danakil_span, danakil_cells
public paint_wedge3        ! ++jtb Nov 21 2026
public lfw_relocate        ! ++jtb Dec 19 2026
public lfw_shapes          ! ++jtb Dec 19 2026
public refine_nodos        ! ++jtb Nov 22 2026
public refined_nodes_in_list   ! ++jtb Dec 21 2026
public crest_from_wedge3, lfw_crest   ! ++jtb Dec 21 2026
public ridge_iter_min                 ! ++jtb Dec 21 2026
public layer_wedges        ! ++jtb Nov 21 2026
public mxdis_eff, ncrest_vis
public ncrest_won        ! ++jtb Dec 21 2026
public mxdeffC               ! ++jtb Nov 23 2026
public riseq_eff, fallq_eff   ! ++jtb Nov 22 2026
public hwdth_eff, hwdth_eff_rise, hwdth_eff_fall
public adapt_c, max_adapt

public peak_type

!===============================================================================
!These quantities will be on ridge-based "list"
  REAL(RPX), allocatable  :: MXVRX(:),MXDIS(:),MNSLP(:),ANGLX(:),ANISO(:),XS(:),YS(:) 
  REAL(RPX), allocatable  :: XSPK(:),YSPK(:),MXDS0(:),MXDS1(:),SFT0(:),SFT1(:)
  REAL(RPX), allocatable  :: PKHTS(:),VLDPS(:),RWPKS(:),RWVLS(:),ANGLL(:)
  REAL(RPX), allocatable  :: BSVAR(:),HWDTH(:),NPKS(:),NVLS(:),MXVRY(:),CLNGT2(:)
  REAL(RPX), allocatable  :: RISEQ(:),FALLQ(:),ANIXY(:),MXDSP(:),CLNGTH(:),MXDS2(:)
  ! ++jtb Dec 20 2026: MXDIS_LFW. The raw lowest-foot wedge span,
  !     MAXVAL(hwedge3_list) - MINVAL(hwedge3_list),
  ! filled by ANISO_ANA_3 for every ridgelet that has a two-footed LFW,
  ! INDEPENDENTLY of lfw_shapes. With --lfw_shapes this equals mxdis; without
  ! it, mxdis is still ANISO_ANA_2's wedge and this is the LFW alternative, so
  ! the two can be compared in any run. -9999 where no LFW exists (no interior
  ! peak, a missing foot, or ANISO_ANA_3 not run at all).
  REAL(RPX), allocatable  :: MXDIS_LFW(:), HWDTH_LFW(:), RISEQ_LFW(:), FALLQ_LFW(:)

  REAL(RPX), allocatable  :: rdg_profiles(:,:) , crst_profiles(:,:), crst_silhous(:,:)
  INTEGER, allocatable ::  MyPanel(:), NSWx_diag(:)
  REAL(RPX), allocatable  :: rt_diag(:,:,:), suba_diag(:,:,:),rdg_profiles_x(:,:)
#ifdef DEBUGOUTPUT
  !--------------------------------------------------------------------------
  ! DEBUGOUTPUT sub-window.
  !
  ! rt_diag/suba_diag are (2*PSW+1, 2*PSW+1, N). Storing EVERY peak costs
  ! ~34.5 GB each at ncube=3000 / nsw=42 / npeaks~287000, i.e. ~69 GB of
  ! memory and the same again on disk. They are therefore stored only for
  ! peaks inside the box below.
  !
  ! Defaults cover southern CONUS on panel 4, which contains both the
  ! San Gabriel Mts (ix~567, iy~2757) and Gatlinburg (ix~1717, iy~2696).
  ! Note CONUS straddles panels 4 and 6: north of roughly 45N in the west
  ! lies on panel 6 and will NOT be captured here.
  !
  ! idiag_of(ipk) is the storage slot for peak ipk, or 0 if not stored;
  ! idiag_list(n) is the peak id held in slot n. The peak id is written into
  ! the output file explicitly, so the join to Ridge_list is by ID and not by
  ! record position.
  !--------------------------------------------------------------------------
  integer, parameter   :: idiag_panel = 4
  integer, parameter   :: idiag_i0    =  300, idiag_i1 = 1900
  integer, parameter   :: idiag_j0    = 2300, idiag_j1 = 3000
  integer              :: ndiag = 0
  integer, allocatable :: idiag_list(:), idiag_of(:)
#endif

  REAL(RPX), allocatable  :: UNIQID(:),ISOHT(:),ISOWD(:),ISOBS(:),xs01(:),ys01(:)
  ! ++jtb Nov 2026: diagnostics of the optional seed->crest iteration (ridge_iter>1)
  !   niter_rdg(ipk) : passes actually done (1..ridge_iter)
  !   istop_rdg(ipk) : 0 single pass (ridge_iter=1), 1 converged, 2 cap reached,
  !                    3 stopped because the next centre would leave the panel,
  !                    4 stopped in a 2-cycle (next centre = centre two passes back)
  !   xseed, yseed   : original seed cell (peaks%i, peaks%j); xs, ys hold the
  !                    centre of the LAST pass
  INTEGER, allocatable  :: niter_rdg(:), istop_rdg(:)
  INTEGER, allocatable  :: ncrest_won(:)   ! ++jtb Dec 21 2026: crest cells won in competition #1
  REAL(RPX), allocatable  :: xseed(:), yseed(:)
  REAL(RPX), allocatable  :: RefFac(:)
  REAL(RPX), allocatable  :: hnodes_list(:,:)
  INTEGER, allocatable  :: xnodes_list(:,:), dcenter_list(:), nnodes_list(:)
  INTEGER, allocatable  :: xwedge_list(:,:)
  REAL(RPX), allocatable  :: hwedge_list(:,:)
  ! ++jtb Nov 21 2026: lowest-foot wedge from ANISO_ANA_3 (see that routine)
  !   xwedge3_list(1:3,ipk) : left foot, peak, right foot, as cell OFFSETS from
  !                           the profile centre (negative = left)
  !   hwedge3_list(1:3,ipk) : their heights (m, terr_dev)
  !   feet3_info(1:5,ipk)   : m3 (profile half-width used), reason left,
  !                           reason right (1 min, 2 flat, 3 end, 0 none),
  !                           blocked left, blocked right (1 = walk stopped by
  !                           terrain higher than the peak)
  INTEGER, allocatable  :: xwedge3_list(:,:), feet3_info(:,:)
  REAL(RPX), allocatable  :: hwedge3_list(:,:)


  REAL(RPX), allocatable  :: hwedge_o(:,:),hwedge_x(:,:),hnodes_x(:,:),hnodes_o(:,:)

!================================================================================


    real(r8), allocatable ::  ALP0(:),BET0(:),LAT0(:),LON0(:)
    real(r8), allocatable ::  ALP1(:),BET1(:),LAT1(:),LON1(:)
    ! ++jtb Nov 2026: geographic location of the diagnosed crest point x_c
    real(r8), allocatable ::  ALPC(:),BETC(:),LATC(:),LONC(:)

  real(r8), allocatable, dimension(:,:) :: anglx_target,aniso_target,mxdis_target,hwdth_target
  real(r8), allocatable, dimension(:,:) :: mxvrx_target,mxvry_target,bsvar_target,wghts_target 
  real(r8), allocatable, dimension(:,:) :: ang22_target,anixy_target,clngt_target,cwght_target
  real(r8), allocatable, dimension(:,:) :: count_target,riseq_target,fallq_target
  real(r8), allocatable, dimension(:,:) :: isoht_target,isowd_target
  real(r8), allocatable, dimension(:)   :: isovar_target,isowgt_target
  !!,rwpks_target

    INTEGER (KIND=int_kind),allocatable :: UQRID(:) 

  real(r8), allocatable, dimension(:,:) :: anglx_tiles,aniso_tiles,mxdis_tiles,hwdth_tiles
  ! ++jtb Dec 20 2026: raw lowest-foot wedge height, per tile (MXDIS_LFW)
  real(r8), allocatable, dimension(:,:) :: mxdlfw_tiles, hwdlfw_tiles, rislfw_tiles, fallfw_tiles
  ! ++jtb Dec 20 2026: visible ('_eff') counterparts, written explicitly
  real(r8), allocatable, dimension(:,:) :: mxdeff_tiles, riseff_tiles, faleff_tiles
  ! ++jtb Nov 22 2026: visible width, alongside HWDTH rather than replacing it
  real(r8), allocatable, dimension(:,:) :: hwdeff_tiles,hwdefr_tiles,hwdeff_tiles_fall
  real(r8), allocatable, dimension(:,:) :: clngt_tiles,angll_tiles
  ! In-column crest length, km. LnObject (cube cells of this ridge's crest
  ! inside this target cell) converted to km and corrected for rasterization,
  ! exactly as clngt_target is built in remapridge2target. This is what CAM
  ! wants for CLNGT; clngt_tiles holds the whole-ridge length instead.
  real(r8), allocatable, dimension(:,:) :: clnin_tiles
  ! ++jtb Nov 2026: ridge unique ID (= peak index ipk in Ridge_list) per tile
  integer,  allocatable, dimension(:,:) :: uniqid_tiles
  real(r8), allocatable, dimension(:,:) :: anixy_tiles,wghts_tiles
  real(r8), allocatable, dimension(:,:) :: riseq_tiles,fallq_tiles
  real(r8), allocatable, dimension(:,:) :: latc_tiles,lonc_tiles
  integer                               :: ntiles_out = -1
  !
  ! Sort ridge objects within each target cell by importance (mxdis*clngt,
  ! descending) before writing. Set .FALSE. to keep the raw MyObject ID order.
  !
  logical                               :: lsort_tiles = .TRUE.
  !
  ! ++jtb Nov 2026: maximum number of passes of the per-peak ridge analysis
  ! (ANISO_ANA + ANISO_ANA_2). Pass 1 is centred on the seed from
  ! find_local_maxes, exactly as before. Each further pass is re-centred on
  ! NINT(xspk,yspk) from the previous pass and redoes everything, including
  ! the angle search. A peak stops early when the centre no longer moves
  ! (converged), when it hops back to the centre of two passes before
  ! (2-cycle), or when the next centre would leave its panel. nswx is kept
  ! at its seed value. 1 (default) reproduces the single-pass results and
  ! output files exactly. Set from cube_to_target (--ridge_iter).
  !
  !--------------------------------------------------------------------
  ! ++jtb Nov 2026: ANISO_ANA_3, the touch-up pass. Ridge scales are small
  ! on crests and grow out onto the flanks, which is physically right but
  ! means closely-spaced ridgelets can end up with crest-sized windows or
  ! flank-sized ones depending only on where they happened to settle, and
  ! hwdth follows the window. ANISO_ANA_3 runs once per ridgelet AFTER the
  ! ridge_iter loop, re-centred on the final (xspk,yspk), and builds a
  ! profile that is WIDER in x than the analysis window while keeping the
  ! y-average over the same +/- c*sigma interval. The wider x reach is what
  ! should make hwdth less jumpy.
  !
  ! profile_extend is the factor on the window half-width:
  !   2.0 (default) = reach twice as far in x as the analysis window
  !   <= 1.0        = skip the pass, leave ANISO_ANA_2's profile alone
  ! The reach is capped at PSW = NINT(1.5*nsw), which is both the width of
  ! rdg_profiles_x and safely inside the halo (nhalo = 2*nsw).
  !
  ! What it writes:
  !   rdg_profiles_x        : the extended profile (the 'profi' field of the
  !                           remap output)
  !   xwedge3_list, hwedge3_list, feet3_info : the lowest-foot wedge
  !                           (Nov 21 2026)
  !   hwedge_o, hwedge_x    : with paint_wedge3 (default), rebuilt from the
  !                           lowest-foot wedge, so the PAINTED wedges (WEDGO,
  !                           WEDGE, the uniqwg ID map used by the tiles)
  !                           follow it (Nov 21 2026)
  ! mxdis, hwdth, anglx, xwedge_list/hwedge_list and the peak location are
  ! left exactly as the loop left them, so the crest painting and the
  ! tiles' widths still come from ANISO_ANA_2's wedge. The tiles' heights
  ! come from layer_profi when layer_wedges is on (see below).
  ! Set from cube_to_target (--profile_extend).
  !--------------------------------------------------------------------
  real(r8)                              :: profile_extend = 2.0_r8
  !
  ! ++jtb Nov 21 2026: paint the LOWEST-FOOT wedge. When ANISO_ANA_3 runs
  ! (profile_extend > 1) and paint_wedge3 is .TRUE., ANISO_ANA_3 rebuilds
  ! hwedge_o and hwedge_x -- the wedge shapes fleshout_profi and
  ! color_on_profi paint (WEDGO, WEDGE, and the uniqwg ID map the tiles are
  ! built from) -- from xwedge3_list/hwedge3_list instead of ANISO_ANA_2's
  ! wedge. A ridgelet with no lowest-foot wedge (its extended profile has no
  ! interior peak: a seed on a slope) is NOT painted: its shapes are zeroed.
  ! mxdis, hwdth and the crest painting are NOT changed here; with
  ! layer_wedges the tiles take their heights from the layered painting
  ! instead (mxdis_eff). Module setting, not a CLI option.
  logical                               :: paint_wedge3 = .TRUE.
  !
  ! ++jtb Nov 22 2026: REFINED NODES IN NODOS (refine_nodos).
  ! nodos is fleshout_profi(hnodes_o). Until now hnodes_o came from
  ! rebuild_nodes acting on ridgescales' unrefined node list over the +/-nsw
  ! window, while hwedge_o (WEDGO) had moved to the extended, refined basis of
  ! ANISO_ANA_3 -- so the two reconstructions no longer sat on the same
  ! profile. When .TRUE., ANISO_ANA_3 rebuilds hnodes_o from the refined node
  ! list it already computes for find_feet. hnodes_x (the NODES field) is left
  ! on the old basis. Module setting, not a CLI option.
  logical                               :: refine_nodos = .TRUE.
  !
  ! ++jtb Dec 21 2026: REFINED NODES IN THE RIDGE LIST (refined_nodes_in_list).
  ! Until now xnodes_list/hnodes_list carried ridgescales' UNREFINED nodes over
  ! the narrow +/-nswx/2 ANISO_ANA_2 window (mean 4.4 nodes), while hnodes_o
  ! and the lowest-foot wedge had both moved to ANISO_ANA_3's extended, refined
  ! basis. The list therefore described a different object from the painting.
  ! With this .TRUE. the list carries ANISO_ANA_3's refined nodes instead
  ! (mean 20.1, 99th pct 57, max 97 measured in v314_e03).
  !
  ! COORDINATE CHANGE: positions are stored as CELL OFFSETS FROM THE CENTRE,
  ! the same convention as xwedge3_list, NOT ridgescales' 1..nswx+1 basis.
  ! The arrays are also resized from PSW+1 to 2*PSW+1 slots, so the Python
  ! reader must move xnodes_list/hnodes_list from shape code 'p' to 'x'.
  logical                               :: refined_nodes_in_list = .TRUE.
  !
  ! ++jtb Dec 21 2026: CREST QUANTITIES FROM ANISO_ANA_3 (crest_from_wedge3).
  ! crst_profiles was written ONLY by ANISO_ANA (rty, the X-average of the
  ! rotated block over the pre-shift window) and crst_silhous was then
  ! overwritten inside ridgescales as maxval over ridgescales' OWN wedge span.
  ! Both therefore described the narrow ANISO_ANA_2 window while everything
  ! cross-ridge had moved to ANISO_ANA_3's extended refined basis.
  !
  ! With this .TRUE. both are rebuilt in ANISO_ANA_3 from rot3, taking the
  ! x-range between the LOWEST-FOOT WEDGE's feet:
  !     crst_profiles(j) = mean   over rot3( iL:iR, j )
  !     crst_silhous (j) = maxval over rot3( iL:iR, j )
  ! The ALONG-CREST window is unchanged -- j runs over j0:j1, the same nswy+1
  ! rows rdg_profiles_x averages over -- because ANISO_ANA_3 extends the
  ! analysis in the CROSS-RIDGE direction only. So the arrays keep their
  ! 1..nswy+1 length and basis, and no reader change is needed.
  !
  ! Purely diagnostic, and not merely because ynudge = 0: ANISO_ANA_3 runs
  ! AFTER the ridge_iter loop has exited, so it writes these arrays later than
  ! every consumer of them. crst_silhous is read only inside ANISO_ANA
  ! (ridgeshift) and ridgescales, both of which have already run for this
  ! ridgelet; after that the arrays are only written to the Ridge_list. So the
  ! rebuild changes what is REPORTED and nothing that is COMPUTED, whatever
  ! ynudge is set to. (ycvar in ridgescales is dead code in any case.)
  logical                               :: crest_from_wedge3 = .TRUE.
  !
  ! ++jtb Dec 21 2026: ANISO AND CLNGTH FROM ANISO_ANA_3 (--lfw_crest, '_Lc1').
  ! ridgescales computes
  !     aniso0  = var/rotvar,  var = variance of the cross-ridge profile,
  !                            rotvar = variance of the rotated nsw x nsw block
  !     clngt0  = min( nsw+1, aniso0*(nsw+1) )
  ! i.e. CLNGT is an anisotropy RATIO scaled by the window, not a measured
  ! crest length, and it is capped at the analysis window by construction.
  ! With lfw_crest both are recomputed over the lowest-foot wedge's span and
  ! the same nswy+1 along-crest rows, so they describe the same patch of
  ! terrain as mxdis/hwdth do.
  !
  ! NOT bit-for-bit: clngth sets the crest-competition claim box LENGTH
  ! (ncl = INT(clngth/2)) and the crest painting extent, and mxdis*aniso is
  ! the dedup ranking. Default .FALSE.
  logical                               :: lfw_crest = .FALSE.
  !
  ! ++jtb Dec 21 2026: MINIMUM PASSES (--ridge_iter_min, tag '_Im##').
  ! A single pass of the ridge_iter loop already contains a shift AND a
  ! re-centre: ANISO_ANA's ridgeshift moves the centre to the profile max
  ! (median ~3.6 cells), the window is then re-sized from gauss_scale at the
  ! NEW centre, and ANISO_ANA_2 builds its profile there. The convergence test
  ! therefore sees the residual AFTER one correction, which is why 89.9% of
  ! ridgelets exit after one pass with a median |pshift| of 0.5 cells
  ! (measured, v315_e03, ridge_pshift_tol = 2.0).
  !
  ! That leaves open whether the one-pass answer is a FIXED POINT or merely
  ! where the loop stopped: pass 2 re-reads gauss_scale at the new centre and
  ! so uses a DIFFERENT nswx, hence a different profile, even for a ridgelet
  ! sitting at pshift = 0. Setting ridge_iter_min = 2 forces every ridgelet
  ! through a second pass; if the results barely move, one pass is genuinely
  ! converged, and if they move a lot the window re-sizing is injecting noise.
  !
  ! The convergence exits (istop 1, 4, 5, 6) are deferred until this many
  ! passes are done. The panel-edge exit (istop 3) and the ridge_iter cap
  ! (istop 2) are NOT deferred -- the first is a bounds guard on the next
  ! window read, the second is the loop limit itself.
  !
  ! 1 (default) = off, bit-for-bit with earlier code. Must not exceed
  ! ridge_iter, and needs ridge_iter > 1 to have any effect.
  integer                               :: ridge_iter_min = 1
  !
  ! ++jtb Dec 22 2026: GEOLOC / SHAPE SPLIT (--geoloc_smooth, tag '_Gd##').
  ! Two fields instead of one:
  !   geoloc_topo_dev  WHERE the ridgelet is and which way it points, and the
  !                    scale that sizes every window: ANISO_ANA, ANISO_ANA_2,
  !                    the seed search, and gauss_scale_km.
  !   shape_topo_dev   WHAT its profile looks like: ANISO_ANA_3 and the
  !                    lowest-foot wedge, hence mxdis/hwdth/riseq/fallq.
  ! shape is always the raw terr_dev. geoloc is terr_dev blurred to
  ! geoloc_smooth km, or terr_dev itself when geoloc_smooth <= 0.
  !
  ! Motivation: with ridge_pshift_tol = 0.5, 90.1% of ridgelets land within
  ! half a cell, yet Pt05 and Pt20+Im03 still agree on only 57% of mxdis with
  ! a mean crest separation of 1.20 cells. The ambiguity is about a cell wide
  ! and does not shrink with the tolerance, which points at the FIELD the
  ! crest is located on rather than at the stopping rule. A smoother field
  ! has a better-defined maximum.
  !
  ! 0 (default) = off, geoloc => shape, bit-for-bit with earlier code.
  ! geoloc_smooth and geoloc_topo_dev live in smooth_topo_cube_sph (see the
  ! use statement at the top of this module).
  !
  ! ++jtb Dec 19 2026: RELOCATE (xspk,yspk) ONTO THE LOWEST-FOOT WEDGE APEX
  ! (--lfw_relocate, tag '_Lr#').
  !
  ! ANISO_ANA/ANISO_ANA_2 own the geolocation: ridgeshift moves the centre
  ! NORMAL to the ridge by the offset of the cross-ridge profile maximum, and
  ! the ridge_iter loop repeats that until pshift converges. ANISO_ANA_3 then
  ! rebuilds the profile on an extended, refined-node basis and finds the
  ! lowest-foot wedge, whose apex xwedge3_list(2,ipk) is a cell offset from
  ! that same centre, in the same rotated frame. When that offset is non-zero
  ! the apex is a better centre than the one ANISO_ANA_2 left, so with
  ! lfw_relocate the offset is applied to (xspk,yspk) using ridgeshift's own
  ! convention (+cos on x, -sin on y).
  !
  ! It is applied as an INCREMENT, so a zero offset leaves (xspk,yspk) bit for
  ! bit unchanged; recomputing from NINT(xspk) instead would snap the centre
  ! onto its own rounding even when the apex has not moved.
  !
  ! Two guards, both measured on v310_e05 (319,107 ridgelets):
  !   - the apex is a local max of the raw profile for 98.3%; the rest are the
  !     'highest node' fallback in find_feet when there is no interior local
  !     maximum, and are not moved.
  !   - 3.6% of non-zero offsets point DOWNHILL (the apex is a refined NODE, so
  !     a centre sitting on a smooth steep stretch between kinks can be higher
  !     than the nearest node maximum). Those are not moved either.
  ! Of the remainder 31.3% move one cell and 3.4% two or more; where it moves
  ! the centre gains a mean of 27.7 m (90th pct 76 m).
  !
  ! NOT bit-for-bit backwards compatible when on: paintridge2cube paints at
  ! NINT(xspk), so moving centres changes which cells each ridgelet claims in
  ! the crest competition. Default .FALSE.
  logical                               :: lfw_relocate = .FALSE.
  !
  ! ++jtb Dec 19 2026: TAKE mxdis/hwdth/riseq/fallq FROM THE LOWEST-FOOT WEDGE
  ! (--lfw_shapes, tag '_Ls1').
  !
  ! ridgescales sets these four from ANISO_ANA_2's wedge (ridge_utils.F90):
  !     mxdis0 = maxval(hwedge) - minval(hwedge)
  !     riseq0 = hwedge(2)-hwedge(1) ;  fallq0 = hwedge(3)-hwedge(2)
  !     hwdth0 = xwedge(3)-xwedge(1)
  ! so until now the ridgelet's SHAPE described ANISO_ANA_2's wedge while the
  ! painting (hwedge_o/hwedge_x) and the _eff family described the lowest-foot
  ! wedge. With lfw_shapes the same four are recomputed from xwedge3_list /
  ! hwedge3_list by the identical formulae, putting list, painting and tiles
  ! on one wedge. Units are unchanged: hwedge3 in m, xwedge3 in cells, exactly
  ! as hwedge/xwedge are.
  !
  ! A ridgelet with no lowest-foot wedge keeps its ANISO_ANA_2 values rather
  ! than collapsing to zero, which would otherwise push it below the
  ! mxdis >= 1 painting cut. Counted in nlfw_shape_held.
  !
  ! NOT bit-for-bit, and a much wider change than lfw_relocate. riseq/fallq are
  ! only carried to the outputs, but mxdis and hwdth are READ downstream:
  !   quali_sv = mxdis*aniso            dedup ranking
  !   pkhts < 0.1*mxdis                 validity filter (pkhts stays ANISO_ANA_2)
  !   mxdis >= 1.0                      painting eligibility
  !   nhw = INT(hwdth/4)                crest-competition claim box HALF-WIDTH
  !   subblk = subblk0*mxdis            claim box VALUE, and the comparison
  ! so the crest competition is re-run on different boxes with different
  ! values. Default .FALSE.
  logical                               :: lfw_shapes = .FALSE.
  !
  ! ++jtb Nov 22 2026: FOOT-SEARCH WINDOW (--wedge_search, tag '_Ws##').
  ! The lowest-foot search in ANISO_ANA_3 runs over the refined nodes of the
  ! EXTENDED profile, so on a shallow run-out a foot can walk far past the
  ! feature and inherit a distant basin's depth. This restricts the search to
  !    +/- mw cells,  mw = MAX( 1, MIN( m3, NINT( wedge_search*nswx ) ) )
  ! where nswx is the ridgelet's own analysis window. Nodes outside that span
  ! are dropped, and the span's two end cells are added as nodes using the
  ! profile there, so a side with no node of its own still gets a foot at
  ! +/- mw ('end'). wedge_search <= 0 restores the unrestricted search.
  real(r8)                              :: wedge_search = 1.0_r8
  !
  ! ++jtb Nov 22 2026: "DANAKIL FILTER". A crest standing on genuinely flat
  ! ground has no nearby minimum, so the foot search runs until it falls into
  ! whatever basin is next door and the ridgelet inherits that basin's depth.
  ! The adaptive window is no protection: in the Danakil the surrounding
  ! LARGE-scale gauss_scale pins nswx at its cap, so +/-nswx is still ~140 km.
  ! Measured in v309: all 9 ridgelets with a <10 m profile span over +/-20
  ! cells and a >50 m drop beyond were at the nswx cap, 6 of them in the
  ! Danakil, the worst a 9.5 m bump credited with 478.6 m.
  !
  ! Test: if the profile spans less than danakil_span metres over
  ! +/-danakil_cells of the centre, the foot search is capped at
  ! danakil_cells REGARDLESS of gauss_scale. Self-guaranteeing: with both
  ! feet then inside that band the relief cannot exceed the span either.
  ! danakil_span <= 0 disables. Module settings, not CLI options.
  real(r8)                              :: danakil_span  = 50.0_r8
  integer                               :: danakil_cells = 20
  integer                               :: ndanakil = 0
  integer                               :: nnodos_refined = 0
  integer                               :: nwedge3_painted = 0, nwedge3_none = 0
  integer                               :: nwedge3_clipped = 0   ! ++jtb Nov 22 2026
  integer                               :: nlfw_moved = 0, nlfw_held = 0  ! ++jtb Dec 19 2026
  integer                               :: nlfw_shaped = 0, nlfw_shape_held = 0  ! ++jtb Dec 19 2026
  integer                               :: nnodes_truncated = 0   ! ++jtb Dec 21 2026
  integer                               :: ncrest_w3 = 0, nlfw_crest = 0   ! ++jtb Dec 21 2026
  !
  ! ++jtb Nov 21 2026: LAYERED wedge painting (see subroutine layer_profi).
  ! When .TRUE., remapridge2cube paints WEDGO and the uniqwg ownership map by
  ! layering the wedges WIDEST FIRST instead of plain max-wins, and records
  ! for each ridgelet how far it rises above the wider wedges beneath it.
  ! remapridge2tiles then takes, for each ridgelet:
  !   MXDIS     : its largest rise at its VISIBLE crest cells (mxdis_eff)
  !   crest     : only its visible crest cells (uniqvisC), so CLNGT (in-column)
  !               and CLNGT_RDG (whole ridgelet, ncrest_vis) count what shows
  !               on top
  ! HWDTH and the other tile fields are unchanged for now. Module setting,
  ! not a CLI option; .FALSE. restores max-wins painting and the old tiles.
  logical                               :: layer_wedges = .TRUE.
  real(r8), allocatable                 :: mxdis_eff(:)    ! (npeaks) effective height, m
  integer,  allocatable                 :: ncrest_vis(:)   ! (npeaks) visible crest cells
  ! ++jtb Nov 22 2026: the two flanks of the VISIBLE wedge, measured at paint
  ! time. riseq_eff is the drop from the crest to the lowest still-visible
  ! pixel on the rise side, fallq_eff the same on the fall side, and
  ! mxdis_eff = MAX of the two. Both are POSITIVE drops -- note riseq/fallq
  ! from ridgescales keep the old signed convention (fallq <= 0).
  real(r8), allocatable                 :: riseq_eff(:), fallq_eff(:)
  ! ++jtb Nov 27 2026: VISIBLE wedge width -- the HORIZONTAL companion to
  ! riseq_eff/fallq_eff, taken from the SAME pixel.
  !
  ! These feed simple flow models, so what is wanted is a cross-section: a
  ! height and a horizontal distance that together give the slope the flow
  ! must climb. riseq_eff is crest minus the lowest still-visible pixel on
  ! that side; hwdth_eff_rise is the across-crest OFFSET of that same pixel.
  ! The pair closes a triangle, and riseq_eff/hwdth_eff_rise is a real
  ! property of the visible wedge rather than a ratio of two things measured
  ! over different objects.
  !
  ! (The Nov 22 version was an area-over-crest-length mean. That carried a
  ! short-crest bias -- the stamp is 3 cells deep, so a crest of L cells
  ! paints a footprint about L+2 long while the divisor was L -- and the
  ! median ncrest_vis is only 3 cells. The offset form has no divisor and no
  ! bias.)
  !
  ! The offset comes from koff, which is the rotated across-crest coordinate,
  ! so it is orientation-aware by construction. It is a measured coordinate,
  ! NOT a cell count, so NO length_in_square correction applies -- that
  ! correction belongs only to counts along a rasterised path, like CLNGT.
  !
  ! Units: cube cells, as hwdth, so the tiles writer scales both by
  ! grid_length_scale. With nothing buried the lowest visible pixel is the
  ! wedge's own foot, so hwdth_eff -> xwedge3(3)-xwedge3(1) = the geometric
  ! width; burial shortens it.
  real(r8), allocatable                 :: hwdth_eff(:), hwdth_eff_rise(:), hwdth_eff_fall(:)
  real(r8), allocatable                 :: uniqvisC(:)     ! (ncube*ncube*6) visible-crest ID map
  ! ++jtb Nov 23 2026: mxdis_eff painted on the crest web, the companion to
  ! the mxdisC map. Written on EVERY crest cell (uniqidC > 0), so it keeps the
  ! same skeleton as mxdisC and the two can be differenced cell by cell; a
  ! ridgelet buried by wider wedges has mxdis_eff = 0 and so reads 0 here.
  real(r8), allocatable                 :: mxdeffC(:)      ! (ncube*ncube*6)
  ! ++jtb Nov 22 2026: path of the Ridge_list file find_ridges wrote, so the
  ! layered-painting diagnostics can be appended to it once layer_profi has run
  character(len=1024)                   :: ridge_list_file = ''

  integer                               :: ridge_iter = 1
  !
  ! ++jtb Nov 2026: adaptive ridge-analysis window. When adapt_c(1) > 0,
  ! each pass sets its window from the Gaussian ridge scale (gauss_scale_km,
  ! from --gauss_scales) at the pass centre:
  !     nswx = MAX( 4, MIN( nsw, NINT( c * sigma / grid_length_scale ) ) )
  ! with c = adapt_c( MIN(pass, number of values given) ). nsw (set by
  ! smoothing_scale and ridge_window_ratio) is the ceiling. DETGDEP and the
  ! refinement factor are bypassed. A seed with sigma = 0 (never ridge-like)
  ! is excluded (mxdis = 0, NSWx_diag = 0); a later pass landing on sigma = 0
  ! keeps the previous window. adapt_c(1) <= 0 (default): fixed window as
  ! before. Set from cube_to_target (--adaptive_window).
  !
  integer,  parameter                   :: max_adapt = 20
  real(r8)                              :: adapt_c(max_adapt) = -1.0_r8
  real(r8), allocatable                 :: sigwin_rdg(:)   ! sigma (km) behind the final window
  ! ++jtb Nov 22 2026: PENDING SHIFT A -- the across-crest shift the FINAL
  ! rdg_profiles implies but which is never applied, because the ridge_iter
  ! loop ended first. Computed exactly as ridgeshift would:
  !    ipkh  = MAXLOC( rdg_profiles(1:nswx+1) )
  !    pshft = (ipkh-1) - nswx/2                        [profile cells]
  ! Zero (or +/-0.5, from xmn being a half-integer for odd nswx) means the
  ! window is centred on the profile's own maximum, i.e. shift A converged.
  ! Units are cells ALONG THE ACROSS-RIDGE PROFILE, so the move it implies in
  ! cube coordinates is pshft*cos(anglx) in i and -pshft*sin(anglx) in j.
  ! |pshft| = nswx/2 means the maximum sits on the profile edge: sloping
  ! terrain with no interior peak, which ANISO_ANA already flags via npks.
  real(r8), allocatable                 :: pshift_rdg(:)

  integer :: PSW  ! NSW/PSW extremely clever analogy to ncols/pcols 

    REAL(RPX), allocatable ::  wt1p(:,:)

    REAL(RPX), allocatable :: agnom(:),bgnom(:)

    REAL(r8) :: grid_length_scale

    !-------------------------------------------------------------------------
    ! Fraction of the brush half-width NSWx that is actually stamped onto the
    ! cubed sphere. The painting loops run over -NSWx_lim:NSWx_lim where
    !
    !     NSWx_lim = MAX( 1, MIN( nsw, INT(paint_reach*NSWx + tiny) ) )
    !
    ! so no setting can index outside suba/subdis, which are (-nsw:nsw,-nsw:nsw).
    !
    ! 0.5 reproduces the historical -NSWx/2:NSWx/2 behaviour exactly.
    ! 1.0 stamps the full brush, roughly 4x the cells and 4x the cost.
    !
    ! Crest and wedge are separate knobs because they mean different things:
    ! the crest is a line whose paintable length caps CLNGT and LnObject, while
    ! the wedge is a footprint whose extent sets WGHTS. Lengthening crests
    ! without redistributing WGHTS means raising only paint_reach_crest.
    !-------------------------------------------------------------------------
    ! ++jtb Nov 26 2026: ORIENTATION IN THE CREST COMPETITION (--crest_perp_angle).
    ! paintridge2cube claims a box clngth long by hwdth/2 wide and suppresses
    ! everything in it except the winner's own crest line. The test is a bare
    ! comparison of mxdis with no orientation term, so a crossing ridge at 90
    ! degrees is deleted exactly like a parallel duplicate. Measured at
    ! v310_e02: controlling for distance, survival differs by only ~3 points
    ! between 0-15 deg and 75-90 deg neighbours.
    !
    ! When the incumbent's ridge axis differs by MORE than crest_perp_angle,
    ! the newcomer no longer suppresses the box; it claims only the cells its
    ! own crest line passes through, and only where it is taller -- so a
    ! genuine crossing is still won by the taller crest.
    !
    ! 90 (default) = off, exactly the behaviour before this option. 45 is the
    ! natural trial value. Requires one extra haloed cube array (QA, ~482 MB
    ! at ncube=3000), allocated only when the option is on.
    REAL(r8) :: crest_perp_angle = 90.0_r8
    !
    ! ++jtb Nov 30 2026: PSHIFT-BASED CONVERGENCE (--ridge_pshift_tol, cells).
    !
    ! The ridge_iter loop exits when the centre stops moving between passes
    ! (icnx == icen). That asks "did ANISO_ANA move me this pass?", which
    ! conflates two different profiles. What paintridge2cube depends on is that
    ! the FINAL profile peaks at the crest line it draws -- i.e. that
    ! pshift_rdg is ~0. The two disagree badly: at Rw050/Aw50, 80% of ridgelets
    ! have |pshift| <= 0.5 while only 49% report istop = 1.
    !
    ! With ridge_pshift_tol > 0 the loop continues while |pshift| from the
    ! profile ridgescales has just rebuilt exceeds the tolerance, up to the
    ! ridge_iter cap. Only ~9% exceed 2 cells after two passes, so this costs
    ! LESS than raising ridge_iter for everyone while chasing the ridgelets
    ! that are actually misplaced.
    !
    ! Tolerance floor: xmn is a half-integer for odd nswx, so |pshift| can be
    ! 0.5 at perfect convergence, and NINT quantisation adds another 0.5. Use
    ! 2.0 or more; 1.0 would chase noise. 0 (default) = off, as before.
    !
    ! istop_rdg codes with this on: 1 converged (|pshift| <= tol), 2 cap,
    ! 3 panel edge, 4 two-cycle, 5 profile-edge maximum (monotonic terrain, no
    ! interior peak, can never converge), 6 stalled (centre not moving but
    ! |pshift| still over tolerance).
    REAL(r8) :: ridge_pshift_tol = 0.5_r8
    !
    ! ++jtb Dec 19 2026: COARSE-SCALE RIDGE PASS (three knobs, all off by
    ! default; with all three at 0 the code path is bit-for-bit as before).
    !
    ! Motivation (southern Andes): seeds are local maxima of terr_dev, so each
    ! one sits on a summit, and gauss_scale read AT a summit reflects the
    ! summit's own scale, not the range's. Measured in the Andes box, median
    ! gauss_scale is 11.70 km at seeds against 15.43 km over the surrounding
    ! terrain -- a 24% low bias. The result is ridgelets aligned with
    ! transverse spurs rather than with the N-S range at large scale.
    !
    !   coarse_seed_scale  (km)    > 0 : the SEED search runs on terr_dev
    !                              blurred to this sigma, so seeds land on the
    !                              range crest rather than on individual
    !                              summits. The ridge analysis that follows
    !                              still uses the RAW terr_dev, so wedge
    !                              heights are never reduced by the blur.
    !                              Start well below the band-pass scales that
    !                              have been tried before: 20-30 km.
    !   coarse_seed_block  (cells) > 0 : overrides bloc in find_local_maxes,
    !                              which is MAX(4,NINT(nsw/8)) = 5 cells (17 km)
    !                              at nsw=42. Seed spacing should scale with
    !                              the blur, or a dozen seeds land on each
    !                              broad ridge and competition #1 has to throw
    !                              them away again. bloc ~ 15 suits 50 km.
    !   sigma_floor        (km)    > 0 : floors the gauss_scale used to size
    !                              the adaptive window, so nswx comes from
    !                              MAX(sigma, sigma_floor). Lets a seed on a
    !                              small-scale summit still be analysed with a
    !                              window wide enough to see the range.
    REAL(r8) :: coarse_seed_scale = 0.0_r8
    INTEGER  :: coarse_seed_block = 0
    REAL(r8) :: sigma_floor       = 0.0_r8
    REAL(r8) :: paint_reach_crest = 1.0_r8 ! 0.5_r8   ! paintridge2cube
    REAL(r8) :: paint_reach_wedge = 1.0_r8 ! 0.5_r8   ! fleshout_block/profi, color_on_profi

    REAL(KIND=dbl_kind), PARAMETER :: pi        = 3.14159265358979323846264338327
    REAL(KIND=dbl_kind), PARAMETER :: earth_radius        = 6371.0

    integer, parameter             ::   NANG=16
    integer, parameter             ::   NSUBR = NANG
    integer, parameter             ::   NTILES = 250


  !-----------------------------------
  ! Tunable parameters for Aniso Ana
  real(rpx), parameter  :: CC_L1=0.5   ! y-slop/max(x_slop) for length (0.2 for cesm2.0)
  real(rpx), parameter  :: CC_L2=0.5   ! y/max(y) for length
  real(rpx), parameter  :: CC_W1=0.5   ! y/max(y) for length



!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
  TYPE peak_type
    REAL(RPX) :: maxht = -999.
    INTEGER :: i  = -99
    INTEGER :: j  = -99
    INTEGER :: ip = -99
    INTEGER :: idpk = -99
 end type peak_type

 type (peak_type), allocatable, dimension(:)  ::  peaks

contains

!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
subroutine find_local_maxes ( terr_dev, ncube, nhalo, nsw, iopt_ridge_seed )
!------------------------------------------------
!  INPUTS.
!      NSW = size of window used for ridge analysis
!      

    !type (peak_type), allocatable, dimension(:), intent(out) ::  peaks


    REAL(KIND=dbl_kind), &
            DIMENSION(ncube,ncube,6), INTENT(IN) :: terr_dev

       INTEGER (KIND=int_kind), INTENT(IN)  :: ncube, nhalo, nsw
       INTEGER (KIND=int_kind), INTENT(IN)  :: iopt_ridge_seed
       INTEGER (KIND=int_kind) :: i,j,np,ncube_halo,ipanel,N,norx,nory,ip,nhigher,npeaks
       INTEGER (KIND=int_kind) :: ipk,nblock,ijaa(2),im,jm,bloc,ivar1,ivar2,ii,jj
       INTEGER (KIND=int_kind) :: np0,np1

    REAL(KIND=dbl_kind), &
            DIMENSION(ncube,ncube,6)  :: terr_max , terr_sm
    ! ++jtb Dec 19 2026: the field the seed search scans. Identical to
    ! terr_dev unless coarse_seed_scale > 0, in which case it is a blurred
    ! copy -- used ONLY to place seeds.
    REAL(KIND=dbl_kind), allocatable, DIMENSION(:,:,:) :: seed_fld

    REAL(KIND=dbl_kind),                                            &
         DIMENSION(1-nhalo:ncube+nhalo, 1-nhalo:ncube+nhalo, 6) :: terr_max_halo

    REAL(KIND=dbl_kind),                                            &
         DIMENSION(1-nhalo:ncube+nhalo, 1-nhalo:ncube+nhalo, 6) :: terr_dev_halo, terr_sm_halo, terr_dev_halox

    REAL(RPX) ,                                                          &
         DIMENSION(1-nhalo:ncube+nhalo )                          :: xv,yv,alph,beta

    real(KIND=dbl_kind), allocatable :: aa(:,:)


    !real(r8)  :: lon_r8, lat_r8, cosll, dx, dy, dcube2, ampfsm,dbet,dalp,diss,diss00
    real(r8)  :: thsh

    CHARACTER(len=1024) :: ofile,ve

!---------------------------------------------------------------------------------------
!  B E G I N   C A L C U L A T I O N S
!---------------------------------------------------------------------------------------



     ! ++jtb Dec 19 2026: the seed search scans seed_fld. With
     ! coarse_seed_scale = 0 that IS terr_dev and nothing changes; otherwise
     ! it is a blurred copy used ONLY to place seeds -- find_ridges still
     ! analyses the raw terr_dev (see the matching halo fill there).
     ! seed_fld is allocated ONLY when the coarse pass is on, so the default
     ! path costs no extra memory and fills the halo straight from terr_dev.
     if ( coarse_seed_scale > 0.0_r8 ) then
        write(*,*) " COARSE SEEDING: blurring terr_dev to sigma =", &
                     coarse_seed_scale," km for the seed search only"
        allocate( seed_fld(ncube,ncube,6) )
        call gauss_blur_cube( terr_dev, ncube, coarse_seed_scale, seed_fld )
     end if

    DO np = 1, 6
     if ( coarse_seed_scale > 0.0_r8 ) then
        CALL CubedSphereFillHalo_Linear_extended(seed_fld, terr_dev_halo(:,:,np), np, ncube+1,nhalo)
     else if ( geoloc_smooth > 0.0_r8 .and. allocated(geoloc_topo_dev) ) then
        ! ++jtb Dec 22 2026: seeds are a GEOLOCATION question, so they are
        ! found on the geoloc field like everything else that decides WHERE.
        CALL CubedSphereFillHalo_Linear_extended(geoloc_topo_dev, terr_dev_halo(:,:,np), np, ncube+1,nhalo)
     else
        CALL CubedSphereFillHalo_Linear_extended(terr_dev, terr_dev_halo(:,:,np), np, ncube+1,nhalo)
     end if
    END DO



    DO np = 1, 6
    DO j=1-nhalo,ncube+nhalo
    DO i=1-nhalo,ncube+nhalo
       terr_max_halo(i,j,np) = 0._r8
    END DO
    END DO
    END DO

    terr_sm = terr_dev*0._r8
 
 
    if( iopt_ridge_seed == 3 ) then
    thsh  = 0.
    bloc  = 1 
    ivar2 = INT( (2*bloc+1)**2   )-1 ! INT( (2*bloc+1)**2 /2  ) 
    allocate( aa(-bloc:bloc,-bloc:bloc) )
    write(*,*) " in find_local_max iopt_ridge_seed=3 "
    write(*,*) " ---> NSW , bloc , thresh count ",nsw,bloc,ivar2

    DO np = 1, 6
    DO j=1-nhalo+bloc,ncube+nhalo-bloc
    DO i=1-nhalo+bloc,ncube+nhalo-bloc
       aa   = terr_dev_halo(i-bloc:i+bloc,j-bloc:j+bloc,np)
       ivar1=0
       do jj=-bloc,bloc
       do ii=-bloc,bloc
          if (aa(0,0) > aa(ii,jj) ) ivar1=ivar1+1
       end do
       end do
       if ( (ivar1 >=ivar2) .AND. ( terr_dev_halo(i,j,np) > thsh )) &
           terr_max_halo(i,j,np)= terr_dev_halo(i,j,np)
    END DO
    END DO
             write(*,*) " FACE = ",np
    END DO
    deallocate(aa)
    end if

    if( iopt_ridge_seed == 2 ) then
    thsh = 10.
    bloc = MAX( 4 ,  NINT(nsw/8.) ) ! Think about floor of 4
    ! ++jtb Dec 19 2026: seed spacing should scale with the seed blur
    if ( coarse_seed_block > 0 ) bloc = coarse_seed_block
    !bloc = MAX( 2 ,  NINT(nsw/16.) ) ! Think about floor of 4
    allocate( aa(bloc+1,bloc+1) )
    write(*,*) " in find_local_max iopt_ridge_seed=2 "
    write(*,*) " ---> NSW , bloc ",nsw,bloc

    DO np = 1, 6
    DO j=1-nhalo+1,ncube+nhalo-1,bloc
       DO i=1-nhalo+1,ncube+nhalo-1,bloc
          if (i-bloc<1-nhalo.or.j-bloc<1-nhalo.or.i+bloc>ncube+nhalo.or.j+bloc>ncube+nhalo) then
             !out of bounds - skip
          else          
             aa   = terr_dev_halo(i:i+bloc,j:j+bloc,np)
             ijaa = MAXLOC( aa )
             im   = ijaa(1)-1 + i
             jm   = ijaa(2)-1 + j
             if ( terr_dev_halo(im,jm,np) >= thsh ) terr_max_halo(im,jm,np)= terr_dev_halo(im,jm,np)
          end if
       END DO
    END DO
             write(*,*) " FACE = ",np
    END DO
    deallocate(aa)
    end if

    if( iopt_ridge_seed == 1 ) then
    write(*,*) "performing a diff with 3x3 to find 'peaks' "

    DO np = 1, 6
    DO j=1-nhalo+1,ncube+nhalo-1
    DO i=1-nhalo+1,ncube+nhalo-1

      terr_dev_halox(i,j,np) =       &
         terr_dev_halo(i+1,j,np) -   &
         (  terr_dev_halo(i+1,j,np)+ &
            terr_dev_halo(i-1,j,np)+ &
            terr_dev_halo(i,j+1,np)+ &
            terr_dev_halo(i,j-1,np)+ & 
            terr_dev_halo(i+1,j-1,np)+ & 
            terr_dev_halo(i-1,j-1,np)+ & 
            terr_dev_halo(i+1,j+1,np)+ & 
            terr_dev_halo(i-1,j+1,np)+ & 
            terr_dev_halo(i,j,np) ) /9.

    END DO
    END DO
             write(*,*) " FACE = ",np
    END DO

    terr_dev_halo = terr_dev_halox
    end if

    if( ( iopt_ridge_seed == 1 ).OR. ( iopt_ridge_seed == 0 )) then
    thsh = 0.
    DO np = 1, 6
    DO j=1-nhalo+1,ncube+nhalo-1
    DO i=1-nhalo+1,ncube+nhalo-1

      if ( ( terr_dev_halo(i,j,np) > terr_dev_halo(i+1,j,np)   ) .and. &
           ( terr_dev_halo(i,j,np) > terr_dev_halo(i-1,j,np)   ) .and. &
           ( terr_dev_halo(i,j,np) > terr_dev_halo(i,j+1,np)   ) .and. &
           ( terr_dev_halo(i,j,np) > terr_dev_halo(i,j-1,np)   ) .and. & 
           ( terr_dev_halo(i,j,np) > terr_dev_halo(i+1,j-1,np)   ) .and. & 
           ( terr_dev_halo(i,j,np) > terr_dev_halo(i-1,j-1,np)   ) .and. & 
           ( terr_dev_halo(i,j,np) > terr_dev_halo(i+1,j+1,np)   ) .and. & 
           ( terr_dev_halo(i,j,np) > terr_dev_halo(i-1,j+1,np)   ) .and. & 
           ( terr_dev_halo(i,j,np) > 0. )  ) then 

                  terr_max_halo(i,j,np) = terr_dev_halo(i,j,np)
       END IF

    END DO
    END DO
             write(*,*) " FACE = ",np
    END DO
    end if


    do np=1,6
       terr_max(1:ncube,1:ncube,np) = terr_max_halo(1:ncube,1:ncube,np )
    end do

     
    if ( allocated(seed_fld) ) deallocate( seed_fld )

    np0 = 1 ; np1 = 6  ! set to 4,4 for single-panel debugging
    npeaks = count(  (terr_max(:,:,np0:np1) > thsh) )

    allocate( peaks( npeaks ) )

    ipk=1
    DO np = np0,np1
    DO j=1,ncube
    DO i=1,ncube
       if (terr_max(i,j,np) > thsh ) then
          peaks( ipk )%i  = i
          peaks( ipk )%j  = j
          peaks( ipk )%ip = np
          peaks( ipk )%idpk  = ipk
          peaks( ipk )%maxht = terr_max(i,j,np)
          ipk=ipk+1
       endif
    end do
    end do
    write(*,*) ' PANEL = ',NP
    end do

    if ( ipk-1 /= npeaks ) then
       write(*,*) 'find_local_maxes: filled ',ipk-1,' peaks but allocated ',npeaks
       stop 1
    end if

    write(*,*) " two sizes of peaks ", npeaks, ipk-1
    write(*,*) " SHAPE ", shape( peaks%i )


 end subroutine find_local_maxes

!===================================================================================================

subroutine find_ridges ( terr_dev, terr_raw, ncube, nhalo, nsw,     & 
!                        ++ following used only for file name construction -11/8/21
                         ncube_sph_smooth_coarse, ncube_sph_smooth_fine, &
                         ldevelopment_diags, lregional_refinement, rr_factor)
! ++jtb Dec 21 2026: for ANGLL on the ridge list (same routine the tiles use)
  use ridge_angles_mod, only: ridge_anglx_to_latlon
!---------------------------------------------------------------------
!  Key INPUTS.
!      NSW: = HALF-size of square window used for ridge analysis. Subsquares of
!             topo are created and fed to ridge analysis scheme ANISO_ANA, e.g, 
!                    suba    = shape_dev_halo_r4( i-nsw:i+nsw , j-nsw:j+nsw, np )
!             NSW winds up in file names, e.g., here where nsw=42
!                    fv_0.9x1.25_nc3000_Nsw042_Nrs008_Co060_Fi001_20211102.nc
!             The current thought (11/2021) is that NSW should be about 
!             SQRT(2)*coarse_smoothing_radius, i.e., inscribed square (Note units
!             are ~3km pixel-lengths). This is refected in example filename 'Co60'.
!----------------------------------------------------------------------


    !type (peak_type), dimension(npeaks), intent(inout) ::  peaks
    REAL(KIND=dbl_kind), &
            DIMENSION(ncube,ncube,6),           INTENT(IN) :: terr_dev
    REAL(KIND=dbl_kind), &
            DIMENSION(ncube,ncube,6),           INTENT(IN) :: terr_raw
    INTEGER (KIND=int_kind),                    INTENT(IN) :: ncube, nhalo, nsw !, npeaks
    INTEGER (KIND=int_kind),                    INTENT(IN) :: ncube_sph_smooth_coarse
    INTEGER (KIND=int_kind),                    INTENT(IN) :: ncube_sph_smooth_fine
    LOGICAL,                                    INTENT(IN) :: ldevelopment_diags
    LOGICAL, OPTIONAL,                          INTENT(IN) :: lregional_refinement
    REAL(KIND=dbl_kind), &
            DIMENSION(ncube,ncube,6), optional, INTENT(IN) :: rr_factor
    !
    ! Local variables
    ! 
    INTEGER (KIND=int_kind) :: i,j,np,ncube_halo,ipanel,N,norx,nory,ip,ipk,npeaks,nswx
    INTEGER (KIND=int_kind) :: icen3,jcen3,m3                 ! ++jtb ANISO_ANA_3
    INTEGER (KIND=int_kind) :: ipkh3(1)                       ! ++jtb Nov 22 2026: pending shift
    REAL(r8)                :: pshft                          ! ++jtb Nov 30 2026
    REAL(RPX), allocatable  :: sub3(:,:)                      ! ++jtb ANISO_ANA_3
#ifdef DEBUGOUTPUT
    INTEGER (KIND=int_kind) :: idg
#endif
    INTEGER (KIND=int_kind) :: ispk,jspk
    ! ++jtb Nov 2026: locals for wedge lon/lat
    INTEGER   :: iw
    REAL(r8)  :: ang00, dxr, xwg, ywg, awg, bwg, lwg, pwg
    INTEGER (KIND=int_kind) :: num_iter_ridge,iter_ridge,ns0,ns1
    ! ++jtb Nov 2026: window centre of the current / next pass (ridge_iter>1)
    INTEGER (KIND=int_kind) :: icen,jcen,icnx,jcnx,iprv,jprv
    LOGICAL                 :: lmay_stop   ! ++jtb Dec 21 2026
    ! ++jtb Nov 2026: adaptive window
    logical  :: ladapt
    integer  :: nadapt, nexcl
    real(r8) :: cadapt, sgw

    REAL(KIND=dbl_kind),                                            &
         DIMENSION(1-nhalo:ncube+nhalo, 1-nhalo:ncube+nhalo, 6) :: terr_halo
    REAL(KIND=dbl_kind),                                            &
         DIMENSION(1-nhalo:ncube+nhalo, 1-nhalo:ncube+nhalo, 6) :: terr_dev_halo
    REAL(RPX) ,                                            &
         DIMENSION(1-nhalo:ncube+nhalo, 1-nhalo:ncube+nhalo, 6) :: terr_halo_r4
    REAL(RPX) ,                                            &
         DIMENSION(1-nhalo:ncube+nhalo, 1-nhalo:ncube+nhalo, 6) :: shape_dev_halo_r4
    ! ++jtb Dec 22 2026: the geolocation field. Same data as shape_dev_halo_r4
    ! unless --geoloc_smooth is set.
    REAL(RPX) ,                                            &
         DIMENSION(1-nhalo:ncube+nhalo, 1-nhalo:ncube+nhalo, 6) :: geoloc_dev_halo_r4

    REAL(RPX) ,                                                          &
         DIMENSION(1-nhalo:ncube+nhalo )                          :: xv,yv,alph,beta

    !! real(RPX) :: SUBA(2*nsw+1, 2*nsw+1 ), SUBARW(2*nsw+1, 2*nsw+1 ), SUBX(2*nsw+1), SUBY(2*nsw+1)
    real(RPX),allocatable ::SUBA(: , : ), SUBARW( : , : ), SUBX(:), SUBY(:),subrot(:,:)

    real(r8)  :: lon_r8, lat_r8, cosll, dx, dy, dcube2, ampfsm,dbet,dalp,diss,diss00
    real(r8)  :: ggaa,ggbb,ggab,irho
    !! Square root of DET(metric tensor), i.e., area 

    REAL(KIND=dbl_kind),                                            &
         DIMENSION(1-nhalo:ncube+nhalo, 1-nhalo:ncube+nhalo ) :: rdtg

    CHARACTER(len=1024) :: ofile,ve
    character(len=8)    :: date
    character(len=10)   :: time
    logical :: do_refine

!----------------------------------------------------------------------------------------------------
    do_refine = .FALSE.
    if(present(lregional_refinement)) do_refine = lregional_refinement

    if(do_refine) then
      write(*,*) "regional refinement not merged - ABORT"
      !STOP
    end if

    npeaks = size( peaks% i )
   
write(*,*) " size of peaks in find_ridge ", npeaks
write(*,*) " SHAPE ", shape( peaks%i )



!---------------------------------------------------------------------------------------
!  B E G I N   C A L C U L A T I O N S
!---------------------------------------------------------------------------------------

    DO np = 1, 6
     CALL CubedSphereFillHalo_Linear_extended(terr_raw, terr_halo(:,:,np), np, ncube+1,nhalo)  
     CALL CubedSphereFillHalo_Linear_extended(terr_dev, terr_dev_halo(:,:,np), np, ncube+1,nhalo)  
    END DO


#if 1
! Original definitions  
    DO i=1-nhalo,ncube+nhalo
       xv(i)=1.*i   !  xv,yv are 'SW' corners
       yv(i)=1.*i   
    END DO
    DO i=1-nhalo,ncube+nhalo
       alph(i) =  ( xv(i) - 0.5 - ncube/2 )*(pi/2.)/ncube
       beta(i) =  ( yv(i) - 0.5 - ncube/2 )*(pi/2.)/ncube
    END DO
#else
    DO i=1-nhalo,ncube+nhalo
       xv(i)=1.*i - 0.5   !  xv,yv are cell centers
       yv(i)=1.*i - 0.5
    END DO
    DO i=1-nhalo,ncube+nhalo
       alph(i) =  ( xv(i) - ncube/2 )*(pi/2.)/ncube
       beta(i) =  ( yv(i) - ncube/2 )*(pi/2.)/ncube
    END DO
#endif

    !! Calculate Square root of DET(metric tensor), i.e., area 
    DO j=1-nhalo,ncube+nhalo
    DO i=1-nhalo,ncube+nhalo
       irho = ( 1. + (tan(alph(i))**2) + (tan(beta(j))**2 ) )**2   
       irho = 1. / ( ( cos(alph(i))**2 ) * (cos(beta(j))**2) * irho )  
       !irho = 1./ ( ( cos(alph(i))**2)*(cos(beta(j))**2)* ( ( 1. + (tan(alph(i))**2) + (tan(beta(j))**2 ) )**2  ))   ???
       ggaa = irho * ( 1. + ( tan( alph(i) ) )**2 )
       ggbb = irho * ( 1. + ( tan( beta(j) ) )**2 )
       ggab = -irho *( tan( beta(j) ) ) * ( tan( alph(i) ) )
       rdtg(i,j) = SQRT( ggaa*ggbb - ggab**2 )
    END DO
    END DO

    grid_length_scale = ( alph(1)-alph(0) )*earth_radius


    write(*,*) "ALPHA(1:NCUBE) ",alph(1)*180./pi,alph(ncube)*180./pi

    write(*,*) " GRID scale ",grid_length_scale

    allocate( agnom(ncube) )
    allocate( bgnom(ncube) )
    agnom(1:ncube) = alph(1:ncube)
    bgnom(1:ncube) = beta(1:ncube)

      shape_dev_halo_r4 = terr_dev_halo
      terr_halo_r4     = terr_halo

      ! ++jtb Dec 22 2026: geoloc field. With geoloc_smooth <= 0 this is a
      ! copy of the shape field, so the split is inert and bit-for-bit.
      if ( geoloc_smooth > 0.0_r8 .and. allocated(geoloc_topo_dev) ) then
         do np = 1, 6
            CALL CubedSphereFillHalo_Linear_extended(geoloc_topo_dev, &
                 terr_dev_halo(:,:,np), np, ncube+1, nhalo)
         end do
         geoloc_dev_halo_r4 = terr_dev_halo
         ! terr_dev_halo was just overwritten; restore the SHAPE halo
         do np = 1, 6
            CALL CubedSphereFillHalo_Linear_extended(terr_dev, &
                 terr_dev_halo(:,:,np), np, ncube+1, nhalo)
         end do
         shape_dev_halo_r4 = terr_dev_halo
      else
         geoloc_dev_halo_r4 = shape_dev_halo_r4
      end if


      ncube_halo = size( terr_halo_r4, 1)

   call alloc_ridge_qs(npeaks , NSW)

   ! ++jtb Nov 2026: adaptive window set-up
   ladapt = ( adapt_c(1) > 0.0_r8 )
   nadapt = COUNT( adapt_c > 0.0_r8 )
   nexcl  = 0
   allocate( sigwin_rdg(npeaks) )
   sigwin_rdg = 0.0_r8
   allocate( pshift_rdg(npeaks) )
   pshift_rdg = 0.0_r8
   if ( ladapt ) then
     if ( .not. allocated(gauss_scale_km) ) then
       write(*,*) "find_ridges: --adaptive_window needs the Gaussian ridge scales (--gauss_scales). STOP"
       stop
     end if
     write(*,*) " Adaptive ridge window: c = ",adapt_c(1:nadapt)," ; nswx in [4,",nsw,"]"
   end if
 
   do ipk = 1,npeaks
        i  = peaks(ipk)%i
        j  = peaks(ipk)%j
        np = peaks(ipk)%ip
        MyPanel( ipk ) = np  ! could just write peaks%ip but WTF        



        if ( .not. ladapt ) then
#ifndef DETGDEP
        ! Fixed ridge-finding window 
        nswx=  nsw 
#else
        ! det(g) dependent ridge-finding window 
        nswx=  NINT( 1.*nsw / rdtg(i,j) )
#endif
        if(do_refine) nswx = NINT( nswx / rr_factor(i,j,np) )
        if(do_refine) RefFac(ipk) = rr_factor(i,j,np) 

        !++jtb 05/26/24: Protection against too-small nswx
        nswx = MAX( 4 , nswx )
        else
          ! ++jtb Nov 2026: adaptive window from the Gaussian ridge scale at the seed
          sgw = gauss_scale_km(i,j,np)
          ! ++jtb Dec 19 2026: floor the scale that sizes the window
          if ( sigma_floor > 0.0_r8 .and. sgw > 0.0_r8 ) sgw = MAX( sgw, sigma_floor )
          if ( sgw <= 0.0_r8 ) then
            nexcl = nexcl + 1                 ! never ridge-like: excluded
            NSWx_diag( ipk ) = 0
            xseed(ipk) = 1.*i
            yseed(ipk) = 1.*j
            cycle
          end if
          nswx = MAX( 4, MIN( nsw, NINT( adapt_c(1)*sgw/grid_length_scale ) ) )
          sigwin_rdg(ipk) = sgw
        end if

        NSWx_diag( ipk ) = nswx

             allocate( suba( 2*nswx+1 ,  2*nswx+1 ) )
             allocate( subarw( 2*nswx+1 ,  2*nswx+1 ) )
             allocate( subx( 2*nswx+1  ) )
             allocate( suby( 2*nswx+1  ) )

        !----------------------------------------------------------------
        ! ++jtb Nov 2026: optional iteration (ridge_iter>1). Pass 1 is the
        ! original single pass, centred on the seed (i,j). Pass k>1 is
        ! centred on NINT(xspk,yspk) from pass k-1 and redoes ANISO_ANA
        ! (angle search + across-crest shift) and ANISO_ANA_2 (profile,
        ! wedge, scales, along-crest shift). A pass depends only on its
        ! integer centre, so when NINT(xspk,yspk) comes back equal to that
        ! centre a further pass would repeat it exactly: converged. A peak
        ! hopping between two neighbouring centres (common on flat crests)
        ! is stopped when the next centre equals the one two passes back.
        ! Passes also stop before a centre outside 1..ncube, which keeps
        ! every window as far inside the halo as in the single-pass code.
        ! With ridge_iter=1 the loop body runs once and nothing changes.
        !----------------------------------------------------------------
        xseed(ipk) = 1.*i
        yseed(ipk) = 1.*j
        istop_rdg(ipk) = 0
        icen = i
        jcen = j
        iprv = -HUGE(1)
        jprv = -HUGE(1)
        do iter_ridge = 1, MAX( 1, ridge_iter )

        ! ++jtb Nov 2026: adaptive window, passes after the first: window from
        ! the scale at this pass's centre (keep the previous one if sigma = 0).
        ! Clear this peak's profile arrays so a smaller window leaves no tails.
        if ( ladapt .and. iter_ridge > 1 ) then
          sgw = gauss_scale_km(icen,jcen,np)
          ! ++jtb Dec 19 2026: floor the scale that sizes the window
          if ( sigma_floor > 0.0_r8 .and. sgw > 0.0_r8 ) sgw = MAX( sgw, sigma_floor )
          if ( sgw > 0.0_r8 ) then
            cadapt = adapt_c( MIN( iter_ridge, nadapt ) )
            nswx   = MAX( 4, MIN( nsw, NINT( cadapt*sgw/grid_length_scale ) ) )
            sigwin_rdg(ipk) = sgw
          end if
          NSWx_diag( ipk ) = nswx
          deallocate( suba, subarw, subx, suby )
          allocate( suba( 2*nswx+1 , 2*nswx+1 ), subarw( 2*nswx+1 , 2*nswx+1 ) )
          allocate( subx( 2*nswx+1 ), suby( 2*nswx+1 ) )
          rdg_profiles(:,ipk)   = 0.d0 ; crst_profiles(:,ipk) = 0.d0 ; crst_silhous(:,ipk) = 0.d0
          rdg_profiles_x(:,ipk) = 0.d0 ; hnodes_list(:,ipk)   = 0.d0 ; xnodes_list(:,ipk)  = 0
        end if

        suba    = geoloc_dev_halo_r4( icen-nswx:icen+nswx , jcen-nswx:jcen+nswx, np )
        subarw  = terr_halo_r4( icen-nswx:icen+nswx , jcen-nswx:jcen+nswx, np )
        subx    = xv(icen-nswx:icen+nswx )
        suby    = yv(jcen-nswx:jcen+nswx )
        call ANISO_ANA( suba , subarw , subX , subY ,NSWx, ipk )

        ispk = NINT(1.*xspk(ipk) )
        jspk = NINT(1.*yspk(ipk) )

        ! ++jtb Nov 2026: ANISO_ANA has just shifted the centre from (icen,jcen)
        ! to (ispk,jspk) -- a median of about 3.6 cells for ne30pg3/Sco100, and
        ! more than two cells for 69 per cent of ridges. ANISO_ANA_2 is what
        ! builds the profile and fits the wedge, so size its window from the
        ! ridge scale AT (ispk,jspk) instead of inheriting the one read where
        ! the pass started. Without this the wedge width is always set by a
        ! window read one shift upstream, which is seen as wedge widths varying
        ! along a single ridge even after the seed->crest iteration converges.
        !
        ! gauss_scale_km is (ncube,ncube,6) with NO halo, unlike
        ! shape_dev_halo_r4, so the read is guarded: a peak shifted off the panel
        ! simply keeps the window it already has. Likewise when sigma = 0.
        !
        ! ridgescales rebuilds ridge, crest and ridge_x from suba, so clearing
        ! the arrays it fills only stops a shrinking window from leaving stale
        ! tails beyond nswx+1. crst_profiles is deliberately NOT cleared:
        ! ANISO_ANA is its only writer, so it stays a diagnostic of the
        ! pre-shift window.
        !----------------------------------------------------------------
        if ( ladapt .and. (ispk >= 1) .and. (ispk <= ncube) &
                    .and. (jspk >= 1) .and. (jspk <= ncube) ) then
          sgw = gauss_scale_km(ispk,jspk,np)
          ! ++jtb Dec 19 2026: floor the scale that sizes the window
          if ( sigma_floor > 0.0_r8 .and. sgw > 0.0_r8 ) sgw = MAX( sgw, sigma_floor )
          if ( sgw > 0.0_r8 ) then
            cadapt = adapt_c( MIN( iter_ridge, nadapt ) )
            nswx   = MAX( 4, MIN( nsw, NINT( cadapt*sgw/grid_length_scale ) ) )
            sigwin_rdg(ipk) = sgw
          end if
          NSWx_diag( ipk ) = nswx
          deallocate( suba, subarw, subx, suby )
          allocate( suba( 2*nswx+1 , 2*nswx+1 ), subarw( 2*nswx+1 , 2*nswx+1 ) )
          allocate( subx( 2*nswx+1 ), suby( 2*nswx+1 ) )
          rdg_profiles(:,ipk)   = 0.d0 ; crst_silhous(:,ipk) = 0.d0
          rdg_profiles_x(:,ipk) = 0.d0 ; hnodes_list(:,ipk)  = 0.d0
          xnodes_list(:,ipk)    = 0
        end if

        suba    = geoloc_dev_halo_r4( ispk-nswx:ispk+nswx , jspk-nswx:jspk+nswx, np )
        call ANISO_ANA_2( SUBA,NSWx,IPK )

           niter_rdg(ipk) = iter_ridge
           if ( ridge_iter <= 1 ) exit
           icnx = NINT(1.*xspk(ipk) )
           jcnx = NINT(1.*yspk(ipk) )

           ! ++jtb Dec 21 2026: --ridge_iter_min. Hold off the CONVERGENCE
           ! exits until this many passes have been done, so every ridgelet is
           ! looked at at least that often. istop 3 (next centre leaves the
           ! panel) and istop 2 (cap) are deliberately left outside this guard.
           lmay_stop = ( iter_ridge >= ridge_iter_min )

           ! ++jtb Nov 30 2026: converge on pshift rather than on "did I move".
           ! pshft is computed exactly as ridgeshift would, from the profile
           ! ridgescales has just rebuilt at (ispk,jspk).
           if ( ridge_pshift_tol > 0.0_r8 .and. nswx >= 1 ) then
              ipkh3 = MAXLOC( rdg_profiles(1:nswx+1,ipk) )
              pshft = REAL( ipkh3(1)-1, r8 ) - 0.5_r8*REAL( nswx, r8 )
              if ( lmay_stop .and. ABS(pshft) >= 0.5_r8*REAL(nswx,r8) - 0.01_r8 ) then
                 istop_rdg(ipk) = 5       ! max on the profile edge: sloping
                 exit                     ! terrain, no interior peak to find
              end if
              if ( lmay_stop .and. ABS(pshft) <= ridge_pshift_tol ) then
                 istop_rdg(ipk) = 1       ! converged: crest line is on the peak
                 exit
              end if
              if ( lmay_stop .and. (icnx == icen) .and. (jcnx == jcen) ) then
                 istop_rdg(ipk) = 6       ! stalled: not moving, but still off
                 exit
              end if
           else
              if ( lmay_stop .and. (icnx == icen) .and. (jcnx == jcen) ) then
                 istop_rdg(ipk) = 1       ! converged (original test)
                 exit
              end if
           end if
           if ( lmay_stop .and. (icnx == iprv) .and. (jcnx == jprv) ) then
              istop_rdg(ipk) = 4          ! 2-cycle: hopping between two centres
              exit
           end if
           if ( (icnx < 1) .or. (icnx > ncube) .or. (jcnx < 1) .or. (jcnx > ncube) ) then
              istop_rdg(ipk) = 3          ! next centre would leave the panel
              exit
           end if
           if ( iter_ridge == ridge_iter ) then
              istop_rdg(ipk) = 2          ! cap reached, still moving
              exit
           end if
           iprv = icen
           jprv = jcen
           icen = icnx
           jcen = jcnx
        end do

        !----------------------------------------------------------------
        ! ++jtb Nov 2026: geographic (lon,lat) of the 3-point wedge.
        ! Wedge index k (1..nswx+1) lives on the Y-averaged profile of the
        ! rotated window rt(ns0:ns1-1,...) centred on cell (ispk,jspk);
        ! its cross-ridge offset from that centre, in cube cells, is
        !     dxr = k - (nswx - nswx/2) - 1        (integer nswx/2)
        ! and the cross-ridge direction in (x,y) cube indices is
        !     (cos anglx, -sin anglx)              (same as ridgeshift).
        ! Cube index -> (alpha,beta) uses the 'SW corner' convention
        ! (xv(i)=i) as everywhere else in this module.  lon/lat in RADIANS.
        !----------------------------------------------------------------
        if ( xwedge_list(2,ipk) > 0 ) then
           ang00 = anglx(ipk) * (pi/180.)
           do iw = 1, 3
              dxr  = REAL( xwedge_list(iw,ipk) - (nswx - nswx/2) - 1 , r8 )
              xwg  = REAL( ispk, r8 ) + dxr * COS( ang00 )
              ywg  = REAL( jspk, r8 ) - dxr * SIN( ang00 )
              awg  = ( xwg - 0.5_r8 - ncube/2 ) * (pi/2._r8) / ncube
              bwg  = ( ywg - 0.5_r8 - ncube/2 ) * (pi/2._r8) / ncube
              call CubedSphereRLLFromABP( awg, bwg, np, lwg, pwg )
              select case (iw)
              case (1) ; ALP0(ipk)=awg ; BET0(ipk)=bwg ; LON0(ipk)=lwg ; LAT0(ipk)=pwg
              case (2) ; ALPC(ipk)=awg ; BETC(ipk)=bwg ; LONC(ipk)=lwg ; LATC(ipk)=pwg
              case (3) ; ALP1(ipk)=awg ; BET1(ipk)=bwg ; LON1(ipk)=lwg ; LAT1(ipk)=pwg
              end select
           end do
        end if
  
        deallocate( suba, subarw, subx, suby )
#if 0
        allocate( suba( 2*PSW+1 , 2*PSW+1 ) )
        allocate( subrot( 2*PSW+1 , 2*PSW+1 ) )
        suba    = shape_dev_halo_r4( ispk-PSW:ispk+PSW , jspk-PSW:jspk+PSW, np )
        subrot  = rotbyx( suba, 2*PSW+1 , anglx(ipk) )
        where(subrot < -8000.) subrot=0.
        rdg_profiles_x(:,ipk) = sum( subrot( : , PSW-nsw/2:PSW+nsw/2 ) , 2 ) /(nsw+1) 
        deallocate( suba, subrot )
#endif

        ! ++jtb Nov 22 2026: the shift the final profile implies but that the
        ! loop never applied. rdg_profiles has just been rewritten by
        ! ridgescales at (ispk,jspk), so this is the residual of shift A.
        if ( nswx >= 1 ) then
           ipkh3 = MAXLOC( rdg_profiles(1:nswx+1,ipk) )
           pshift_rdg(ipk) = REAL( ipkh3(1)-1, r8 ) - 0.5_r8*REAL( nswx, r8 )
        end if

        ! ++jtb Nov 2026: touch-up pass (the live version of the block above).
        ! Re-centre on the FINAL peak and build an x-extended, narrow-y-averaged
        ! profile into rdg_profiles_x; from it (Nov 21 2026) the lowest-foot
        ! wedge, which with paint_wedge3 replaces the PAINTED wedge shapes
        ! hwedge_o/hwedge_x. mxdis, hwdth and the other ridge properties
        ! computed above are not changed.
        if ( profile_extend > 1.0_r8 ) then
           ! ++jtb Nov 19 2026: centre on the SAME cell ANISO_ANA_2 used, even when
           ! the ridgelet has moved past the face edge into the halo. Clamping the
           ! centre onto the face (old lines below) put 886 face-edge ridgelets on
           ! a different cell from ANISO_ANA_2, so their profiles disagreed.
           !icen3 = MIN( MAX( NINT(xspk(ipk)), 1 ), ncube )
           !jcen3 = MIN( MAX( NINT(yspk(ipk)), 1 ), ncube )
           icen3 = NINT( xspk(ipk) )
           jcen3 = NINT( yspk(ipk) )
           m3    = MIN( PSW, MAX( nswx, NINT( profile_extend*REAL(nswx,r8) ) ) )
           ! keep the cut inside the halo by shortening the reach, not by moving
           ! the centre. With ynudge=0 this never bites (centre at most nswx/2 off
           ! the face, nswx/2 + PSW <= nhalo); with along-crest shifts it can.
           m3    = MIN( m3, icen3 - (1-nhalo), (ncube+nhalo) - icen3, &
                            jcen3 - (1-nhalo), (ncube+nhalo) - jcen3 )
           ! safety: the y-average needs nswx+1 rows, i.e. m3 >= nswx - nswx/2.
           ! Should never fail; if it does, leave ANISO_ANA_2's profile in place.
           if ( m3 >= nswx - nswx/2 ) then
              allocate( sub3( 2*m3+1, 2*m3+1 ) )
              sub3 = shape_dev_halo_r4( icen3-m3:icen3+m3, jcen3-m3:jcen3+m3, np )
              call ANISO_ANA_3( sub3, m3, nswx, ipk )
              deallocate( sub3 )
           end if
        end if

        write(*,903,advance='no') achar(13) , ipk, npeaks,nswx , mxdis(ipk)
 
   end do

    ! ++jtb Dec 21 2026: ANGLL for the ridge list. LONC/LATC (crest centre,
    ! radians) were filled per ridgelet above via CubedSphereRLLFromABP, and
    ! anglx is in degrees, so the same routine the TILES use can be applied
    ! here with maxtiles = 1. Until now angll was left at its -999 initial
    ! value in the list, which meant list-stage crestlines could not be drawn
    ! with the geographic angle the tiles carry.
    ! Sentinels are safe: the routine skips lonc <= -900 and leaves the fill,
    ! and in v315_e03 there was no ridgelet with a bad anglx but a good lonc.
    call ridge_anglx_to_latlon( npeaks, 1, LONC, LATC, anglx, angll, &
                                latlon_in_degrees=.FALSE. )
    write(*,*) " ANGLL computed for ", COUNT( angll > -900._r8 ), " ridgelets"

    write(*,*)

    write(*,*) " Done with anisotropy analysis "
    if ( profile_extend > 1.0_r8 .and. paint_wedge3 ) then
       write(*,*) " Lowest-foot wedge painted for ", nwedge3_painted, " ridgelets; ", &
                  nwedge3_none, " not painted (no lowest-foot wedge)"
       if ( refine_nodos ) write(*,*) " NODOS rebuilt from refined nodes for ", &
            nnodos_refined, " ridgelets"
       if ( crest_from_wedge3 ) write(*,*) " Crest profiles rebuilt over the", &
            " wedge3 span for ", ncrest_w3, " ridgelets"
       if ( lfw_crest ) write(*,*) " LFW crest: aniso/clngth recomputed in", &
            " ANISO_ANA_3 for ", nlfw_crest, " ridgelets"
       if ( refined_nodes_in_list ) write(*,*) " Ridge-list nodes = ANISO_ANA_3", &
            " refined nodes (centre offsets, 2*PSW+1 slots);", nnodes_truncated, &
            " ridgelets had their node list truncated"
       if ( wedge_search > 0.0_r8 ) write(*,*) " Foot search clipped to +/-", &
            wedge_search," * nswx for ", nwedge3_clipped, " ridgelets"
       if ( lfw_relocate ) write(*,*) " LFW relocate: (xspk,yspk) moved onto the", &
            " wedge apex for ", nlfw_moved, " ridgelets; ", nlfw_held, " held back"
       if ( lfw_shapes ) write(*,*) " LFW shapes: mxdis/hwdth/riseq/fallq taken", &
            " from the lowest-foot wedge for ", nlfw_shaped, " ridgelets; ", &
            nlfw_shape_held, " kept ANISO_ANA_2 values"
       if ( danakil_span > 0.0_r8 ) write(*,*) " Danakil filter (flat within ", &
            danakil_cells," cells, span <",danakil_span," m) fired for ", &
            ndanakil, " ridgelets"
    end if
    if ( ladapt ) then
       write(*,*) " Adaptive ridge window, c = ",adapt_c(1:nadapt)
       write(*,*) "    seeds excluded (no ridge scale) : ", nexcl, " of ", npeaks
       write(*,*) "    nswx: min ", MINVAL( NSWx_diag, NSWx_diag > 0 ), "  max ", MAXVAL( NSWx_diag ), &
                  "  mean ", REAL( SUM( NSWx_diag, NSWx_diag > 0 ) ) / REAL( MAX( 1, COUNT( NSWx_diag > 0 ) ) )
       write(*,*) "    at the ceiling nsw = ", nsw, " : ", COUNT( NSWx_diag == nsw )
    end if
    if ( ridge_iter > 1 ) then
       write(*,*) " Ridge iteration, ridge_iter = ", ridge_iter
       write(*,*) "    converged             : ", COUNT( istop_rdg == 1 )
       write(*,*) "    cap reached (moving)  : ", COUNT( istop_rdg == 2 )
       write(*,*) "    stopped at panel edge : ", COUNT( istop_rdg == 3 )
       write(*,*) "    stopped in a 2-cycle  : ", COUNT( istop_rdg == 4 )
       write(*,*) "    mean passes per peak  : ", REAL( SUM( niter_rdg ) ) / REAL( MAX( 1, npeaks ) )
       if ( ridge_iter_min > 1 ) write(*,*) "    minimum passes forced : ", ridge_iter_min
    end if

900 format( a1, "  Analyzed Ridges (original) ",i8," out of ",i8,"  NSWx=",i3," mxdis=",f8.2 )
902 format( a1, "  Analyzed Ridges (iterative): N="i2," Ridge ",i8," out of ",i8,"  NSWx=",i3," mxdis=",f8.2 )
903 format( a1, "  Analyzed Ridges (two-Phase) ",i8," out of ",i8,"  NSWx=",i3," mxdis=",f8.2 )
901 format(" Ridge coords ", i6,i6,i3 )
!++tune 
    !call thinout_list( ncube, npeaks, nsw )

    if (ldevelopment_diags) then
      write( ofile, &
           "('./output/Ridge_list_nc',i0.4, '_Nsw',i0.3,  &
           '_Co',i0.3,'_Fi',i0.3 )" ) & 
           ncube, nsw , ncube_sph_smooth_coarse, ncube_sph_smooth_fine 
      
      !--- get time stamp for output filename
      !----------------------------------------------------------------------
      call DATE_AND_TIME( DATE=date,TIME=time)
      
      ofile  = trim(ofile)//'_'//date//'_'//time(1:4)//'.dat'
      
      ridge_list_file = trim(ofile)   ! ++jtb Nov 22 2026: reopened after layer_profi

      OPEN (unit = 31, file= trim(ofile) ,form="UNFORMATTED" )

      write(31) npeaks  , NSW, PSW
      write(31) xs,ys  , MyPanel, NSWx_diag
      write(31) mxvrx
      write(31) bsvar
      write(31) mxdis
      write(31) anglx
      write(31) aniso
      write(31) mnslp
      write(31) angll
      write(31) xspk , xs01
      write(31) yspk , ys01
      write(31) mxds0
      write(31) mxds1
      write(31) sft0
      write(31) sft1
      write(31) hwdth
      write(31) npks
      write(31) mxvry
      
      write(31) nvls
      write(31) pkhts
      write(31) vldps
      write(31) rwpks
      write(31) rwvls
      
      write(31) lon0
      write(31) lon1
      write(31) lat0
      write(31) lat1
      
      write(31) uniqid
      write(31) riseq
      write(31) fallq
      write(31) clngth
      
      write(31) mxds2
      
      
      write(31) rdg_profiles
      write(31) crst_profiles
      write(31) crst_silhous
      write(31) isoht
      write(31) isowd
      write(31) isobs
      write(31) RefFac
      write(31) rdg_profiles_x

      write(31) xnodes_list
      write(31) hnodes_list
      write(31) dcenter_list
      write(31) xwedge_list,hwedge_list

      write(31) nnodes_list
      write(31) hwedge_x
      write(31) hnodes_x
      write(31) hwedge_o
      write(31) hnodes_o
      ! ++jtb Nov 2026: crest-point lon/lat (radians); ends are in lon0/lat0, lon1/lat1 above
      write(31) lonc
      write(31) latc
      ! ++jtb Nov 2026: iteration diagnostics, ONLY when ridge_iter>1 so the
      ! single-pass file is unchanged. Readers treat them as optional.
      ! Adaptive runs always write the iteration records too, so the optional
      ! records keep a fixed order (iteration first, then sigwin).
      if ( ridge_iter > 1 .or. ladapt ) then
         write(31) niter_rdg, istop_rdg
         write(31) xseed, yseed
      end if
      if ( ladapt ) then
         write(31) sigwin_rdg                    ! ++jtb Nov 2026: sigma (km) behind each window
         write(31) pshift_rdg                    ! ++jtb Nov 22 2026: unapplied shift A, profile cells
      end if
      ! ++jtb Nov 21 2026: lowest-foot wedge from ANISO_ANA_3, only when that
      ! pass runs. One record, so readers can recognise it by its size.
      if ( profile_extend > 1.0_r8 ) then
         write(31) xwedge3_list, hwedge3_list, feet3_info
      end if

      CLOSE(31)

#ifdef DEBUGOUTPUT
      write( ofile , &
           "('./output/TerrXY_list_nc',i0.4, '_Nsw',i0.3,  &
           '_Co',i0.3,'_Fi',i0.3 )" ) & 
           ncube, nsw , ncube_sph_smooth_coarse, ncube_sph_smooth_fine 
      
      !--- get time stamp for output filename
      !----------------------------------------------------------------------
      call DATE_AND_TIME( DATE=date,TIME=time)
      
      ofile  = trim(ofile)//'_'//date//'_'//time(1:4)//'.dat'
      
      OPEN (unit = 32, file= trim(ofile) ,form="UNFORMATTED" )
      
      ! ndiag records follow, NOT npeaks. Each carries its peak id so that
      ! the join to the Ridge_list file is by ID, not by record position.
      write(32) ndiag , PSW , npeaks
      do idg = 1, ndiag
        ipk = idiag_list(idg)
        write(32) ipk, xs(ipk),ys(ipk)  , MyPanel(ipk),xspk(ipk),yspk(ipk)
        write(32) rt_diag(:,:,idg)
        write(32) suba_diag(:,:,idg)
      end do
      write(*,*) " DEBUGOUTPUT: wrote ",ndiag," peak windows to ",trim(ofile)
      
      close(32)
#endif
 
    end if
end subroutine find_ridges
!----------------------------------------------------------

!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
  subroutine ANISO_ANA( SUBA,SUBARW,SUBX,SUBY,NSW,IPK )
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
  INTEGER,            intent(IN)  ::  NSW,IPK
  REAL(RPX),               intent(IN)  ::  SUBA(2*nsw+1,2*nsw+1),SUBX( 2*nsw+1),SUBY(2*nsw+1)
  REAL(RPX),               intent(IN)  ::  SUBARW( 2*nsw+1, 2*nsw+1)

  real(rpx), allocatable :: RT(:,:),RTX(:),XRT(:),RTXMN(:),RTXSLP(:),rtx_dt(:)
  real(rpx), allocatable :: PKLC(:), RTY(:),RTRW(:,:),RTRWX(:),DERTX(:),DERTY(:),CUSP(:),face(:)
  real(rpx), allocatable :: silux(:), sillx(:), siluy(:), silly(:)

  real(rpx), allocatable :: rdg_profile(:,:),crst_profile(:,:)
  real(rpx), allocatable :: crst_silhouette(:,:)
  real(rpx), allocatable :: rdg_profile_bk(:),crst_silhouette_bk(:)

  logical,allocatable :: lhgts(:),lflats(:),lsides(:)
  logical :: Keep_Cuestas=.true.
  logical :: reposition_ridge

  real(RPX) :: THETRAD,PI,swt,ang,rotmn,rotvar,mnt,var,xmn,xvr,basmn,basvar,mn2,var2
  real(RPX) :: dyr_crest
  real(RPX) :: xspk0 , yspk0
  integer :: i,j,l,m,n2,mini,maxi,minj,maxj,ns0,ns1,iorn(1),jj
  integer :: ipkh(1),ivld(1),ift0(1),ift1(1),i2,ii,ipksv(1),nswx
  integer :: ibad_left,ibad_rght
  integer :: phase

  real(RPX) :: vvaa(NANG),qual(NANG),dex(NANG),beta(NANG),alph,xpkh(NANG),ang00
  real(RPX) :: dex0(nang),dex1(nang),xft0(NANG),xft1(NANG),xvld(NANG)
        
  real(RPX) :: NPKX(NANG),NVLX(NANG),vva2(NANG),pkht(NANG),vldp(NANG),rwpk(NANG)
  real(RPX) :: rwvl(NANG),RISEX(NANG),FALLX(NANG)
  real(RPX) :: dex_dt(NANG)


  !-----------------------------------------
  ! Indices for most ridge scheme subarrays.
  ! Note ns1-ns0 = nsw+1 always. Appears 
  ! safe for any value of nsw.
  !-----------------------------------------
  ns0=nsw/2+1
  ns1=ns0+nsw+1
 

  PI = 2*ACOS(0.0)


! Allocate work arrays for ridge analysis
!-----------------------------------------
  allocate( rt( 2*nsw+1, 2*nsw+1 ) )
  allocate( rtrw( 2*nsw+1, 2*nsw+1 ) )
  allocate( rtx( nsw+1  ) )
  allocate( rtx_dt( nsw+1  ) )
  allocate( rty( nsw+1  ) )
  allocate( cusp( nsw+1  ) )
  allocate( dertx( nsw+1-1  ) )
  allocate( derty( nsw+1-1  ) )
  allocate( rtrwx( nsw+1  ) )
  allocate( rtxslp( nsw+1-1  ) )
  allocate( pklc( 2:nsw+1-1  ) )
  allocate( rtxmn( nsw+1  ) )
  allocate( xrt( nsw+1  ) )
  allocate( face( nsw+1  ) )

  allocate( silux( nsw+1  ) )
  allocate( sillx( nsw+1  ) )
  allocate( siluy( nsw+1  ) )
  allocate( silly( nsw+1  ) )

  allocate( Lhgts( nsw+1  ) )
  allocate( Lflats( nsw+1  ) )
  allocate( Lsides( nsw+1  ) )

  allocate( rdg_profile(nsw+1,NANG) )
  allocate( crst_profile(nsw+1,NANG) )
  allocate( crst_silhouette(nsw+1,NANG) )
  allocate( rdg_profile_bk(nsw+1) )
  allocate( crst_silhouette_bk(nsw+1) )



  !!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!


  do i=1,nsw+1 
     xrt(i) = 1.*(i-1)
  end do
  xmn=0.5*(xrt(1)+xrt(nsw+1))
  xvr=sum( (xrt-xmn)**2 )/nsw+1

     ys(ipk)= sum( suby )/size(suby,1)
     xs(ipk)= sum( subx )/size(subx,1)

        basmn  =  sum( sum( suba(ns0:ns1-1,ns0:ns1-1) , 1 ), 1) /(( ns1-ns0 )*(ns1-ns0))
        basvar =  sum( sum( (suba(ns0:ns1-1,ns0:ns1-1)-basmn)**2 , 1 ), 1) /(( ns1-ns0 )*(ns1-ns0))
        bsvar(ipk) = basvar

        vvaa(:)=0
        qual(:)=0.
        npkx(:)=0.
        do L=1,nang
                                           ! Rotate 2D topography by ANG
           ang = (L-1)*(180./nang)
           rt  = rotbyx( suba, 2*nsw+1 , ang )
           rtrw  = rotbyx( subarw, 2*nsw+1 , ang )  ! Raw topo rotation

                                           ! Take "Y" (and "X")-average of rotated topography.
                                           ! Yields topo profile in X ==> RTX
           rtx = sum( rt(ns0:ns1-1,ns0:ns1-1) , 2 ) /( ns1-ns0 ) ! Y-average 
           rty = sum( rt(ns0:ns1-1,ns0:ns1-1) , 1 ) /( ns1-ns0 ) ! X-average
           rtrwx = sum( rtrw(ns0:ns1-1,ns0:ns1-1) , 2 ) /( ns1-ns0 ) ! Y-average of Raw topo

                                          ! "Silhouettes" in x and y
           do m=ns0,ns1-1
              siluy(m-ns0+1) = maxval(  rt( ns0:ns1-1, m) )
           end do
                          
                                           ! Mean elevation
           mnt = sum( rtx )/( ns1-ns0 ) 
           mn2 = sum( rty )/( ns1-ns0 ) 


                 ! count actual peaks and valleys in RTX cross section
           pklc = 0.
           do i2=2,nsw
              if ( ( rtx(i2-1)<rtx(i2) ).and.( rtx(i2+1)<rtx(i2) ) ) pklc(i2)=1.
           end do
           npkx(L)=sum(pklc)



           ! Accumulate rising and falling segments
           risex(L)=0.
           fallx(L)=0.


           ! Record actual max and min elevations in RTX and Raw topo profile (RTRWX)
           pkht(L)=maxval(RTX)


           var = sum( (rtx-mnt)**2 )/( ns1-ns0 ) 
           vvaa(L) = var
           dex(L)  = MAXVAL(RTX)-MINVAL(RTX)


           var2 = sum( (rty-mn2)**2 )/( ns1-ns0 ) 
           vva2(L) = var2


           !================ Dec 2021  =========================================
           ! Ideally ipkh=nsw/2, i.e, center of ridge profile. If ipkh=1 or nsw
           ! this feature could just be sloping terrain.  In practice it appears
           ! redundancy saves our a-- in paintridge2cube.  Here we provide some 
           ! more protection against id'ing sloping terrain as a ridge:
           !
           !      1 -- | ---       nsw/2      --- | -- nsw
           !      //////                          //////
           !           ibad_left                  ibad_rght
           !
           ! If ipkh is /// region then we flag it as "bad".  Maybe this code 
           ! should be removed altogether ... 
           !====================================================================
           ipkh    = MAXLOC( RTX ) ! index of MAX peak height in rotated topo avg cross-section
           if (nsw>=8) then
              ibad_left  = 1    
              ibad_rght  = nsw 
           else
              ibad_left  = 1
              ibad_rght  = nsw
           endif
           if( ( ipkh(1) <= ibad_left ).or.( ipkh(1) >= ibad_rght ) ) then
               npkx(L)=0.0
           end if
           
 
           rotmn  =  sum( sum( rt(ns0:ns1-1,ns0:ns1-1) , 1 ), 1) /(( ns1-ns0 )*(ns1-ns0))
           rotvar =  sum( sum( (rt(ns0:ns1-1,ns0:ns1-1)-rotmn)**2 , 1 ), 1) /(( ns1-ns0 )*(ns1-ns0))
           if (rotvar>0.) qual(L) = var/rotvar
           if (rotvar>0.) vvaa(L) = vvaa(L)*(basvar/rotvar)
           if (rotvar>0.) vva2(L) = vva2(L)*(basvar/rotvar)


           rdg_profile( : , L )  = rtx( : )
           crst_profile( : , L ) = rty( : )
           crst_silhouette( : , L ) = siluy( : )


        end do ! LOOP over angles - index=L

        iorn       = MAXLOC( vvaa )

        uniqid(ipk) = (1.0d+0) * ipk
        aniso(ipk) = qual( iorn(1) )
        anglx(ipk) = (iorn(1)-1)*(180./nang)

        mxdis(ipk) = dex( iorn(1) )

        mxvrx(ipk) = vvaa( iorn(1) ) !MAXVAL( vvaa )
        mxvry(ipk) = vva2( iorn(1) ) !MAXVAL( vvaa )
        npks(ipk)  = npkx( iorn(1) )

        pkhts(ipk) = pkht( iorn(1) )
 
        rdg_profiles(1:nsw+1,ipk)  = rdg_profile( : , iorn(1) )
        crst_profiles(1:nsw+1,ipk) = crst_profile( : , iorn(1) )
        crst_silhous(1:nsw+1,ipk)  = crst_silhouette( : , iorn(1) )


!===============================================================
!  Could be more direct and intuitive to relocate xspk and yspk,
!  and to estimate ridge width and crest length here, from saved 
!  ridge profiles in X and Y.  In fact lots of simplification 
!  could follow.
!
!  Note, we have access to the full 2D topo block in this subr
!      Deviations: SUBA(2*nsw+1,2*nsw+1)
!      Raw:        SUBARW( 2*nsw+1, 2*nsw+1)
!===============================================================

        call ridgeshift( nsw, rdg_profiles(:,ipk), crst_silhous(:,ipk), &
             anglx(ipk), xs(ipk) , ys(ipk), & 
             xspk(ipk) , yspk(ipk)  )

  xs01(ipk) =  xspk(ipk)
  ys01(ipk) =  yspk(ipk)

  deallocate( rt)
  deallocate( rtrw)
  deallocate( rtx)
  deallocate( rty)
  deallocate( cusp)
  deallocate( dertx)
  deallocate( derty)
  deallocate( rtrwx)
  deallocate( lhgts)
  deallocate( rtxslp)
  deallocate( pklc)
  deallocate( rtxmn)
  deallocate( xrt)
  deallocate( face)
  deallocate( lflats)
  deallocate( lsides)
  deallocate( silux)
  deallocate( siluy)
  deallocate( sillx)
  deallocate( silly)

!++11/1/21
  deallocate( rdg_profile )
  deallocate( crst_profile )
  deallocate( crst_silhouette )
  deallocate( rdg_profile_bk )
  deallocate( crst_silhouette_bk )

end subroutine ANISO_ANA

!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
subroutine ANISO_ANA_2( SUBA,NSW,IPK )
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
  INTEGER,   intent(IN)  ::  NSW,IPK
  REAL(RPX), intent(IN)  ::  SUBA(2*nsw+1,2*nsw+1)
  real(RPX) :: rt( 2*nsw+1, 2*nsw+1)
  real(RPX) :: ridge_x( 2*nsw+1 )  ,hnodes(nsw+1),pkht0,npk0
  integer   :: ns0,ns1, xnodes(nsw+1)
  logical :: lredo
  !-----------------------------------------
  ! Indices for most ridge scheme subarrays.
  ! Note ns1-ns0 = nsw+1 always. Appears 
  ! safe for any value of nsw.
  !-----------------------------------------
  ns0=nsw/2+1
  ns1=ns0+nsw+1

     call ridgescales( nsw, ipk, suba, & 
          rdg_profiles(:,ipk), &
          crst_silhous(:,ipk), &
          xnodes_list(:,ipk), &
          hnodes_list(:,ipk), & 
          nnodes_list(ipk),   &
          xwedge_list(:,ipk), &
          hwedge_list(:,ipk), &
          xspk(ipk), yspk(ipk), &
          dcenter_list(ipk) , &             
          anglx(ipk) , &
          clngth(ipk), hwdth(ipk), & 
          aniso(ipk),  mxdis(ipk), & 
          npks(ipk),   pkhts(ipk), &
          riseq(ipk),  fallq(ipk), &
          ridge_x )




          call rebuild_nodes( nsw , PSW, &
               3 , &
               xwedge_list(:,ipk), &
               hwedge_list(:,ipk), & 
               hwedge_o(:,ipk) ,  lextend_profiles=.FALSE.)

          call rebuild_nodes( nsw , PSW, &
               nnodes_list(ipk) , &
               xnodes_list(:,ipk), &
               hnodes_list(:,ipk), & 
               hnodes_o(:,ipk),  lextend_profiles=.FALSE. )

          call rebuild_nodes( nsw , PSW, &
               3 , &
               xwedge_list(:,ipk), &
               hwedge_list(:,ipk), & 
               hwedge_x(:,ipk) )

          call rebuild_nodes( nsw , PSW, &
               nnodes_list(ipk) , &
               xnodes_list(:,ipk), &
               hnodes_list(:,ipk), & 
               hnodes_x(:,ipk) )

          rdg_profiles_x(PSW+1-nsw:PSW+1+nsw,ipk) = ridge_x(1:2*nsw+1)


#ifdef DEBUGOUTPUT  
             if ( idiag_of(ipk) > 0 ) then
                rt  = rotbyx( suba, 2*nsw+1 , anglx(ipk) )
                rt_diag  ( PSW+1-nsw:PSW+1+nsw, PSW+1-nsw:PSW+1+nsw, idiag_of(ipk) ) = rt(:,:)
                suba_diag( PSW+1-nsw:PSW+1+nsw, PSW+1-nsw:PSW+1+nsw, idiag_of(ipk) ) = suba(:,:)
             end if
#endif

end subroutine ANISO_ANA_2

!=============================================================================
subroutine ANISO_ANA_3( SUB3, M3, NSWY, IPK )
!
! Touch-up pass, run once per ridgelet after the ridge_iter loop.
!
!   SUB3 : (2*m3+1)^2 window of terr_dev cut by the caller around the FINAL
!          peak, so the profile is centred where the ridgelet actually ended
!          up rather than where any pass began
!   M3   : half-width of that window in x, >= nswy, capped at PSW
!   NSWY : half-width of the y-average, i.e. the ORIGINAL analysis window, so
!          the along-crest averaging interval is unchanged
!
! Averaging over nswy+1 rows while reaching 2*m3+1 cells in x gives a
! cross-ridge profile that runs well past the analysis window, which is what
! lets the flanks be seen and should steady hwdth.
!
! Writes rdg_profiles_x, and (Nov 21 2026) the lowest-foot wedge
! xwedge3_list / hwedge3_list / feet3_info. With paint_wedge3 (default) it
! also REBUILDS hwedge_o and hwedge_x, the wedge shapes the painting uses
! (WEDGO, WEDGE, the uniqwg ID map), from the lowest-foot wedge.
! It does NOT change mxdis, hwdth, xwedge_list/hwedge_list (ANISO_ANA_2's
! wedge) or the crest painting.
!=============================================================================
  implicit none
  integer,   intent(in) :: m3, nswy, ipk
  real(RPX), intent(in) :: SUB3( 2*m3+1, 2*m3+1 )

  real(RPX) :: rot3( 2*m3+1, 2*m3+1 )
  integer   :: j0, j1, nrow
  ! ++jtb Nov 21 2026: lowest-foot wedge
  real(RPX) :: prof3( 2*m3+1 ), hr( 2*(2*m3+1) )
  integer   :: n3, nk, nr, ipeak, ifoot(2), reason(2), blocked(2)
  integer   :: xk( 2*m3+1 ), xr( 2*(2*m3+1) )
  ! ++jtb Nov 22 2026: node list restricted to the foot-search window
  real(RPX) :: hrw( 2*(2*m3+1) + 2 )
  integer   :: xrw( 2*(2*m3+1) + 2 )
  integer   :: nrw, mw, ia, ileft, iright
  integer   :: nsw_eff, i0d, i1d
  logical   :: lflat
  ! ++jtb Dec 19 2026: lfw_relocate
  real(r8)  :: ang00_3, xshft_3
  integer   :: iapex_3, iapexoff_3
  integer   :: nnd            ! ++jtb Dec 21 2026
  ! ++jtb Dec 21 2026: crest from the wedge3 span
  integer   :: iLc, iRc, jc
  real(RPX) :: mnt3, var3, rmn3, rvr3

  rot3 = rotbyx( sub3, 2*m3+1, anglx(ipk) )
  where( rot3 < -8000. ) rot3 = 0.

  ! nswy+1 rows centred in the window, same convention as ns0:ns1-1 in
  ! ridgescales (ns0 = nsw/2+1 in a 2*nsw+1 array)
  j0   = (m3+1) - ( nswy - nswy/2 )
  j1   = j0 + nswy
  nrow = j1 - j0 + 1

  rdg_profiles_x(:,ipk) = 0.d0
  rdg_profiles_x( PSW+1-m3 : PSW+1+m3, ipk ) = SUM( rot3(:, j0:j1), 2 ) / REAL(nrow,RPX)

  !---------------------------------------------------------------------------
  ! ++jtb Nov 21 2026: LOWEST-FOOT WEDGE on this extended profile.
  !   1. nodes      : turning points + ends (find_kinks, as rnodes picks them)
  !   2. refine     : one best-fit node inserted between each neighbouring
  !                   pair (refine_nodes)
  !   3. feet       : walk out from the central peak node, the one nearest
  !                   the profile centre (index m3+1); the LOWEST kept foot on
  !                   each side (find_feet; settings feet_flat_frac and
  !                   feet_stop_at_higher in ridge_utils)
  !   4. 3-pt wedge : left foot, central peak, right foot
  ! Positions are stored as cell offsets from the profile centre, so they do
  ! not depend on m3. Prominence is deliberately NOT applied here; that is
  ! for the painting step.
  !---------------------------------------------------------------------------
  n3    = 2*m3+1
  prof3 = rdg_profiles_x( PSW+1-m3 : PSW+1+m3, ipk )

  call find_kinks( n3, prof3, nk, xk )
  call refine_nodes( n3, prof3, nk, xk(1:nk), nr, xr, hr )

  ! ++jtb Nov 22 2026: restrict the foot search to +/- mw cells of the centre
  ! (--wedge_search). The window's two end cells are carried as nodes, so a
  ! side whose nodes all lie inside the window still has somewhere to stop.
  ! ++jtb Nov 22 2026: Danakil filter -- flat near the crest, so cap the reach
  ! at danakil_cells whatever gauss_scale said. Applied even with
  ! wedge_search <= 0, since it is a safety net rather than a tuning knob.
  lflat   = .FALSE.
  nsw_eff = nswy
  if ( danakil_span > 0.0_r8 .and. m3 >= danakil_cells ) then
     i0d = (m3+1) - danakil_cells
     i1d = (m3+1) + danakil_cells
     if ( MAXVAL( prof3(i0d:i1d) ) - MINVAL( prof3(i0d:i1d) ) < danakil_span ) then
        lflat   = .TRUE.
        nsw_eff = MIN( nsw_eff, danakil_cells )
        ndanakil = ndanakil + 1
     end if
  end if

  if ( wedge_search > 0.0_r8 .or. lflat ) then
     if ( wedge_search > 0.0_r8 ) then
        mw = MAX( 1, MIN( m3, NINT( wedge_search*REAL(nsw_eff,r8) ) ) )
     else
        mw = MAX( 1, MIN( m3, nsw_eff ) )      ! filter only
     end if
     ileft  = (m3+1) - mw
     iright = (m3+1) + mw
     nrw = 0
     do ia = 1, nr
        if ( xr(ia) >= ileft .and. xr(ia) <= iright ) then
           if ( nrw == 0 .and. xr(ia) > ileft ) then
              nrw = nrw + 1 ; xrw(nrw) = ileft  ; hrw(nrw) = prof3(ileft)
           end if
           nrw = nrw + 1 ; xrw(nrw) = xr(ia) ; hrw(nrw) = hr(ia)
        end if
     end do
     if ( nrw == 0 ) then
        nrw = 2
        xrw(1) = ileft  ; hrw(1) = prof3(ileft)
        xrw(2) = iright ; hrw(2) = prof3(iright)
     else if ( xrw(nrw) < iright ) then
        nrw = nrw + 1 ; xrw(nrw) = iright ; hrw(nrw) = prof3(iright)
     end if
     nwedge3_clipped = nwedge3_clipped + MERGE( 1, 0, nrw < nr )
  else
     nrw = nr
     xrw(1:nr) = xr(1:nr) ; hrw(1:nr) = hr(1:nr)
  end if

  call find_feet( nrw, xrw(1:nrw), hrw(1:nrw), REAL(m3+1,r8), ipeak, ifoot, reason, blocked )

  feet3_info(:,ipk) = (/ m3, reason(1), reason(2), blocked(1), blocked(2) /)
  if ( ipeak > 0 .and. ifoot(1) > 0 .and. ifoot(2) > 0 ) then
     xwedge3_list(:,ipk) = (/ xrw(ifoot(1)), xrw(ipeak), xrw(ifoot(2)) /) - (m3+1)
     hwedge3_list(:,ipk) = (/ hrw(ifoot(1)), hrw(ipeak), hrw(ifoot(2)) /)
  else
     xwedge3_list(:,ipk) = 0          ! no central peak, or no foot on a side
     hwedge3_list(:,ipk) = 0.
  end if

  !---------------------------------------------------------------------------
  ! ++jtb Dec 19 2026: RELOCATE (xspk,yspk) ONTO THE WEDGE APEX (lfw_relocate).
  ! xwedge3_list(2,ipk) is the apex offset in CELLS along the rotated x axis,
  ! i.e. normal to the ridge, measured from the profile centre (m3+1, laid on
  ! NINT(xspk,yspk)). ridgeshift maps such an offset to the cube frame as
  !     xspk = xs + xshft*cos(ang) ;  yspk = ys - xshft*sin(ang)
  ! and rot3 here was built with the SAME anglx(ipk), so the convention carries
  ! over unchanged. Applied as an increment: a zero offset is a no-op.
  !
  ! Held back (counted in nlfw_held, left where ANISO_ANA_2 put them):
  !   - no lowest-foot wedge at all (the branch above)
  !   - the apex is not a local max of the raw profile: find_feet's 'highest
  !     node' fallback fired because the refined list had no interior maximum
  !   - the move would go DOWNHILL, the apex being a node and the old centre
  !     possibly sitting between nodes on a steeper stretch
  ! Safe to write xspk/yspk here: ANISO_ANA_3 runs after the ridge_iter loop
  ! has exited, and nothing re-reads this ridgelet's centre in this pass.
  !---------------------------------------------------------------------------
  if ( lfw_relocate ) then
     if ( ipeak > 0 .and. ifoot(1) > 0 .and. ifoot(2) > 0 .and. &
          xwedge3_list(2,ipk) /= 0 .and. anglx(ipk) > -900._r8 ) then
        iapex_3 = (m3+1) + xwedge3_list(2,ipk)
        if ( iapex_3 > 1 .and. iapex_3 < n3 .and. &
             prof3(iapex_3) >= prof3(iapex_3-1) .and. &
             prof3(iapex_3) >= prof3(iapex_3+1) .and. &
             prof3(iapex_3) >= prof3(m3+1) ) then
           ang00_3    = anglx(ipk) * ( 2._r8*ACOS(0._r8) ) / 180._r8
           iapexoff_3 = xwedge3_list(2,ipk)
           xshft_3    = REAL( iapexoff_3, r8 )
           xspk(ipk) = xspk(ipk) + xshft_3 * COS( ang00_3 )
           yspk(ipk) = yspk(ipk) - xshft_3 * SIN( ang00_3 )
           ! ++jtb Dec 20 2026: the centre has moved to the apex, so the stored
           ! offsets must be re-referenced to it -- the apex is now at 0. Doing
           ! it HERE, rather than special-casing paint_shapes, keeps every later
           ! consumer consistent: layer_profi builds its scan window as
           ! sL = PSW+1+xwedge3_list(1), sR = PSW+1+xwedge3_list(3), and that
           ! window has to sit where the wedge was actually painted. Shifting
           ! only the painting left crestv and the visible-foot scan reading a
           ! window displaced by the apex offset, which inflated mxdis_eff for
           ! 4.59% of visible ridgelets (to 36x in the worst case).
           ! hwdth/riseq/fallq/mxdis_lfw are DIFFERENCES, so they are unchanged.
           xwedge3_list(1,ipk) = xwedge3_list(1,ipk) - iapexoff_3
           xwedge3_list(3,ipk) = xwedge3_list(3,ipk) - iapexoff_3
           xwedge3_list(2,ipk) = 0
           nlfw_moved = nlfw_moved + 1
        else
           nlfw_held = nlfw_held + 1
        end if
     end if
  end if

  !---------------------------------------------------------------------------
  ! ++jtb Dec 19 2026: SHAPE SCALARS FROM THE LOWEST-FOOT WEDGE (lfw_shapes).
  ! The same four formulae ridgescales uses (ridge_utils.F90:249-252), applied
  ! to the lowest-foot wedge instead of ANISO_ANA_2's. hwedge3 is in m and
  ! xwedge3 in cells, matching hwedge/xwedge, so no unit conversion is needed.
  ! Ridgelets with no lowest-foot wedge keep their ANISO_ANA_2 values.
  !---------------------------------------------------------------------------
  ! ++jtb Dec 20 2026: MXDIS_LFW is recorded for every ridgelet with a
  ! two-footed lowest-foot wedge, whether or not lfw_shapes is replacing
  ! mxdis, so the tiles carry the raw LFW height in any run.
  if ( ipeak > 0 .and. ifoot(1) > 0 .and. ifoot(2) > 0 .and. &
       xwedge3_list(3,ipk) > xwedge3_list(1,ipk) ) then
     ! Same four formulae ridgescales uses (ridge_utils.F90:249-252), on the
     ! lowest-foot wedge. fallq keeps ridgescales' sign convention, i.e.
     ! hwedge(3)-hwedge(2), which is NEGATIVE for a peak above its right foot.
     mxdis_lfw(ipk) = MAXVAL( hwedge3_list(:,ipk) ) - MINVAL( hwedge3_list(:,ipk) )
     riseq_lfw(ipk) = hwedge3_list(2,ipk) - hwedge3_list(1,ipk)
     fallq_lfw(ipk) = hwedge3_list(3,ipk) - hwedge3_list(2,ipk)
     hwdth_lfw(ipk) = REAL( xwedge3_list(3,ipk) - xwedge3_list(1,ipk), RPX )
  end if

  if ( lfw_shapes ) then
     if ( ipeak > 0 .and. ifoot(1) > 0 .and. ifoot(2) > 0 .and. &
          xwedge3_list(3,ipk) > xwedge3_list(1,ipk) ) then
        mxdis(ipk) = MAXVAL( hwedge3_list(:,ipk) ) - MINVAL( hwedge3_list(:,ipk) )
        riseq(ipk) = hwedge3_list(2,ipk) - hwedge3_list(1,ipk)
        fallq(ipk) = hwedge3_list(3,ipk) - hwedge3_list(2,ipk)
        hwdth(ipk) = REAL( xwedge3_list(3,ipk) - xwedge3_list(1,ipk), RPX )
        nlfw_shaped = nlfw_shaped + 1
     else
        nlfw_shape_held = nlfw_shape_held + 1
     end if
  end if

  !---------------------------------------------------------------------------
  ! ++jtb Dec 21 2026: CREST QUANTITIES over the lowest-foot wedge's span.
  ! rot3's first index is cross-ridge and its second is along-crest -- the same
  ! convention rdg_profiles_x uses when it does SUM(rot3(:,j0:j1),2). The
  ! x-range is the wedge's two feet; the y-range is j0:j1, the UNCHANGED
  ! along-crest window, since ANISO_ANA_3 extends the analysis cross-ridge only.
  !---------------------------------------------------------------------------
  if ( crest_from_wedge3 .and. &
       ipeak > 0 .and. ifoot(1) > 0 .and. ifoot(2) > 0 ) then
     iLc = MAX( 1,  (m3+1) + xwedge3_list(1,ipk) )
     iRc = MIN( n3, (m3+1) + xwedge3_list(3,ipk) )
     if ( iRc > iLc ) then
        crst_profiles(:,ipk) = 0.
        crst_silhous(:,ipk)  = 0.
        do jc = j0, j1
           crst_profiles(jc-j0+1,ipk) = SUM( rot3(iLc:iRc, jc) ) / REAL(iRc-iLc+1,RPX)
           crst_silhous (jc-j0+1,ipk) = MAXVAL( rot3(iLc:iRc, jc) )
        end do
        ncrest_w3 = ncrest_w3 + 1

        ! ++jtb Dec 21 2026: and, with --lfw_crest, the two scalars ridgescales
        ! derives from the same geometry. Same formulae as ridge_utils.F90:
        !   aniso0 = var/rotvar ;  clngt0 = min( nswy+1, aniso0*(nswy+1) )
        ! evaluated over the wedge span instead of the full nsw window.
        if ( lfw_crest ) then
           mnt3 = SUM( prof3(iLc:iRc) ) / REAL(iRc-iLc+1,RPX)
           var3 = SUM( (prof3(iLc:iRc)-mnt3)**2 ) / REAL(iRc-iLc+1,RPX)
           rmn3 = SUM( rot3(iLc:iRc, j0:j1) ) / REAL((iRc-iLc+1)*nrow,RPX)
           rvr3 = SUM( (rot3(iLc:iRc, j0:j1)-rmn3)**2 ) / REAL((iRc-iLc+1)*nrow,RPX)
           if ( rvr3 > 0. ) then
              aniso(ipk)  = var3 / rvr3
              clngth(ipk) = MIN( REAL(nswy+1,RPX), aniso(ipk)*REAL(nswy+1,RPX) )
              nlfw_crest  = nlfw_crest + 1
           end if
        end if
     end if
  end if

  !---------------------------------------------------------------------------
  ! ++jtb Nov 21 2026: PAINT THE LOWEST-FOOT WEDGE (paint_wedge3).
  ! Rebuild the two painted wedge shapes on the 2*PSW+1 frame whose centre,
  ! index PSW+1, is laid on each painted crest cell by fleshout_profi:
  !   hwedge_o : the 3-point polyline between the two feet, 0 outside
  !   hwedge_x : the same, plus straight ramps from each foot down to 0 at
  !              the frame ends (as rebuild_nodes does for the old wedge)
  ! Built here rather than with rebuild_nodes because a foot can sit on the
  ! frame end (an 'end' foot with m3 = PSW), where rebuild_nodes' ramp would
  ! divide by zero.
  !---------------------------------------------------------------------------
  if ( paint_wedge3 ) then
     if ( ipeak > 0 .and. ifoot(1) > 0 .and. ifoot(2) > 0 ) then
        ! fleshout_profi lays frame index PSW+1 on the painted crest cell, so a
        ! wedge built at PSW+1+xwedge3_list(:) puts its apex xwedge3_list(2)
        ! cells off that cell -- correct, because the crest cell is the centre
        ! those offsets are measured from. With lfw_relocate the centre has
        ! been moved onto the apex and xwedge3_list re-referenced to match
        ! (above), so xwedge3_list(2) is 0 and this one call is right either way.
        call paint_shapes( PSW+1+xwedge3_list(:,ipk), hwedge3_list(:,ipk) )
        nwedge3_painted = nwedge3_painted + 1
     else
        ! no lowest-foot wedge (no interior peak: sloping ground) -> paint nothing
        hwedge_o(:,ipk) = 0.
        hwedge_x(:,ipk) = 0.
        nwedge3_none = nwedge3_none + 1
     end if
  end if

  !---------------------------------------------------------------------------
  ! ++jtb Nov 22 2026: REBUILD hnodes_o FROM THE REFINED NODES (refine_nodos).
  ! The refined list (xr,hr) is already in hand for find_feet; here it is also
  ! laid on the 2*PSW+1 painting frame, so NODOS is built from the same
  ! extended, refined profile as WEDGO instead of ridgescales' unrefined nodes
  ! over the +/-nsw window. hnodes_x (NODES) is deliberately left alone.
  !---------------------------------------------------------------------------
  if ( refine_nodos .and. nr >= 2 ) then
     call paint_nodes( nr, xr(1:nr), hr(1:nr) )
     nnodos_refined = nnodos_refined + 1
  end if

  !---------------------------------------------------------------------------
  ! ++jtb Dec 21 2026: the REFINED node list replaces ridgescales' nodes in the
  ! Ridge_list (refined_nodes_in_list). Positions become cell offsets from the
  ! centre, matching xwedge3_list. hnodes_x is rebuilt from the same list so
  ! the NODES field and the node list describe one object; hnodes_o was
  ! already on this basis via paint_nodes above.
  !---------------------------------------------------------------------------
  if ( refined_nodes_in_list .and. nr >= 2 ) then
     nnd = MIN( nr, 2*PSW+1 )
     if ( nr > 2*PSW+1 ) nnodes_truncated = nnodes_truncated + 1
     nnodes_list(ipk)       = nnd
     xnodes_list(:,ipk)     = 0
     hnodes_list(:,ipk)     = 0.
     xnodes_list(1:nnd,ipk) = xr(1:nnd) - (m3+1)
     hnodes_list(1:nnd,ipk) = hr(1:nnd)
     call paint_nodes_x( nnd, xr(1:nnd), hr(1:nnd) )
  end if

contains

  subroutine paint_nodes( nn, xn, hn )
     ! piecewise-linear through the refined nodes, 0 outside their span
     integer,   intent(in) :: nn
     integer,   intent(in) :: xn(nn)      ! 1..2*m3+1 on the extended profile
     real(RPX), intent(in) :: hn(nn)
     integer :: a, i, i0, i1
     hnodes_o(:,ipk) = 0.
     do a = 1, nn-1
        i0 = PSW+1 + ( xn(a)   - (m3+1) )
        i1 = PSW+1 + ( xn(a+1) - (m3+1) )
        if ( i0 < 1 .or. i1 > 2*PSW+1 ) cycle      ! outside the frame
        if ( i1 <= i0 ) cycle                      ! coincident nodes
        do i = i0, i1
           hnodes_o(i,ipk) = hn(a) + (hn(a+1)-hn(a)) &
                             * REAL(i-i0,RPX) / REAL(i1-i0,RPX)
        end do
     end do
  end subroutine paint_nodes

  subroutine paint_nodes_x( nn, xn, hn )
     ! ++jtb Dec 21 2026: as paint_nodes, plus straight ramps from the end
     ! nodes down to 0 at the frame ends -- the same treatment hwedge_x gets,
     ! so hnodes_x and hwedge_x remain directly comparable.
     integer,   intent(in) :: nn
     integer,   intent(in) :: xn(nn)
     real(RPX), intent(in) :: hn(nn)
     integer :: a, i, i0, i1, iL, iR
     integer :: nf
     nf = 2*PSW+1
     hnodes_x(:,ipk) = 0.
     do a = 1, nn-1
        i0 = PSW+1 + ( xn(a)   - (m3+1) )
        i1 = PSW+1 + ( xn(a+1) - (m3+1) )
        if ( i0 < 1 .or. i1 > nf ) cycle
        if ( i1 <= i0 ) cycle
        do i = i0, i1
           hnodes_x(i,ipk) = hn(a) + (hn(a+1)-hn(a)) &
                             * REAL(i-i0,RPX) / REAL(i1-i0,RPX)
        end do
     end do
     iL = PSW+1 + ( xn(1)  - (m3+1) )
     iR = PSW+1 + ( xn(nn) - (m3+1) )
     if ( iL > 1 ) then
        do i = 1, iL-1
           hnodes_x(i,ipk) = hn(1) * REAL(i-1,RPX) / REAL(iL-1,RPX)
        end do
     end if
     if ( iR < nf ) then
        do i = iR+1, nf
           hnodes_x(i,ipk) = hn(nn) * REAL(nf-i,RPX) / REAL(nf-iR,RPX)
        end do
     end if
  end subroutine paint_nodes_x

  subroutine paint_shapes( xw, hw )
     integer,   intent(in) :: xw(3)        ! frame indices (1..2*PSW+1) of foot, peak, foot
     real(RPX), intent(in) :: hw(3)
     integer :: i, nf
     nf = 2*PSW+1
     hwedge_o(:,ipk) = 0.
     hwedge_x(:,ipk) = 0.
     do i = xw(1), xw(3)
        if ( i <= xw(2) ) then
           if ( xw(2) > xw(1) ) then
              hwedge_o(i,ipk) = hw(1) + (hw(2)-hw(1)) * REAL(i-xw(1),RPX) / REAL(xw(2)-xw(1),RPX)
           else
              hwedge_o(i,ipk) = hw(2)
           end if
        else
           hwedge_o(i,ipk) = hw(2) + (hw(3)-hw(2)) * REAL(i-xw(2),RPX) / REAL(xw(3)-xw(2),RPX)
        end if
     end do
     hwedge_x(:,ipk) = hwedge_o(:,ipk)
     do i = 1, xw(1)-1                    ! ramp up from 0 at the left frame end
        hwedge_x(i,ipk) = hw(1) * REAL(i-1,RPX) / REAL(xw(1)-1,RPX)
     end do
     do i = xw(3)+1, nf                   ! ramp down to 0 at the right frame end
        hwedge_x(i,ipk) = hw(3) * REAL(nf-i,RPX) / REAL(nf-xw(3),RPX)
     end do
  end subroutine paint_shapes

end subroutine ANISO_ANA_3


subroutine thinout_list( ncube, npeaks,NSW )
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
  INTEGER,   intent(IN)  ::  ncube,NSW,npeaks
  integer :: i,j,ipk,bloc,np,ipkx,nalloc,ipk0,ib0,ib1,jb0,jb1
  real(rpx), allocatable     :: anglx_sv(:),quali_sv(:)
  real(RPX)  :: max_quali
  integer, allocatable  :: ipk_sv(:)


  bloc   =  NINT( 1.*NSW/ 4. ) ! 4
  nalloc =  2*(bloc+1)*(bloc+1)

  allocate( anglx_sv( nalloc ) , quali_sv( nalloc ), ipk_sv( nalloc ) )

#if 0
  !------------------------------------------------------------
  ! This form of thinning gives good metrics and is intuitively
  ! clear, but is extremely slow when 'bloc' is small and 
  ! npeaks is large, e.g., nc=3000, co=15 ...
  !
  ! Keep it in code base for now, maybe an be sped up
  !-------------------------------------------------------------
  do np= 1,6
  do j = 1-bloc,ncube+bloc,bloc
  do i = 1-bloc,ncube+bloc,bloc
     
     quali_sv(:) = 0.
     anglx_sv(:) = 0.
     ipk_sv(:)   = 0
     ipkx        = 0

     do ipk=1,npeaks
        if ( (xspk(ipk) >= i).AND.(xspk(ipk) < i+bloc) .AND. & 
             (yspk(ipk) >= j).AND.(yspk(ipk) < j+bloc) .AND. & 
             (MyPanel(ipk) == np ) ) then
             ipkx=ipkx+1
             ipk_sv(ipkx)   = ipk
             quali_sv(ipkx) = mxdis(ipk)*aniso(ipk)
             anglx_sv(ipkx) = anglx(ipk)
        end if
     end do
 
     if (ipkx >=1 ) then
        max_quali = maxval( quali_sv(1:ipkx) )
        do ipk=1,ipkx
           if (quali_sv(ipk) < max_quali ) & 
             mxdis( ipk_sv(ipk) )= -999.0
        end do
     end if
                       
  end do
  end do
        write(*,*) "Thinning list Panel=",np," with BLOC=",bloc
  end do
#else
  !----------------------------------------------------
  ! This form of thinning seems to give marginally better
  ! metrics than other forms, or than no thinning, and is 
  ! also much faster when 'bloc' is small
  !----------------------------------------------------
  do ipk0=1,npeaks
     quali_sv(:) = 0.
     anglx_sv(:) = 0.
     ipk_sv(:)   = 0
     ipkx        = 0

     !!i  = NINT( 1.* xspk(ipk0) )
     !!j  = NINT( 1.* yspk(ipk0) )
     i  = INT( xspk(ipk0) )
     j  = INT( yspk(ipk0) )
     np = MyPanel(ipk0)

     ! ib0=i-bloc/2
     ! ib1=i+bloc/2
     ! jb0=j-bloc/2
     ! jb1=j+bloc/2


     ib0=bloc*INT(i/bloc) + 1
     ib1=ib0 + bloc
     jb0=bloc*INT(j/bloc) + 1
     jb1=jb0 + bloc

     do ipk=1,npeaks
        if ( ( INT(xspk(ipk)) >= ib0 ).AND.( INT(xspk(ipk)) <= ib1 ) .AND. & 
             ( INT(yspk(ipk)) >= jb0 ).AND.( INT(yspk(ipk)) <= jb1 ) .AND. & 
             (MyPanel(ipk) == np ) ) then
             ipkx=ipkx+1
             if (ipkx >nalloc) STOP "not enough space in thinout bloc"
             ipk_sv(ipkx)   = ipk
             quali_sv(ipkx) = mxdis(ipk)*aniso(ipk)
             anglx_sv(ipkx) = anglx(ipk)
        end if
     end do
     if (ipkx >=1 ) then
        max_quali = maxval( quali_sv(1:ipkx) )
        do ipk=1,ipkx
           if (quali_sv(ipk) < max_quali ) & 
             mxdis( ipk_sv(ipk) )= -999.0
        end do
     end if
    
       write(*,900,advance='no') achar(13) , ipk0,npeaks,bloc
    end do


900 format( a1, "  Thinning peaks ",i8," out of ",i8 , " bloc=" ,i4)
#endif

    deallocate( anglx_sv , quali_sv , ipk_sv )
 
      write(*,*) " will ZERO out negative peaks and 'Cuestas' in thinout "

      do ipk=1,npeaks
         if( (pkhts(ipk)<0.1*mxdis(ipk)).or.(npks(ipk)<1.0) ) then
           mxdis(ipk)  = -222.0
         endif
      end do
      do ipk=1,npeaks
          if( ( minval( hwedge_list(:,ipk))<0.).AND.(hwedge_list(2,ipk)>0.).AND. &
             ( minval( hwedge_list(:,ipk)) < -4*hwedge_list(2,ipk)) ) then
           mxdis(ipk)  = -333.0
         endif
      end do
     do ipk=1,npeaks
         if( hwedge_list(2,ipk)<=1. ) then
           mxdis(ipk)  = -444.0
         endif
     end do
 
end subroutine THINOUT_LIST

!====================================
   subroutine remapridge2cube(ncube,nhalo,nsw,nsmcoarse,nsmfine,lzerovalley, & 
         ldevelopment_diags,lregional_refinement,rr_factor, &
         uniqidC,uniqwgC,anisoC,anglxC,mxdisC,hwdthC,clngtC,riseqC, &
         fallqC,mxvrxC,mxvryC,nodesC,cwghtC,wedgoC )
!==========================================
! Some key inputs
!      NSW:  = 'nwindow_halfwidth' which comes from topo namelist, but should always be 
!              about SQRT(2)*coarse_smoothing_radius (in # of 3km pixels), i.e., size of
!              inscribed square for rotation etc.. Winds up in file names, e.g., 
!                      fv_0.9x1.25_nc3000_Nsw042_Nrs008_Co060_Fi001_20211102.nc
!===========================================

      use shr_kind_mod, only: r8 => shr_kind_r8
      use remap
      use reconstruct !, only : EquiangularAllAreas
      implicit none
      integer ,           intent(in) :: ncube,nhalo,nsw,nsmcoarse,nsmfine
      logical,            intent(in) :: lzerovalley
      logical,            intent(in) :: ldevelopment_diags
      REAL(KIND=dbl_kind), &
                          intent(in) :: rr_factor(ncube,ncube,6)
      LOGICAL,            intent(in) :: lregional_refinement

      real(KIND=dbl_kind), & 
           dimension(ncube*ncube*6),            INTENT(out) :: uniqidC, uniqwgC, mxdisC
      real(KIND=dbl_kind), & 
           dimension(ncube*ncube*6),            INTENT(out) :: anglxC,  anisoC,  hwdthC, clngtC
      real(KIND=dbl_kind), & 
           dimension(ncube*ncube*6),            INTENT(out) :: riseqC,  fallqC,  mxvrxC,  mxvryC
      real(KIND=dbl_kind), & 
           dimension(ncube*ncube*6),            INTENT(out) :: nodesC,  cwghtC, wedgoC
  
      REAL(RPX) ,                                                          &
         DIMENSION(1-nhalo:ncube+nhalo )                          :: xv,yv,alph,beta
      
      integer :: alloc_error

      integer :: i,ix,iy,ip,ii,counti,norx,nory,i_last,isubr,iip,j,ipk,npeaks
      integer :: nswx,nrs_junk
      real(r8):: wt
      real(KIND=dbl_kind), dimension(1-nhalo:ncube+nhalo,1-nhalo:ncube+nhalo ,6) :: tmpx6
      real(KIND=dbl_kind), dimension(ncube*ncube*6) :: wedgeC, nodosC , wedgiC
      real(KIND=dbl_kind), dimension(ncube*ncube*6) :: profiC
      real(KIND=dbl_kind), dimension(ncube*ncube*6) :: bsvarC,  blockC
      real(KIND=dbl_kind), dimension(ncube*ncube*6) :: itrgtC,  rwpksC, itrgxC
      real(KIND=dbl_kind), dimension(ncube*ncube)   :: dA    
      real(KIND=dbl_kind), dimension(ncube*ncube*6) :: tempC,repntC

      CHARACTER(len=1024) :: ofile
      character(len=8)  :: date
      character(len=10) :: time

!----------------------------------------------------------------------------------------------------

    !!allocate ( dA(ncube,ncube),stat=alloc_error )
    CALL EquiangularAllAreas(ncube, dA)

    DO i=1-nhalo,ncube+nhalo
       xv(i)=1.*i
       yv(i)=1.*i
    END DO
 
     npeaks=size(mxdis)

     itrgtC = 0.

        write(*,*) " about to call paintridge2cube "

     ! "Paint" basic ridge quanitities back onto 3km cubed-sphere
     ! using default "skeleton" approach, i.e., onto notional 
     ! ridge lines 
     !---------------------------------------------------------------
     write(*,*) " painting UNIQID "
     tmpx6 = paintridge2cube ( uniqid ,  ncube,nhalo,nsw,lzerovalley )
     uniqidC = reshape( tmpx6(1:ncube, 1:ncube, 1:6 ) , (/ncube*ncube*6/) )

     write(*,*) " painting MXDIS "
     tmpx6 = paintridge2cube ( mxdis ,  ncube,nhalo,nsw,lzerovalley )
     mxdisC = reshape( tmpx6(1:ncube, 1:ncube, 1:6 ) , (/ncube*ncube*6/) )

     write(*,*) " painting HWDTH "
     tmpx6 = paintridge2cube ( hwdth ,  ncube,nhalo,nsw,lzerovalley )
     hwdthC = reshape( tmpx6(1:ncube, 1:ncube, 1:6 ) , (/ncube*ncube*6/) )

     write(*,*) " painting CLNGT "
     tmpx6 = paintridge2cube ( clngth ,  ncube,nhalo,nsw,lzerovalley )
     clngtC = reshape( tmpx6(1:ncube, 1:ncube, 1:6 ) , (/ncube*ncube*6/) )

     write(*,*) " painting ANGLX "
     tmpx6 = paintridge2cube ( anglx ,  ncube,nhalo,nsw,lzerovalley )
     anglxC = reshape( tmpx6(1:ncube, 1:ncube, 1:6 ) , (/ncube*ncube*6/) )

     write(*,*) " painting ANISO "
     tmpx6 = paintridge2cube ( aniso ,  ncube,nhalo,nsw,lzerovalley )
     anisoC = reshape( tmpx6(1:ncube, 1:ncube, 1:6 ) , (/ncube*ncube*6/) )

     write(*,*) " painting MXVRX "
     tmpx6 = paintridge2cube ( mxvrx ,  ncube,nhalo,nsw,lzerovalley )
     mxvrxC = reshape( tmpx6(1:ncube, 1:ncube, 1:6 ) , (/ncube*ncube*6/) )

     write(*,*) " painting MXVRY "
     tmpx6 = paintridge2cube ( mxvry ,  ncube,nhalo,nsw,lzerovalley )
     mxvryC = reshape( tmpx6(1:ncube, 1:ncube, 1:6 ) , (/ncube*ncube*6/) )

        ! The 'crest_weight' option simply forces paintridge2cube to paint 
        ! a value of 1 along the ridge.
     write(*,*) " painting CWGHT "
     tmpx6 = paintridge2cube ( clngth ,  ncube,nhalo,nsw,lzerovalley, crest_weight=.true. )
     cwghtC = reshape( tmpx6(1:ncube, 1:ncube, 1:6 ) , (/ncube*ncube*6/) )

     write(*,*) " painting FALLQ "
     tmpx6 = paintridge2cube ( fallq ,  ncube,nhalo,nsw,lzerovalley )
     fallqC = reshape( tmpx6(1:ncube, 1:ncube, 1:6 ) , (/ncube*ncube*6/) )

     write(*,*) " painting RISEQ "
     tmpx6 = paintridge2cube ( riseq ,  ncube,nhalo,nsw,lzerovalley )
     riseqC = reshape( tmpx6(1:ncube, 1:ncube, 1:6 ) , (/ncube*ncube*6/) )

     write(*,*) " painting WEDGI "
     tmpx6 = paintridge2cube ( hwedge_list(2,:) ,  ncube,nhalo,nsw,lzerovalley )
     wedgiC = reshape( tmpx6(1:ncube, 1:ncube, 1:6 ) , (/ncube*ncube*6/) )


     !----------------------------------------------
     ! New approach to add volume ...
     !----------------------------------------------
     write(*,*) " fleshing out BLOCK "
     tmpx6  = fleshout_block ( ncube,nhalo,nsw,mxdisC,hwdthC,anglxC, rr_factor )
     blockC = reshape( tmpx6(1:ncube, 1:ncube, 1:6 ) , (/ncube*ncube*6/) )

     write(*,*) " fleshing out PROFI "
     tmpx6  = fleshout_profi ( ncube,nhalo,PSW,mxdisC,anglxC,uniqidC, rr_factor, rdg_profiles_x )
     profiC = reshape( tmpx6(1:ncube, 1:ncube, 1:6 ) , (/ncube*ncube*6/) )

     write(*,*) " fleshing out NODES "
     tmpx6  = fleshout_profi ( ncube,nhalo,PSW,mxdisC,anglxC,uniqidC, rr_factor, hnodes_x )
     nodesC = reshape( tmpx6(1:ncube, 1:ncube, 1:6 ) , (/ncube*ncube*6/) )

     write(*,*) " fleshing out WEDGES "
     tmpx6  = fleshout_profi ( ncube,nhalo,PSW,mxdisC,anglxC,uniqidC, rr_factor, hwedge_x )
     wedgeC = reshape( tmpx6(1:ncube, 1:ncube, 1:6 ) , (/ncube*ncube*6/) )

     write(*,*) " fleshing out NODOS "
     tmpx6  = fleshout_profi ( ncube,nhalo,PSW,mxdisC,anglxC,uniqidC, rr_factor, hnodes_o )
     nodosC = reshape( tmpx6(1:ncube, 1:ncube, 1:6 ) , (/ncube*ncube*6/) )

     if ( .not. layer_wedges ) then
     write(*,*) " fleshing out WEDGO "
     tmpx6  = fleshout_profi ( ncube,nhalo,PSW,mxdisC,anglxC,uniqidC, rr_factor, hwedge_o )
     wedgoC = reshape( tmpx6(1:ncube, 1:ncube, 1:6 ) , (/ncube*ncube*6/) )

     write(*,*) " Painting IDs on top of WEDGO "
     tmpx6  = color_on_profi ( ncube,nhalo,PSW,mxdisC,anglxC,uniqidC, rr_factor, hwedge_o, uniqid )
     uniqwgC = reshape( tmpx6(1:ncube, 1:ncube, 1:6 ) , (/ncube*ncube*6/) )
     else
     ! ++jtb Nov 21 2026: LAYERED painting, widest wedge first (layer_wedges).
     ! Fills WEDGO and the uniqwg map in place of the two max-wins calls above,
     ! and sets mxdis_eff, ncrest_vis and uniqvisC for remapridge2tiles.
     write(*,*) " Layering WEDGO (widest wedge first) "
     call layer_profi( ncube, nhalo, PSW, mxdisC, anglxC, uniqidC, rr_factor, wedgoC, uniqwgC )

     ! ++jtb Nov 22 2026: append the per-ridgelet layering diagnostics to the
     ! Ridge_list. They do not exist when find_ridges writes that file, so the
     ! file is reopened here and two trailing records are added:
     !   ncrest_vis (npeaks, integer) : visible crest cells per ridgelet
     !   mxdis_eff  (npeaks, r8)      : MAX(riseq_eff, fallq_eff), m
     !   riseq_eff  (npeaks, r8)      : visible drop from the crest, rise side
     !   fallq_eff  (npeaks, r8)      : visible drop from the crest, fall side
     !   hwdth_eff  (npeaks, r8)      : visible width, cells (rise + fall)
     !   hwdth_eff_rise / _fall       : the two halves of it
     ! Trailing and separate, so a reader that does not know about them still
     ! finds every earlier record in place.
     if ( len_trim(ridge_list_file) > 0 .and. &
          allocated(ncrest_vis) .and. allocated(mxdis_eff) ) then
        OPEN ( unit=31, file=trim(ridge_list_file), form="UNFORMATTED", &
               position="APPEND" )
        write(31) ncrest_vis
        write(31) mxdis_eff
        write(31) riseq_eff
        write(31) fallq_eff
        write(31) hwdth_eff
        write(31) hwdth_eff_rise
        write(31) hwdth_eff_fall
        write(31) ncrest_won        ! ++jtb Dec 21 2026, LAST so older readers are unaffected
        CLOSE(31)
        write(*,*) "    appended ncrest_vis, mxdis_eff, riseq_eff, fallq_eff, ncrest_won to ", trim(ridge_list_file)
     end if
     end if
                   
    i_last = -9999

    ! call repaint( ncube, mxdisC, uniqidC, repntC )
    repntC = mxdisC * 0._r8
    
! Previous calculation of wghts_target was bad because "flat" areas had ANGLX=0.
! Fix by setting ANGLX to "bad" value in "flats" before remap
     where( mxdisC < 0.1 )
       anglxC = -999.
     end where


     if (ldevelopment_diags) then
       nrs_junk=0
       call DATE_AND_TIME( DATE=date,TIME=time)
       
       write( ofile , &
            "('./output/remap_nc',i0.4, '_Nsw',i0.3,'_Nrs',i0.3  &
            '_Co',i0.3,'_Fi',i0.3)" ) & 
            ncube, nsw, nrs_junk, nsmcoarse, nsmfine
       ofile= trim(ofile)//'_vX_'//date//'_'//time(1:4)//'.dat'
       
       OPEN (unit = 911, file= trim(ofile) ,form="UNFORMATTED" )
       
       write(911) ncube,npeaks
       write(911) uniqidC
       write(911) anisoC
       write(911) anglxC

       write(911) mxdisC
       write(911) hwdthC
       write(911) clngtC

       write(911) blockC
       write(911) profiC

       write(911) nodesC
       write(911) wedgeC

       write(911) nodosC
       write(911) wedgoC


       write(911) xs,ys,xspk,yspk,peaks%i,peaks%j
              
       write(911) riseqC
       write(911) fallqC
       write(911) uniqwgC
       write(911) wedgiC
       write(911) repntC
       ! ++jtb Nov 21 2026: the VISIBLE-crest ID map from layer_profi, written
       ! only when layered painting ran. A trailing record, so a reader that
       ! does not know about it still finds every field before it in place.
       ! Recoverable as (uniqid == uniqwg) today, but written explicitly so the
       ! two do not have to agree about what 'visible' means.
       if ( layer_wedges .and. allocated(uniqvisC) ) write(911) uniqvisC
       ! ++jtb Nov 23 2026: mxdis_eff on the crest web (0 where buried)
       if ( layer_wedges .and. allocated(mxdeffC) )  write(911) mxdeffC

       close(911)
              
       write(*,*) " GOT OUT OF remapridge2cube "
     end if
       
  end subroutine remapridge2cube
     
!====================================
   subroutine remapridge2target(area_target,target_center_lon,target_center_lat,  &
         weights_eul_index_all,weights_lgr_index_all,weights_all,ncube,jall, &
         nreconstruction,ntarget, & 
         output_grid,ldevelopment_diags,terr_dev, &
         uniqidC,uniqwgC,anisoC,anglxC,mxdisC,hwdthC,clngtC, & 
         riseqC,fallqC,mxvrxC,mxvryC,nodesC,cwghtC,residHC,residIC, &
         itrgtC )
!==========================================
! Some key inputs
!      NSW:  = 'nwindow_halfwidth' which comes from topo namelist, but should always be 
!              about SQRT(2)*coarse_smoothing_radius (in # of 3km pixels), i.e., size of
!              inscribed square for rotation etc.. Winds up in file names, e.g., 
!                      fv_0.9x1.25_nc3000_Nsw042_Nrs008_Co060_Fi001_20211102.nc
!===========================================

      use shr_kind_mod, only: r8 => shr_kind_r8
      use remap
      use reconstruct !, only : EquiangularAllAreas
      implicit none
      real(r8),           intent(in) :: weights_all(jall,nreconstruction)
      integer ,           intent(in) :: weights_eul_index_all(jall,3),weights_lgr_index_all(jall)
      integer ,           intent(in) :: ncube,jall,nreconstruction,ntarget
      real(r8),           intent(in) :: area_target(ntarget),target_center_lon(ntarget),target_center_lat(ntarget)
      character(len=1024),intent(in) :: output_grid
      logical,            intent(in) :: ldevelopment_diags

      integer,dimension(ncube*ncube*6),intent(out)  :: itrgtC

      REAL(KIND=dbl_kind), &
            DIMENSION(ncube*ncube*6),           INTENT(IN)  :: terr_dev
      real(KIND=dbl_kind), & 
           dimension(ncube*ncube*6),            INTENT(IN)  :: uniqidC, uniqwgC, mxdisC
      real(KIND=dbl_kind), & 
           dimension(ncube*ncube*6),            INTENT(IN)  :: anglxC,  anisoC,  hwdthC, clngtC
      real(KIND=dbl_kind), & 
           dimension(ncube*ncube*6),            INTENT(IN)  :: riseqC,  fallqC,  mxvrxC,  mxvryC
      real(KIND=dbl_kind), & 
           dimension(ncube*ncube*6),            INTENT(IN)  :: nodesC,  cwghtC, residHC, residIC

      real(r8):: f(ntarget)
        
      integer :: alloc_error

      integer :: i,ix,iy,ip,ii,counti,norx,nory,i_last,isubr,iip,j,ipk,npeaks
      integer :: nswx,nrs_junk
      real(r8):: wt
      !!real(KIND=dbl_kind), dimension(ncube*ncube*6) :: itrgtC, itrgxC
      integer,            dimension(ncube*ncube*6) :: itrgxC
      real(KIND=dbl_kind), dimension(ncube*ncube)   :: dA    
      real(KIND=dbl_kind), dimension(ncube*ncube*6) :: tempC

      CHARACTER(len=1024) :: ofile
      character(len=8)  :: date
      character(len=10) :: time

!----------------------------------------------------------------------------------------------------

    !!allocate ( dA(ncube,ncube),stat=alloc_error )
    CALL EquiangularAllAreas(ncube, dA)

    allocate (wghts_target(ntarget,nsubr),stat=alloc_error )
    if( alloc_error /= 0 ) then; print*,'Program could not allocate space for wghts_target'; stop; endif
    wghts_target = 0.
    allocate (mxdis_target(ntarget,nsubr),stat=alloc_error )
    if( alloc_error /= 0 ) then; print*,'Program could not allocate space for mxdis_target'; stop; endif
    mxdis_target = 0.
    allocate (anglx_target(ntarget,nsubr),stat=alloc_error )
    if( alloc_error /= 0 ) then; print*,'Program could not allocate space for anglx_target'; stop; endif
    anglx_target = 0.
    allocate (aniso_target(ntarget,nsubr),stat=alloc_error )
    if( alloc_error /= 0 ) then; print*,'Program could not allocate space for aniso_target'; stop; endif
    aniso_target = 0.
    allocate (anixy_target(ntarget,nsubr),stat=alloc_error )
    if( alloc_error /= 0 ) then; print*,'Program could not allocate space for anixy_target'; stop; endif
    anixy_target = 0.
    allocate (mxvrx_target(ntarget,nsubr),stat=alloc_error )
    if( alloc_error /= 0 ) then; print*,'Program could not allocate space for mxvrx_target'; stop; endif
    mxvrx_target = 0.
    allocate (mxvry_target(ntarget,nsubr),stat=alloc_error )
    if( alloc_error /= 0 ) then; print*,'Program could not allocate space for mxvry_target'; stop; endif
    mxvry_target = 0.
    allocate (hwdth_target(ntarget,nsubr),stat=alloc_error )
    if( alloc_error /= 0 ) then; print*,'Program could not allocate space for hwdth_target'; stop; endif
    hwdth_target = 0.
    allocate (clngt_target(ntarget,nsubr),stat=alloc_error )
    if( alloc_error /= 0 ) then; print*,'Program could not allocate space for clngt_target'; stop; endif
    clngt_target = 0.
    allocate (cwght_target(ntarget,nsubr),stat=alloc_error )
    if( alloc_error /= 0 ) then; print*,'Program could not allocate space for cwght_target'; stop; endif
    cwght_target = 0.
    allocate (count_target(ntarget,nsubr),stat=alloc_error )
    if( alloc_error /= 0 ) then; print*,'Program could not allocate space for count_target'; stop; endif
    count_target = 0.
    allocate (riseq_target(ntarget,nsubr),stat=alloc_error )
    if( alloc_error /= 0 ) then; print*,'Program could not allocate space for riseq_target'; stop; endif
    riseq_target = 0.
    allocate (fallq_target(ntarget,nsubr),stat=alloc_error )
    if( alloc_error /= 0 ) then; print*,'Program could not allocate space for fallq_target'; stop; endif
    fallq_target = 0.
    allocate (bsvar_target(ntarget,nsubr),stat=alloc_error )
    if( alloc_error /= 0 ) then; print*,'Program could not allocate space for bsvar_target'; stop; endif
    bsvar_target = 0.
    allocate (isovar_target(ntarget),stat=alloc_error )
    if( alloc_error /= 0 ) then; print*,'Program could not allocate space for isovar_target'; stop; endif
    isovar_target = 0.
    allocate (isowgt_target(ntarget),stat=alloc_error )
    if( alloc_error /= 0 ) then; print*,'Program could not allocate space for isovar_target'; stop; endif
    isowgt_target = 0.

    itrgtC = 0.
    i_last = -9999
    itrgxC = -1


! 
!      In the following loop "counti" is the index of a piece of 
!      the "exchange grid" - created by cutting the cubed-sphere topo
!      and target grid into each other.  
    do counti=1,jall
     
      i    = weights_lgr_index_all(counti)

      ix  = weights_eul_index_all(counti,1)
      iy  = weights_eul_index_all(counti,2)
      ip  = weights_eul_index_all(counti,3)
      !
      ! convert to 1D indexing of cubed-sphere
      !
      ii = (ip-1)*ncube*ncube+(iy-1)*ncube+ix
      wt = weights_all(counti,1)

      iip=(iy-1)*ncube+ix

      itrgtC(ii) = i
      if (mxdisC(ii) > 0.1)  itrgxC(ii) = i
      isubr = INT( anglxC(ii) * nsubr/180. ) + 1
      if ( (isubr >= 1).and.(isubr <= nsubr) ) then
      wghts_target( i , isubr ) = wghts_target( i , isubr ) + wt
      hwdth_target( i , isubr ) = hwdth_target( i , isubr ) + wt*hwdthC(ii)
      mxvrx_target( i , isubr ) = mxvrx_target( i , isubr ) + wt*mxvrxC(ii)
      mxvry_target( i , isubr ) = mxvry_target( i , isubr ) + wt*mxvryC(ii)
      mxdis_target( i , isubr ) = mxdis_target( i , isubr ) + wt*mxdisC(ii)
      aniso_target( i , isubr ) = aniso_target( i , isubr ) + wt*anisoC(ii)
      anglx_target( i , isubr ) = anglx_target( i , isubr ) + wt*anglxC(ii)
      clngt_target( i , isubr ) = clngt_target( i , isubr ) + wt*cwghtC(ii)/dA(iip)
      cwght_target( i , isubr ) = cwght_target( i , isubr ) + wt*cwghtC(ii) 
      count_target( i , isubr ) = count_target( i , isubr ) + wt/dA(iip)
      fallq_target( i , isubr ) = fallq_target( i , isubr ) + wt*fallqC(ii)
      riseq_target( i , isubr ) = riseq_target( i , isubr ) + wt*riseqC(ii)
      endif

      i_last = i
    end do       

    ! change width (and length) to km
    hwdth_target = hwdth_target * grid_length_scale
    clngt_target = clngt_target * grid_length_scale


     !==========================================
     ! Note: Weighting by CWGHT saved your 
     ! ass in the presence of the WGHTS bug.
     !==========================================
     where( wghts_target > 1.e-15 )
        mxdis_target = mxdis_target / wghts_target
        fallq_target = fallq_target / wghts_target
        riseq_target = riseq_target / wghts_target
        aniso_target = aniso_target / wghts_target
        anglx_target = anglx_target / wghts_target
        hwdth_target = hwdth_target / wghts_target
        mxvrx_target = mxvrx_target / wghts_target
        mxvry_target = mxvry_target / wghts_target
     elsewhere      
        clngt_target = 0.
        mxdis_target = 0.
        fallq_target = 0.
        riseq_target = 0.
        aniso_target = 0.
        anglx_target = -9000.
        hwdth_target = 0.
        mxvrx_target = 0.
        mxvry_target = 0.
     end where

     do isubr=1,nsubr
     do i=1,ntarget 
        if (anglx_target(i,isubr) > -9000. ) &
        clngt_target(i,isubr) = clngt_target(i,isubr)*length_in_square( anglx_target(i,isubr) )
     end do
     end do

     anixy_target = mxvrx_target /( mxvrx_target + mxvry_target + 0.0001 )
      
     call importancesort (ntarget)

     call latlonangles (target_center_lon,target_center_lat,ntarget)

     tempC = nodesC
     where( (terr_dev < 0.) .AND. (abs(nodesC)<1.0) ) tempC = terr_dev
!--------------------------------------------------------------------------
!      In the following loop "counti" is the index of a piece of 
!      the "exchange grid" - created by cutting the cubed-sphere topo
!      and target grid into each other.  
    do counti=1,jall
       i    = weights_lgr_index_all(counti)

       ix  = weights_eul_index_all(counti,1)
       iy  = weights_eul_index_all(counti,2)
       ip  = weights_eul_index_all(counti,3)
       !
       ! convert to 1D indexing of cubed-sphere
       !
       ii = (ip-1)*ncube*ncube+(iy-1)*ncube+ix
       wt = weights_all(counti,1)
       !isovar_target( i ) = isovar_target( i ) + wt*( (tempC(ii)-terr_dev(ii))**2 )/area_target(i)
       isovar_target( i ) = isovar_target( i ) + wt*( residHC(ii)**2 )/area_target(i)
       isowgt_target( i ) = isowgt_target( i ) + wt*( residIC(ii) )/area_target(i)
    end do
    isovar_target = SQRT( isovar_target )

      write(*,*) " remap--target "
      write(*,*) "Min Max ITRGT  " , minval(itrgtC),maxval(itrgtC)

    if (ldevelopment_diags) then
       write( ofile , &
            "('./output/grid_remap_nc',i0.4 )" ) ncube
       ofile= trim(ofile)//'_'//trim(output_grid)//'.dat'
       
       OPEN (unit = 911, file= trim(ofile) ,form="UNFORMATTED" )
       write(911) ncube,npeaks
       write(911) dble(itrgtC)
       write(911) dble(itrgxC)
       write(911) xs,ys,xspk,yspk,peaks%i,peaks%j
       close(911)
       
       
       write(*,*) " GOT OUT OF remapridge2target "
     end if

       
  end subroutine remapridge2target
   
!====================================
   subroutine residual(ncube, terr_dev, rdganaC, residHC, residIC )  
!==========================================
! 
!===========================================

      use shr_kind_mod, only: r8 => shr_kind_r8
      use remap
      use reconstruct !, only : EquiangularAllAreas
      implicit none

      integer, intent(in) :: ncube

      REAL(KIND=dbl_kind), &
            DIMENSION(ncube*ncube*6),           INTENT(IN)  :: terr_dev, rdganaC

      real(KIND=dbl_kind), & 
           dimension(ncube*ncube*6),            INTENT(OUT)  :: residHC , residIC

      residhC = terr_dev - rdganaC

      residiC = 0._r8

      where ( residHC > 10._r8 )
         residIC = 1.0_r8
      end where

    end subroutine residual

!====================================
   subroutine remapridge2tiles ( ntarget,ncube,jall,nreconstruction,     &
              area_target,target_center_lon,target_center_lat,         &
              weights_eul_index_all,weights_lgr_index_all,weights_all, &
              uniqidC,uniqwgC,itrgtC,wedgoC )

      use shr_kind_mod, only: r8 => shr_kind_r8
      use remap
      use reconstruct
      use ridge_angles_mod, only: ridge_anglx_to_latlon

      
      implicit none
      real(r8),           intent(in) :: weights_all(jall,nreconstruction)
      integer ,           intent(in) :: weights_eul_index_all(jall,3),weights_lgr_index_all(jall)
      integer ,           intent(in) :: ncube,jall,nreconstruction,ntarget
      real(r8),           intent(in) :: area_target(ntarget),target_center_lon(ntarget),target_center_lat(ntarget)
      !character(len=1024),intent(in) :: output_grid
      !logical,            intent(in) :: ldevelopment_diags

      real(KIND=dbl_kind), & 
           dimension(ncube*ncube*6), INTENT(IN)  :: uniqidC, uniqwgC, wedgoC
      integer, & 
           dimension(ncube*ncube*6), INTENT(IN)  :: itrgtC

      real(r8):: f(ntarget)
        
      integer :: alloc_error
      integer :: npack,NobMin,NobMax,iir,iic,maxtiles,npeaks
      integer :: i,ix,iy,ip,ii,counti,norx,nory,i_last,isubr,iip,j,ipk,ir
      integer :: nswx,nrs_junk,ig,nalloc,n,ird,ThisRidge,k,nf1,nf2,IdxMin,IdxMax
      real(r8):: wt,wght
      real(r8),allocatable, dimension(:)             :: tkey
      integer, allocatable, dimension(:)             :: iperm
      integer,             dimension(ncube*ncube*6) :: xcoord,ycoord,pcoord
      real(KIND=dbl_kind), dimension(ncube*ncube)   :: dA     
      real(KIND=dbl_kind), dimension(ncube,ncube,6) :: tempC
      integer,             dimension(ntarget)       :: ncells

      integer, allocatable, dimension(:)             :: gxv,gyv,gyp,gid,idcoun,NumRidges,NumCrests,idx1,idx2
      integer, allocatable, dimension(:)             :: NumObjects,idxU,IdxOc,IdxPack,IdxPackRdg,IdxPackCst
      integer, allocatable, dimension(:,:)           :: idxmap,MyRidges,MyCrests,MyObject,panel_tiles
      real(r8),allocatable, dimension(:,:)           :: WtRidges,LnCrests,WtObject,LnObject
      integer, allocatable, dimension(:)             :: xpack,ypack
      real(r8),allocatable, dimension(:)             :: hpack
      real(r8),allocatable, dimension(:,:)           :: xlext_tiles,ylext_tiles,clext_tiles
      real(r8),allocatable, dimension(:,:)           :: xwoid_tiles,ywoid_tiles,xloid_tiles,yloid_tiles
      !real(r8),allocatable, dimension(:,:)           :: lonc_tiles,latc_tiles
      real(r8),allocatable, dimension(:,:)           :: lonw_tiles,latw_tiles

      integer, allocatable, dimension(:)             :: uniqwgMap,uniqidMap,xcoordMap,ycoordMap
      real(r8),allocatable, dimension(:)             :: wedgoMap

      real(r8) :: alph,beta,lono,lato,xobj,yobj
      integer  :: pobj       
      logical  :: lvis                    ! ++jtb Nov 21 2026: layered painting in use

      CHARACTER(len=1024) :: ofile
      character(len=8)  :: date
      character(len=10) :: time

      write(*,*) "Using Claude's mod"
      
      CALL EquiangularAllAreas(ncube, dA)
      write(*,*) "Max target grid area   ",maxval( area_target )
      write(*,*) "Min cubetopo grid area ",maxval( dA )
      write(*,*) "                     Ratio: ",  maxval( area_target ) / minval( dA )
      nalloc = 5*NINT(  maxval( area_target ) / minval( dA ) )

      write(*,*) " remap--xxx "
      write(*,*) " nalloc     ",nalloc
      write(*,*) "Min Max ITRGT  " , minval(itrgtC),maxval(itrgtC)
      write(*,*)

      allocate( WtRidges(ntarget, nalloc) )
      allocate( MyRidges(ntarget, nalloc) )
      allocate( LnCrests(ntarget, nalloc) )
      allocate( MyCrests(ntarget, nalloc) )
      allocate( NumRidges(ntarget) )
      allocate( NumCrests(ntarget) )

      allocate( NumObjects(ntarget) )
      allocate( MyObject(ntarget, nalloc) )
      allocate( WtObject(ntarget, nalloc) , LnObject(ntarget, nalloc)  )

      allocate( idxmap(nalloc, ntarget) )
      allocate( idcoun(ntarget) )
      allocate( idx1(nalloc) , idx2(nalloc) )
      allocate( IdxOc(nalloc) )
      idxmap = -1      
      idcoun = 0   
      NumRidges = 0
      MyRidges  = 0
      WtRidges  = 0._r8
      NumCrests = 0
      MyCrests  = 0
      LnCrests  = 0._r8
      MyObject  = 0
      WtObject  = 0._r8
      LnObject  = 0._r8
      
      do counti=1,jall
         i   = weights_lgr_index_all(counti)
         ix  = weights_eul_index_all(counti,1)
         iy  = weights_eul_index_all(counti,2)
         ip  = weights_eul_index_all(counti,3)
         !
         ! convert to 1D indexing of cubed-sphere
         !
         ii = (ip-1)*ncube*ncube+(iy-1)*ncube+ix
         if (itrgtC(ii)==i) then
            idcoun(i)   = idcoun(i)+1
            idxmap(idcoun(i),i)= ii
         end if
      write(*,900,advance='no') achar(13) , counti, jall
      end do
      write(*,*)" "
      !--------------------------------------------
      ! idxmap stores the 1D index for cube arrays 
      ! in each target cell: idxmap ( [cube] , [target] ). 
      ! idcoun stores the number of cube cells in each
      ! target cell
      !--------------------------------------------

      do j=1,ntarget
         ird=0
         IdxOc(:) = 0.
         do i=1,idcoun(j)
            IdxOc(i) = uniqwgC( idxmap(i,j) )
         end do
         IdxPack = pack( IdxOc, (IdxOc>0) )
         npack   = size( IdxPack )
         if (npack > 0 ) then
            IdxMin  = minval(IdxPack)
            IdxMax  = maxval(IdxPack)
            do ii   = IdxMin,IdxMax
               wght  = count( IdxPack == ii )
               if (wght > 0) then 
                  ird=ird+1
                  MyRidges(j,ird) =  ii
                  WtRidges(j,ird) =  wght
               end if
            end do
         end if
         NumRidges(j)=ird
         !deallocate( IdxPack )
         write(*,901,advance='no') achar(13), 1 ,j,ntarget,ird
      end do
      write(*,*)" "
 
      ! Crests
      ! ++jtb Nov 21 2026: with layered painting the crests are the VISIBLE
      ! crest cells only (uniqvisC), see layer_profi.
      lvis = layer_wedges .and. allocated(uniqvisC)
      do j=1,ntarget
         ird=0
         IdxOc(:) = 0.
         do i=1,idcoun(j)
            if ( lvis ) then
               IdxOc(i) = uniqvisC( idxmap(i,j) )
            else
               IdxOc(i) = uniqidC( idxmap(i,j) )
            end if
         end do
         IdxPack = pack( IdxOc, (IdxOc>0) )
         npack   = size( IdxPack )
         if (npack > 0 ) then
            IdxMin  = minval(IdxPack)
            IdxMax  = maxval(IdxPack)
            do ii   = IdxMin,IdxMax
               wght  = count( IdxPack == ii )
               if (wght > 0) then 
                  ird=ird+1
                  MyCrests(j,ird) =  ii
                  LnCrests(j,ird) =  wght
               end if
            end do
         end if
         NumCrests(j)=ird
         !deallocate( IdxPack )
         write(*,901,advance='no') achar(13), 2 ,j,ntarget,ird
      end do
      write(*,*) ' '

      ! Merge to general objects
      do i=1,ntarget
         IdxOc = MyRidges(i,: )
         IdxPackRdg  = pack( IdxOc, (IdxOc>0) )
         IdxOc = MyCrests(i,: )
         IdxPackCst = pack( IdxOc, (IdxOc>0) )
         NobMin   = min( minval(IdxPackRdg),minval(IdxPackCst) )
         NobMax   = max( maxval(IdxPackRdg),maxval(IdxPackCst) )
         ird = 0          

         do j=NobMin,NobMax
            if ( (any(IdxPackRdg==j)) .and. (any(IdxPackCst==j)) ) then ! both ridge and crest
               ird = ird+1 
               MyObject(i,ird)=j   
               do ii=1,numridges(i)
                  if (MyRidges(i,ii)==j) iir=ii
               end do
               do ii=1,numcrests(i)
                  if (MyCrests(i,ii)==j) iic=ii
               end do
               WtObject(i,ird) = WtRidges(i,iir)
               LnObject(i,ird) = LnCrests(i,iic)
            end if
            if ( (any(IdxPackRdg==j)) .and. .not.(any(IdxPackCst==j)) ) then ! just ridge NOT crest
               ird = ird+1 
               MyObject(i,ird)=j   
               do ii=1,numridges(i)
                  if (MyRidges(i,ii)==j) iir=ii
               end do
               WtObject(i,ird) = WtRidges(i,iir)
               LnObject(i,ird) = 0._r8
            end if
            if ( .not.(any(IdxPackRdg==j)) .and. (any(IdxPackCst==j)) ) then ! just crest NOT ridge. Shouldn't happen much, ...
               ird = ird+1 
               MyObject(i,ird)=j   
               do ii=1,numcrests(i)
                  if (MyCrests(i,ii)==j) iic=ii
               end do
               WtObject(i,ird) = 0._r8
               LnObject(i,ird) = LnCrests(i,iic)
            end if
         end do
         NumObjects(i)=ird
         !deallocate( IdxPack )
         write(*,901,advance='no') achar(13), 3 ,i,ntarget,ird
      end do
      maxtiles = maxval( NumObjects )


!------------------------------------------------
! AT this you have 4 arrays on the target grid
!
! NumObjects( ntarget ) - the number of objects
!    in each target cell
! MyObject( ntarget ,: ) - the unique ID of each
!    object derived in remapridge2cube
! WtObject( ntarget, : ) - the number of topo cells
!    associated with the 3pt 'WEDGE' of each object
! LnObject( ntarget, : ) - the number of topo cells
!    associated with the 'crest' of each object
!
! Note the 2D arrays only really need to go to 
! maxtiles in the 2nd dimension
!--------------------------------------------------
 
      do ip=1,6
      do iy=1,ncube
      do ix=1,ncube
         ! convert to 1D indexing of cubed-sphere
         !---------------------------------------
         ii = (ip-1)*ncube*ncube+(iy-1)*ncube+ix
         xcoord(ii) = 1.*ix
         ycoord(ii) = 1.*iy
         pcoord(ii) = 1.*ip
      end do
      end do
      end do
  
    
      write(*,*) " "
      allocate( xwoid_tiles(ntarget,maxtiles ) )
      allocate( ywoid_tiles(ntarget,maxtiles ) )
      xwoid_tiles(:,:)=-9999._r8  
      ywoid_tiles(:,:)=-9999._r8
      allocate( xloid_tiles(ntarget,maxtiles ) )
      allocate( yloid_tiles(ntarget,maxtiles ) )
      xloid_tiles(:,:)=-9999._r8  
      yloid_tiles(:,:)=-9999._r8
      allocate( panel_tiles(ntarget,maxtiles ) )
      panel_tiles(:,:)=-1
      allocate( clext_tiles(ntarget,maxtiles ) )
      clext_tiles(:,:)=0._r8

      allocate( uniqwgMap(nalloc),uniqidMap(nalloc),xcoordMap(nalloc),ycoordMap(nalloc), &
                wedgoMap(nalloc)  )

      do j=1,ntarget
         n=NumObjects(j)
         uniqwgMap(:) = -1 
         uniqidMap(:) = -1
         xcoordMap(:) = -1
         ycoordMap(:) = -1
         wedgoMap(:)  = -1._r8
         do i=1,idcoun(j)
            uniqwgMap(i) = uniqwgC( idxmap(i,j) )
            if ( lvis ) then
               uniqidMap(i) = uniqvisC( idxmap(i,j) )        ! ++jtb Nov 21 2026
            else
               uniqidMap(i) = uniqidC( idxmap(i,j) )
            end if
            xcoordMap(i) = xcoord ( idxmap(i,j) )
            ycoordMap(i) = ycoord ( idxmap(i,j) )
            wedgoMap(i)  = wedgoC ( idxmap(i,j) )
         end do
         do ir=1,n
            ThisRidge = MyObject(j,ir)  !
            xpack = pack( xcoordMap, (uniqwgMap == ThisRidge) ) 
            ypack = pack( ycoordMap, (uniqwgMap == ThisRidge) )
            hpack = pack( MAX(wedgoMap,0._r8), (uniqwgMap == ThisRidge) )
            npack = size(xpack)
            if ( sum(hpack) > 0) then 
               xwoid_tiles(j,ir) = sum( xpack *hpack )/ sum(hpack) !npack
               ywoid_tiles(j,ir) = sum( ypack *hpack )/ sum(hpack) !npack
            end if
            xpack = pack( xcoordMap, (uniqidMap == ThisRidge) )
            ypack = pack( ycoordMap, (uniqidMap == ThisRidge) )
            npack = size(xpack)
            if (npack > 0) then
               xloid_tiles(j,ir) = REAL( sum(xpack), r8 ) / REAL( npack, r8 )
               yloid_tiles(j,ir) = REAL( sum(ypack), r8 ) / REAL( npack, r8 )
               clext_tiles(j,ir) = sqrt( 1.*(maxval(xpack)-minval(xpack))**2 &
                                       + 1.*(maxval(ypack)-minval(ypack))**2 )
            end if
          end do
          write(*,902,advance='no') achar(13), j,ntarget
       end do

      allocate( mxdlfw_tiles(ntarget,maxtiles), hwdlfw_tiles(ntarget,maxtiles), &
                rislfw_tiles(ntarget,maxtiles), fallfw_tiles(ntarget,maxtiles), &
                mxdeff_tiles(ntarget,maxtiles), riseff_tiles(ntarget,maxtiles), &
                faleff_tiles(ntarget,maxtiles) )   ! ++jtb Dec 20 2026
      allocate( mxdis_tiles(ntarget,maxtiles ), aniso_tiles(ntarget,maxtiles ), & 
                anglx_tiles(ntarget,maxtiles ), hwdth_tiles(ntarget,maxtiles ), &  
                hwdeff_tiles(ntarget,maxtiles ), hwdefr_tiles(ntarget,maxtiles ), &
                hwdeff_tiles_fall(ntarget,maxtiles ), &
                clngt_tiles(ntarget,maxtiles ), lonc_tiles(ntarget,maxtiles ) , &
                latc_tiles(ntarget,maxtiles ) , lonw_tiles(ntarget,maxtiles ) , &
                latw_tiles(ntarget,maxtiles ) , angll_tiles(ntarget,maxtiles ) )

      latc_tiles(:,:)  =-9999._r8 
      lonc_tiles(:,:)  =-9999._r8  
      latw_tiles(:,:)  =-9999._r8 
      lonw_tiles(:,:)  =-9999._r8  
      aniso_tiles(:,:) =-9999._r8  
      anglx_tiles(:,:) =-9999._r8  
      angll_tiles(:,:) =-9999._r8  
      mxdis_tiles(:,:) =-9999._r8  
      mxdlfw_tiles(:,:)=-9999._r8 ; hwdlfw_tiles(:,:)=-9999._r8   ! ++jtb Dec 20 2026
      rislfw_tiles(:,:)=-9999._r8 ; fallfw_tiles(:,:)=-9999._r8
      mxdeff_tiles(:,:)=-9999._r8 ; riseff_tiles(:,:)=-9999._r8
      faleff_tiles(:,:)=-9999._r8
      hwdth_tiles(:,:) =-9999._r8  
      hwdeff_tiles(:,:) =-9999._r8
      hwdefr_tiles(:,:) =-9999._r8
      hwdeff_tiles_fall(:,:) =-9999._r8
      clngt_tiles(:,:) =-9999._r8  

      allocate( anixy_tiles(ntarget,maxtiles), wghts_tiles(ntarget,maxtiles), &
                riseq_tiles(ntarget,maxtiles), fallq_tiles(ntarget,maxtiles), &
                clnin_tiles(ntarget,maxtiles) )
      anixy_tiles(:,:) =-9999._r8
      riseq_tiles(:,:) =-9999._r8
      fallq_tiles(:,:) =-9999._r8
      wghts_tiles(:,:) =    0._r8
      clnin_tiles(:,:) =    0._r8

      write(*,*) ' '


      do i=1,ntarget
         n=NumObjects(i)
         do ir=1,n
            ThisRidge = MyObject(i,ir)
            write(*,903,advance='no') achar(13), i,ir,ThisRidge
            panel_tiles(i,ir) = MyPanel(ThisRidge)
            mxdis_tiles(i,ir) = mxdis(ThisRidge)
            ! ++jtb Nov 21 2026: layered painting -> effective height, the
            ! ridgelet's largest rise above the wider wedges beneath it
            if ( lvis ) mxdis_tiles(i,ir) = mxdis_eff(ThisRidge)
            ! ++jtb Dec 20 2026: the RAW lowest-foot wedge height alongside it.
            ! MXDIS above is mxdis_eff (visible); this one is not reduced by
            ! burial, so MXDIS/MXDIS_LFW is the fraction of the obstacle that
            ! stands clear of the wedges beneath it.
            mxdlfw_tiles(i,ir) = mxdis_lfw(ThisRidge)
            hwdlfw_tiles(i,ir) = hwdth_lfw(ThisRidge)
            rislfw_tiles(i,ir) = riseq_lfw(ThisRidge)
            fallfw_tiles(i,ir) = fallq_lfw(ThisRidge)
            ! ++jtb Dec 20 2026: explicit visible counterparts. MXDIS/HWDTH/
            ! RISEQ/FALLQ keep whatever the flags give them (the gw_drag read
            ! contract); these always mean the layered-painting value.
            ! fallq_eff is built as a POSITIVE drop, so it is negated here to
            ! match FALLQ's sign convention and stay drop-in comparable.
            if ( lvis ) then
               mxdeff_tiles(i,ir) =  mxdis_eff(ThisRidge)
               riseff_tiles(i,ir) =  riseq_eff(ThisRidge)
               faleff_tiles(i,ir) = -fallq_eff(ThisRidge)
            end if
            aniso_tiles(i,ir) = aniso(ThisRidge)
            anglx_tiles(i,ir) = anglx(ThisRidge)
            hwdth_tiles(i,ir) = hwdth(ThisRidge)
            ! ++jtb Nov 22 2026: visible width from the layered painting, in
            ! cube cells like hwdth, so the writer scales both the same way
            if ( lvis ) then
               hwdeff_tiles(i,ir)      = hwdth_eff(ThisRidge)
               hwdefr_tiles(i,ir)      = hwdth_eff_rise(ThisRidge)
               hwdeff_tiles_fall(i,ir) = hwdth_eff_fall(ThisRidge)
            end if
            clngt_tiles(i,ir) = clngth(ThisRidge)
            ! ++jtb Nov 21 2026: layered painting -> whole-ridgelet crest
            ! length from its VISIBLE crest cells (cells; CLNGT_RDG in km)
            if ( lvis .and. anglx(ThisRidge) > -900._r8 ) &
               clngt_tiles(i,ir) = REAL( ncrest_vis(ThisRidge), r8 ) * length_in_square( anglx(ThisRidge) )
            riseq_tiles(i,ir) = riseq(ThisRidge)
            fallq_tiles(i,ir) = fallq(ThisRidge)
            anixy_tiles(i,ir) = mxvrx(ThisRidge) &
                              / ( mxvrx(ThisRidge) + mxvry(ThisRidge) + 0.0001_r8 )
            !
            ! WGHTS analogue for tiles. WtObject counts cube cells in this
            ! object's wedge, idcoun counts all cube cells in the target cell,
            ! so the ratio is the covered fraction. Scaling by area_target puts
            ! it in the same units as wghts_target, which is a sum of overlap
            ! weights in steradians.
            !
            wghts_tiles(i,ir) = area_target(i) * WtObject(i,ir) &
                              / REAL( MAX(1,idcoun(i)), r8 )
            !
            ! In-column crest length, km. LnObject counts the cube cells of
            ! this ridge's crest that lie in this target cell; grid_length_scale
            ! converts cells to km; length_in_square corrects for the fact that
            ! a rasterized line touches fewer cells than its true length
            ! (1 axis-aligned, sqrt(2) at 45 deg). Same construction as
            ! clngt_target in remapridge2target.
            !
            ! length_in_square leaves its result undefined outside
            ! (-pi/4, 9pi/4], so guard against fill angles.
            !
            if ( anglx_tiles(i,ir) > -900._r8 ) then
               clnin_tiles(i,ir) = LnObject(i,ir) * grid_length_scale &
                                 * length_in_square( anglx_tiles(i,ir) )
            else
               clnin_tiles(i,ir) = 0._r8
            end if
            clngt2(ThisRidge) = clngt2(ThisRidge)+clext_tiles(i,ir)
         end do
         !write(*,903,advance='no') achar(13), i,ntarget
      end do
#if 1     
       do j=1,ntarget
          n=NumObjects(j)
          do ir=1,n
             xobj = xloid_tiles(j,ir)
             yobj = yloid_tiles(j,ir)
             pobj = panel_tiles(j,ir)
             if ((xobj>-999.).AND.(yobj>-999.).AND.(pobj>-1)) then
                alph =  ( xobj - 0.5 - ncube/2 )*(pi/2.)/ncube
                beta =  ( yobj - 0.5 - ncube/2 )*(pi/2.)/ncube
                call CubedSphereRLLFromABP(alph, beta, pobj, lono, lato)
                lonc_tiles(j,ir) = lono
                latc_tiles(j,ir) = lato
             end if
             xobj = xwoid_tiles(j,ir)
             yobj = ywoid_tiles(j,ir)
             pobj = panel_tiles(j,ir)
             if ((xobj>-999.).AND.(yobj>-999.).AND.(pobj>-1)) then
                alph =  ( xobj - 0.5 - ncube/2 )*(pi/2.)/ncube
                beta =  ( yobj - 0.5 - ncube/2 )*(pi/2.)/ncube
                call CubedSphereRLLFromABP(alph, beta, pobj, lono, lato)
                lonw_tiles(j,ir) = lono
                latw_tiles(j,ir) = lato
             end if
          end do
       end do
#endif

       ! Get ANGLL from ANGLX
       !-------------------------------------------------------------------------------
       call ridge_anglx_to_latlon( ntarget, maxtiles, lonc_tiles, &
                                   latc_tiles, anglx_tiles, angll_tiles, &
                                   latlon_in_degrees=.True. )

      !-------------------------------------------------------------------------
      ! Sort the ridge objects in each target cell by importance, descending.
      !
      ! Objects arrive in MyObject ID order, which is arbitrary -- it reflects
      ! the order peaks were found while scanning the cubed sphere. The
      ! *_target arrays are sorted by importancesort so that ridge 1 is the
      ! dominant one; this does the same for tiles so the two representations
      ! have consistent semantics, and so that truncating nrdg keeps the
      ! largest ridges rather than arbitrary ones.
      !
      ! Key is mxdis*clnin: obstacle height times the IN-COLUMN crest length,
      ! which is what this column actually contains. clngt_tiles is the
      ! whole-ridge length and would rank a ridge on crest lying in other
      ! columns.
      !
      ! Linear in mxdis, not squared. Tracing a ridge's contribution through
      ! gw_rdg_calc, the width cancels between effgw ~ hwdth*clngt/gbxar and
      ! kwvrdg ~ 1/hwdth, leaving
      !
      !    unblocked (mxdis < U/N):  drag ~ clngt * mxdis**2
      !    blocked   (mxdis > U/N):  drag ~ clngt * mxdis
      !
      ! because in the blocked regime the wave displacement saturates at
      ! Fr*U/N and the low-level term  Cd*rho*U**2*(tlb-z)  takes over, with
      ! tlb -> mxdis. The sort matters mainly for deciding which ridges
      ! survive truncation at n_rdg, and those are the tall, blocked ones,
      ! so the linear form is the appropriate one.
      !
      ! Only the first NumObjects(i) entries are permuted, so -9999 fills stay
      ! at the end. Every per-tile array is permuted together, including the
      ! ones written to Ridge_tile_map.dat, so that file stays self-consistent.
      !-------------------------------------------------------------------------
      if (lsort_tiles) then
         write(*,*) " "
         write(*,*) " Sorting tiles by importance (mxdis*clngt, descending) "

         allocate( tkey(maxtiles), iperm(maxtiles) )

         do i=1,ntarget
            n = NumObjects(i)
            if (n <= 1) cycle

            do k=1,n
               tkey(k)  = mxdis_tiles(i,k) * clnin_tiles(i,k)
               iperm(k) = k
            end do
            !
            ! Selection sort, descending. Same algorithm as importancesort;
            ! n is at most a few dozen so this is not worth improving.
            !
            do k=1,n-1
               do ii=k+1,n
                  if ( tkey(k) < tkey(ii) ) then
                     wt        = tkey(k)
                     tkey(k)   = tkey(ii)
                     tkey(ii)  = wt
                     ird       = iperm(k)
                     iperm(k)  = iperm(ii)
                     iperm(ii) = ird
                  end if
               end do
            end do

            ! Arrays consumed by wrtncdf_ridge_tiles
            call permute_row_r8( mxdis_tiles, i, n, iperm )
            call permute_row_r8( mxdlfw_tiles, i, n, iperm )
            call permute_row_r8( hwdlfw_tiles, i, n, iperm )
            call permute_row_r8( rislfw_tiles, i, n, iperm )
            call permute_row_r8( fallfw_tiles, i, n, iperm )
            call permute_row_r8( mxdeff_tiles, i, n, iperm )
            call permute_row_r8( riseff_tiles, i, n, iperm )
            call permute_row_r8( faleff_tiles, i, n, iperm )
            call permute_row_r8( aniso_tiles, i, n, iperm )
            call permute_row_r8( anglx_tiles, i, n, iperm )
            call permute_row_r8( angll_tiles, i, n, iperm )
            call permute_row_r8( hwdth_tiles, i, n, iperm )
            call permute_row_r8( hwdeff_tiles, i, n, iperm )
            call permute_row_r8( hwdefr_tiles, i, n, iperm )
            call permute_row_r8( hwdeff_tiles_fall, i, n, iperm )
            call permute_row_r8( clngt_tiles, i, n, iperm )
            call permute_row_r8( clnin_tiles, i, n, iperm )
            call permute_row_r8( anixy_tiles, i, n, iperm )
            call permute_row_r8( wghts_tiles, i, n, iperm )
            call permute_row_r8( riseq_tiles, i, n, iperm )
            call permute_row_r8( fallq_tiles, i, n, iperm )

            ! Arrays written to Ridge_tile_map.dat, kept aligned
            call permute_row_i4( MyObject   , i, n, iperm )
            call permute_row_i4( panel_tiles, i, n, iperm )
            call permute_row_r8( WtObject   , i, n, iperm )
            call permute_row_r8( LnObject   , i, n, iperm )
            call permute_row_r8( xwoid_tiles, i, n, iperm )
            call permute_row_r8( ywoid_tiles, i, n, iperm )
            call permute_row_r8( xloid_tiles, i, n, iperm )
            call permute_row_r8( yloid_tiles, i, n, iperm )
            call permute_row_r8( lonc_tiles , i, n, iperm )
            call permute_row_r8( latc_tiles , i, n, iperm )
            call permute_row_r8( lonw_tiles , i, n, iperm )
            call permute_row_r8( latw_tiles , i, n, iperm )
            call permute_row_r8( clext_tiles, i, n, iperm )
         end do

         deallocate( tkey, iperm )
         write(*,*) " Done sorting tiles "
      end if

      ! ++jtb Nov 2026: capture ridge IDs per tile AFTER the importance sort so
      ! slot ir matches mxdis_tiles etc.  MyObject(i,ir) = ipk = uniqid(ipk);
      ! 0 marks an empty slot.
      allocate( uniqid_tiles(ntarget,maxtiles) )
      uniqid_tiles(:,:) = MyObject(:,1:maxtiles)

! Logging ....
      write(*,*)" "
      write(*,*)"  max (NumObjects) ",maxtiles
      write(*,*) " writing IDXMAP to file "
900   format( a1, "  Remapping -2- Tiles 01 ",i8," out of ",i8  )
901   format( a1, "  Remapping -2- Tiles Phase ",i2," ",i6," out of ",i8 ," # ridges ",i6 )
902   format( a1, "  More remapping stuff ",i8," out of ",i8  )
903   format( a1, "  Matching ID's stuff; i= ",i6," ir= ",i6," uniqid=",i8  )
!903   format( a1, "  Matching ID's stuff ",i8," out of ",i8  )
!902   format( a1, "  Doing more stuff; i=",i6," ir=",i6," npack=",i6  )
! -------------------------------------

      npeaks = size(clngt2 )

      ! Publish the tile count so wrtncdf_ridge_tiles knows the nrdg dimension.
      ntiles_out = maxtiles

      ofile="output/Ridge_tile_map.dat"
      OPEN (unit = 911, file= trim(ofile) ,form="UNFORMATTED" )
      write(911) ntarget,nalloc,maxtiles,npeaks
      write(911) idxmap,idcoun
      write(911) NumObjects
      write(911) MyObject(:,1:maxtiles )
      write(911) WtObject(:,1:maxtiles )
      write(911) LnObject(:,1:maxtiles )
      write(911) xwoid_tiles
      write(911) ywoid_tiles
      write(911) xloid_tiles
      write(911) yloid_tiles
      write(911) panel_tiles
      write(911) lonc_tiles
      write(911) latc_tiles
      write(911) lonw_tiles
      write(911) latw_tiles
      write(911) aniso_tiles
      write(911) anglx_tiles
      write(911) angll_tiles
      write(911) mxdis_tiles
      write(911) hwdth_tiles
      write(911) clngt_tiles
      write(911) clext_tiles
      write(911) clngt2
              close(911)


      deallocate(idxmap,idcoun,MyRidges,WtRidges,NumRidges)
            write(*,*) " GOT OUT OF remapridge2tiles "

  end subroutine remapridge2tiles
!================================================================
  subroutine latlonangles (target_center_lon,target_center_lat,ntarget)
!-----------------------------------

      real(r8), intent(in) :: target_center_lon(ntarget),target_center_lat(ntarget)
      integer,  intent(in) :: ntarget

  real(r8) :: lat22,lon22,a22,b22,dx2,dy2,cosll
  real(r8) :: lat22s,lon22s,a22s,b22s
  real(r8) :: To_Radians

  integer  :: i,j,isubr,ipanel22
  integer  :: alloc_error

    if ( maxval( abs( target_center_lat )) > 2.0 ) then
       ! Center coords are in DEGREES. Rescale.
       To_Radians = PI/180.
    else
       ! Center coords are in RADIANS. Leave alone.
       To_Radians=  1.
    endif

    allocate (ang22_target(ntarget,nsubr),stat=alloc_error )
    if( alloc_error /= 0 ) then; print*,'Program could not allocate space for ang22_target'; stop; endif
    ang22_target = 0.

! Calculate angles in lat-lon system

  do i=1,ntarget
     lon22 = target_center_lon(i) * To_Radians
     lat22 = target_center_lat(i) * To_Radians
     call CubedSphereABPFromRLL(lon22, lat22, a22, b22, ipanel22 , .true. )

     do isubr=1,nsubr
        if ( ANGLX_TARGET(i,isubr) > -9000. ) then
          a22s = a22 + 0.01*SIN( ANGLX_TARGET(i,isubr)*PI/180. )   
          b22s = b22 + 0.01*COS( ANGLX_TARGET(i,isubr)*PI/180. )
          call CubedSphereRLLFromABP(a22s, b22s , ipanel22, lon22s, lat22s )
          dx2 = COS( lat22 )*(lon22s-lon22 )
          dy2 = ( lat22s-lat22 )
          if ( dx2 < 0.0 ) dy2  = -1.*dy2  ! 
          COSLL  = dy2 /sqrt( dx2**2 + dy2**2 )
          ANG22_TARGET(i,isubr) = ACOS( COSLL )*180./PI
        else
          ANG22_TARGET(i,isubr) = -9000.
        end if   
     end do
  end do

 end subroutine latlonangles


!================================================================
 subroutine importancesort (ntarget)
!-----------------------------------

   integer,  intent(in) :: ntarget


  real(r8), allocatable, dimension(:) :: imprtnc,tmp2
  integer,  allocatable, dimension(:) :: insrt

  
  real(r8) :: tmp
  integer  :: i,ii,jj,kk,itmp
  integer  :: alloc_error

 
    allocate( insrt(nsubr) , stat=alloc_error )
    if( alloc_error /= 0 ) then; print*,'Program could not allocate space for INSRT '; stop; endif
    allocate( imprtnc(nsubr) , stat=alloc_error )
    if( alloc_error /= 0 ) then; print*,'Program could not allocate space for IMPRTNC '; stop; endif
    allocate( tmp2(nsubr) , stat=alloc_error )
    if( alloc_error /= 0 ) then; print*,'Program could not allocate space for TMP2 '; stop; endif



  do i=1,ntarget

     do JJ = 1,nsubr
        insrt(JJ)   = JJ
        !imprtnc(JJ) = mxvrx_target(i,JJ) * wghts_target(i,JJ) * aniso_target(i,JJ)
        imprtnc(JJ) = mxdis_target(i,JJ) * clngt_target(i,JJ) 
     end do

     do JJ = 1,nsubr-1
        do KK = JJ+1,nsubr
           if ( imprtnc(JJ) < imprtnc(KK) ) then
              tmp = imprtnc(KK)
              imprtnc(KK) = imprtnc(JJ)
              imprtnc(JJ) = tmp
              itmp = insrt(KK)
              insrt(KK)   = insrt(JJ)
              insrt(JJ)   = itmp
           end if
        end do
     end do


     do JJ = 1,nsubr
        tmp2(JJ) =  mxvrx_target(i,JJ)
     end do
     do JJ = 1,nsubr
        mxvrx_target(i,JJ) = tmp2( insrt(JJ) )
     end do

     do JJ = 1,nsubr
        tmp2(JJ) =  mxvry_target(i,JJ)
     end do
     do JJ = 1,nsubr
        mxvry_target(i,JJ) = tmp2( insrt(JJ) )
     end do

     do JJ = 1,nsubr
        tmp2(JJ) =  mxdis_target(i,JJ)
     end do
     do JJ = 1,nsubr
        mxdis_target(i,JJ) = tmp2( insrt(JJ) )
     end do

     do JJ = 1,nsubr
        tmp2(JJ) =  riseq_target(i,JJ)
     end do
     do JJ = 1,nsubr
        riseq_target(i,JJ) = tmp2( insrt(JJ) )
     end do

     do JJ = 1,nsubr
        tmp2(JJ) =  fallq_target(i,JJ)
     end do
     do JJ = 1,nsubr
        fallq_target(i,JJ) = tmp2( insrt(JJ) )
     end do

     do JJ = 1,nsubr
        tmp2(JJ) =  bsvar_target(i,JJ)
     end do
     do JJ = 1,nsubr
        bsvar_target(i,JJ) = tmp2( insrt(JJ) )
     end do

     do JJ = 1,nsubr
        tmp2(JJ) =  aniso_target(i,JJ)
     end do
     do JJ = 1,nsubr
        aniso_target(i,JJ) = tmp2( insrt(JJ) )
     end do

     do JJ = 1,nsubr
        tmp2(JJ) =  anixy_target(i,JJ)
     end do
     do JJ = 1,nsubr
        anixy_target(i,JJ) = tmp2( insrt(JJ) )
     end do

     do JJ = 1,nsubr
        tmp2(JJ) =  anglx_target(i,JJ)
     end do
     do JJ = 1,nsubr
        anglx_target(i,JJ) = tmp2( insrt(JJ) )
     end do

     do JJ = 1,nsubr
        tmp2(JJ) =  hwdth_target(i,JJ)
     end do
     do JJ = 1,nsubr
        hwdth_target(i,JJ) = tmp2( insrt(JJ) )
     end do

     do JJ = 1,nsubr
        tmp2(JJ) =  wghts_target(i,JJ)
     end do
     do JJ = 1,nsubr
        wghts_target(i,JJ) = tmp2( insrt(JJ) )
     end do

     do JJ = 1,nsubr
        tmp2(JJ) =  cwght_target(i,JJ)
     end do
     do JJ = 1,nsubr
        cwght_target(i,JJ) = tmp2( insrt(JJ) )
     end do

     do JJ = 1,nsubr
        tmp2(JJ) =  clngt_target(i,JJ)
     end do
     do JJ = 1,nsubr
        clngt_target(i,JJ) = tmp2( insrt(JJ) )
     end do

!++ 11/2/21
! Never sorted count variable!!
     do JJ = 1,nsubr
        tmp2(JJ) =  count_target(i,JJ)
     end do
     do JJ = 1,nsubr
        count_target(i,JJ) = tmp2( insrt(JJ) )
     end do
  end do


end subroutine importancesort

!======================================

!++1/22/22 Added 
function fleshout_block ( ncube,nhalo,nsw,mxdisC,hwdthC,anglxC,rrfac ) result( axc )
   
       integer, intent(in) :: ncube,nhalo,nsw
       real(KIND=dbl_kind), intent(in), dimension( ncube, ncube, 6 ) :: mxdisC
       real(KIND=dbl_kind), intent(in), dimension( ncube, ncube, 6 ) :: hwdthC
       real(KIND=dbl_kind), intent(in), dimension( ncube, ncube, 6 ) :: anglxC
       real(KIND=dbl_kind), intent(in), dimension( ncube, ncube, 6 ) :: rrfac

       real(KIND=dbl_kind), dimension(1-nhalo:ncube+nhalo,1-nhalo:ncube+nhalo ,6) :: axc
       real(rpx), dimension(-nsw:nsw,-nsw:nsw) :: suba,sub1,sub11
       real(rpx), dimension(-nsw:nsw,-nsw:nsw) :: subr,subq,subdis
       real(rpx), dimension(-nsw:nsw)          :: xq,yq
       real(RPX) :: rotangl,dsq,ssq
       integer :: i,j,x0,x1,y0,y1,ip,ns0,ns1,ii,jj,norx,nory,nql,ncl,nhw,ipk,npeaks,jw,iw,nswx,NSWx_lim
!---------------------------------------------------


write(*,*) " in fleshout_block "
!===============================
! Initialize cube sphere "canvas"
! for "painting"
!================================
  axc = 0.

  do ip=1,6
  do j=1,ncube
  do i=1,ncube
     if(mxdisC(i,j,ip)>=1.0) then
       nswx = NINT( nsw / rrfac(i,j,ip) )
       NSWx_lim = MAX( 1, MIN( nsw, INT(paint_reach_wedge*NSWx + 1.0e-9_r8) ) )
       suba(:,:) = 0.
       subr(:,:) = 0.
       nhw  = MIN( INT(hwdthC(i,j,ip)/2) , nswx/2 )
       do jw=-nhw,nhw
          suba( jw , -1:1 ) = 1.-1.0*abs(jw)/nhw
       end do
       rotangl = - anglxC(i,j,ip) 
       subr = rotbyx( suba , 2*nsw+1, rotangl )
       subdis = subr  *    mxdisC(i,j,ip)
       where(abs(subdis)>=8000.)
           subdis = 0.
       end where

                ! Reconstruct 
                !------------------------
                do jj = -NSWx_lim,NSWx_lim
                do ii = -NSWx_lim,NSWx_lim
                    x0 = i ! INT( xspk(ipk) ) + 1
                    y0 = j ! INT( yspk(ipk) ) + 1
                    if ( (x0+ii>=1-nhalo).and.(x0+ii<=ncube+nhalo).AND.(Y0+jj>=1-nhalo).and.(Y0+jj<=ncube+nhalo) ) then
                       if ( subdis(ii,jj) >=  AXC( x0+ii, y0+jj, ip ) )  AXC( x0+ii, y0+jj, ip ) = subdis(ii,jj)
                    end if
                end do
                end do
     end if
  end do
  end do
  write(*,*)" finished panel=",ip
  end do

end function fleshout_block
!======================================
!++1/25/22 Added 
function fleshout_profi ( ncube,nhalo,nsw,mxdisC,anglxC,uniqidC,rrfac,shape_x ) & 
                          result( axc )
   
       integer, intent(in) :: ncube,nhalo,nsw
       real(KIND=dbl_kind), intent(in), dimension( ncube, ncube, 6 ) :: mxdisC
       real(KIND=dbl_kind), intent(in), dimension( ncube, ncube, 6 ) :: anglxC
       real(KIND=dbl_kind), intent(in), dimension( ncube, ncube, 6 ) :: uniqidC
       real(KIND=dbl_kind), intent(in), dimension( ncube, ncube, 6 ) :: rrfac
       real(rpx),                intent(in), dimension( 2*PSW+1, size(xs) ) :: shape_x

       real(KIND=dbl_kind), dimension(1-nhalo:ncube+nhalo,1-nhalo:ncube+nhalo ,6) :: axc
       real(rpx), dimension(-nsw:nsw,-nsw:nsw) :: suba,sub1,sub11
       real(rpx), dimension(-nsw:nsw,-nsw:nsw) :: subr,subq,subdis
       real(rpx), dimension(-nsw:nsw)          :: xq,yq
       real(RPX) :: rotangl,dsq,ssq
       integer :: i,j,x0,x1,y0,y1,ip,ns0,ns1,ii,jj,norx,nory,nql,ncl,nhw,ipk,npeaks,jw,iw,idx1,nswx,NSWx_lim
!---------------------------------------------------

!===============================
! Initialize cube sphere "canvas"
! for "painting"
!================================
  axc  =  0.

  do ip=1,6
  do j=1,ncube
  do i=1,ncube
     if(mxdisC(i,j,ip)>=1.0) then
       nswx = NINT( nsw / rrfac(i,j,ip) )
       NSWx_lim = MAX( 1, MIN( nsw, INT(paint_reach_wedge*NSWx + 1.0e-9_r8) ) )
       ipk  = INT( uniqidC ( i,j,ip ) )
       suba(:,:) = 0.
       subr(:,:) = 0.
       do jw=-1,1
          !!suba(: , jw  ) = rdg_profiles_x(PSW+1-nsw:PSW+1+nsw,ipk) 
          suba(: , jw  ) = shape_x(PSW+1-nsw:PSW+1+nsw,ipk) 
       end do
       rotangl = - anglxC(i,j,ip) 
       subr = rotbyx( suba , 2*nsw+1, rotangl )
       subdis = subr
       where(abs(subdis)>=8000.)
           subdis = 0.
       end where
                ! Reconstruct 
                !------------------------
                do jj = -NSWx_lim,NSWx_lim
                do ii = -NSWx_lim,NSWx_lim
                    x0 = i ! INT( xspk(ipk) ) + 1
                    y0 = j ! INT( yspk(ipk) ) + 1
                    if ( (x0+ii>=1-nhalo).and.(x0+ii<=ncube+nhalo).AND.(Y0+jj>=1-nhalo).and.(Y0+jj<=ncube+nhalo) ) then
                       if ( (subdis(ii,jj) <= 0.).and. (AXC( x0+ii, y0+jj, ip )<=0. ) ) then
                          if ( subdis(ii,jj) <=  AXC( x0+ii, y0+jj, ip ) )  AXC( x0+ii, y0+jj, ip ) = subdis(ii,jj)
                       else
                          if ( subdis(ii,jj) >=  AXC( x0+ii, y0+jj, ip ) )  AXC( x0+ii, y0+jj, ip ) = subdis(ii,jj)
                       end if
                    end if
                end do
                end do
     end if
  end do
  end do
  write(*,*)" finished panel=",ip
  end do

end function fleshout_profi

!======================================
function color_on_profi ( ncube,nhalo,nsw,mxdisC,anglxC,uniqidC,rrfac,shape_x,colors ) & 
                          result( bxc )
   
       integer, intent(in) :: ncube,nhalo,nsw
       real(KIND=dbl_kind), intent(in), dimension( ncube, ncube, 6 )   :: mxdisC
       real(KIND=dbl_kind), intent(in), dimension( ncube, ncube, 6 )   :: anglxC
       real(KIND=dbl_kind), intent(in), dimension( ncube, ncube, 6 )   :: uniqidC
       real(KIND=dbl_kind), intent(in), dimension( ncube, ncube, 6 )   :: rrfac
       real(rpx),                intent(in), dimension( 2*PSW+1, size(xs) ) :: shape_x
       real(rpx),                intent(in), dimension( size(xs) )          :: colors

       real(KIND=dbl_kind), dimension(1-nhalo:ncube+nhalo,1-nhalo:ncube+nhalo ,6) :: axc
       real(KIND=dbl_kind), dimension(1-nhalo:ncube+nhalo,1-nhalo:ncube+nhalo ,6) :: bxc
       real(rpx), dimension(-nsw:nsw,-nsw:nsw) :: suba,sub1,sub11
       real(rpx), dimension(-nsw:nsw,-nsw:nsw) :: subr,subq,subdis,subcolo
       real(rpx), dimension(-nsw:nsw)          :: xq,yq
       real(RPX) :: rotangl,dsq,ssq
       integer :: i,j,x0,x1,y0,y1,ip,ns0,ns1,ii,jj,norx,nory,nql,ncl,nhw,ipk,npeaks,jw,iw,idx1,nswx,NSWx_lim
!---------------------------------------------------

 
!write(*,*) " in fleshout_profi "
!===============================
! Initialize cube sphere "canvas"
! for "painting"
!================================
  axc  =  0.
  bxc  =  0.

  do ip=1,6
  do j=1,ncube
  do i=1,ncube
     if(mxdisC(i,j,ip)>=1.0) then
       nswx = NINT( nsw / rrfac(i,j,ip) )
       NSWx_lim = MAX( 1, MIN( nsw, INT(paint_reach_wedge*NSWx + 1.0e-9_r8) ) )
       ipk  = INT( uniqidC ( i,j,ip ) )
       suba(:,:) = 0.
       subr(:,:) = 0.
       subcolo(:,:) = 0.
       do jw=-1,1
          !!suba(: , jw  ) = rdg_profiles_x(PSW+1-nsw:PSW+1+nsw,ipk) 
          suba(: , jw  ) = shape_x(PSW+1-nsw:PSW+1+nsw,ipk) 
       end do
       rotangl = - anglxC(i,j,ip) 
       subr = rotbyx( suba , 2*nsw+1, rotangl )
       subdis = subr
       where(abs(subdis)>=8000.)
           subdis = 0.
       end where
       where((subdis)>0.001)
           subcolo = colors(ipk)
       end where
                ! Reconstruct 
                !------------------------
                do jj = -NSWx_lim,NSWx_lim
                do ii = -NSWx_lim,NSWx_lim
                    x0 = i ! INT( xspk(ipk) ) + 1
                    y0 = j ! INT( yspk(ipk) ) + 1
                    if ( (x0+ii>=1-nhalo).and.(x0+ii<=ncube+nhalo).AND.(Y0+jj>=1-nhalo).and.(Y0+jj<=ncube+nhalo) ) then
                       if ( (subdis(ii,jj) <= 0.).and. (AXC( x0+ii, y0+jj, ip )<=0. ) ) then
                          if ( subdis(ii,jj) <=  AXC( x0+ii, y0+jj, ip ) ) then
                             AXC( x0+ii, y0+jj, ip ) = subdis(ii,jj)
                             BXC( x0+ii, y0+jj, ip ) = subcolo(ii,jj)
                          end if
                       else
                          if ( subdis(ii,jj) >=  AXC( x0+ii, y0+jj, ip ) )  then 
                             AXC( x0+ii, y0+jj, ip ) = subdis(ii,jj)
                             BXC( x0+ii, y0+jj, ip ) = subcolo(ii,jj)
                          end if
                       end if
                    end if
                end do
                end do
     end if
  end do
  end do
  write(*,*)" finished panel=",ip
  end do

end function color_on_profi

!=============================================================================
subroutine layer_profi( ncube, nhalo, nsw, mxdisC, anglxC, uniqidC, rrfac, wedgoC, uniqwgC )
!=============================================================================
! ++jtb Nov 21 2026: LAYERED WEDGE PAINTING (layer_wedges).
!
! Replaces the max-wins painting of WEDGO (fleshout_profi with hwedge_o) and
! of the uniqwg ownership map (color_on_profi) with a layered one:
!
!   1. Ridgelets are painted one at a time, WIDEST WEDGE FIRST. Width is the
!      distance between the wedge's feet. With paint_wedge3 (and ANISO_ANA_3
!      running) that is the lowest-foot wedge (xwedge3_list), and a ridgelet
!      WITHOUT a lowest-foot wedge is not painted at all. Otherwise every
!      ridgelet uses ANISO_ANA_2's wedge (xwedge_list).
!   2. Each ridgelet is stamped exactly as fleshout_profi stamps it (its
!      wedge laid across each of its painted crest cells at the painted
!      angle), but ONLY between its two feet -- outside them it paints nothing.
!   3. Its RISE at a cell is its value minus the higher of (a) the surface
!      painted before it (by wider ridgelets) and (b) its own lower foot;
!      where nothing was painted yet, minus its own lower foot. So a ridgelet
!      never claims more than its own lowest-foot relief. Its own
!      neighbouring stamps never count as "beneath" it: all its stamps are
!      collected first (kmax), then compared.
!   4. The surface takes the higher value; ON-TOP ownership: the ridgelet
!      that set the final surface value owns the cell. Negative and positive
!      values are treated alike; the canvas starts UNPAINTED, not at zero.
!
! Afterwards, for each ridgelet:
!   visible crest cell : one of its painted crest cells that it still owns
!   ncrest_vis(k)      : number of visible crest cells
!   mxdis_eff(k)       : largest rise at its visible crest cells (0 if none)
!   uniqvisC           : crest ID map keeping only visible crest cells
!
! Outputs wedgoC (the layered surface, 0 where unpainted) and uniqwgC (the
! on-top owner, 0 where unpainted) on the cube, in place of the max-wins
! versions. Painting into the halo is kept and then discarded, as in
! fleshout_profi.
!=============================================================================
  implicit none
  integer, intent(in) :: ncube, nhalo, nsw          ! nsw = PSW, as for fleshout_profi
  real(KIND=dbl_kind), intent(in),  dimension(ncube,ncube,6) :: mxdisC, anglxC, uniqidC, rrfac
  real(KIND=dbl_kind), intent(out), dimension(ncube,ncube,6) :: wedgoC, uniqwgC

  real(r8), parameter :: UNP = -1.0e30_r8, UNPHALF = -0.5e30_r8
  real(r8), allocatable :: surf(:,:,:), kmax(:,:,:)
  ! ++jtb Nov 27 2026: the SIGNED across-crest offset (cells) of the winning
  ! kmax value, from the rotated offset stamp. Negative = rise side, positive
  ! = fall side, 0 on the crest. Was a bare -1/0/+1 side flag; carrying the
  ! magnitude costs nothing and gives the horizontal scale directly.
  integer,  allocatable :: koff(:,:,:)
  integer,  allocatable :: owner(:,:,:)
  ! ++jtb Dec 21 2026: the former local ncr is now the module array
  ! ncrest_won, so the count of
  ! crest cells each ridgelet WON in the competition survives to the ridge
  ! list. Without it ncrest_vis == 0 cannot distinguish "lost the competition
  ! outright" from "won cells but was buried by the layering".
  integer,  allocatable :: cstart(:), clist(:), nfill(:), order(:)
  real(r8), allocatable :: wkey(:), lowft(:)
  integer,  allocatable :: sL(:), sR(:)
  integer,  allocatable :: tx(:), ty(:), tp(:), tmp(:)
  real(RPX) :: suba(-nsw:nsw,-nsw:nsw), subm(-nsw:nsw,-nsw:nsw)
  real(RPX) :: subr(-nsw:nsw,-nsw:nsw), subq(-nsw:nsw,-nsw:nsw)
  ! ++jtb Nov 22 2026: side stamp. Its value IS the signed profile offset, and
  ! it is rotated by the SAME rotbyx call as the wedge, so the side label
  ! travels with the wedge value and no angle arithmetic is needed here.
  real(RPX) :: subs(-nsw:nsw,-nsw:nsw), subp(-nsw:nsw,-nsw:nsw)
  real(r8)  :: v, sv, lastang, crestv, lowvis(2), lowoff(2)
  real(r8), parameter :: BIGH = 1.0e30_r8
  integer   :: sgn, isd
  logical   :: vis
  integer   :: npk, k, ik, i, j, ip, ic, c, jw, ii, jj, x, y, f, nswx, lim, ntouch, nmax, t
  integer   :: ncell, ipaint, nvis_rdg, nburied, i0, kp
  logical   :: use_new

  npk = size(mxdis)

  !--------------------------------------------------------------------
  ! 1. crest cells of each ridgelet (painted crest cells: mxdisC >= 1)
  !--------------------------------------------------------------------
  ! ++jtb Dec 21 2026: ncrest_won is a MODULE array now, so it is sized here
  ! (where the old local ncr was) and must SURVIVE to the ridge-list write.
  if ( allocated(ncrest_won) ) deallocate( ncrest_won )
  allocate( ncrest_won(npk) )
  ncrest_won = 0
  allocate( cstart(npk+1), nfill(npk) )
  do ip=1,6 ; do j=1,ncube ; do i=1,ncube
     if ( mxdisC(i,j,ip) >= 1.0 ) then
        k = INT( uniqidC(i,j,ip) )
        if ( k >= 1 .and. k <= npk ) ncrest_won(k) = ncrest_won(k) + 1
     end if
  end do ; end do ; end do
  cstart(1) = 1
  do k=1,npk
     cstart(k+1) = cstart(k) + ncrest_won(k)
  end do
  ncell = cstart(npk+1) - 1
  allocate( clist( MAX(ncell,1) ) )
  nfill = 0
  do ip=1,6 ; do j=1,ncube ; do i=1,ncube
     if ( mxdisC(i,j,ip) >= 1.0 ) then
        k = INT( uniqidC(i,j,ip) )
        if ( k >= 1 .and. k <= npk ) then
           clist( cstart(k) + nfill(k) ) = (ip-1)*ncube*ncube + (j-1)*ncube + i
           nfill(k) = nfill(k) + 1
        end if
     end if
  end do ; end do ; end do

  !--------------------------------------------------------------------
  ! 2. wedge support (feet, as 1..2*PSW+1 frame indices), lower foot and
  !    painting order (widest first)
  !--------------------------------------------------------------------
  allocate( wkey(npk), lowft(npk), sL(npk), sR(npk), order(npk) )
  wkey = -HUGE(1.0_r8) ; lowft = 0._r8 ; sL = 0 ; sR = -1
  ! lowest-foot mode: the shapes in hwedge_o are lowest-foot wedges
  use_new = paint_wedge3 .and. ( profile_extend > 1.0_r8 )
  do k=1,npk
     if ( ncrest_won(k) == 0 ) cycle
     if ( use_new ) then
        if ( xwedge3_list(3,k) > xwedge3_list(1,k) ) then
           sL(k)    = PSW + 1 + xwedge3_list(1,k)
           sR(k)    = PSW + 1 + xwedge3_list(3,k)
           lowft(k) = MIN( hwedge3_list(1,k), hwedge3_list(3,k) )
           wkey(k)  = REAL( sR(k) - sL(k), r8 )
        end if                       ! else: no lowest-foot wedge -> not painted (sR < sL)
     else if ( xwedge_list(2,k) > 0 ) then
        i0       = PSW - ( NSWx_diag(k) + 1 ) / 2          ! as in rebuild_nodes
        sL(k)    = MAX( 1,       xwedge_list(1,k) + i0 )
        sR(k)    = MIN( 2*PSW+1, xwedge_list(3,k) + i0 )
        lowft(k) = MIN( hwedge_list(1,k), hwedge_list(3,k) )
        wkey(k)  = REAL( sR(k) - sL(k), r8 )
     end if
  end do
  call sort_desc( npk, wkey, order )

  !--------------------------------------------------------------------
  ! 3. layered painting
  !--------------------------------------------------------------------
  allocate( surf (1-nhalo:ncube+nhalo, 1-nhalo:ncube+nhalo, 6) )
  allocate( kmax (1-nhalo:ncube+nhalo, 1-nhalo:ncube+nhalo, 6) )
  allocate( owner(1-nhalo:ncube+nhalo, 1-nhalo:ncube+nhalo, 6) )
  allocate( koff(ncube, ncube, 6) )
  surf = UNP ; kmax = UNP ; owner = 0 ; koff = 0
  ! ++jtb Nov 22 2026: filled per ridgelet as it is painted, not afterwards
  if ( allocated(mxdis_eff) )  deallocate( mxdis_eff )
  if ( allocated(riseq_eff) )  deallocate( riseq_eff )
  if ( allocated(fallq_eff) )  deallocate( fallq_eff )
  allocate( mxdis_eff(npk), riseq_eff(npk), fallq_eff(npk) )
  mxdis_eff = 0._r8 ; riseq_eff = 0._r8 ; fallq_eff = 0._r8
  if ( allocated(hwdth_eff) )      deallocate( hwdth_eff )
  if ( allocated(hwdth_eff_rise) ) deallocate( hwdth_eff_rise )
  if ( allocated(hwdth_eff_fall) ) deallocate( hwdth_eff_fall )
  allocate( hwdth_eff(npk), hwdth_eff_rise(npk), hwdth_eff_fall(npk) )
  hwdth_eff = 0._r8 ; hwdth_eff_rise = 0._r8 ; hwdth_eff_fall = 0._r8
  nmax = 100000
  allocate( tx(nmax), ty(nmax), tp(nmax) )
  ipaint = 0

  do ik = 1, npk
     k = order(ik)
     if ( ncrest_won(k) == 0 .or. sR(k) < sL(k) ) cycle
     ipaint = ipaint + 1

     ! the stamp before rotation: 3 rows of the wedge shape, and a 1/0 mask
     ! that is 1 only between the feet
     suba = 0. ; subm = 0. ; subs = 0.
     do jw = -1, 1
        suba(:, jw) = hwedge_o( PSW+1-nsw:PSW+1+nsw, k )
        do f = sL(k), sR(k)
           subm( f-(PSW+1), jw ) = 1.
           subs( f-(PSW+1), jw ) = REAL( f-(PSW+1), RPX )   ! signed offset
        end do
     end do
     lowvis = BIGH ; lowoff = 0._r8
     ! ++jtb Nov 22 2026: the wedge's own crest. NOT hwedge_o(PSW+1): the peak
     ! node need not sit on the profile centre (31% of ridgelets have
     ! xwedge3_list(2) /= 0, and for a few the centre is outside the wedge
     ! span altogether, where hwedge_o reads 0). Take the maximum between the
     ! feet, which is right for the lowest-foot wedge and for the
     ! ANISO_ANA_2 fallback alike.
     crestv = MAXVAL( hwedge_o( sL(k):sR(k), k ) )
     lastang = -HUGE(1.0_r8)

     ! pass A: this ridgelet's own highest value at every cell it touches
     ntouch = 0
     ip = 0
     do ic = cstart(k), cstart(k+1)-1
        c  = clist(ic) - 1
        ip = c / (ncube*ncube) + 1
        j  = MOD( c, ncube*ncube ) / ncube + 1
        i  = MOD( c, ncube ) + 1
        if ( anglxC(i,j,ip) /= lastang ) then              ! rotate once per angle
           lastang = anglxC(i,j,ip)
           subr = rotbyx( suba, 2*nsw+1, REAL(-lastang,RPX) )
           subq = rotbyx( subm, 2*nsw+1, REAL(-lastang,RPX) )
           subp = rotbyx( subs, 2*nsw+1, REAL(-lastang,RPX) )
        end if
        nswx = NINT( nsw / rrfac(i,j,ip) )
        lim  = MAX( 1, MIN( nsw, INT( paint_reach_wedge*nswx + 1.0e-9_r8 ) ) )
        do jj = -lim, lim
        do ii = -lim, lim
           if ( subq(ii,jj) < 0.5 ) cycle                  ! outside the feet / rotation corner
           x = i + ii ; y = j + jj
           if ( x < 1-nhalo .or. x > ncube+nhalo .or. y < 1-nhalo .or. y > ncube+nhalo ) cycle
           v   = subr(ii,jj)
           sgn = NINT( subp(ii,jj) )          ! signed across-crest offset, cells
           if ( kmax(x,y,ip) <= UNPHALF ) then
              ntouch = ntouch + 1
              if ( ntouch > nmax ) then                    ! grow the touched list
                 allocate( tmp(2*nmax) ) ; tmp(1:nmax) = tx ; call move_alloc( tmp, tx )
                 allocate( tmp(2*nmax) ) ; tmp(1:nmax) = ty ; call move_alloc( tmp, ty )
                 allocate( tmp(2*nmax) ) ; tmp(1:nmax) = tp ; call move_alloc( tmp, tp )
                 nmax = 2*nmax
              end if
              tx(ntouch) = x ; ty(ntouch) = y ; tp(ntouch) = ip
              kmax(x,y,ip) = v
              koff(x,y,ip) = sgn
           else
              if ( v > kmax(x,y,ip) ) then
                 kmax(x,y,ip) = v
                 koff(x,y,ip) = sgn
              end if
           end if
        end do
        end do
     end do

     ! pass B: compare with the surface painted before this ridgelet
     do t = 1, ntouch
        x = tx(t) ; y = ty(t) ; ip = tp(t)
        v  = kmax(x,y,ip)
        sv = surf(x,y,ip)
        ! ++jtb Nov 22 2026: a cell is VISIBLE for this ridgelet when nothing
        ! was painted beneath it, or when its wedge stands above what was.
        vis = ( sv <= UNPHALF )
        if ( .not. vis ) vis = ( v > sv )
        if ( vis ) then
           surf(x,y,ip)  = v
           owner(x,y,ip) = k
           ! lowest still-visible pixel of the wedge on each side of the crest
           isd = 0
           if ( koff(x,y,ip) < 0 ) isd = 1          ! rise side
           if ( koff(x,y,ip) > 0 ) isd = 2          ! fall side
           ! lowest still-visible pixel on this side, and ITS offset: the
           ! height and the horizontal scale come from the same pixel
           if ( isd > 0 ) then
              if ( v < lowvis(isd) ) then
                 lowvis(isd) = v
                 lowoff(isd) = REAL( ABS( koff(x,y,ip) ), r8 )
              end if
           end if
        end if
        kmax(x,y,ip) = UNP
        koff(x,y,ip) = 0
     end do

     ! ++jtb Nov 22 2026: the two visible flanks of this ridgelet, as drops
     ! from its crest. A side with no visible pixel contributes nothing.
     ! ++jtb Nov 27 2026: height and horizontal scale from the SAME pixel
     if ( lowvis(1) < BIGH ) then
        riseq_eff(k)      = MAX( crestv - lowvis(1), 0._r8 )
        hwdth_eff_rise(k) = lowoff(1)
     end if
     if ( lowvis(2) < BIGH ) then
        fallq_eff(k)      = MAX( crestv - lowvis(2), 0._r8 )
        hwdth_eff_fall(k) = lowoff(2)
     end if
     mxdis_eff(k) = MAX( riseq_eff(k), fallq_eff(k) )
     hwdth_eff(k) = hwdth_eff_rise(k) + hwdth_eff_fall(k)
  end do

  !--------------------------------------------------------------------
  ! 4. visible crests, effective heights, outputs
  !--------------------------------------------------------------------
  if ( allocated(ncrest_vis) ) deallocate( ncrest_vis )
  if ( allocated(uniqvisC) )   deallocate( uniqvisC )
  if ( allocated(mxdeffC) )    deallocate( mxdeffC )
  allocate( ncrest_vis(npk), uniqvisC(ncube*ncube*6), mxdeffC(ncube*ncube*6) )
  ncrest_vis = 0 ; uniqvisC = 0._r8 ; mxdeffC = 0._r8
  ! NB ncrest_won is deliberately NOT touched here -- it was filled in step 1
  ! above and re-zeroing it would discard the competition counts.
  do ip=1,6 ; do j=1,ncube ; do i=1,ncube
     c = (ip-1)*ncube*ncube + (j-1)*ncube + i
     if ( surf(i,j,ip) > UNPHALF ) then
        wedgoC(i,j,ip)  = surf(i,j,ip)
        uniqwgC(i,j,ip) = REAL( owner(i,j,ip), dbl_kind )
     else
        wedgoC(i,j,ip)  = 0.
        uniqwgC(i,j,ip) = 0.
     end if
     if ( mxdisC(i,j,ip) >= 1.0 ) then
        k = INT( uniqidC(i,j,ip) )
        if ( k >= 1 .and. k <= npk ) then
           ! ++jtb Nov 23 2026: on EVERY crest cell, visible or not
           mxdeffC(c) = mxdis_eff(k)
           if ( owner(i,j,ip) == k ) then
              ncrest_vis(k) = ncrest_vis(k) + 1
              uniqvisC(c)   = REAL( k, r8 )
           end if
        end if
     end if
  end do ; end do ; end do

  ! ++jtb Nov 22 2026: a ridgelet buried by NARROWER wedges painted after it
  ! keeps no visible crest cell, so it carries no height, as before.
  where( ncrest_vis == 0 )
     mxdis_eff = 0._r8 ; riseq_eff = 0._r8 ; fallq_eff = 0._r8
     hwdth_eff = 0._r8 ; hwdth_eff_rise = 0._r8 ; hwdth_eff_fall = 0._r8
  end where

  nvis_rdg = COUNT( ncrest_vis > 0 )
  nburied  = COUNT( ncrest_won > 0 .and. ncrest_vis == 0 )
  write(*,*) " Layered wedge painting (layer_wedges): ridgelets painted ", ipaint
  write(*,*) "    with visible crest ", nvis_rdg, " ; fully buried ", nburied
  write(*,*) "    crest cells ", ncell, " ; visible ", COUNT( uniqvisC > 0._r8 )
  kp = COUNT( ncrest_vis > 0 .and. mxdis > 0. )
  if ( kp > 0 ) write(*,*) "    mean effective / original height (visible ridgelets) ", &
       SUM( mxdis_eff/MAX(mxdis,1._r8), mask = ( ncrest_vis > 0 .and. mxdis > 0. ) ) / REAL(kp,r8)

  deallocate( surf, kmax, owner, koff, tx, ty, tp )
  deallocate( cstart, nfill, clist, wkey, lowft, sL, sR, order )

contains

  subroutine sort_desc( n, key, idx )
  ! stable merge sort: idx = indices of key in DESCENDING order (ties keep
  ! ascending index order, so the painting order is reproducible)
     integer,  intent(in)  :: n
     real(r8), intent(in)  :: key(n)
     integer,  intent(out) :: idx(n)
     integer, allocatable  :: w(:)
     integer :: width, lo, mid, hi, a, b, m
     allocate( w(n) )
     do m = 1, n
        idx(m) = m
     end do
     width = 1
     do while ( width < n )
        lo = 1
        do while ( lo <= n )
           mid = MIN( lo+width-1, n ) ; hi = MIN( lo+2*width-1, n )
           a = lo ; b = mid+1 ; m = lo
           do while ( a <= mid .and. b <= hi )
              if ( key(idx(b)) > key(idx(a)) ) then
                 w(m) = idx(b) ; b = b+1
              else
                 w(m) = idx(a) ; a = a+1
              end if
              m = m+1
           end do
           do while ( a <= mid ) ; w(m) = idx(a) ; a = a+1 ; m = m+1 ; end do
           do while ( b <= hi )  ; w(m) = idx(b) ; b = b+1 ; m = m+1 ; end do
           lo = lo + 2*width
        end do
        idx = w
        width = 2*width
     end do
     deallocate( w )
  end subroutine sort_desc

end subroutine layer_profi


!======================================
function paintridge2cube ( axr, ncube,nhalo,nsw, lzerovalley, crest_length, crest_weight, all_pixels ) & 
                           result( axc )
   
       integer, intent(in) :: ncube,nhalo,nsw
       real(rpx), intent(in), dimension( size(xs) ) :: axr
       logical, intent(in) :: lzerovalley
       logical, optional, intent(in) :: crest_length
       logical, optional, intent(in) :: crest_weight
       logical, optional, intent(in) :: all_pixels

       real(KIND=dbl_kind), dimension(1-nhalo:ncube+nhalo,1-nhalo:ncube+nhalo ,6) :: axc
       real(KIND=dbl_kind), dimension(1-nhalo:ncube+nhalo,1-nhalo:ncube+nhalo ,6) :: qc
       ! ++jtb Nov 26 2026: incumbent's ridge axis at each cell, for the
       ! orientation test. Allocated only when crest_perp_angle < 90.
       real(KIND=dbl_kind), allocatable, dimension(:,:,:) :: qa
       logical   :: lperp, lcrest, use_box
       real(RPX) :: dang
       real(rpx), dimension(-nsw:nsw,-nsw:nsw) :: suba,sub1,sub11
       real(rpx), dimension(-nsw:nsw,-nsw:nsw) :: subr,subq,subdis
       real(rpx), dimension(-nsw:nsw,-nsw:nsw) :: subblk,subblk0
       real(rpx), dimension(-nsw:nsw)          :: xq,yq
       real(RPX) :: rotangl,dsq,ssq
       integer :: i,j,x0,x1,y0,y1,ip,ns0,ns1,ii,jj,norx,nory,nql,ncl,nhw,ipk,npeaks,jw,iw,nswx,NSWx_lim
       logical :: lcrestln,lcrestwt,lblockfl,lprofifl,lbumpfl,allpixels
!---------------------------------------------------


       write(*,*) " in paintridge "

    if(present(crest_length)) then
      lcrestln = crest_length
    else
       lcrestln = .false.
    endif
    if(present(crest_weight)) then
      lcrestwt = crest_weight
    else
       lcrestwt = .false.
    endif
    if(present(all_pixels)) then
       allpixels = all_pixels
    else
       allpixels = .false.
    endif


    DO i=-nsw,nsw
       xq(i)=i
       yq(i)=i
    END DO
 

  ns0=nsw/2+1
  ns1=ns0+nsw

     npeaks=size(mxdis)


!===============================================================
! Set-up 2*NSW+1 sub1 square "brush" for future reconcilaition/annealing.
! The array SUB1 is supposed to be =1.0 for all points within NSW 
! of center, and =0.0 for points further out.
!===============================================================
  sub1(:,:)=0.
  nql = INT( nsw/1.0 )

    DO j=-nsw,nsw
    DO i=-nsw,nsw
       ssq= SQRT(xq(i)**2+yq(j)**2)
       if (SSQ < nql) sub1(i,j)=1.0
    END DO
    END DO
  
    sub11(:,:)=0.
    DO j=-nsw/2,nsw/2
    DO i=-nsw/4,nsw/4
          sub11(i,j)=1.0
    END DO
    END DO
#if 0
    DO j=-nsw/2,nsw/2
    DO i=-nsw/2,nsw/2
          sub11(i,j)=1.0
    END DO
    END DO
#endif
#ifdef ROTATEBRUSH
    write(*,*) "Using nsw/2 x nsw/2 ROTATED brush in paintridge"
#endif
!=======================================
! Initialize cube sphere "canvas" arrays 
! for "painting"
!=======================================
  axc = 0.
  qc  = 0.
  lperp = ( crest_perp_angle < 90.0_r8 )
  if ( lperp ) then
     allocate( qa(1-nhalo:ncube+nhalo, 1-nhalo:ncube+nhalo, 6) )
     qa = -999._r8
  end if


!==================================================================
! Notes following 11/3/2021
!  In the following we create arrays suba(-nsw:nsw, -nsw:nsw)  
!  with normalized magnitudes 0.0-1.0. Here X (dim1) is the 
!  cross-ridge direction while Y (dim2) is the long-crest 
!  direction.  The suba array is then rotated into the correct
!  orientation for the current peak/feature, resulting in subr. The 
!  starting suba array can take on different shapes depending on task. 
!  suba is always ZERO for Y indices further than ncl=CLNGTH/2 from
!  center.  For all tasks except block_fill (and maybe a future
!  profile_fill), suba is 0 everywhere except for suba(0,-ncl:ncl)=1.0,
!  i.e., a one-pixel line along the ridge crest.  
!
!  After rotation of suba to subr, subr (still =0.0-1.0) may be 
!  multiplied by a peak/feature-list quantity passed in arguments as 
!  axr( size(xs)(npks?) ) to create the array subdis(-nsw:nsw,-nsw:nsw), 
!  which may now have physical units, e.g., meters if axr=mxdis.
!
!  After subdis has been created it is "painted" onto a "haloed" 
!  (ncube+halo,ncube+halo,6) output array AXC. Multiple paints 
!  are possible due to many redundant features. The "best" painting 
!  is selected based the closeness of the feature center (xs,ys) to
!  its diagnosed peak-ridgecrest location (xspk,yspk)
!=======================================================================
  do ipk=1,npeaks
        if(mxdis(ipk)>=1.0) then
 
            if(Lcrestwt) then
               suba(:,:) = 0.
               ncl  = MIN( INT(clngth(ipk)/2) , nsw   )
               suba( 0 , -ncl:ncl ) = 1.        
               rotangl = - anglx(ipk) 
               subr = rotbyx( suba , 2*nsw+1, rotangl )
               subdis = subr 
             else if(Lcrestln) then
               suba(:,:) = 0.
               ncl  = MIN( INT(clngth(ipk)/2) , nsw   )
               suba( 0 , -ncl:ncl ) = 1.        
               rotangl = - anglx(ipk) 
               subr = rotbyx( suba , 2*nsw+1, rotangl )
               subdis = subr * axr(ipk)
             else            
               suba(:,:) = 0.
               ncl  = MIN( INT(clngth(ipk)/2) , nsw   )
               suba( 0 , -ncl:ncl ) = 1.        
               rotangl = - anglx(ipk) 
               subr = rotbyx( suba , 2*nsw+1, rotangl )
               subdis =  subr * axr(ipk)
             end if


#ifdef ROTATEBRUSH
             ! rotated "brush"
             rotangl = - anglx(ipk) 
             sub1 = rotbyx( sub11 , 2*nsw+1, rotangl )
#endif

             
             
             NSWx = NSW / RefFac(ipk)
             !++jtb 05/26/24: Protection against too-small nswx
             NSWx = MAX( 4 , NSWx )
             NSWx_lim = MAX( 1, MIN( nsw, INT(paint_reach_crest*NSWx + 1.0e-9_r8) ) )

             if (.NOT.(allpixels)) then
#if 0
             !-------------------------------------------------------
             ! original reconciliation based on {xs,ys} vs {xspk,yspk} 
             !-------------------------------------------------------
             !======================================================
             ! Scale sub1 by 1 minus normalized distance 
             ! from current feature location (xs,ys) to diagnosed 
             ! peak/ridge location (xspk,yspk).  Idea here is
             ! that we want features that are also close to actual
             ! peaks to "win" when creating skeletons.
             !======================================================
             dsq    = 1.0 - SQRT( (xs(ipk)-xspk(ipk))**2 + (ys(ipk)-yspk(ipk))**2 )/nsw
             subq   = sub1 * dsq
             do jj = -NSWx_lim,NSWx_lim
             do ii = -NSWx_lim,NSWx_lim
                ip = peaks(ipk)%ip
                x0 = INT( xspk(ipk) ) + 1  ! original, original has +1
                y0 = INT( yspk(ipk) ) + 1  ! original, original has +1
                !x0 = INT( xspk(ipk) )      ! why do we need +1 
                !y0 = INT( yspk(ipk) )
                if ( (x0+ii>=1-nhalo).and.(x0+ii<=ncube+nhalo).AND.(Y0+jj>=1-nhalo).and.(Y0+jj<=ncube+nhalo) ) then
                       if ( QC( x0+ii, y0+jj, ip ) <= subq(ii,jj) )  AXC( x0+ii, y0+jj, ip ) = subdis(ii,jj)
                       if ( QC( x0+ii, y0+jj, ip ) <= subq(ii,jj) )  QC( x0+ii, y0+jj, ip )  = subq(ii,jj)
                endif
             end do
             end do
#else
             !------------------------------------------------------------
             ! reconstruction/reconciliation based on a quality/amplitude
             ! measure in rotated rectangle (subblk)
             !------------------------------------------------------------
             rotangl = - anglx(ipk) 
             subblk0(:,:)=0.
             ncl  = MIN( INT(clngth(ipk)/2) , nsw   )

!++tune
!   For now make opt='_h2' the default. Compromise
              !nhw  = MIN( INT(hwdth(ipk)/1) , nsw/2 )  ! _h0 
              !nhw  = MIN( INT(hwdth(ipk)/2) , nsw/2 )  ! _h1 
             nhw  = MIN( INT(hwdth(ipk)/4) , nsw/2 )  ! _h2
              !nhw  = MIN( INT(hwdth(ipk)/8) , nsw/2 )  ! _h3 
              !nhw  = MIN( INT(hwdth(ipk)/16) , nsw/2 ) ! _h4 
#if 1
             do jw=-nhw,nhw
               subblk0( jw , -ncl:ncl ) = 1.
             end do
#else
             if (ncl>0) then
             do jw=-ncl,ncl
             do iw=-nhw,nhw
               subblk0( iw , jw ) = 1. * (1. - abs(jw)/ncl )
             end do
             end do
             else
             do jw=-ncl,ncl
             do iw=-nhw,nhw
               subblk0( iw , jw ) = 1. 
             end do
             end do
             end if
#endif
             subblk0 = rotbyx( subblk0 , 2*nsw+1, rotangl )
             subblk  = subblk0 * mxdis(ipk) 

             do jj = -NSWx_lim,NSWx_lim
             do ii = -NSWx_lim,NSWx_lim
                ip = peaks(ipk)%ip
                !x0 = INT( xspk(ipk) )      ! do we need +1 
                !y0 = INT( yspk(ipk) )  
                x0 = NINT( 1.*xspk(ipk) )      ! do we need +1 
                y0 = NINT( 1.*yspk(ipk) )  
                if ( (x0+ii>=1-nhalo).and.(x0+ii<=ncube+nhalo).AND.(Y0+jj>=1-nhalo).and.(Y0+jj<=ncube+nhalo) ) then
                   ! ++jtb Nov 26 2026: orientation test. NOTE the crest test
                   ! uses SUBR, the rotated 0/1 line, NOT subdis = subr*axr:
                   ! paintridge2cube is called once per field and every call
                   ! must make identical decisions or the maps stop sharing a
                   ! skeleton. fallq <= 0 and riseq can be 0, so subdis /= 0
                   ! would diverge between fields. subr > 0.5 also excludes
                   ! the -9999999.9 out-of-range corners from rotby4.
                   use_box = .TRUE.
                   if ( lperp ) then
                      if ( QC( x0+ii, y0+jj, ip ) > 0._r8 ) then
                         dang = ABS( anglx(ipk) - qa( x0+ii, y0+jj, ip ) )
                         dang = MIN( dang, 180._r8 - dang )
                         use_box = ( dang <= crest_perp_angle )
                      end if
                   end if
                   lcrest = ( subr(ii,jj) > 0.5 )
                   if ( use_box ) then
                      if (subblk(ii,jj) >= QC( x0+ii, y0+jj, ip )) then
                         AXC( x0+ii, y0+jj, ip ) = subdis(ii,jj)
                         QC ( x0+ii, y0+jj, ip ) = subblk(ii,jj)
                         if ( lperp ) qa( x0+ii, y0+jj, ip ) = anglx(ipk)
                      end if
                   else
                      ! near-perpendicular incumbent: do not suppress its box.
                      ! Claim only my own crest cells, and only if taller --
                      ! at a genuine crossing the taller crest wins.
                      if ( lcrest .and. mxdis(ipk) >= QC( x0+ii, y0+jj, ip ) ) then
                         AXC( x0+ii, y0+jj, ip ) = subdis(ii,jj)
                         QC ( x0+ii, y0+jj, ip ) = subblk(ii,jj)
                         qa ( x0+ii, y0+jj, ip ) = anglx(ipk)
                      end if
                   end if
                 endif
             end do
             end do
#endif
             else
             ! allpixels reconstruction/reconcilaition
             !----------------------------------------
             do jj = -NSWx_lim,NSWx_lim
             do ii = -NSWx_lim,NSWx_lim
                ip = peaks(ipk)%ip
                x0 = INT( xspk(ipk) )
                y0 = INT( yspk(ipk) )
                if ( (x0+ii>=1-nhalo).and.(x0+ii<=ncube+nhalo).AND.(Y0+jj>=1-nhalo).and.(Y0+jj<=ncube+nhalo) ) then
                       if (subdis(ii,jj) >= AXC( x0+ii, y0+jj, ip ))  AXC( x0+ii, y0+jj, ip ) = subdis(ii,jj)
                 endif
             end do
             end do
             end if
          end if
      end do

     if ( allocated(qa) ) deallocate( qa )
     write(*,*) " finished paintridge2cube "
     
  end function paintridge2cube
 !==================================================================

 subroutine alloc_ridge_qs (npeaks , NSW )

  integer, intent(in) :: npeaks
  integer, intent(in) :: NSW
#ifdef DEBUGOUTPUT
  integer :: ipk_d
#endif

  allocate( xs(npeaks) )
  allocate( ys(npeaks) )
  ys=-999.
  xs=-999.

  allocate( bsvar(npeaks) )
  bsvar=0. !-999.

  allocate( mxvrx(npeaks) )
   mxvrx=0.
  allocate( mxvry(npeaks) )
   mxvry=0.
  allocate( mxdis(npeaks) )
   mxdis=0.
  allocate( mxdis_lfw(npeaks), hwdth_lfw(npeaks), &
            riseq_lfw(npeaks), fallq_lfw(npeaks) )          ! ++jtb Dec 20 2026
       mxdis_lfw=-9999._r8 ; hwdth_lfw=-9999._r8
       riseq_lfw=-9999._r8 ; fallq_lfw=-9999._r8
  allocate( mxds2(npeaks) )
   mxds2=0.
  allocate( anglx(npeaks) )
   anglx=-999.
  allocate( angll(npeaks) )
   angll=-999.
  allocate( aniso(npeaks) )
   aniso=0.
  allocate( anixy(npeaks) )
   anixy=0.
  allocate( mnslp(npeaks) )
   mnslp=0.
  allocate( xspk(npeaks) )
   xspk=0.
  allocate( yspk(npeaks) )
   yspk=0.
  allocate( xs01(npeaks) )
   xs01=0.
  allocate( ys01(npeaks) )
   ys01=0.
  allocate( niter_rdg(npeaks) )
   niter_rdg=0
  allocate( istop_rdg(npeaks) )
   istop_rdg=0
  allocate( xseed(npeaks) )
   xseed=0.
  allocate( yseed(npeaks) )
   yseed=0.
  allocate( mxdsp(npeaks) )
   mxdsp=0.
  allocate( mxds0(npeaks) )
   mxds0=0.
  allocate( mxds1(npeaks) )
   mxds1=0.
  allocate( hwdth(npeaks) )
   hwdth=0.
  allocate( npks(npeaks) )
   npks=0.
  allocate( nvls(npeaks) )
   nvls=0.
  allocate( sft0(npeaks) )
   sft0=0.
  allocate( sft1(npeaks) )
   sft1=0.
  allocate( vldps(npeaks) )
   vldps=0.
  allocate( pkhts(npeaks) )
   pkhts=0.
  allocate( rwvls(npeaks) )
   rwvls=0.
  allocate( rwpks(npeaks) )
   rwpks=0.
  allocate( uqrid(npeaks) )
   uqrid=-1
  allocate( riseq(npeaks) )
   riseq=-1.
  allocate( fallq(npeaks) )
   fallq=0.
  allocate( clngth(npeaks) )
   clngth=0.
  allocate( clngt2(npeaks) )
   clngt2=0.

          allocate( ALP0(npeaks))
            ALP0  = -9999.d+0
          allocate( BET0(npeaks))
            BET0  = -9999.d+0
          allocate( LON0(npeaks))
              LON0  = -9999.d+0
          allocate( LAT0(npeaks))
              LAT0  = -9999.d+0
          allocate( ALP1(npeaks))
            ALP1  = -9999.d+0
          allocate( BET1(npeaks))
            BET1  = -9999.d+0
          allocate( LON1(npeaks))
             LON1  = -9999.d+0
          allocate( LAT1(npeaks))
              LAT1  = -9999.d+0
          allocate( ALPC(npeaks))
              ALPC  = -9999.d+0
          allocate( BETC(npeaks))
              BETC  = -9999.d+0
          allocate( LONC(npeaks))
              LONC  = -9999.d+0
          allocate( LATC(npeaks))
              LATC  = -9999.d+0

  ! Set for original fixed NSW ridge-finding 
  !PSW = nsw
  ! Set for ridge-finding w/ det(g) dependent window
  PSW = NINT ( 3.*nsw / 2.)

  allocate( rdg_profiles( PSW+1, npeaks ) )
       rdg_profiles(:,:)=0.d+0
  allocate( crst_profiles( PSW+1, npeaks ) )
       crst_profiles(:,:)=0.d+0
  allocate( crst_silhous( PSW+1, npeaks ) )
       crst_silhous(:,:)=0.d+0
   allocate( MyPanel( npeaks ) )
       MyPanel = -1
   allocate( NSWx_diag( npeaks ) )
       NSWx_diag = -1


  allocate( UNIQID( npeaks ) )
       UNIQID(:)=-9999.d+0


  allocate( isoht(npeaks) )
   isoht=0.
  allocate( isowd(npeaks) )
   isowd=0.
  allocate( isobs(npeaks) )
   isobs=0.
  allocate( RefFac(npeaks) )
   RefFac=1.0
 
  ! ++jtb Dec 21 2026: 2*PSW+1 slots, for ANISO_ANA_3's refined node list
  allocate( hnodes_list( 2*PSW+1, npeaks ) )
       hnodes_list(:,:)=0.d+0
  allocate( xnodes_list( 2*PSW+1, npeaks ) )
       xnodes_list(:,:)=0
  allocate( nnodes_list( npeaks ) )
       nnodes_list(:)=0
  allocate( dcenter_list( npeaks ) )
       dcenter_list=-999

  allocate( xwedge_list( 3 , npeaks ) )
       xwedge_list(:,:)=0
  allocate( hwedge_list( 3 , npeaks ) )
       hwedge_list(:,:)=0
  ! ++jtb Nov 21 2026: lowest-foot wedge (ANISO_ANA_3)
  allocate( xwedge3_list( 3 , npeaks ), hwedge3_list( 3 , npeaks ), feet3_info( 5 , npeaks ) )
       xwedge3_list(:,:)=0
       hwedge3_list(:,:)=0
       feet3_info(:,:)=0


  allocate( rdg_profiles_x( 2*PSW+1, npeaks ) )
       rdg_profiles_x(:,:)=0.d+0
  allocate( hnodes_x( 2*PSW+1, npeaks ) )
       hnodes_x(:,:)=0.d+0
  allocate( hnodes_o( 2*PSW+1, npeaks ) )
       hnodes_o(:,:)=0.d+0
  allocate( hwedge_x( 2*PSW+1, npeaks ) )
       hwedge_x(:,:)=0.d+0
  allocate( hwedge_o( 2*PSW+1, npeaks ) )
       hwedge_o(:,:)=0.d+0




#ifdef DEBUGOUTPUT
  !--- select the peaks whose analysis windows will be retained ---
  allocate( idiag_of(npeaks) )
  idiag_of = 0
  ndiag    = 0
  do ipk_d = 1, npeaks
     if ( peaks(ipk_d)%ip == idiag_panel                              .and. &
          peaks(ipk_d)%i  >= idiag_i0 .and. peaks(ipk_d)%i <= idiag_i1 .and. &
          peaks(ipk_d)%j  >= idiag_j0 .and. peaks(ipk_d)%j <= idiag_j1 ) then
        ndiag            = ndiag + 1
        idiag_of(ipk_d)  = ndiag
     end if
  end do
  allocate( idiag_list( MAX(ndiag,1) ) )
  idiag_list = -1
  do ipk_d = 1, npeaks
     if ( idiag_of(ipk_d) > 0 ) idiag_list( idiag_of(ipk_d) ) = ipk_d
  end do

  write(*,*) " "
  write(*,*) " DEBUGOUTPUT: retaining analysis windows for ",ndiag," of ",npeaks," peaks"
  write(*,*) "    panel ",idiag_panel,"   i ",idiag_i0,":",idiag_i1, &
             "   j ",idiag_j0,":",idiag_j1
  write(*,*) "    window ",2*PSW+1,"x",2*PSW+1,"   memory ", &
             2.0*((2.0*PSW+1.0)**2)*ndiag*8.0/(1024.0**3)," GB"
  write(*,*) " "

  allocate( rt_diag( 2*PSW+1, 2*PSW+1, MAX(ndiag,1) ) )
       rt_diag(:,:,:)=0.d+0
  allocate( suba_diag( 2*PSW+1, 2*PSW+1, MAX(ndiag,1) ) )
       suba_diag(:,:,:)=0.d+0
#endif

end subroutine alloc_ridge_qs

!==================================================================



!==================================================================
! Reorder the first n entries of row i of a per-tile array according
! to the permutation iperm, i.e. new(:,k) = old(:,iperm(k)).
!
! Entries beyond n are untouched, so -9999 fills stay where they are.
! The second dimension of `a` only has to be at least n; MyObject,
! WtObject and LnObject are dimensioned nalloc rather than maxtiles
! and are handled correctly for that reason.
!==================================================================
  subroutine permute_row_r8( a, i, n, iperm )
    real(r8), intent(inout) :: a(:,:)
    integer,  intent(in)    :: i, n, iperm(:)
    real(r8) :: tmp(n)
    tmp        = a(i,1:n)
    a(i,1:n)   = tmp(iperm(1:n))
  end subroutine permute_row_r8

!==================================================================
  subroutine permute_row_i4( a, i, n, iperm )
    integer, intent(inout) :: a(:,:)
    integer, intent(in)    :: i, n, iperm(:)
    integer :: tmp(n)
    tmp        = a(i,1:n)
    a(i,1:n)   = tmp(iperm(1:n))
  end subroutine permute_row_i4

!==================================================================

end module ridge_ana
