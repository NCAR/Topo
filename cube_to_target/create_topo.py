#!/usr/bin/env python
import os
import sys
import math
import shutil
import subprocess
import glob
import argparse
import yaml

def parse_arguments():
    parser = argparse.ArgumentParser(description="Generate topo cases.")
    parser.add_argument("--ogrid", type=str, help="Output grid, e.g., ne30pg3")
    parser.add_argument("--smoothing_scale", type=int, help="Smoothing scale")
    parser.add_argument("--ridge_window_ratio", type=float, default=None,
                        help="Scale factor on the ridge-analysis window half-width (default 1.0)")
    parser.add_argument("--ridge_iter", type=int, default=None,
                        help="Max passes of the per-peak ridge analysis, re-centred on the "
                             "crest each pass (default 1 = single pass, as before)")
    parser.add_argument("--wedge_method", type=int, default=None,
                        help="3-point wedge: 1 = original node-based search, "
                             "2 = rms_wedge (default)")
    parser.add_argument("--gauss_scales", type=str, default=None,
                        help="Comma-separated Gaussian widths in km, e.g. 6,7.5,9,12,18,25,37,50,75: "
                             "index-space ridge-scale analysis of terr_dev, written to the "
                             "topo_smooth file (gauss_scale, gauss_strength, gauss_angle). Omit to disable.")
    parser.add_argument("--gauss_smooth", type=int, default=None,
                        help="Box width in cells for the log-mean smoothing of "
                             "gauss_scale_km (default 5, i.e. 5x5). 0, 1 or 2 "
                             "turn the smoothing off; even values are rounded "
                             "up to stay centred.")
    parser.add_argument("--coarse_seed_scale", type=float, default=None,
                        help="Gaussian sigma in km used to blur terr_dev "
                             "BEFORE the seed search, so seeds land on broad "
                             "ridge crests rather than on individual summits. "
                             "The ridge analysis itself still runs on the raw "
                             "terr_dev, so wedge heights are unaffected. "
                             "0 (default) = off. Tag '_Cs##'.")
    parser.add_argument("--coarse_seed_block", type=int, default=None,
                        help="Seed block size in cells, overriding "
                             "MAX(4,NINT(nsw/8)) (= 5 at nsw=42). Seed "
                             "spacing should scale with coarse_seed_scale or "
                             "many seeds land on the same broad ridge. "
                             "0 (default) = off. Tag '_Cb##'.")
    parser.add_argument("--sigma_floor", type=float, default=None,
                        help="Floor in km on the gauss_scale that sizes the "
                             "adaptive window, so nswx comes from "
                             "MAX(sigma, sigma_floor). Lets a seed on a "
                             "small-scale summit still be analysed with a "
                             "window wide enough to see the range. "
                             "0 (default) = off. Tag '_Sm##'.")
    parser.add_argument("--geoloc_smooth", type=float, default=None,
                        help="Gaussian blur, in km, applied to terr_dev to "
                             "build geoloc_topo_dev: the field that decides "
                             "WHERE ridgelets are, which way they point, and "
                             "how big every window is (the seed search, "
                             "gauss_scale_km, ANISO_ANA and ANISO_ANA_2). The "
                             "SHAPE analysis -- ANISO_ANA_3 and the "
                             "lowest-foot wedge, hence mxdis/hwdth/riseq/"
                             "fallq -- always stays on raw terr_dev. Cannot "
                             "be combined with --coarse_seed_scale, which "
                             "this subsumes. 0 (default) = off, geoloc = "
                             "shape, bit-for-bit. Tag '_Gd##'.")
    parser.add_argument("--ridge_iter_min", type=int, default=None,
                        help="Minimum passes of the ridge_iter loop before the "
                             "convergence exits may fire, so every ridgelet "
                             "gets at least this many. One pass already "
                             "contains a shift and a re-centre, so ~90%% exit "
                             "after a single pass; forcing 2 tests whether "
                             "that answer is a fixed point or just where the "
                             "loop stopped. The panel-edge exit and the "
                             "ridge_iter cap still fire. Must not exceed "
                             "ridge_iter. 1 (default) = off. Tag '_Im##'.")
    parser.add_argument("--lfw_crest", action="store_true", default=False,
                        help="Recompute aniso and clngth in ANISO_ANA_3 over "
                             "the lowest-foot wedge's span, using the same "
                             "formulae ridgescales uses (aniso = var/rotvar, "
                             "clngth = min(nswy+1, aniso*(nswy+1))), so they "
                             "describe the same terrain as mxdis/hwdth. The "
                             "crest PROFILES are rebuilt from the wedge3 span "
                             "regardless; this flag adds the two scalars. "
                             "clngth sets the crest-competition claim box "
                             "length and mxdis*aniso the dedup ranking, so "
                             "this is NOT bit-for-bit. Off by default. "
                             "Tag '_Lc1'.")
    parser.add_argument("--lfw_shapes", action="store_true", default=False,
                        help="Take mxdis, hwdth, riseq and fallq from the "
                             "lowest-foot wedge in ANISO_ANA_3 instead of "
                             "ANISO_ANA_2's wedge, by the same formulae, so "
                             "the list, the painting and the tiles all "
                             "describe one wedge. riseq/fallq are only "
                             "reported, but mxdis and hwdth set the crest "
                             "competition's claim box value and width, and "
                             "the dedup ranking and validity filters, so this "
                             "changes results broadly. Needs "
                             "profile_extend > 1. NOT bit-for-bit. Off by "
                             "default. Tag '_Ls1'.")
    parser.add_argument("--lfw_relocate", action="store_true", default=False,
                        help="Move each ridgelet's (xspk,yspk) onto the apex "
                             "of its lowest-foot wedge in ANISO_ANA_3, using "
                             "ridgeshift's convention. ANISO_ANA/ANISO_ANA_2 "
                             "set the geolocation; this is a one-cell-class "
                             "touch-up on top (about 35%% of ridgelets move, "
                             "mostly by one cell). Moves that are not a local "
                             "max of the raw profile, or that would go "
                             "downhill, are held back. Needs "
                             "profile_extend > 1. Changes the crest "
                             "competition, so NOT bit-for-bit. Off by "
                             "default. Tag '_Lr1'.")
    parser.add_argument("--ridge_pshift_tol", type=float, default=None,
                        help="Convergence tolerance on pshift, in cube cells. "
                             "With this > 0 the ridge_iter loop continues "
                             "while the final profile's peak is further than "
                             "this from the crest line, instead of exiting "
                             "when the centre stops moving. ridge_iter stays "
                             "the hard cap. Use 2.0 or more -- 1.0 chases "
                             "quantisation noise. 0 (default) = off. "
                             "Tag '_Pt##'.")
    parser.add_argument("--crest_perp_angle", type=float, default=None,
                        help="Orientation tolerance in degrees for the crest "
                             "competition in paintridge2cube. When an "
                             "incumbent's ridge axis differs by MORE than "
                             "this, the newcomer does not suppress its box; "
                             "it claims only its own crest cells, and only "
                             "where taller, so a genuine crossing is won by "
                             "the taller crest. 90 (default) = off, the "
                             "behaviour before Nov 2026. Tag '_Cp##'.")
    parser.add_argument("--wedge_search", type=float, default=None,
                        help="Lowest-foot search window in ANISO_ANA_3, as a "
                             "multiple of the ridgelet's own analysis window "
                             "nswx (default 1.0). Nodes further than "
                             "wedge_search*nswx from the crest are dropped, "
                             "and the window edges are used as feet if a side "
                             "has no node of its own. <=0 restores the "
                             "unrestricted search over the whole extended "
                             "profile. Tag '_Ws##'.")
    parser.add_argument("--profile_extend", type=float, default=None,
                        help="ANISO_ANA_3 touch-up pass: how far in x the "
                             "re-centred diagnostic profile reaches, as a "
                             "multiple of the analysis window (default 2.0, "
                             "capped at PSW). <=1 skips the pass. Diagnostic "
                             "only: writes rdg_profiles_x / the 'profi' field.")
    parser.add_argument("--ynudge", type=float, default=None,
                        help="Damping on the along-crest shift in ridgescales. "
                             "1.0 (default) jumps straight to the crest centroid, "
                             "<1 approaches it over several passes, 0 disables the "
                             "shift entirely. Must be in [0,1].")
    parser.add_argument("--adaptive_window", type=str, default=None,
                        help="Adaptive ridge window: nswx = c*sigma/dx clamped to [4, nsw]. One c "
                             "(e.g. 5) or one per ridge_iter pass (e.g. 5,4). Needs --gauss_scales. "
                             "Omit for the fixed window.")
    parser.add_argument("--fine_smoothing_scale", type=float, default=None,
                        help="Band-pass: additionally low-pass terr_dev at this scale in km. "
                             "Must be < smoothing_scale. Omit to disable.")
    parser.add_argument("--tag", type=str, help="Tag for case identification")
    parser.add_argument("--config", type=str, default="create_topo.yaml", help="Path to YAML configuration file (default: create_topo.yaml)")
    parser.add_argument("--clean_case", action="store_true", help="Delete existing case directory if it exists")
    parser.add_argument("--setup_only", action="store_true",
                        help="Stage the case directory and stop: no compile, no run. "
                             "Use when the sources are to be edited in the case before building.")
    return parser.parse_args()

def load_config(config_path):
    with open(config_path, 'r') as file:
        return yaml.safe_load(file)

def ridge_window_tag(ridge_window_ratio):
    """
    Build the '_Rw###' name fragment. ++jtb Dec 18 2026: ALWAYS emitted, so
    the default 1.0 now shows as '_Rw100'. Runs before this date have no
    '_Rw' fragment when the ratio was 1.0.

    This must stay byte-identical to the tag cube_to_target.F90 appends to
    the output file name:

        if (lfind_ridges) then
           write( str, "('_Rw',i0.3)" ) NINT(100.0_r8*ridge_window_ratio)

    Note floor(x+0.5) rather than round(): Python's round() is banker's
    rounding (round(12.5) == 12) while Fortran NINT rounds half away from
    zero (NINT(12.5) == 13). They differ on exact halves, e.g. a ratio of
    0.125, which would otherwise put the case directory and the netCDF file
    name out of step.
    """
    r = 1.0 if ridge_window_ratio is None else float(ridge_window_ratio)
    return f"_Rw{int(math.floor(100.0 * r + 0.5)):03d}"

def ridge_iter_tag(ridge_iter):
    """
    Build the '_It##' name fragment for ridge_iter > 1, or '' for the default
    single pass. Must stay identical to the tag cube_to_target.F90 appends:

        if (lfind_ridges.and.ridge_iter>1) then
           write( str, "('_It',i0.2)" ) ridge_iter
    """
    if ridge_iter is None or ridge_iter <= 1:
        return ""
    return f"_It{int(ridge_iter):02d}"

def wedge_method_tag(wedge_method):
    """
    Build the '_Wm#' name fragment for a non-default wedge method, or '' for
    the default rms_wedge (2). Must stay identical to cube_to_target.F90:

        if (lfind_ridges.and.wedge_method/=2) then
           write( str, "('_Wm',i0)" ) wedge_method
    """
    if wedge_method is None or wedge_method == 2:
        return ""
    return f"_Wm{int(wedge_method)}"

def gauss_smooth_tag(gauss_smooth):
    """
    '_Gs##' holding the box width. Always emitted, so a case name
    records what it used rather than only flagging a non-default. Must stay
    byte-identical to the tag cube_to_target.F90 appends:

        if (lfind_ridges.and.gauss_scale_smooth_cells/=5) then
           write( str, "('_Gs',i0.2)" ) gauss_scale_smooth_cells
    """
    g = 5 if gauss_smooth is None else int(gauss_smooth)
    return f"_Gs{g:02d}"

def coarse_seed_tags(coarse_seed_scale, coarse_seed_block, sigma_floor):
    """
    '_Cs##', '_Cb##', '_Sm##' -- emitted only when active, so default runs
    keep their existing names. Must stay byte-identical to cube_to_target.F90:

        write( str, "('_Cs',i0.2)" ) NINT( coarse_seed_scale )
        write( str, "('_Cb',i0.2)" ) coarse_seed_block
        write( str, "('_Sm',i0.2)" ) NINT( sigma_floor )
    """
    t = ""
    if coarse_seed_scale is not None and coarse_seed_scale > 0.0:
        t += f"_Cs{int(math.floor(float(coarse_seed_scale) + 0.5)):02d}"
    if coarse_seed_block is not None and int(coarse_seed_block) > 0:
        t += f"_Cb{int(coarse_seed_block):02d}"
    if sigma_floor is not None and sigma_floor > 0.0:
        t += f"_Sm{int(math.floor(float(sigma_floor) + 0.5)):02d}"
    return t

def geoloc_smooth_tag(geoloc_smooth):
    """
    '_Gd##' when on, nothing when off. Must stay byte-identical to the tag
    cube_to_target.F90 appends:

        write( str, "('_Gd',i0.2)" ) NINT( geoloc_smooth )
    """
    if geoloc_smooth is None or float(geoloc_smooth) <= 0.0:
        return ""
    return f"_Gd{int(math.floor(float(geoloc_smooth) + 0.5)):02d}"

def ridge_iter_min_tag(ridge_iter_min):
    """'_Im##' when >1, nothing when 1 or unset. Must match cube_to_target.F90."""
    if ridge_iter_min is None or int(ridge_iter_min) <= 1:
        return ""
    return f"_Im{int(ridge_iter_min):02d}"

def lfw_crest_tag(lfw_crest):
    """'_Lc1' when on, nothing when off. Must match cube_to_target.F90."""
    return "_Lc1" if lfw_crest else ""

def lfw_shapes_tag(lfw_shapes):
    """
    '_Ls1' when on, nothing when off, so default run names are unchanged.
    Must stay byte-identical to the tag cube_to_target.F90 appends.
    """
    return "_Ls1" if lfw_shapes else ""

def lfw_relocate_tag(lfw_relocate):
    """
    '_Lr1' when on, nothing when off, so default run names are unchanged.
    Must stay byte-identical to the tag cube_to_target.F90 appends.
    """
    return "_Lr1" if lfw_relocate else ""

PSHIFT_TOL_DEFAULT = 0.5      # must match ridge_pshift_tol in ridge_ana.F90

def pshift_tol_tag(ridge_pshift_tol):
    """
    '_Pt##' holding 10*ridge_pshift_tol. Always emitted. Must stay
    byte-identical to the tag cube_to_target.F90 appends:

        write( str, "('_Pt',i0.2)" ) NINT( 10.0_r8*MAX(ridge_pshift_tol,0.0_r8) )
    """
    # ++jtb Dec 22 2026: default 0.5, matching ridge_pshift_tol in ridge_ana.
    # Pt05 reaches |pshift|<=0.5 for 90.1% of ridgelets in 1.43 passes, where
    # Pt20 needed 3.02 forced passes to reach 87.9% (v317_e03 vs v317_e02).
    t = PSHIFT_TOL_DEFAULT if ridge_pshift_tol is None else max(float(ridge_pshift_tol), 0.0)
    return f"_Pt{int(math.floor(10.0 * t + 0.5)):02d}"

def crest_perp_tag(crest_perp_angle):
    """
    '_Cp##' holding NINT(crest_perp_angle). Always emitted. Must stay
    byte-identical to the tag cube_to_target.F90 appends:

        write( str, "('_Cp',i0.2)" ) NINT( crest_perp_angle )
    """
    a = 90.0 if crest_perp_angle is None else float(crest_perp_angle)
    return f"_Cp{int(math.floor(a + 0.5)):02d}"

def wedge_search_tag(wedge_search):
    """
    '_Ws##' holding 10*wedge_search. Always emitted. Must stay
    byte-identical to the tag cube_to_target.F90 appends:

        write( str, "('_Ws',i0.2)" ) NINT( 10.0_r8*MAX(wedge_search,0.0_r8) )
    """
    w = 1.0 if wedge_search is None else max(float(wedge_search), 0.0)
    return f"_Ws{int(math.floor(10.0 * w + 0.5)):02d}"

def profile_extend_tag(profile_extend):
    """
    '_Px##' holding 10*profile_extend. Always emitted. Must stay
    byte-identical to the tag cube_to_target.F90 appends:

        if (lfind_ridges.and.ABS(profile_extend-2.0_r8)>1.0e-6_r8) then
           write( str, "('_Px',i0.2)" ) NINT( 10.0_r8*profile_extend )
    """
    p = 2.0 if profile_extend is None else float(profile_extend)
    return f"_Px{int(math.floor(10.0 * p + 0.5)):02d}"

def ynudge_tag(ynudge):
    """
    Build the '_Yn##' case-name fragment holding 10*ynudge. Always emitted,
    so 1.0 gives '_Yn10' (the original undamped shift).

    Must stay byte-identical to the tag cube_to_target.F90 appends:

        if (lfind_ridges.and.ABS(ynudge_param-1.0_r8)>1.0e-6_r8) then
           write( str, "('_Yn',i0.2)" ) NINT( 10.0_r8*ynudge_param )

    floor(x+0.5) rather than round(), for the same banker's-rounding reason as
    ridge_window_tag: Fortran NINT rounds half away from zero.
    """
    y = 1.0 if ynudge is None else float(ynudge)
    return f"_Yn{int(math.floor(10.0 * y + 0.5)):02d}"

def adaptive_window_tag(adaptive_window):
    """
    '_Aw' + NINT(10*c) for each c joined by '-', e.g. '_Aw50' or '_Aw50-40';
    '' when off. Must match cube_to_target.F90 (NINT = floor(x+0.5) here).
    """
    if not adaptive_window:
        return ""
    cs = [float(c) for c in str(adaptive_window).split(",") if c.strip()]
    if not cs or cs[0] <= 0:
        return ""
    return "_Aw" + "-".join(f"{int(math.floor(10.0*c + 0.5)):02d}" for c in cs)

def fine_smoothing_tag(fine_smoothing_scale):
    """
    Build the '_Sfi##' case-name fragment for band-pass smoothing, or '' when
    band-pass is off.

    Formatted to match the existing '_Sco##' fragment, which uses the bare
    value with no zero padding. A whole number renders as an integer
    (25.0 -> '_Sfi25'); a fractional scale uses 'p' for the decimal point
    (12.5 -> '_Sfi12p5') to keep the directory name free of dots.
    """
    if fine_smoothing_scale is None or fine_smoothing_scale <= 0:
        return ""
    if float(fine_smoothing_scale).is_integer():
        return f"_Sfi{int(fine_smoothing_scale)}"
    return f"_Sfi{fine_smoothing_scale:g}".replace(".", "p")

def clean_case_directory(case_dir):
    if os.path.exists(case_dir):
        print(f"Cleaning existing case directory: {case_dir}")
        shutil.rmtree(case_dir)

def gridInfo(grid):
    # Default values
    scrip = None
    scrip_gll = None
    yfac = None

    base_path = "/glade/work/juliob/GridFiles/Scrip/"

    # Conditional logic for all grids
    if grid == "geos_fv_c48":
        scrip = f"{base_path}PE48x288-CF.nc4"
    elif grid == "geos_fv_c90":
        scrip = f"{base_path}PE90x540-CF.nc4"
    elif grid == "geos_fv_c180":
        scrip = f"{base_path}PE180x1080-CF.nc4"
    elif grid == "geos_fv_c360":
        scrip = f"{base_path}PE360x2160-CF.nc4"
    elif grid == "geos_fv_c720":
        scrip = f"{base_path}PE720x4320-CF.nc4"
    elif grid == "geos_fv_c1440":
        scrip = f"{base_path}PE1440x8640-CF.nc4"
    elif grid == "fv0.9x1.25" or grid == "scam" or grid == "fv1x1":
        scrip = f"{base_path}fv0.9x1.25.nc"
    elif grid == "ne120pg3":
        scrip = f"{base_path}ne120pg3_scrip_170628.nc"
        scrip_gll = f"{base_path}ne120np4_pentagons_100310.nc"
    elif grid == "ne240pg3":
        scrip = f"{base_path}ne240pg3_scrip_170628.nc"
        scrip_gll = f"{base_path}ne240np4_091227_pentagons.nc"
    elif grid == "ne30pg3":
        scrip = f"{base_path}ne30pg3.nc"
        scrip_gll = f"{base_path}ne30np4_091226_pentagons.nc"
    elif grid == "Arctic":
        scrip = f"{base_path}ne0ARCTICne30x4_np4_SCRIP.nc"
        yfac = "4"
    elif grid == "POLARRES":
        scrip = f"{base_path}POLARRES_ne30x4_np4_SCRIP.nc"
        yfac = "4"
    elif grid == "HMA":
        scrip = f"{base_path}HMACUBIT_ne30x16_np4_SCRIP.nc"
    else:
        raise ValueError(f"Unrecognized grid: {grid}")

    # Return results as a dictionary
    Res = {
        "scrip": scrip,
        "scrip_gll": scrip_gll,
        "yfac": yfac
                    }

    return Res

def create_command(ogrid=None, cstopo=None, smoothing_scale=None, scrip=None, scrip_gll=None, yfac=None , development_diags=False, ridge_window_ratio=None, fine_smoothing_scale=None, ridge_iter=None, wedge_method=None, gauss_scales=None, adaptive_window=None, ynudge=None, profile_extend=None, gauss_smooth=None, wedge_search=None, crest_perp_angle=None, ridge_pshift_tol=None,
                    coarse_seed_scale=None, coarse_seed_block=None, sigma_floor=None, lfw_relocate=False, lfw_shapes=False, lfw_crest=False, ridge_iter_min=None, geoloc_smooth=None ):
    """
    Creates a command for subprocess.run, in this list form:
      Note:
     Currently hardwired greenland antarctic sgh30 fac of 2.5
    
    command = [
        "./cube_to_target",
        f"--grid_descriptor_file={scrip}",
        f"--intermediate_cs_name={cstopo}",
        f"--output_grid={ogrid}",
        f"--smoothing_scale={smoothing_scale}",
        f"--fine_radius=0",
        "-u", "juliob@ucar.edu",
        "-q", "output/",
        "-z"
         ]
    """
    #----------------------------------------------------
    # Some of these 'optional' arguments are not really
    # optional - ogrid, cstopo, scrip and smoothing_scale.
    # Sorry.
    #-----------------------------------------------------
    command = [  "./cube_to_target" ]
    #------------------------------------------------------------
    # We are to rely on Python's 'truthy' vs 'falsy' idea below,
    # to decide whether an input is 'provided'. If this doesn't 
    # work can always go to 'if var is not None:'
    #------------------------------------------------------------
    if scrip: 
        command.append(f"--grid_descriptor_file={scrip}")
    else:
        raise ValueError("scrip file is required but was not provided.")
    if scrip_gll: 
        command.append(f"--grid_descriptor_file_gll={scrip_gll}")
    if cstopo: 
        command.append(f"--intermediate_cs_name={cstopo}")
    else:
        raise ValueError("intermediate cubed sphere topo file is required but was not provided.")
    if ogrid: 
        command.append(f"--output_grid={ogrid}")
    else:
        raise ValueError("destination grid is required but was not provided.")
    if smoothing_scale: 
        command.append(f"--smoothing_scale={smoothing_scale}")
    else:
        raise ValueError("smoothing scale is required but was not provided.")

    command.append(f"--fine_radius=0")

    #------------------------------------------------------------
    # Ridge-analysis window scale factor. Note this one is tested
    # with 'is not None' rather than truthiness: 0.0 is falsy, and
    # we want an explicit 0 to reach the validation below instead
    # of being silently dropped.
    #------------------------------------------------------------
    if ridge_window_ratio is not None:
        if ridge_window_ratio <= 0:
            raise ValueError(f"ridge_window_ratio must be > 0, got {ridge_window_ratio}")
        command.append(f"--ridge_window_ratio={ridge_window_ratio}")

    #------------------------------------------------------------
    # Ridge iteration. Passed only when > 1, so a default run has
    # exactly the same command line (and output) as before.
    #------------------------------------------------------------
    if ridge_iter is not None:
        if ridge_iter < 1:
            raise ValueError(f"ridge_iter must be >= 1, got {ridge_iter}")
        if ridge_iter > 1:
            command.append(f"--ridge_iter={ridge_iter}")

    #------------------------------------------------------------
    # 3-point wedge method. Passed only when not the default (2).
    #------------------------------------------------------------
    if wedge_method is not None:
        if wedge_method not in (1, 2):
            raise ValueError(f"wedge_method must be 1 or 2, got {wedge_method}")
        if wedge_method != 2:
            command.append(f"--wedge_method={wedge_method}")

    #------------------------------------------------------------
    # Index-space Gaussian ridge-scale analysis. Only adds fields
    # to the topo_smooth file, so no case-name tag.
    #------------------------------------------------------------
    if gauss_scales:
        command.append(f"--gauss_scales={gauss_scales}")

    #------------------------------------------------------------
    # Adaptive ridge window (needs gauss_scales).
    #------------------------------------------------------------
    if gauss_smooth is not None:
        if gauss_smooth < 0:
            raise ValueError(
                f"gauss_smooth must be >= 0, got {gauss_smooth}")
        if int(gauss_smooth) != 5:
            command.append(f"--gauss_smooth={int(gauss_smooth)}")

    if coarse_seed_scale is not None and coarse_seed_scale > 0.0:
        command.append(f"--coarse_seed_scale={coarse_seed_scale}")
    if coarse_seed_block is not None and int(coarse_seed_block) > 0:
        command.append(f"--coarse_seed_block={int(coarse_seed_block)}")
    if sigma_floor is not None and sigma_floor > 0.0:
        command.append(f"--sigma_floor={sigma_floor}")
    # Always passed explicitly, so the _Pt tag and the binary can never disagree.
    tol = PSHIFT_TOL_DEFAULT if ridge_pshift_tol is None else ridge_pshift_tol
    if tol > 0.0:
        command.append(f"--ridge_pshift_tol={tol}")
    if lfw_relocate:
        command.append("--lfw_relocate")
    if lfw_shapes:
        command.append("--lfw_shapes")
    if lfw_crest:
        command.append("--lfw_crest")
    if ridge_iter_min is not None and int(ridge_iter_min) > 1:
        command.append(f"--ridge_iter_min={int(ridge_iter_min)}")
    if geoloc_smooth is not None and float(geoloc_smooth) > 0.0:
        command.append(f"--geoloc_smooth={geoloc_smooth}")
    if crest_perp_angle is not None and abs(crest_perp_angle - 90.0) > 1.0e-6:
        if not (0.0 <= crest_perp_angle <= 90.0):
            raise ValueError(
                f"crest_perp_angle must be in [0,90] degrees, got {crest_perp_angle}")
        command.append(f"--crest_perp_angle={crest_perp_angle}")
    if wedge_search is not None and abs(wedge_search - 1.0) > 1.0e-6:
        command.append(f"--wedge_search={wedge_search}")
    if profile_extend is not None:
        if 0.0 < profile_extend < 1.0:
            raise ValueError(
                f"profile_extend must be >= 1 (or <= 0 to disable), got {profile_extend}")
        if abs(profile_extend - 2.0) > 1.0e-6:
            command.append(f"--profile_extend={profile_extend}")

    if ynudge is not None:
        if not (0.0 <= ynudge <= 1.0):
            raise ValueError(f"ynudge must be in [0,1], got {ynudge}")
        if abs(ynudge - 1.0) > 1.0e-6:
            command.append(f"--ynudge={ynudge}")

    if adaptive_window:
        if not gauss_scales:
            raise ValueError("adaptive_window needs gauss_scales")
        command.append(f"--adaptive_window={adaptive_window}")

    #------------------------------------------------------------
    # Band-pass fine smoothing scale (km). Omitted entirely when not
    # requested, so cube_to_target skips the band-pass.
    #------------------------------------------------------------
    if fine_smoothing_scale is not None and fine_smoothing_scale > 0:
        if smoothing_scale is not None and fine_smoothing_scale >= smoothing_scale:
            raise ValueError(
                f"fine_smoothing_scale ({fine_smoothing_scale}) must be < "
                f"smoothing_scale ({smoothing_scale})")
        command.append(f"--fine_smoothing_scale={fine_smoothing_scale}")

    # Hard wired for now -
    #command.append(f"--smooth_topo_file=/glade/work/juliob/Topo/NCARTopoJTB/cases/ne30pg3_Sco100_small_rdgs/output/topo_smooth_gmted2010_modis_bedmachine_nc3000_Co060.nc")
    # Hard wired for now -
    command.append(f"--ridge2tiles")
    # Hard wired for now --greenlndantarcsgh30_fac
    command.append(f"--greenlndantarcsgh30_fac=2.5")

    if yfac: 
        command.append(f"--rrfac_max={yfac}")

    command.append(f"-u juliob@ucar.edu")
    command.append(f"-q output")

    if development_diags==True: 
        command.append(f"-z")

    print("created command line", flush=True)
    print( command, flush=True )
    
    return command

def main():

    # Parse command-line arguments
    args = parse_arguments()

    # Load settings from YAML if the file exists
    config = {}
    try:
        config = load_config(args.config)
    except FileNotFoundError:
        print(f"Configuration file '{args.config}' not found. Using defaults where applicable.")

    # Override YAML settings with explicit command-line arguments
    ogrid = args.ogrid or config.get("ogrid")
    smoothing_scale = args.smoothing_scale or config.get("smoothing_scale")
    tag = args.tag or config.get("tag")
    #----------------------------------------------------------------
    # 'is not None' rather than 'or' here: a YAML/CLI value of 0.0 is
    # falsy and would otherwise be silently replaced by the default.
    #----------------------------------------------------------------
    if args.ridge_window_ratio is not None:
        ridge_window_ratio = args.ridge_window_ratio
    else:
        ridge_window_ratio = config.get("ridge_window_ratio", 1.0)
    if args.ridge_iter is not None:
        ridge_iter = args.ridge_iter
    else:
        ridge_iter = config.get("ridge_iter", 1)
    if args.wedge_method is not None:
        wedge_method = args.wedge_method
    else:
        wedge_method = config.get("wedge_method", 2)
    if args.gauss_scales is not None:
        gauss_scales = args.gauss_scales
    else:
        gauss_scales = config.get("gauss_scales", None)
    if isinstance(gauss_scales, (list, tuple)):             # YAML list -> "6,7.5,9"
        gauss_scales = ",".join(f"{float(s):g}" for s in gauss_scales)
    if gauss_scales is not None:
        gauss_scales = str(gauss_scales).replace(" ", "")
    if args.gauss_smooth is not None:
        gauss_smooth = args.gauss_smooth
    else:
        gauss_smooth = config.get("gauss_smooth", None)

    coarse_seed_scale = (args.coarse_seed_scale if args.coarse_seed_scale is not None
                         else config.get("coarse_seed_scale", None))
    coarse_seed_block = (args.coarse_seed_block if args.coarse_seed_block is not None
                         else config.get("coarse_seed_block", None))
    sigma_floor       = (args.sigma_floor if args.sigma_floor is not None
                         else config.get("sigma_floor", None))
    lfw_relocate      = bool(args.lfw_relocate or config.get("lfw_relocate", False))
    lfw_shapes        = bool(args.lfw_shapes or config.get("lfw_shapes", False))
    lfw_crest         = bool(args.lfw_crest or config.get("lfw_crest", False))
    ridge_iter_min    = (args.ridge_iter_min if args.ridge_iter_min is not None
                         else config.get("ridge_iter_min", None))
    geoloc_smooth     = (args.geoloc_smooth if args.geoloc_smooth is not None
                         else config.get("geoloc_smooth", None))
    if args.ridge_pshift_tol is not None:
        ridge_pshift_tol = args.ridge_pshift_tol
    else:
        ridge_pshift_tol = config.get("ridge_pshift_tol", None)
    if args.crest_perp_angle is not None:
        crest_perp_angle = args.crest_perp_angle
    else:
        crest_perp_angle = config.get("crest_perp_angle", None)
    if args.wedge_search is not None:
        wedge_search = args.wedge_search
    else:
        wedge_search = config.get("wedge_search", None)
    if args.profile_extend is not None:
        profile_extend = args.profile_extend
    else:
        profile_extend = config.get("profile_extend", None)

    if args.ynudge is not None:
        ynudge = args.ynudge
    else:
        ynudge = config.get("ynudge", None)

    if args.adaptive_window is not None:
        adaptive_window = args.adaptive_window
    else:
        adaptive_window = config.get("adaptive_window", None)
    if isinstance(adaptive_window, (list, tuple)):          # YAML list -> "5,4"
        adaptive_window = ",".join(f"{float(c):g}" for c in adaptive_window)
    if adaptive_window is not None:
        adaptive_window = str(adaptive_window).replace(" ", "")
    if args.fine_smoothing_scale is not None:
        fine_smoothing_scale = args.fine_smoothing_scale
    else:
        fine_smoothing_scale = config.get("fine_smoothing_scale", None)
    #clean_case = args.clean_case or config.get("clean_case")
    clean_case = args.clean_case if args.clean_case else config.get("clean_case", False)
    setup_only = args.setup_only if args.setup_only else config.get("setup_only", False)

    # Ensure required arguments are set
    if not ogrid or not smoothing_scale or not tag:
        raise ValueError("Missing required arguments: ogrid, smoothing-scale, tag")

    print(f"Ogrid: {ogrid}")
    print(f"Smoothing Scale: {smoothing_scale}")
    print(f"Ridge Window Ratio: {ridge_window_ratio}")
    print(f"Ridge Iterations: {ridge_iter}")
    print(f"Wedge Method: {wedge_method}")
    print(f"Gaussian ridge scales (km): {gauss_scales if gauss_scales else 'off'}")
    print(f"Adaptive ridge window c: {adaptive_window if adaptive_window else 'off'}")
    print(f"Along-crest nudge: {ynudge if ynudge is not None else 1.0}")
    print(f"Profile extend (ANISO_ANA_3): {profile_extend if profile_extend is not None else 2.0}")
    print(f"Wedge search window (x nswx): {wedge_search if wedge_search is not None else 1.0}")
    print(f"Crest perp angle (deg, 90=off): {crest_perp_angle if crest_perp_angle is not None else 90.0}")
    print(f"pshift tol (cells, 0=off): {ridge_pshift_tol if ridge_pshift_tol is not None else 0.0}")
    print(f"coarse seed: scale {coarse_seed_scale} km, block {coarse_seed_block} cells, sigma_floor {sigma_floor} km")
    print(f"lfw_relocate (apex recentre): {lfw_relocate}")
    print(f"lfw_shapes (LFW mxdis/hwdth/riseq/fallq): {lfw_shapes}")
    print(f"lfw_crest (ANISO_ANA_3 aniso/clngth): {lfw_crest}")
    print(f"ridge_iter_min (passes, 1=off): {ridge_iter_min if ridge_iter_min is not None else 1}")
    print(f"geoloc_smooth (km, 0=off): {geoloc_smooth if geoloc_smooth is not None else 0.0}")
    print(f"gauss_scale smoothing box: {gauss_smooth if gauss_smooth is not None else 5}")
    print(f"Fine Smoothing Scale: {fine_smoothing_scale if fine_smoothing_scale else 'off'}")
    print(f"Tag: {tag}")
    print(f"Setup only: {setup_only}")

    #------------------------------------------------------------------
    # The _Rw tag matches the one cube_to_target.F90 puts on the netCDF
    # file name, so a sweep over ridge_window_ratio gets its own case
    # directory instead of recompiling over the previous run. At the
    # default ratio of 1.0 the tag is empty and case names are unchanged.
    #------------------------------------------------------------------
    case = f"{ogrid}_Sco{smoothing_scale}" f"{fine_smoothing_tag(fine_smoothing_scale)}" f"{ridge_window_tag(ridge_window_ratio)}{ridge_iter_tag(ridge_iter)}{adaptive_window_tag(adaptive_window)}{wedge_method_tag(wedge_method)}{ynudge_tag(ynudge)}{profile_extend_tag(profile_extend)}{gauss_smooth_tag(gauss_smooth)}{wedge_search_tag(wedge_search)}{crest_perp_tag(crest_perp_angle)}{pshift_tol_tag(ridge_pshift_tol)}{coarse_seed_tags(coarse_seed_scale, coarse_seed_block, sigma_floor)}{lfw_relocate_tag(lfw_relocate)}{lfw_shapes_tag(lfw_shapes)}{lfw_crest_tag(lfw_crest)}{geoloc_smooth_tag(geoloc_smooth)}{ridge_iter_min_tag(ridge_iter_min)}_{tag}"
    print(case)
    case_dir = os.path.join("..", "cases", case)

    # Clean the case directory if the flag is set
    if clean_case==True :
        clean_case_directory(case_dir)

    # Create directories
    os.makedirs(os.path.join(case_dir, "output", "raw"), exist_ok=True)
    os.makedirs(os.path.join(case_dir, "output", "clean"), exist_ok=True)

    # Copy files
    for file in ["Makefile", "machine_settings.make"]:
        shutil.copy(file, case_dir)
    shutil.copy(__file__, os.path.join(case_dir, "create_topo.py"))
    
    # Copy all .F90 files to the target directory
    f90_files = glob.glob("*.F90")  # This will match all .F90 files in the current directory
    for f90_file in f90_files:
        shutil.copy(f90_file, case_dir)

    # Move to case directory
    os.chdir(case_dir)

    #----------------------------------------------------------
    # Stop here if we were only asked to stage the case. The
    # directory now holds the sources, Makefile and machine
    # settings, but nothing has been compiled and cube_to_target
    # has not been run. Build it by hand with
    #    module load gcc ; gmake -f Makefile
    # Note git_version.F90 is generated by that Makefile rule,
    # so it is not present until the first build.
    #----------------------------------------------------------
    if setup_only==True :
        print(f"setup_only: case staged in {os.getcwd()}", flush=True)
        print("            not compiled, not run.", flush=True)
        return

    
    #----------------------------------------------------------
    # Load gcc and compile.  Note these command are glommed 
    # together because otherwise gcc's settting of FC=gfortran
    # is not passed to the make commands ...
    #----------------------------------------------------------
    command=f"module load gcc; gmake -f Makefile clean; gmake -f Makefile"
    result = subprocess.run(command, shell=True, executable="/bin/tcsh", capture_output=True, text=True)
    print(result.stdout)
    print(result.stderr)
    print("Return code:", result.returncode)

    #------------------------------------------------------------------------------------
    # Get information about destination grid 'ogrid' 
    #------------------------------------------------------------------------------------
    grid_info = gridInfo( ogrid )
    scrip = grid_info['scrip']
    scrip_gll = grid_info['scrip_gll']
    yfac = grid_info['yfac']
    
    #------------------------------------------------------------------------------------
    # Specify cubed-sphere 'intermediate' topography. Currently, code is configured 
    # to work with a 3000x3000x6 grid, which corresponds to a grid size of around 3km.
    # Clearly, this is a problem at k-scale resolutions.
    #------------------------------------------------------------------------------------
    cstopo = "/glade/work/juliob/Topo/CubeData/gmted2010_modis_bedmachine-ncube3000-220518.nc"

    cog = f"Co{int(smoothing_scale):03d}"
    smtopo = f"topo_smooth_gmted2010_bedmachine_nc3000_{cog}.nc"

    print("Here you are")
    print(f"Smoothing scale: {cog}")
    print(f"Smooth topo file: {smtopo}")

    # Create command line that runs cube_to_target
    command = create_command(ogrid=ogrid, 
                             cstopo=cstopo, 
                             smoothing_scale=smoothing_scale, 
                             scrip=scrip, 
                             scrip_gll=None,   #scrip_gll, 
                             yfac=yfac, 
                             development_diags=True,
                             ridge_window_ratio=ridge_window_ratio,
                             fine_smoothing_scale=fine_smoothing_scale,
                             ridge_iter=ridge_iter,
                             wedge_method=wedge_method,
                             gauss_scales=gauss_scales,
                             adaptive_window=adaptive_window,
                             ynudge=ynudge,
                             profile_extend=profile_extend,
                             wedge_search=wedge_search,
                             crest_perp_angle=crest_perp_angle,
                             ridge_pshift_tol=ridge_pshift_tol,
                             coarse_seed_scale=coarse_seed_scale,
                             coarse_seed_block=coarse_seed_block,
                             sigma_floor=sigma_floor,
                             lfw_relocate=lfw_relocate,
                             lfw_shapes=lfw_shapes,
                             lfw_crest=lfw_crest,
                             ridge_iter_min=ridge_iter_min,
                             geoloc_smooth=geoloc_smooth,
                             gauss_smooth=gauss_smooth )
        
    subprocess.run(command, check=True)
    #print( f" Did not run, but here is command \n {' '.join(command)}" )
    
if __name__ == "__main__":
    main()
