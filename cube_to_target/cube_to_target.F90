! #define idealized_test
!
!  DESCRIPTION:  Remap topo data from cubed-sphere grid to target grid using rigorous remapping
!                (Lauritzen, Nair and Ullrich, 2010, J. Comput. Phys.)
!
!  Author: Peter Hjort Lauritzen (pel@ucar.edu), AMP/CGD/NCAR 
!          Julio Bacmeister, AMP/CGD/NCAR 
!          Adam Herrington, AMP/CGD/NCAR
!
! ex: ./cube_to_target --help to get list of long and short option names.
!
program convterr
  use shr_kind_mod, only: r8 => shr_kind_r8
  use smooth_topo_cube_sph
  use ridge_ana
  use smooth_topo_cube_sph, only: geoloc_smooth   ! ++jtb Dec 22 2026
  use ridge_utils, only: wedge_method, ynudge_param
  use shared_vars
  use reconstruct
  use f90getopt
  use mask
  implicit none
#     include         <netcdf.inc>

  integer :: ncube                   !dimension of intermediate cubed-sphere grid
  
  integer :: alloc_error 
  !
  ! turn extra debugging on/off
  ! 
  logical :: ldbg=.false.
  real(r8):: wt
  integer :: ii,ip,jx,jy,jp,np,counti !counters,dimensions
  integer :: jmax_segments=-1,jall,jall_anticipated !overlap segments
  integer, parameter :: ngauss = 3               !quadrature for line integrals
  
  integer                              :: ntarget, ncorner, nrank, nlon, nlat               !target grid dimensions
  logical                              :: ltarget_latlon,lpole                              !if target grid lat-lon
  real(r8), allocatable, dimension(:)  :: rrfac_target,target_rrfac
  real(r8), allocatable, dimension(:,:):: target_corner_lon, target_corner_lat              !target grid coordinates
  real(r8), allocatable, dimension(:)  :: target_center_lon, target_center_lat, target_area, area_target !target grid coordinates
  
  real(r8), allocatable, dimension(:,:) :: weights_all                        !overlap weights
  integer , allocatable, dimension(:)   :: weights_lgr_index_all              !overlap index
  integer , allocatable, dimension(:,:) :: weights_eul_index_all              !overlap index
  integer :: ix,iy  , i
  !
  ! volume of topography
  !
  real(r8) :: vol_target, vol_target_un, area_target_total,vol_source,area_source,mea_source
  
  logical :: lphis_gll=.false.
  logical :: llandfrac=.false. !if landfrac is on the intermediate cubed-sphere file it will be mapped to target grid
  logical :: lzero_negative_peaks  = .TRUE.
  !
  ! for internal filtering
  !
  real(r8), allocatable, dimension(:,:) :: da, terr_2(:,:,:),rrfac(:,:,:)
  integer  :: nreconstruction
  real(r8) :: da_min_ncube, da_min_target ! used to compute jmax_segments
  real(r8) :: volterr, volterr_sm  
  !
  ! namelist variables
  !
  logical :: ldevelopment_diags    = .FALSE.
  logical :: lread_smooth_topofile = .FALSE.
  logical :: luse_prefilter        = .FALSE.
  logical :: lstop_after_smoothing = .FALSE.
  logical :: lrrfac_manipulation   = .FALSE.
  !
  ! Cubed sphere terr is band-pass filtered using circular kernels
  !                             *Radii* of smoothing circles
  integer :: ncube_sph_smooth_coarse = -1
  integer :: ncube_sph_smooth_fine   =  0
  !
  ! namelist variables for detection of sub-grid scale orientation
  ! i.e., "ridge finding"
  !
  logical :: lfind_ridges = .TRUE.
  !                             Ridge analysis takes place on
  !                             squares of 2*NW+1
  integer :: nwindow_halfwidth =  0
  !                             
  !                             for backwards compat with CESM2.0
  !                             Not used, 0 here for naming
  integer :: nridge_subsample = 0 !
  !
  !                             Scale factor applied to the default
  !                             ridge-analysis window half-width.
  !                             1.0 reproduces the historical setting.
  real(r8) :: ridge_window_ratio = 1.0_r8
  !
  logical :: lridgetiles = .FALSE.
  
  logical :: lregional_refinement = .FALSE. !set in read_target_grid if rrfac is on file
  integer :: rrfac_max = 1
  logical :: lread_pre_smoothtopo = .FALSE.      !use pre-smoothed (on intermediate cubed-sphere grid) topo file
  logical :: lwrite_rrfac_to_topo_file = .FALSE. !for debugging write rrfac on target grid to topo file
  logical :: linterp_phis = .FALSE.              !interpolate PHIS to grid center (instead of area average remapping; used for GLL grids)
  logical :: lsmoothing_over_ocean = .FALSE.      !default is that no smoothing is applied where landfrac=0; turn off
  logical :: ldistance_weighted_smoother = .FALSE.!use distance weighted smoother instead of Laplacian smoother

  real (r8):: nu_lap = -1
  !
  ! Band-pass: fine cutoff scale in km for the Laplacian smoother.
  ! <=0 disables. Must be smaller than smoothing_scale.
  !
  real (r8):: fine_smoothing_scale = -1
  real (r8):: nu_lap_fine = -1
  integer  :: smooth_phis_numcycle_fine = -1
  integer  :: smooth_phis_numcycle=-1
  real (r8):: smoothing_scale=0
  real (r8):: compute_sgh30_from_sgh_fac=-1
  real (r8):: greenlndantarcsgh30_fac=-1
  !
  INTEGER :: UNIT, ioptarg, nml_log
  
  INTEGER :: NSCL_f, NSCL_c, nhalo,nsw

  !++JTB
  integer :: iopt_ridge_seed = 2
  ! cube quantities for remapping
  real(r8), allocatable, dimension(:) :: uniqiC , uniqwC,  cwghtC, wedgoC
  real(r8), allocatable, dimension(:) :: anglxC,  anisoC,  hwdthC, clngtC, mxdisC
  real(r8), allocatable, dimension(:) :: riseqC,  fallqC,  mxvrxC, mxvryC, nodesC
  real(r8), allocatable, dimension(:) :: residHC, residIC
  integer,  allocatable, dimension(:) :: itrgtC
  !--JTB

  !
  ! namelist filenames
  !
  character(len=1024) :: grid_descriptor_fname,intermediate_cubed_sphere_fname,output_fname=''
  character(len=1024) :: grid_descriptor_fname_gll
  character(len=1024) :: output_grid='', ofile,smooth_topo_fname = '',str_dir='', greenland_str = ''
  character(len=1024) :: str_gauss = ''   ! ++jtb Nov 2026: --gauss_scales list
  character(len=1024) :: str_adapt = ''   ! ++jtb Nov 2026: --adaptive_window list
  integer             :: iadapt
  character(len=1024) :: rrfactor_fname, command_line_arguments, str, str_creator, str_source=''

  character(len=8)  :: date
  character(len=10) :: time


  type(option_s):: opts(46)
  !               
  !                     long name                   has     | short | specified    | required
  !                                                 argument| name  | command line | argument
  ! 
  opts(1 ) = option_s( "smoothing_scale"           ,.true.    , 'c'   ,.false.       ,.true.)
  opts(2 ) = option_s( "fine_radius"               ,.true.    , 'f'   ,.false.       ,.false.)!xxx remove
  opts(3 ) = option_s( "grid_descriptor_file"      ,.true.    , 'g'   ,.false.       ,.true.)
  opts(4 ) = option_s( "help"                      ,.false.   , 'h'   ,.false.       ,.false.)
  opts(5 ) = option_s( "intermediate_cs_name"      ,.true.    , 'i'   ,.false.       ,.true.)
  opts(6 ) = option_s( "output_grid"               ,.true.    , 'o'   ,.false.       ,.true.)
  opts(7 ) = option_s( "use_prefilter"             ,.false.   , 'p'   ,.false.       ,.false.)
  opts(8 ) = option_s( "no_ridges"                 ,.false.   , 'r'   ,.false.       ,.false.)
  opts(9)  = option_s( "stop_after_smooth"         ,.false.   , 'x'   ,.false.       ,.false.)
  opts(10) = option_s( "rrfac_max"                 ,.true.    , 'y'   ,.false.       ,.false.)
  opts(11) = option_s( "rrfac_manipulation"        ,.false.   , 'v'   ,.false.       ,.false.)
  opts(12) = option_s( "development_diags"         ,.false.   , 'z'   ,.false.       ,.false.)
  opts(13) = option_s( "ridge2tiles"               ,.false.   , '1'   ,.false.       ,.false.)
  opts(14) = option_s( "smooth_topo_file"          ,.true.    , 't'   ,.false.       ,.false.)
  opts(15) = option_s( "write_rrfac_to_topo_file"  ,.false.   , 'd'   ,.false.       ,.false.)
  opts(16) = option_s( "name_email_of_creator"     ,.true.    , 'u'   ,.false.       ,.true.)
  opts(17) = option_s( "source_data_identifier"    ,.true.    , 'n'   ,.false.       ,.false.)
  opts(18) = option_s( "output_data_directory"     ,.true.    , 'q'   ,.false.       ,.false.)
  opts(19) = option_s( "grid_descriptor_file_gll"  ,.true.    , 'a'   ,.false.       ,.false.)
  opts(20) = option_s( "interpolate_phis"          ,.false.   , 's'   ,.false.       ,.false.)
  opts(21) = option_s( "distance_weighted_smoother",.false.   , 'b'   ,.false.       ,.false.)
  opts(22) = option_s( "smooth_phis_numcycle"      ,.true.    , 'l'   ,.false.       ,.false.)
  opts(23) = option_s( "smoothing_over_ocean"      ,.false.   , 'm'   ,.false.       ,.false.)
  opts(24) = option_s( "jmax_segments"             ,.true.    , 'j'   ,.false.       ,.false.)
  opts(25) = option_s( "compute_sgh30_from_sgh_fac",.true.    , '3'   ,.false.       ,.false.)
  opts(26) = option_s( "greenlndantarcsgh30_fac"   ,.true.    , '4'   ,.false.       ,.false.)
  opts(27) = option_s( "ridge_window_ratio"        ,.true.    , 'w'   ,.false.       ,.false.)
  opts(28) = option_s( "fine_smoothing_scale"      ,.true.    , 'e'   ,.false.       ,.false.)
  opts(29) = option_s( "ridge_iter"                ,.true.    , 'k'   ,.false.       ,.false.)
  opts(30) = option_s( "wedge_method"              ,.true.    , '5'   ,.false.       ,.false.)
  opts(31) = option_s( "gauss_scales"              ,.true.    , '6'   ,.false.       ,.false.)
  opts(32) = option_s( "adaptive_window"           ,.true.    , '7'   ,.false.       ,.false.)
  opts(33) = option_s( "ynudge"                    ,.true.    , '8'   ,.false.       ,.false.)
  opts(34) = option_s( "profile_extend"            ,.true.    , '9'   ,.false.       ,.false.)
  opts(35) = option_s( "gauss_smooth"              ,.true.    , '0'   ,.false.       ,.false.)
  opts(36) = option_s( "wedge_search"              ,.true.    , '2'   ,.false.       ,.false.)
  opts(37) = option_s( "crest_perp_angle"          ,.true.    , 'A'   ,.false.       ,.false.)
  opts(38) = option_s( "ridge_pshift_tol"          ,.true.    , 'B'   ,.false.       ,.false.)
  opts(39) = option_s( "coarse_seed_scale"         ,.true.    , 'C'   ,.false.       ,.false.)
  opts(40) = option_s( "coarse_seed_block"         ,.true.    , 'D'   ,.false.       ,.false.)
  opts(41) = option_s( "sigma_floor"               ,.true.    , 'E'   ,.false.       ,.false.)
  opts(42) = option_s( "lfw_relocate"              ,.false.   , 'F'   ,.false.       ,.false.)
  opts(43) = option_s( "lfw_shapes"                ,.false.   , 'G'   ,.false.       ,.false.)
  opts(44) = option_s( "lfw_crest"                 ,.false.   , 'H'   ,.false.       ,.false.)
  opts(45) = option_s( "ridge_iter_min"            ,.true.    , 'I'   ,.false.       ,.false.)
  opts(46) = option_s( "geoloc_smooth"             ,.true.    , 'J'   ,.false.       ,.false.)
  
  ! END longopts
  ! If no options were committed
  if (command_argument_count() .eq. 0 ) call print_help
  !
  ! collect command line arguments in this string for netCDF meta data
  !
  command_line_arguments    = './cube_to_target'
  grid_descriptor_fname     = ''
  grid_descriptor_fname_gll = ''
  
  ! Process options one by one
  do
    select case( getopt( "c:f:g:hi:o:prxy:vz1:t:du:n:q:a:sbl:mj:3:4:w:e:k:5:6:7:8:9:0:2:A:B:C:D:E:FGHI:J:", opts ) ) ! opts is optional (for longopts only)
    case( char(0) )
      exit
    case( 'c' )
      read (optarg, *) smoothing_scale
      write(str,'(F12.4)') smoothing_scale
      command_line_arguments = TRIM(command_line_arguments)//' --smoothing_scale '//TRIM(ADJUSTL(str))
      opts(1)%specified = .true.
    case( 'f' )
      read (optarg, '(i3)') ioptarg
      ncube_sph_smooth_fine = ioptarg
      write(str,*) ioptarg
      command_line_arguments = TRIM(command_line_arguments)//' --fine_radius '//TRIM(ADJUSTL(str))
      opts(2)%specified = .true.
    case( 'g' )
      grid_descriptor_fname = optarg
      write(str,*) TRIM(optarg)
      command_line_arguments = TRIM(command_line_arguments)//' --grid_descriptor_file '//TRIM(ADJUSTL(str))
      opts(3)%specified = .true.
    case( 'h' )
      call print_help
      opts(4)%specified = .true.
    case( 'i' )
      intermediate_cubed_sphere_fname = optarg
      write(str,*) TRIM(optarg)
      command_line_arguments = TRIM(command_line_arguments)//' --intermediate_cs_name '//TRIM(ADJUSTL(str))
      opts(5)%specified = .true.
    case( 'o' )
      output_grid = optarg
      write(str,*) TRIM(optarg)
      command_line_arguments = TRIM(command_line_arguments)//' --output_grid '//TRIM(ADJUSTL(str))
      opts(6)%specified = .true.
    case( 'p' )
      luse_prefilter=.TRUE.
      command_line_arguments = TRIM(command_line_arguments)//' --use_prefilter '
      opts(7)%specified = .true.
    case( 'r' )
      lfind_ridges = .FALSE.
      command_line_arguments = TRIM(command_line_arguments)//' --no_ridges '
      opts(8)%specified = .true.
    case( 'x' )
      lstop_after_smoothing = .TRUE.
      command_line_arguments = TRIM(command_line_arguments)//' --stop_after_smooth '//TRIM(ADJUSTL(str))
      opts(9)%specified = .true.
    case( 'y' )
      read (optarg, '(i3)') ioptarg
      rrfac_max = ioptarg
      lregional_refinement =.true.
      write(str,*) ioptarg
      command_line_arguments = TRIM(command_line_arguments)//' --rrfac_max '//TRIM(ADJUSTL(str))
      opts(10)%specified = .true.
    case( 'v' )
      lrrfac_manipulation= .TRUE.
      command_line_arguments = TRIM(command_line_arguments)//' --rrfac_manipulation '
      opts(11)%specified = .true.
    case( 'z' )
      ldevelopment_diags = .TRUE.
      command_line_arguments = TRIM(command_line_arguments)//' --development_diags '
      opts(12)%specified = .true.
   case( '1' )
      lridgetiles = .TRUE.
      command_line_arguments = TRIM(command_line_arguments)//' --ridge2tiles '
      opts(13)%specified = .true.
    case( 't' )
      smooth_topo_fname = optarg
      write(str,*) TRIM(optarg)
      write(*,*) str
      command_line_arguments = TRIM(command_line_arguments)//' --smooth_topo_file '//TRIM(ADJUSTL(str))
      opts(14)%specified = .true.
    case( 'd' )
      lwrite_rrfac_to_topo_file = .TRUE.
      command_line_arguments = TRIM(command_line_arguments)//' --write_rrfac_to_topo_file '
      opts(15)%specified = .true.
    case( 'u' )
      str_creator = optarg
      write(str,*) TRIM(optarg)
      command_line_arguments = TRIM(command_line_arguments)//' --name_email_of_creator '//TRIM(ADJUSTL(str))
      opts(16)%specified = .true.
    case( 'n' )
      str_source = optarg
      write(str,*) TRIM(optarg)
      command_line_arguments = TRIM(command_line_arguments)//' --source_data_identifier '//TRIM(ADJUSTL(str))
      opts(17)%specified = .true.
    case( 'q' )
      str_dir = optarg
      write(str,*) TRIM(optarg)
      command_line_arguments = TRIM(command_line_arguments)//' --output_data_directory '//TRIM(ADJUSTL(str))
      opts(18)%specified = .true.
    case( 'a' )
      lphis_gll=.TRUE.
      grid_descriptor_fname_gll = optarg
      write(str,*) TRIM(optarg)
      command_line_arguments = TRIM(command_line_arguments)//' --grid_descriptor_file_gll '//TRIM(ADJUSTL(str))
      opts(19)%specified = .true.
    case( 's' )
      linterp_phis = .TRUE.
      command_line_arguments = TRIM(command_line_arguments)//' --interpolate_phis '
      opts(20)%specified = .true.
    case( 'b' )
      ldistance_weighted_smoother = .true.
      command_line_arguments = TRIM(command_line_arguments)//' --distance_weighted_smoother '//TRIM(ADJUSTL(str))
      opts(21)%specified = .true.
    case( 'l' )
      read (optarg, '(i5)') smooth_phis_numcycle
      write(str,*) smooth_phis_numcycle
      write(*,*) trim(str)
      command_line_arguments = TRIM(command_line_arguments)//' --smooth_phis_numcycle '//TRIM(ADJUSTL(str))
      opts(22)%specified = .true.
    case( 'm' )
      lsmoothing_over_ocean = .TRUE.
      command_line_arguments = TRIM(command_line_arguments)//' --smoothing_over_ocean '
      opts(23)%specified = .true.
    case( 'j' )
      read (optarg, '(i7)') ioptarg
      jmax_segments = ioptarg
      write(str,*) ioptarg
      command_line_arguments = TRIM(command_line_arguments)//' --jmax_segments '//TRIM(ADJUSTL(str))
      opts(24)%specified = .true.
   case( '3' )
      read (optarg, *) compute_sgh30_from_sgh_fac
      write(str,*) compute_sgh30_from_sgh_fac
      command_line_arguments = TRIM(command_line_arguments)//' --compute_sgh30_from_sgh_fac '//TRIM(ADJUSTL(str))
      opts(25)%specified = .true.
   case( '4' )
      read (optarg, *) greenlndantarcsgh30_fac
      write(str,'(F12.3)') greenlndantarcsgh30_fac
      command_line_arguments = TRIM(command_line_arguments)//' --greenlndantarcsgh30_fac '//TRIM(ADJUSTL(str))
      opts(26)%specified = .true.
   case( 'w' )
      read (optarg, *) ridge_window_ratio
      write(str,'(F12.4)') ridge_window_ratio
      command_line_arguments = TRIM(command_line_arguments)//' --ridge_window_ratio '//TRIM(ADJUSTL(str))
      opts(27)%specified = .true.
   case( 'e' )
      read (optarg, *) fine_smoothing_scale
      write(str,'(F12.4)') fine_smoothing_scale
      command_line_arguments = TRIM(command_line_arguments)//' --fine_smoothing_scale '//TRIM(ADJUSTL(str))
      opts(28)%specified = .true.
    case( 'k' )
      ! ridge_iter lives in module ridge_ana (public)
      read (optarg, *) ridge_iter
      write(str,*) ridge_iter
      command_line_arguments = TRIM(command_line_arguments)//' --ridge_iter '//TRIM(ADJUSTL(str))
      opts(29)%specified = .true.
    case( '5' )
      ! wedge_method lives in module ridge_utils (public)
      read (optarg, *) wedge_method
      write(str,*) wedge_method
      command_line_arguments = TRIM(command_line_arguments)//' --wedge_method '//TRIM(ADJUSTL(str))
      opts(30)%specified = .true.
    case( '6' )
      ! gauss_sigma_km lives in module smooth_topo_cube_sph (public). The list
      ! (km, comma or blank separated, up to max_gauss values) is read
      ! list-directed; the trailing '/' leaves the unused entries at -1.
      str_gauss = TRIM(optarg)//' /'
      read (str_gauss, *) gauss_sigma_km
      command_line_arguments = TRIM(command_line_arguments)//' --gauss_scales '//TRIM(ADJUSTL(optarg))
      opts(31)%specified = .true.
    case( '0' )
      ! gauss_scale_smooth_cells lives in module smooth_topo_cube_sph (public)
      read (optarg, *) gauss_scale_smooth_cells
      write(str,*) gauss_scale_smooth_cells
      command_line_arguments = TRIM(command_line_arguments)//' --gauss_smooth '//TRIM(ADJUSTL(str))
      opts(35)%specified = .true.
   case( 'C' )
      ! coarse_seed_scale lives in module ridge_ana (public). Gaussian sigma,
      ! km, for blurring terr_dev BEFORE the seed search only; 0 = off.
      read (optarg, *) coarse_seed_scale
      write(str,'(F12.4)') coarse_seed_scale
      command_line_arguments = TRIM(command_line_arguments)//' --coarse_seed_scale '//TRIM(ADJUSTL(str))
      opts(39)%specified = .true.
   case( 'D' )
      ! coarse_seed_block lives in module ridge_ana (public). Seed block size
      ! in cells, overriding MAX(4,NINT(nsw/8)); 0 = off.
      read (optarg, *) coarse_seed_block
      write(str,*) coarse_seed_block
      command_line_arguments = TRIM(command_line_arguments)//' --coarse_seed_block '//TRIM(ADJUSTL(str))
      opts(40)%specified = .true.
   case( 'E' )
      ! sigma_floor lives in module ridge_ana (public). Floor, km, on the
      ! gauss_scale that sizes the adaptive window; 0 = off.
      read (optarg, *) sigma_floor
      write(str,'(F12.4)') sigma_floor
      command_line_arguments = TRIM(command_line_arguments)//' --sigma_floor '//TRIM(ADJUSTL(str))
      opts(41)%specified = .true.
   case( 'J' )
      ! geoloc_smooth lives in module smooth_topo_cube_sph (public). Blur, km,
      ! applied to terr_dev to build geoloc_topo_dev: the field that decides
      ! WHERE ridgelets are, which way they point, and how big every window
      ! is. The SHAPE analysis (ANISO_ANA_3, the lowest-foot wedge) always
      ! stays on raw terr_dev. 0 = off, and bit-for-bit with earlier code.
      read (optarg, *) geoloc_smooth
      write(str,'(F12.4)') geoloc_smooth
      command_line_arguments = TRIM(command_line_arguments)//' --geoloc_smooth '//TRIM(ADJUSTL(str))
      opts(46)%specified = .true.
   case( 'I' )
      ! ridge_iter_min lives in module ridge_ana (public). Minimum passes of
      ! the ridge_iter loop before the convergence exits are allowed to fire;
      ! 1 (default) = off, bit-for-bit with earlier code.
      read (optarg, *) ridge_iter_min
      write(str,*) ridge_iter_min
      command_line_arguments = TRIM(command_line_arguments)//' --ridge_iter_min '//TRIM(ADJUSTL(str))
      opts(45)%specified = .true.
   case( 'H' )
      ! lfw_crest lives in module ridge_ana (public). Bare flag: recompute
      ! aniso and clngth in ANISO_ANA_3 over the lowest-foot wedge's span.
      ! Absent = off, and bit-for-bit with earlier code.
      lfw_crest = .TRUE.
      command_line_arguments = TRIM(command_line_arguments)//' --lfw_crest '
      opts(44)%specified = .true.
   case( 'G' )
      ! lfw_shapes lives in module ridge_ana (public). Bare flag: take mxdis,
      ! hwdth, riseq and fallq from the lowest-foot wedge in ANISO_ANA_3
      ! instead of ANISO_ANA_2's wedge. Absent = off, and bit-for-bit with
      ! earlier code.
      lfw_shapes = .TRUE.
      command_line_arguments = TRIM(command_line_arguments)//' --lfw_shapes '
      opts(43)%specified = .true.
   case( 'F' )
      ! lfw_relocate lives in module ridge_ana (public). Bare flag: move
      ! (xspk,yspk) onto the lowest-foot wedge apex in ANISO_ANA_3. Absent =
      ! off, and bit-for-bit with earlier code.
      lfw_relocate = .TRUE.
      command_line_arguments = TRIM(command_line_arguments)//' --lfw_relocate '
      opts(42)%specified = .true.
   case( 'B' )
      ! ridge_pshift_tol lives in module ridge_ana (public). Convergence
      ! tolerance on pshift, in cells; 0 = off (original icnx==icen test).
      read (optarg, *) ridge_pshift_tol
      write(str,'(F12.4)') ridge_pshift_tol
      command_line_arguments = TRIM(command_line_arguments)//' --ridge_pshift_tol '//TRIM(ADJUSTL(str))
      opts(38)%specified = .true.
   case( 'A' )
      ! crest_perp_angle lives in module ridge_ana (public). Orientation
      ! tolerance, degrees, in the crest competition; 90 = off.
      read (optarg, *) crest_perp_angle
      write(str,'(F12.4)') crest_perp_angle
      command_line_arguments = TRIM(command_line_arguments)//' --crest_perp_angle '//TRIM(ADJUSTL(str))
      opts(37)%specified = .true.
   case( '2' )
      ! wedge_search lives in module ridge_ana (public). Foot-search half-width
      ! in units of the ridgelet's own analysis window nswx; <= 0 disables.
      read (optarg, *) wedge_search
      write(str,'(F12.4)') wedge_search
      command_line_arguments = TRIM(command_line_arguments)//' --wedge_search '//TRIM(ADJUSTL(str))
      opts(36)%specified = .true.
   case( '9' )
      ! profile_extend lives in module ridge_ana (public)
      read (optarg, *) profile_extend
      write(str,'(F12.4)') profile_extend
      command_line_arguments = TRIM(command_line_arguments)//' --profile_extend '//TRIM(ADJUSTL(str))
      opts(34)%specified = .true.
   case( '8' )
      ! ynudge_param lives in module ridge_utils (public)
      read (optarg, *) ynudge_param
      write(str,'(F12.4)') ynudge_param
      command_line_arguments = TRIM(command_line_arguments)//' --ynudge '//TRIM(ADJUSTL(str))
      opts(33)%specified = .true.
   case( '7' )
      ! adapt_c lives in module ridge_ana (public). One value, or one per
      ! ridge_iter pass (the last value repeats); read list-directed.
      str_adapt = TRIM(optarg)//' /'
      read (str_adapt, *) adapt_c
      command_line_arguments = TRIM(command_line_arguments)//' --adaptive_window '//TRIM(ADJUSTL(optarg))
      opts(32)%specified = .true.
    case ('?')
      write(*,*) 'Error: unknown or malformed option: ', trim(optarg)
      stop 2
    case default
      write(*,*) "Option unknown: ",char(0)        
      stop
    end select
  end do
  
  if ( ANY( gauss_sigma_km > 0.0_r8 ) .and. TRIM(smooth_topo_fname).ne.'' ) then
    write(*,*) "WARNING: --gauss_scales is computed during smoothing; it is ignored with --smooth_topo_file."
  end if
  if (TRIM(smooth_topo_fname).ne.'') then
    lread_smooth_topofile = .TRUE.
    write(*,*) " Use pre-computed smooth topo " 
    write(*,*) " File = ", trim(smooth_topo_fname)
  else 
    write(*,*) " No smoothed topo file specified"
  end if
  !
  ! check that all required arguments are specified/initialized
  ! (stopping after smoothing is only for developers so it
  ! is not checked if required arguments are present)
  !
  if (.not.lstop_after_smoothing) then
    do i=1,SIZE(opts)
      if (.not.opts(i)%specified.and.opts(i)%required) then
        write(*,*) "Required argument not specified: ",opts(i)%name
        stop
      end if
    end do
  end if
  
  if (LEN(TRIM(str_source))==0) then
    !
    ! default setting for source topography
    !
    str_source = 'gmted2010_modis_bedmachine'
  end if
  if (LEN(TRIM(str_dir))==0) then
    !
    ! default output directory
    !
    str_dir = 'output'
  end if
  
  write(*,*) " "
  write(*,*) "Namelist settings"
  write(*,*) "================="
  write(*,*)
  write(*,*) "smoothing_scale                 = ",smoothing_scale
  write(*,*) "nwindow_halfwidth               = ",nwindow_halfwidth
  write(*,*) "ridge_window_ratio              = ",ridge_window_ratio
  write(*,*) "ridge_iter                      = ",ridge_iter
  write(*,*) "wedge_method                    = ",wedge_method
  write(*,*) "ynudge (along-crest damping)    = ",ynudge_param
  write(*,*) "profile_extend (ANISO_ANA_3)    = ",profile_extend
  write(*,*) "wedge_search (x nswx)           = ",wedge_search
  write(*,*) "crest_perp_angle (deg, 90=off)  = ",crest_perp_angle
  write(*,*) "ridge_pshift_tol (cells, 0=off) = ",ridge_pshift_tol
  write(*,*) "coarse_seed_scale (km, 0=off)   = ",coarse_seed_scale
  write(*,*) "coarse_seed_block (cells,0=off) = ",coarse_seed_block
  write(*,*) "sigma_floor (km, 0=off)         = ",sigma_floor
  write(*,*) "lfw_relocate (T=apex recentre)  = ",lfw_relocate
  write(*,*) "lfw_shapes (T=LFW mxdis/hwdth)  = ",lfw_shapes
  write(*,*) "lfw_crest (T=A3 aniso/clngth)   = ",lfw_crest
  write(*,*) "ridge_iter_min (passes, 1=off)  = ",ridge_iter_min
  write(*,*) "geoloc_smooth (km, 0=off)       = ",geoloc_smooth
  write(*,*) "gauss_smooth (box cells)        = ",gauss_scale_smooth_cells
  write(*,*) "gauss_scales (km)               = ",PACK( gauss_sigma_km, gauss_sigma_km > 0.0_r8 )
  write(*,*) "adaptive_window (c)             = ",PACK( adapt_c, adapt_c > 0.0_r8 )
  write(*,*) "fine_smoothing_scale            = ",fine_smoothing_scale
  write(*,*) "ncube_sph_smooth_fine           = ",ncube_sph_smooth_fine
  write(*,*) "grid_descriptor_fname           = ",trim(grid_descriptor_fname)
  write(*,*) "intermediate_cubed_sphere_fname = ",trim(intermediate_cubed_sphere_fname)
  write(*,*) "output_grid                     = ",trim(output_grid)
  write(*,*) "luse_prefilter                  = ",luse_prefilter
  write(*,*) "lfind_ridges                    = ",lfind_ridges
  write(*,*) "rrfac_max                       = ",rrfac_max
  write(*,*) "ldevelopment_diags              = ",ldevelopment_diags
  write(*,*) "lridgetiles                     = ",lridgetiles
  write(*,*) "smooth_topo_fname               = ",trim(smooth_topo_fname)
  write(*,*) "lwrite_rrfac_to_topo_file       = ",lwrite_rrfac_to_topo_file
  write(*,*) "str_source                      = ",trim(str_source)
  write(*,*) "interpolate_phis                = ",linterp_phis
  write(*,*) "ldistance_weighted_smoother     = ",ldistance_weighted_smoother
  write(*,*) "smooth_phis_numcycle            = ",smooth_phis_numcycle
  write(*,*) "smoothing_over_ocean            = ",lsmoothing_over_ocean
  write(*,*) "jmax_segments                   = ",jmax_segments
  write(*,*) "compute_sgh30_from_sgh_fac      = ",compute_sgh30_from_sgh_fac
  write(*,*) "greenlndantarcsgh30_fac         = ",greenlndantarcsgh30_fac
  write(*,*) "grid_descriptor_fname_gll       = ",grid_descriptor_fname_gll
  !*********************************************************
  
  call  set_constants
  
  ! Read in target grid
  !------------------------------------------------------------------------------------------------
  if (.not.lstop_after_smoothing) then
    call read_target_grid(grid_descriptor_fname,lregional_refinement,ltarget_latlon,lpole,nlat,nlon,ntarget,ncorner,nrank,&
         target_corner_lon, target_corner_lat, target_center_lon, target_center_lat, target_area, target_rrfac)
    if (.not.lregional_refinement.and.rrfac_max.ne.1) then
      write(*,*) "User has set rrfac_max =",rrfac_max
      write(*,*) "which turns on regional refinement, however, the refinementfactor is not on grid descriptor file"
      write(*,*) "SCRIP format: rrfac; ESMF format: elementRefinementRatio"
      stop
    end if

    allocate (area_target(ntarget),stat=alloc_error )
    area_target = 0.0
  end if

  if (maxval(target_rrfac)/minval(target_rrfac)<1.5) then
    write(*,*) "rrfac specified but little variation: max(rrfac)/min(rrfac)=",maxval(target_rrfac)/minval(target_rrfac)
    write(*,*) "Code will assume this is a uniform resolution setup"
    write(*,*) "setting rrfac_max=1 and lregional_refinement=.false."
    rrfac_max = 1.0
    lregional_refinement=.false.
  end if

  if (lregional_refinement) then
    if (lstop_after_smoothing) then
      write(*,*) "stop after smoothing is not supported for variable resolution grids!"
      write(*,*) " "
      write(*,*) "stop after smoothing is intended for efficiency when produing several"
      write(*,*) "topo files which need the same amount of smoothing but different"
      write(*,*) "target grids"
      stop
    end if
    write(*,*) "rrfac_max = ", rrfac_max
    if (rrfac_max.le.1) then
      if (rrfac_max<1) then
        write(*,*) "refinement factor must be >1"
        stop
      end if
      if (rrfac_max==1) then
        write(*,*) "max refinement factor must be specified in namelist for regional refinement"
        write(*,*) " "
        write(*,*) "  --rrfac_max xx"
        write(*,*) " "
        write(*,*) "where xx = coarse resolution / finest resolution"
        stop
      end if
    end if
    if (lrrfac_manipulation) then
      write(*,*) " "
      write(*,*) " lrrfac_manipulation=.TRUE. -> the following manipulation of rrfac_max is taking place:"
      write(*,*) " "
      write(*,*) "   rrfac = REAL(NINT(rrfac))"
      write(*,*) "   where (rrfac.gt.rrfac_max) rrfac = rrfac_max"
      write(*,*) "   where (rrfac.lt.1.0) rrfac = 1.0"
      write(*,*) "   Laplacian smoother is applied to rrfac"
      write(*,*) "   (same level of smoothing as PHIS)"
      write(*,*) " "
    end if
  else
    if (lrrfac_manipulation) then
      write(*,*) "setting lrrfac_manipulation=.TRUE. (namelist option -v or --rrfac_manipulation)"
      write(*,*) "has no effect when not running regional refinement. Regional refinement is "
      write(*,*) "activated with -y=R --rrfac_max=R where R is the maximum refinement factor"
      write(*,*) " "
      write(*,*) "To keep the user safe - ABORT"
      stop
    end if
  end if
  
  ! Read in topo data on cubed sphere grid
  !------------------------------------------------------------------------------------------------

  call read_intermediate_cubed_sphere_grid(intermediate_cubed_sphere_fname,greenlndantarcsgh30_fac>0,ncube,llandfrac)

  !
  ! set derived variables - scaling for smoothing
  !  
  ncube_sph_smooth_coarse = NINT(60.0*(smoothing_scale/100.0)/(3000.0/real(ncube)))
  nu_lap                  = 20.0E7*(smoothing_scale/100.0)**2
  write(*,*) "ncube_sph_smooth_coarse=",ncube_sph_smooth_coarse
  write(*,*) "nu_lap                  =",nu_lap
  !
  ! Band-pass hyperviscosity. nu scales as length squared, so a cutoff at
  ! fine_smoothing_scale km uses the same formula as the coarse nu_lap.
  ! The subcycle count is scaled the same way, which keeps the per-step
  ! increment (and therefore the stability margin) identical to the coarse
  ! smoother.
  !
  if (fine_smoothing_scale > 0.0_r8) then
    if (fine_smoothing_scale >= smoothing_scale) then
      write(*,*) "fine_smoothing_scale must be < smoothing_scale"
      write(*,*) "  fine_smoothing_scale = ",fine_smoothing_scale
      write(*,*) "  smoothing_scale      = ",smoothing_scale
      stop
    end if
    if (ldistance_weighted_smoother) then
      write(*,*) "fine_smoothing_scale applies to the Laplacian smoother only."
      write(*,*) "The distance-weighted smoother uses --fine_radius instead. ABORT"
      stop
    end if
    nu_lap_fine = 20.0E7*(fine_smoothing_scale/100.0)**2
    smooth_phis_numcycle_fine = MAX(1, NINT((nu_lap_fine/20.0E7)*60*(real(ncube)/540.0)**2))
    write(*,*) "nu_lap_fine             =",nu_lap_fine
    write(*,*) "smooth_phis_numcycle_fine=",smooth_phis_numcycle_fine
  end if

  if (.not.ldistance_weighted_smoother) then
    if (smooth_phis_numcycle<0) then
      write(*,*) "Recommended setting for stability"
      smooth_phis_numcycle= (nu_lap/20.0E7)*60*(real(ncube)/540.0)**2
      write(*,*) "smooth_phis_numcycle = ",smooth_phis_numcycle
    end if
  end if
  !
  ! calculate some defaults
  !
  if (lfind_ridges) then
    if (ridge_window_ratio<=0.0_r8) then
      write(*,*) "ridge_window_ratio must be > 0, got ",ridge_window_ratio
      stop
    end if
    if (ridge_iter<1) then
      write(*,*) "ridge_iter must be >= 1, got ",ridge_iter
      stop
    end if
    if ( adapt_c(1) > 0.0_r8 .and. .not. ANY( gauss_sigma_km > 0.0_r8 ) ) then
      write(*,*) "--adaptive_window needs --gauss_scales (the Gaussian ridge scales)"
      stop
    end if
    if ( adapt_c(1) > 0.0_r8 .and. TRIM(smooth_topo_fname).ne.'' ) then
      write(*,*) "--adaptive_window needs the ridge scales computed during smoothing;"
      write(*,*) "it can not be used with --smooth_topo_file"
      stop
    end if
    if (gauss_scale_smooth_cells < 0) then
      write(*,*) "gauss_smooth must be >= 0 (0, 1 or 2 all mean no smoothing), got ", &
                 gauss_scale_smooth_cells
      stop
    end if
    if (profile_extend > 0.0_r8 .and. profile_extend < 1.0_r8) then
      write(*,*) "profile_extend must be >= 1 (or <= 0 to disable), got ",profile_extend
      stop
    end if
    if (ynudge_param < 0.0_r8 .or. ynudge_param > 1.0_r8) then
      write(*,*) "ynudge must be in [0,1], got ",ynudge_param
      stop
    end if
    if (coarse_seed_scale < 0.0_r8 .or. sigma_floor < 0.0_r8 .or. coarse_seed_block < 0) then
      write(*,*) "coarse_seed_scale, coarse_seed_block, sigma_floor must all be >= 0"
      stop
    end if
    if (lfw_relocate .and. profile_extend <= 1.0_r8) then
      write(*,*) "lfw_relocate needs profile_extend > 1 (ANISO_ANA_3 must run)"
      STOP
    end if
    if (lfw_shapes .and. profile_extend <= 1.0_r8) then
      write(*,*) "lfw_shapes needs profile_extend > 1 (ANISO_ANA_3 must run)"
      STOP
    end if
    ! ++jtb Dec 22 2026: --coarse_seed_scale blurs the field the SEED SEARCH
    ! scans; --geoloc_smooth blurs the field the seed search AND the whole
    ! geolocation stage scan. Setting both means two different blurs fighting
    ! over the same seed field, so refuse rather than silently pick one.
    if (coarse_seed_scale > 0.0_r8 .and. geoloc_smooth > 0.0_r8) then
      write(*,*) "--coarse_seed_scale and --geoloc_smooth cannot both be set:"
      write(*,*) "  coarse_seed_scale = ",coarse_seed_scale," km blurs the SEED field only"
      write(*,*) "  geoloc_smooth     = ",geoloc_smooth," km blurs the whole GEOLOC stage,"
      write(*,*) "  which includes the seed search, so geoloc_smooth subsumes it."
      STOP
    end if
    if (geoloc_smooth < 0.0_r8) then
      write(*,*) "geoloc_smooth must be >= 0 km (0 = off), got ",geoloc_smooth
      STOP
    end if
    if (ridge_iter_min < 1) then
      write(*,*) "ridge_iter_min must be >= 1 (1 = off), got ",ridge_iter_min
      STOP
    end if
    if (ridge_iter_min > ridge_iter) then
      write(*,*) "ridge_iter_min (",ridge_iter_min,") cannot exceed ridge_iter (",ridge_iter,")"
      STOP
    end if
    if (ridge_iter_min > 1 .and. ridge_iter <= 1) then
      write(*,*) "ridge_iter_min needs ridge_iter > 1 to have any effect"
      STOP
    end if
    if (lfw_crest .and. profile_extend <= 1.0_r8) then
      write(*,*) "lfw_crest needs profile_extend > 1 (ANISO_ANA_3 must run)"
      STOP
    end if
    if (ridge_pshift_tol < 0.0_r8) then
      write(*,*) "ridge_pshift_tol must be >= 0 cells (0 = off), got ",ridge_pshift_tol
      stop
    end if
    if (ridge_pshift_tol > 0.0_r8 .and. ridge_iter <= 1) then
      write(*,*) "ridge_pshift_tol needs ridge_iter > 1 to have any effect"
    end if
    if (crest_perp_angle < 0.0_r8 .or. crest_perp_angle > 90.0_r8) then
      write(*,*) "crest_perp_angle must be in [0,90] degrees (90 = off), got ",crest_perp_angle
      stop
    end if
    if (wedge_method/=1 .and. wedge_method/=2) then
      write(*,*) "wedge_method must be 1 (old node-based) or 2 (rms_wedge), got ",wedge_method
      stop
    end if
    if (nwindow_halfwidth<=0) then
      nwindow_halfwidth = floor(ridge_window_ratio*real(ncube_sph_smooth_coarse)/sqrt(2.))
      !nwindow_halfwidth = floor(0.25*real(ncube_sph_smooth_coarse)/sqrt(2.))
      !
      ! nwindow_halfwidth does NOT actually have to be even (JTB Mar 2022)
      !
      write(*,*) "nwindow_halfwidth before clamp  = ",nwindow_halfwidth
      if (nwindow_halfwidth<5) then
        write(*,*) "nwindow_halfwidth can not be < 4"
        write(*,*) "setting nwindow_halfwidth=4"
        nwindow_halfwidth = 4
      end if
    end if
    if (ncube_sph_smooth_coarse<5) then
       write(*,*) "SHOULD NOT try to find ridges when ncube_sph_smooth_coarse<5"
       write(*,*) "but going ahead anyway ... ... "
    end if
  end if

  if (ncube_sph_smooth_fine > 0) then 
    luse_prefilter=.TRUE.
  else
    luse_prefilter=.FALSE.
  end if
  
  !
  ! sanity check
  !
  if (.not.lsmoothing_over_ocean.and..not.llandfrac) then
    write(*,*) "landfrac is needed for not smoothing over ocean"
    write(*,*) "LANDFRAC not found in file: ",intermediate_cubed_sphere_fname
    write(*,*) "ABORT"
    stop
  end if

#ifdef idealized_test
  call idealized(terr,ncube)
#endif

  allocate ( dA(ncube,ncube),stat=alloc_error )
  CALL EquiangularAllAreas(ncube, dA)
  
  !*********************************************************
  !
  ! set standard output file name
  !
  !*********************************************************
  if (ldistance_weighted_smoother) then
    if( ncube_sph_smooth_fine==0) then
      if(lfind_ridges) then
        nsw = nwindow_halfwidth
        call DATE_AND_TIME( DATE=date,TIME=time)
        write( ofile , "('_nc',i0.4, '_Co',i0.3)" ) ncube, ncube_sph_smooth_coarse
        
      else
        call DATE_AND_TIME( DATE=date,TIME=time)
        write( ofile , &
             "('_nc',i0.4,'_NoAniso_Co',i0.3)" ) ncube, ncube_sph_smooth_coarse
        
      endif
    else
      if(lfind_ridges) then
        nsw = nwindow_halfwidth
        call DATE_AND_TIME( DATE=date,TIME=time)
        write( ofile ,"('_nc',i0.4,'_Co',i0.3,'_Fi',i0.3 )" ) &
             ncube, ncube_sph_smooth_coarse,ncube_sph_smooth_fine
        
        
      else
        call DATE_AND_TIME( DATE=date,TIME=time)
        write( ofile , &
             "('_nc',i0.4,'_NoAniso_Co',i0.3,'_Fi',i0.3)" ) & 
             ncube, ncube_sph_smooth_coarse,ncube_sph_smooth_fine
      endif
    end if
  else
    !
    ! Laplacian smoother standard file name
    !
    if(lfind_ridges) then
      nsw = nwindow_halfwidth        
      if (lsmoothing_over_ocean) then
        call DATE_AND_TIME( DATE=date,TIME=time)
        write( ofile ,"('_nc',i0.4,'_Laplace',i0.4)" ) &
             ncube, NINT(smoothing_scale)
      else
        call DATE_AND_TIME( DATE=date,TIME=time)
        write( ofile ,"('_nc',i0.4,'_Laplace',i0.4,'_noleak')" ) &
             ncube, NINT(smoothing_scale)
      endif
    else
      call DATE_AND_TIME( DATE=date,TIME=time)
      if (lsmoothing_over_ocean) then
        write( ofile , "('_nc',i0.4,'_NoAniso_Laplace',i0.4)" ) & 
             ncube, NINT(smoothing_scale)
      else
        write( ofile , "('_nc',i0.4,'_NoAniso_Laplace',i0.4,'_noleak')" ) & 
             ncube, NINT(smoothing_scale)
      end if
    endif
  end if
  !
  ! Tag the file name when a non-default ridge window is used, so that a sweep
  ! over ridge_window_ratio does not overwrite itself. Ratio 1.0 reproduces the
  ! historical file names exactly.
  !
  ! ++jtb Dec 18 2026: always emitted now, like the other ridge tags, so the
  ! window ratio is visible in every case name. Runs before this date have no
  ! '_Rw' fragment when the ratio was 1.0.
  if (lfind_ridges) then
     write( str, "('_Rw',i0.3)" ) NINT(100.0_r8*ridge_window_ratio)
     ofile = TRIM(ofile)//TRIM(str)
  end if
  ! Same for the ridge iteration: '_It##' only when ridge_iter>1.
  if (lfind_ridges.and.ridge_iter>1) then
     write( str, "('_It',i0.2)" ) ridge_iter
     ofile = TRIM(ofile)//TRIM(str)
  end if
  ! Adaptive window: '_Aw' + NINT(10*c) for each c, joined by '-', e.g. _Aw50 or _Aw50-40.
  if (lfind_ridges.and.adapt_c(1)>0.0_r8) then
     ofile = TRIM(ofile)//'_Aw'
     do iadapt = 1, COUNT( adapt_c > 0.0_r8 )
        write( str, "(i0.2)" ) NINT( 10.0_r8*adapt_c(iadapt) )
        if (iadapt > 1) ofile = TRIM(ofile)//'-'
        ofile = TRIM(ofile)//TRIM(str)
     end do
  end if
  ! gauss_scale smoothing box: '_Gs##', ALWAYS emitted so a case name says
  ! what it used rather than only flagging departures from the default.
  if (lfind_ridges) then
     write( str, "('_Gs',i0.2)" ) gauss_scale_smooth_cells
     ofile = TRIM(ofile)//TRIM(ADJUSTL(str))
  end if

  ! ANISO_ANA_3 reach: '_Px##' holding 10*profile_extend, always emitted.
  if (lfind_ridges) then
     write( str, "('_Px',i0.2)" ) NINT( 10.0_r8*profile_extend )
     ofile = TRIM(ofile)//TRIM(ADJUSTL(str))
  end if

  ! ++jtb Dec 19 2026: coarse-seed pass. Emitted only when active, so default
  ! runs keep their existing names.
  if (lfind_ridges.and.coarse_seed_scale>0.0_r8) then
     write( str, "('_Cs',i0.2)" ) NINT( coarse_seed_scale )
     ofile = TRIM(ofile)//TRIM(ADJUSTL(str))
  end if
  if (lfind_ridges.and.coarse_seed_block>0) then
     write( str, "('_Cb',i0.2)" ) coarse_seed_block
     ofile = TRIM(ofile)//TRIM(ADJUSTL(str))
  end if
  if (lfind_ridges.and.sigma_floor>0.0_r8) then
     write( str, "('_Sm',i0.2)" ) NINT( sigma_floor )
     ofile = TRIM(ofile)//TRIM(ADJUSTL(str))
  end if

  ! ++jtb Dec 19 2026: LFW apex recentring. Emitted only when on, so default
  ! runs keep their existing names.
  if (lfind_ridges.and.lfw_relocate) then
     ofile = TRIM(ofile)//'_Lr1'
  end if
  if (lfind_ridges.and.lfw_shapes) then
     ofile = TRIM(ofile)//'_Ls1'
  end if
  if (lfind_ridges.and.lfw_crest) then
     ofile = TRIM(ofile)//'_Lc1'
  end if
  ! ++jtb Dec 22 2026: geoloc/shape split, emitted only when on
  if (lfind_ridges.and.geoloc_smooth>0.0_r8) then
     write( str, "('_Gd',i0.2)" ) NINT( geoloc_smooth )
     ofile = TRIM(ofile)//TRIM(ADJUSTL(str))
  end if
  ! ++jtb Dec 21 2026: emitted only when >1, so default runs keep their names
  if (lfind_ridges.and.ridge_iter_min>1) then
     write( str, "('_Im',i0.2)" ) ridge_iter_min
     ofile = TRIM(ofile)//TRIM(ADJUSTL(str))
  end if

  ! pshift convergence tolerance: '_Pt##' holding 10*ridge_pshift_tol,
  ! always emitted; 00 is off (the original icnx==icen test).
  if (lfind_ridges) then
     write( str, "('_Pt',i0.2)" ) NINT( 10.0_r8*MAX(ridge_pshift_tol,0.0_r8) )
     ofile = TRIM(ofile)//TRIM(ADJUSTL(str))
  end if

  ! Orientation tolerance in the crest competition: '_Cp##' holding
  ! NINT(crest_perp_angle), always emitted; 90 is off.
  if (lfind_ridges) then
     write( str, "('_Cp',i0.2)" ) NINT( crest_perp_angle )
     ofile = TRIM(ofile)//TRIM(ADJUSTL(str))
  end if

  ! Foot-search window: '_Ws##' holding 10*wedge_search, always emitted, so
  ! 1.0 -> '_Ws10'; 0 ('_Ws00') is the unrestricted search of earlier runs.
  if (lfind_ridges) then
     write( str, "('_Ws',i0.2)" ) NINT( 10.0_r8*MAX(wedge_search,0.0_r8) )
     ofile = TRIM(ofile)//TRIM(ADJUSTL(str))
  end if

  ! Along-crest shift damping: '_Yn##' holding 10*ynudge, always emitted,
  ! so 1.0 -> '_Yn10' (original), 0.5 -> '_Yn05', 0.0 -> '_Yn00' (shift off).
  if (lfind_ridges) then
     write( str, "('_Yn',i0.2)" ) NINT( 10.0_r8*ynudge_param )
     ofile = TRIM(ofile)//TRIM(ADJUSTL(str))
  end if

  ! And for a non-default wedge: '_Wm#' only when wedge_method/=2.
  if (lfind_ridges.and.wedge_method/=2) then
     write( str, "('_Wm',i0)" ) wedge_method
     ofile = TRIM(ofile)//TRIM(str)
  end if
  if (greenlndantarcsgh30_fac>0) then
     write(greenland_str,"('greenlndantarcsgh30fac',F4.2)") greenlndantarcsgh30_fac
     output_fname = TRIM(str_dir)//'/'//trim(output_grid)//'_'//trim(str_source)//&
          trim(ofile)//'_'//trim(greenland_str)//'_'//date//'.nc'
     write(*,*) greenland_str
  else
     output_fname = TRIM(str_dir)//'/'//trim(output_grid)//'_'//trim(str_source)//trim(ofile)//'_'//date//'.nc'
  endif
  

  write(*,*) "Writing topo file to ",output_fname
  !*********************************************************
  !
  ! script for plotting
  !
  !*********************************************************
  if (.not.lstop_after_smoothing) then
    OPEN (unit = 711, file= 'plot.sh' ,STATUS='REPLACE',form="FORMATTED")
    write(711,*) 'ncl plot.ncl ''topoFile="',TRIM(output_fname),'"''',&
         ' ''scripFile="',TRIM(grid_descriptor_fname),'"'''
    CLOSE(711)
  end if  
  
  !+++ARH
  ! Compute overlap weights
  !------------------------------------------------------------------------------------------------
  
  ! On entry to overlap_weights 'jall' is a generous guess at the number of cells in
  ! in the 'exchange grid'
  allocate( rrfac(ncube,ncube,6)  )
  rrfac = 0.0
  
  if (.not.lstop_after_smoothing) then    
    if (nrank == 1) then
      da_min_ncube  = 4.0*pi/(6.0*DBLE(ncube*ncube))
      da_min_target = MAXVAL(target_area)
      if (da_min_target==0) then !bug with MPAS files
        write(*,*) "ERROR: da_min_target =",da_min_target
        stop
      else
        if (jmax_segments<0) then
           write(*,*) "using dynamic estimate for jmax_segments " 
           !++ jtb : Increased by 4x. Needed for c1440 FV3
           !jmax_segments = 10 * ncorner*NINT(da_min_target/da_min_ncube)!phl - FAILS for MPAS ~3km
           jmax_segments = 4 * ncorner*NINT(da_min_target/da_min_ncube)
           jmax_segments = MIN( jmax_segments, 10000 )
        else
           write(*,*) "jmax_segments set by user = ",jmax_segments
        end if
      end if
      write(*,*) "ncorner, da_min_target, da_min_ncube =", ncorner, da_min_target, da_min_ncube
      write(*,*) "jmax_segments",jmax_segments,da_min_target,da_min_ncube
    else
      if (jmax_segments<0) then
         jmax_segments = 100000   !can be tweaked
      else
         write(*,*) "jmax_segments set by user = ",jmax_segments
      end if
    end if
    if (real(ntarget)*real(jmax_segments)>huge(real(jall_anticipated))) then
      jall_anticipated = 1080000000 !huge(jmax_segments) !anticipated number of weights (can be tweaked)
      write(*,*) "truncating jall_anticipated to ",jall_anticipated
    else
      jall_anticipated = ntarget*jmax_segments !anticipated number of weights (can be tweaked)
    end if
    if (jall_anticipated<0) then
      write(*,*) "anticipated number of overlaps likely not representable: jall_anticipated=", jall_anticipated
      jall_anticipated = 1080000000
      write(*,*) "setting to large value = ",jall_anticipated
    else
      write(*,*) "anticipated number of overlaps jall_anticipated=", jall_anticipated
    end if
    

  open(newunit=nml_log, file="namelist_settings.txt", status="replace", action="write")

  write(nml_log,*) "This is where calculations actually start "
  write(nml_log,*) " "
  write(nml_log,*) "Final Namelist settings"
  write(nml_log,*) "================="
  write(nml_log,*)
  write(nml_log,*) "smoothing_scale                 = ",smoothing_scale
  write(nml_log,*) "nwindow_halfwidth               = ",nwindow_halfwidth
  write(nml_log,*) "ridge_window_ratio              = ",ridge_window_ratio
  write(nml_log,*) "ridge_iter                      = ",ridge_iter
  write(nml_log,*) "wedge_method                    = ",wedge_method
  write(nml_log,*) "ynudge (along-crest damping)    = ",ynudge_param
  write(nml_log,*) "profile_extend (ANISO_ANA_3)    = ",profile_extend
  write(nml_log,*) "wedge_search (x nswx)           = ",wedge_search
  write(nml_log,*) "crest_perp_angle (deg, 90=off)  = ",crest_perp_angle
  write(nml_log,*) "ridge_pshift_tol (cells, 0=off) = ",ridge_pshift_tol
  write(nml_log,*) "coarse_seed_scale (km, 0=off)   = ",coarse_seed_scale
  write(nml_log,*) "coarse_seed_block (cells,0=off) = ",coarse_seed_block
  write(nml_log,*) "sigma_floor (km, 0=off)         = ",sigma_floor
  write(nml_log,*) "lfw_relocate (T=apex recentre)  = ",lfw_relocate
  write(nml_log,*) "lfw_shapes (T=LFW mxdis/hwdth)  = ",lfw_shapes
  write(nml_log,*) "lfw_crest (T=A3 aniso/clngth)   = ",lfw_crest
  write(nml_log,*) "ridge_iter_min (passes, 1=off)  = ",ridge_iter_min
  write(nml_log,*) "geoloc_smooth (km, 0=off)       = ",geoloc_smooth
  write(nml_log,*) "gauss_smooth (box cells)        = ",gauss_scale_smooth_cells
  write(nml_log,*) "gauss_scales (km)               = ",PACK( gauss_sigma_km, gauss_sigma_km > 0.0_r8 )
  write(nml_log,*) "adaptive_window (c)             = ",PACK( adapt_c, adapt_c > 0.0_r8 )
  write(nml_log,*) "fine_smoothing_scale            = ",fine_smoothing_scale
  write(nml_log,*) "ncube_sph_smooth_fine           = ",ncube_sph_smooth_fine
  write(nml_log,*) "grid_descriptor_fname           = ",trim(grid_descriptor_fname)
  write(nml_log,*) "intermediate_cubed_sphere_fname = ",trim(intermediate_cubed_sphere_fname)
  write(nml_log,*) "output_grid                     = ",trim(output_grid)
  write(nml_log,*) "luse_prefilter                  = ",luse_prefilter
  write(nml_log,*) "lfind_ridges                    = ",lfind_ridges
  write(nml_log,*) "rrfac_max                       = ",rrfac_max
  write(nml_log,*) "ldevelopment_diags              = ",ldevelopment_diags
  write(nml_log,*) "lridgetiles                     = ",lridgetiles
  write(nml_log,*) "smooth_topo_fname               = ",trim(smooth_topo_fname)
  write(nml_log,*) "lwrite_rrfac_to_topo_file       = ",lwrite_rrfac_to_topo_file
  write(nml_log,*) "str_source                      = ",trim(str_source)
  write(nml_log,*) "interpolate_phis                = ",linterp_phis
  write(nml_log,*) "ldistance_weighted_smoother     = ",ldistance_weighted_smoother
  write(nml_log,*) "smooth_phis_numcycle            = ",smooth_phis_numcycle
  write(nml_log,*) "smoothing_over_ocean            = ",lsmoothing_over_ocean
  write(nml_log,*) "jmax_segments                   = ",jmax_segments
  write(nml_log,*) "compute_sgh30_from_sgh_fac      = ",compute_sgh30_from_sgh_fac
  write(nml_log,*) "greenlndantarcsgh30_fac         = ",greenlndantarcsgh30_fac
  write(nml_log,*) "grid_descriptor_fname_gll       = ",trim(grid_descriptor_fname_gll)

  close(nml_log)
  !*********************************************************
  
  
    
    nreconstruction = 1
    allocate (weights_all(jall_anticipated,nreconstruction),stat=alloc_error )
    allocate (weights_eul_index_all(jall_anticipated,3),stat=alloc_error )
    allocate (weights_lgr_index_all(jall_anticipated),stat=alloc_error )
    jall=jall_anticipated
    
    if (.not.lstop_after_smoothing) then
      write(*,*) "Compute overlap weights: "
      CALL overlap_weights(weights_lgr_index_all,weights_eul_index_all,weights_all,&
           jall,ncube,ngauss,ntarget,ncorner,jmax_segments,target_corner_lon,target_corner_lat,nreconstruction,ldbg)
    end if
  end if
  ! On exit from overlap_weights 'jall' is the correct number of cells in the exchange grid. 
  !------------------------------------------------------------------------------------------------
  
  ! Set-up regional refinement control.
  !------------------------------------------
  ! Array rrfac is a refinement factor >= 1.0 
  ! Passed to smooth topo and ridge finder to
  ! control lengthscales used in algorithms. 
  ! RRfac is always used. If output_grid has no 
  ! regional refinement then rrfac(:,:,:)=1.
  
  if (lregional_refinement) then
    !--- remap rrfac to cube
    !-----------------------------------------------------------------
    do counti=1,jall
      i    = weights_lgr_index_all(counti)!!
      !
      ix  = weights_eul_index_all(counti,1)
      iy  = weights_eul_index_all(counti,2)
      ip  = weights_eul_index_all(counti,3)
      !
      ! convert to 1D indexing of cubed-sphere
      !
      ii = (ip-1)*ncube*ncube+(iy-1)*ncube+ix!
      !
      wt = weights_all(counti,1)
      !
      rrfac(ix,iy,ip) = rrfac(ix,iy,ip) + wt*(target_rrfac(i))/dA(ix,iy)
    end do
  else
    write(*,*) " NO refinement: RRFAC = 1. everywhere "
    rrfac = 1.0_r8
  endif
  write(*,*) "MINMAX RRFAC RAW MAPPED FIELD",minval(rrfac),maxval(rrfac)
  !---ARH
!!rrfac( 400:2400,2000:3000,4) = 4.
  
  !++jtb
  NSCL_c = 2*ncube_sph_smooth_coarse
  NSCL_f = 2*ncube_sph_smooth_fine
  nhalo  = NSCL_c  !*ncube_sph_smooth_iter ! 120      
  
  allocate( terr_sm(ncube,ncube,6)  )
  allocate( terr_dev(ncube,ncube,6) )
  allocate( terr_2(ncube,ncube,6)  )
  terr_2 = reshape( terr,    (/ncube,ncube,6/) )


  
  write(*,*) " SMOOTHING on CUBED SPHERE 10/7/15 "
  
  if (NSCL_c > 0 .or. .not.ldistance_weighted_smoother) then
    !+++ARH
    !!NSCL_c = 4*2*ncube_sph_smooth_coarse
    nhalo  = NSCL_c
   
    
    !---rrfac limiting
    if (rrfac_max>1.and.lrrfac_manipulation) then
      rrfac = REAL(NINT(rrfac))
      where (rrfac.gt.rrfac_max) rrfac = rrfac_max
      where (rrfac.lt.1.0) rrfac = 1.0
      write(*,*) "RRFAC Massaged .... "
      write(*,*) "MINMAX RRFAC FINAL",minval(rrfac),maxval(rrfac)
    end if
    
    
    write(*,*) "Entering smooth_intermediate_topo_wrap ..."

    call  smooth_intermediate_topo_wrap (terr, rrfac,da,  & 
         ncube,nhalo, NSCL_f,NSCL_c, &
         terr_sm, terr_dev ,         &
         smooth_topo_fname,          &
         lread_smooth_topofile,      &
         ldistance_weighted_smoother,&
         luse_prefilter, &
         lstop_after_smoothing, &
         lregional_refinement, rrfac_max, &
         ldevelopment_diags, &
         command_line_arguments,str_dir,str_source,&
         output_grid,&
         nu_lap, smooth_phis_numcycle,landfrac,&
         lsmoothing_over_ocean,lrrfac_manipulation,&
         smooth_topo_fname=smooth_topo_fname,&
         nu_lap_fine=nu_lap_fine, &
         smooth_phis_numcycle_fine=smooth_phis_numcycle_fine&
         )
    
  else
    terr_dev = terr_2
  endif
  
  volterr=0.
  volterr_sm=0.
  do np=1,6 
    volterr    =  volterr    + sum( terr_2(:,:,np) * da )
    volterr_sm =  volterr_sm + sum( terr_sm(:,:,np) * da )
  end do
  
  write(*,*) " Topo volume BEFORE smoother = ",volterr/(6*sum(da))
  write(*,*) " Topo volume  AFTER smoother = ",volterr_sm/(6*sum(da))
  write(*,*) "            Difference       = ",(volterr - volterr_sm)/(6*sum(da))
  
  if (ldistance_weighted_smoother) then
    terr_sm = (volterr/volterr_sm)*terr_sm! should we do this?
  end if
  volterr_sm=0.
  do np=1,6 
    volterr_sm =  volterr_sm + sum( terr_sm(:,:,np) * da )
    end do
    
    write(*,*) " Topo volume  AFTER smoother AND fixer = ",volterr_sm/(6*sum(da))
    
    
    if(lfind_ridges) then
      nsw = nwindow_halfwidth
      nhalo=2*nsw
      
      call find_local_maxes ( terr_dev, ncube, nhalo, nsw, iopt_ridge_seed )


      call find_ridges ( terr_dev, terr, ncube, nhalo, nsw,&
           ncube_sph_smooth_coarse   , ncube_sph_smooth_fine,   &
           ldevelopment_diags, lregional_refinement=lregional_refinement,&
           rr_factor = rrfac  )

    endif
    
    !*********************************************************
    !
    ! Begin actual remapping calculations
    !
    !*********************************************************
    
    call allocate_target_vars(ntarget)
    if (lwrite_rrfac_to_topo_file) allocate (rrfac_target(ntarget))
    
    !*********************************************************************
    !      In the following loops "counti" is the index of a piece of 
    !      the "exchange grid"
    !********************************************************************
    
    !
    ! Sum exchange grid cells within each target
    ! grid cell
    !
    do counti=1,jall
      i    = weights_lgr_index_all(counti)
      wt = weights_all(counti,1)
      area_target        (i) = area_target(i) + wt
    end do
    write(*,*) "MIN/MAX area_target",MINVAL(area_target),MAXVAl(area_target)
    write(*,*) "MIN/MAX target_area",MINVAL(target_area),MAXVAl(target_area)
    
    !+++ARH
    if (llandfrac) then
      write(*,*) "Remapping landfrac"
      write(*,*) "MIN/MAX before remap:", MINVAL(landfrac), MAXVAL(landfrac)
      landfrac_target = remap_field(landfrac,area_target,weights_eul_index_all(1:jall,:),weights_lgr_index_all(1:jall),&       
           weights_all(1:jall,:),ncube,jall,nreconstruction,ntarget)
      write(*,*) "MIN/MAX after remap:", MINVAL(landfrac_target), MAXVAL(landfrac_target)
    end if
    !---ARH`
    
    write(*,*) "Remapping terrain"
    terr_target = remap_field(terr,area_target,weights_eul_index_all(1:jall,:),weights_lgr_index_all(1:jall),&
         weights_all(1:jall,:),ncube,jall,nreconstruction,ntarget)
    write(*,*) "MIN/MAX:", MINVAL(terr_target), MAXVAL(terr_target)
    terr_uf_target = remap_field(terr,area_target,weights_eul_index_all(1:jall,:),weights_lgr_index_all(1:jall),&
         weights_all(1:jall,:),ncube,jall,nreconstruction,ntarget)
    write(*,*) "MIN/MAX:", MINVAL(terr_target), MAXVAL(terr_target)
    
    
    write(*,*) "Remapping landm_coslat"
    landm_coslat_target = remap_field(landm_coslat,area_target,weights_eul_index_all(1:jall,:),weights_lgr_index_all(1:jall),&
         weights_all(1:jall,:),ncube,jall,nreconstruction,ntarget)
    write(*,*) "MIN/MAX:", MINVAL(landm_coslat_target), MAXVAL(landm_coslat_target)
    
    write(*,*) "Remapping SGH30"

    if (greenlndantarcsgh30_fac>0) then
       write(*,*) "scale sgh30 over Greenland and Antarctica (CESM2-style hack) on intermediate cubed-sphere grid"
       greenlndantarcsgh30_fac = greenlndantarcsgh30_fac*greenlndantarcsgh30_fac !we take sqrt after mapping
       do i=1,num_cells_intermediate_cubed_sphere_1d
          if (greenland_mask(cube_lat(i),cube_lon(i)).or.antarctica_mask(cube_lat(i),cube_lon(i))) then
             var30(i) = greenlndantarcsgh30_fac*var30(i)
          end if
          !
          ! latitude scaling of SGH30
          !
!          if (ABS(cube_lat(i))<85.0_r8) then
!             var30(i) = ((min(1.0_r8/cos(deg2rad*cube_lat(i)),greenlndantarcsgh30_fac))**2)*var30(i)
!          else
!             var30(i) = (greenlndantarcsgh30_fac**2)*var30(i)
!          end if
       end do
       deallocate(cube_lon,cube_lat)
    end if

    sgh30_target = remap_field(var30,area_target,weights_eul_index_all(1:jall,:),weights_lgr_index_all(1:jall),&
         weights_all(1:jall,:),ncube,jall,nreconstruction,ntarget)
    write(*,*) "MIN/MAX:", MINVAL((sgh30_target)), MAXVAL(sqrt(sgh30_target))
    deallocate(var30)
    deallocate(landm_coslat)
    
    !deallocate(terr_smooth_internal)
    
    WRITE(*,*) "max difference between target grid area and remapping software area",&
         MAXVAL(target_area-area_target)
    
    !
    ! Consistency checks  
    !
    do counti=1,ntarget
      if (terr_target(counti)>8848.0) then
        !
        ! max height is higher than Mount Everest
        !
        write(*,*) "Potential error: max height is higher than Mount Everest!"
        write(*,*) "terr_target",counti,terr_target(counti)
        write(*,*) "(lon,lat) locations of vertices of cell with excessive max height::"
        do i=1,ncorner
          write(*,*) target_corner_lon(i,counti),target_corner_lat(i,counti)
        end do
!        STOP
      else if (terr_target(counti)<-423.0) then
        !
        ! min height is lower than Dead Sea
        !
        write(*,*) "Potential error: min height is lower than Dead Sea!"
        write(*,*) "terr_target",counti,terr_target(counti)
        write(*,*) "(lon,lat) locations of vertices of cell with excessive min height::"
        write(*,*) "counti=",counti,ncorner
        do i=1,ncorner
          write(*,*) target_corner_lon(i,counti),target_corner_lat(i,counti)
        end do
!        STOP
      else 
        
      end if
    end do
    WRITE(*,*) "Elevation data passed min/max consistency check!"
    WRITE(*,*) " "
    deallocate(target_corner_lon,target_corner_lat)
    
    
    !
    ! compute mean height (globally) of topography about sea-level for target grid unfiltered elevation
    !
    vol_target_un     = 0.0D0
    area_target_total = 0.0D0
    DO i=1,ntarget
      area_target_total = area_target_total+area_target(i)
      !    write(*,*) i,vol_target_un,terr_target(i),area_target(i)
      vol_target_un     = vol_target_un+terr_target(i)*area_target(i)
    END DO
    WRITE(*,*) "mean height (globally) of topography about sea-level for target grid unfiltered elevation",&
         vol_target_un/area_target_total,vol_target_un,area_target_total
    
    !
    ! diagnostics
    !
    vol_source     = 0.0D0
    mea_source     = 0.0D0
    area_source    = 0.0D0
    !++jtb
    !   The two lines below moved up before call
    !   to smooth_intermediate_topo
    !
    !allocate ( dA(ncube,ncube),stat=alloc_error )
    !CALL EquiangularAllAreas(ncube, dA)
    !--jtb
    DO jp=1,6
      DO jy=1,ncube
        DO jx=1,ncube
          ii = (jp-1)*ncube*ncube+(jy-1)*ncube+jx
          vol_source = vol_source+terr(ii)*dA(jx,jy)
          !+++ARH
          !if (landfrac(ii)>0.0D0) then
          mea_source   = mea_source  + terr(ii)*dA(jx,jy)
          area_source  = area_source +          dA(jx,jy)
          !else
          !end if
          !---ARH
        END DO
      END DO
    END DO
    WRITE(*,*) "volume of input cubed-sphere terrain           :",vol_source
    WRITE(*,*) "average elevation of input cubed-sphere terrain:",vol_source/(4.0D0*pi)
    WRITE(*,*) "average elevation of input cubed-sphere terrain over land:",vol_source/area_source
    
    DEALLOCATE(dA)
    !+++ARH
    deallocate(landfrac)
    !---ARH
    !
    ! compute variance with respect to cubed-sphere data
    !
    WRITE(*,*) "compute variance with respect to 3km cubed-sphere data: SGH"
    !  
    ! compute mean height (globally) of topography about sea-level for target grid filtered elevation
    !
    vol_target = 0.0
    DO i=1,ntarget
      vol_target = vol_target+terr_target(i)*area_target(i)
    END DO
    WRITE(*,*) "mean height (globally) of topography about sea-level for target grid filtered elevation",&
         vol_target/area_target_total
    WRITE(*,*) "percentage change in mean height between filtered and unfiltered elevations",&
         100.0D0*(vol_target-vol_target_un)/vol_target_un
    WRITE(*,*) "percentage change in mean height between input cubed-sphere and unfiltered elevations",&
         100.0D0*(vol_source-vol_target_un)/vol_source    
    !
    ! Done internal smoothing
    !
    terr_target=0.0
    sgh_target=0.0
    sgh_uf_target=0.0
    do counti=1,jall
      
      i    = weights_lgr_index_all(counti)!!
      !
      ix  = weights_eul_index_all(counti,1)
      iy  = weights_eul_index_all(counti,2)
      ip  = weights_eul_index_all(counti,3)
      !
      ! convert to 1D indexing of cubed-sphere
      !
      ii = (ip-1)*ncube*ncube+(iy-1)*ncube+ix!
      
      wt = weights_all(counti,1)
      
      sgh_target  (i) = sgh_target  (i) + wt*(terr_dev(ix,iy,ip))**2/area_target(i)
      terr_target (i) = terr_target (i) + wt*(terr_sm(ix,iy,ip))/area_target(i) 
      sgh_uf_target(i) = sgh_uf_target(i)+wt*((terr_uf_target(i)-terr(ii))**2)/area_target(i)
      
    end do

    if (linterp_phis) then
      write(*,*) "bilinear interpolation of PHIS from intermediate cubed-sphere grid to target grid"
      CALL bilinear_interp(ncube,ntarget,target_center_lon,target_center_lat,terr_sm(1:ncube,1:ncube,:),terr_target)
    end if


    if(lfind_ridges) then

      allocate( uniqiC( ncube*ncube*6 ), uniqwC( ncube*ncube*6 ), wedgoC( ncube*ncube*6 )  )
      allocate( anisoC( ncube*ncube*6 ), anglxC( ncube*ncube*6 ), mxdisC( ncube*ncube*6 )  )
      allocate( hwdthC( ncube*ncube*6 ), clngtC( ncube*ncube*6 )  )
      allocate( riseqC( ncube*ncube*6 ), fallqC( ncube*ncube*6 )  )
      allocate( mxvrxC( ncube*ncube*6 ), mxvryC( ncube*ncube*6 )  )
      allocate( nodesC( ncube*ncube*6 ), cwghtC( ncube*ncube*6 ) )
      allocate( residHC( ncube*ncube*6 ), residIC( ncube*ncube*6 ) )
      allocate( itrgtC( ncube*ncube*6 )  )
  
 
      call remapridge2cube( ncube,nhalo,nsw, &
           ncube_sph_smooth_coarse,ncube_sph_smooth_fine,lzero_negative_peaks, &
           ldevelopment_diags,lregional_refinement,  &
           rrfac, & 
           uniqiC, uniqwC, anisoC, &
           anglxC,mxdisC,hwdthC,clngtC, &
           riseqC,fallqC,mxvrxC,mxvryC, & 
           nodesC,cwghtC,wedgoC  )

      call residual(ncube, terr_dev, nodesC, residHC, residIC ) 


      call remapridge2target(area_target,target_center_lon,target_center_lat, & 
           weights_eul_index_all(1:jall,:), & 
           weights_lgr_index_all(1:jall),weights_all(1:jall,:),ncube,jall,&
           nreconstruction,ntarget, &
           output_grid, ldevelopment_diags,&
           terr_dev, uniqiC, uniqwC, anisoC, &
           anglxC,mxdisC,hwdthC,clngtC, &
           riseqC,fallqC,mxvrxC,mxvryC,nodesC,cwghtC, &
           residHC,residIC,itrgtC  )

      if (lridgetiles) then 
      call remapridge2tiles ( ntarget,ncube,jall,nreconstruction,     &
           area_target,target_center_lon,target_center_lat,         &
           weights_eul_index_all(1:jall,:), &
           weights_lgr_index_all(1:jall),  &
           weights_all(1:jall,:), &
           uniqiC,uniqwC,itrgtC,wedgoC )
      end if      

      deallocate( uniqiC,uniqwC,anisoC,anglxC,mxdisC,hwdthC,clngtC, &
                  riseqC,fallqC,mxvrxC,mxvryC,nodesC,cwghtC   )


    endif

    if (lwrite_rrfac_to_topo_file) then
      rrfac_target = 0.0_r8
      do counti=1,jall
        
        i    = weights_lgr_index_all(counti)!!
        !
        ix  = weights_eul_index_all(counti,1)
        iy  = weights_eul_index_all(counti,2)
        ip  = weights_eul_index_all(counti,3)
        !
        ! convert to 1D indexing of cubed-sphere
        !
        ii = (ip-1)*ncube*ncube+(iy-1)*ncube+ix!
        
        wt = weights_all(counti,1)
        
        rrfac_target  (i) = rrfac_target  (i) + wt*rrfac(ix,iy,ip)/area_target(i)
      end do
    end if
    DEALLOCATE(weights_all,weights_eul_index_all)
    
    write(*,*) " !!!!!!!!  ******* maxval terr_target " , maxval(terr_target)
    
    !!    if(lfind_ridges)  call paintridgeoncube ( ncube,nhalo,nsb,nsw , terr_dev )
    
    !
    ! zero out small values
    !
    if (llandfrac) then
      do i=1,ntarget
        !+++ARH
        IF (landfrac_target(i)<.001_r8)  landfrac_target(i) = 0.0D0
        !---ARH
      end do
      WRITE(*,*) "min/max of landfac_target                : ",MINVAL(landfrac_target    ),MAXVAL(landfrac_target    )
    end if

    DO i=1,ntarget
      IF (sgh_target(i)     <    0.5)  sgh_target(i)       = 0.0D0
      IF (sgh30_target(i)<       0.5D0) sgh30_target(i)    = 0.0D0
    END DO
    sgh30_target = SQRT(sgh30_target)
    sgh_target = SQRT(sgh_target)

    if (compute_sgh30_from_sgh_fac>0.0D0) then
       write(*,*) "Overwriting SGH30 with SGH*",compute_sgh30_from_sgh_fac
       sgh30_target = compute_sgh30_from_sgh_fac*sgh_target
    end if

    
    WRITE(*,*) "min/max of terr source                   : ",MINVAL(terr),MAXVAL(terr)
    WRITE(*,*) "min/max of terr_target                   : ",MINVAL(terr_target    ),MAXVAL(terr_target    )
    if (lwrite_rrfac_to_topo_file) then
      WRITE(*,*) "min/max of rrfac                       : ",MINVAL(rrfac_target),MAXVAL(rrfac_target)
    end if
    WRITE(*,*) "min/max of landm_coslat_target           : ",&
         MINVAL(landm_coslat_target),MAXVAL(landm_coslat_target)
    WRITE(*,*) "min/max of var30_target                  : ",MINVAL(sgh30_target   ),MAXVAL(sgh30_target   )
    WRITE(*,*) "min/max of var_target                    : ",MINVAL(sgh_target   ),MAXVAL(sgh_target   )
    
    write(*,*) " Model topo output file ",trim(output_fname)

    IF (ltarget_latlon) THEN
      if (lphis_gll) then
        write(*,*) "separate grid for PHIS not supported for lat-lon grids"
        stop
      end if
      CALL wrtncdf_rll(nlon,nlat,lpole,ntarget,terr_target,landfrac_target,sgh_target,sgh30_target,&
           landm_coslat_target,target_center_lon,target_center_lat,output_fname,&
           lfind_ridges,str_creator, command_line_arguments,area_target,llandfrac)
      
    ELSE
      CALL wrtncdf_unstructured(ntarget,terr_target,landfrac_target,sgh_target,sgh30_target,&
           landm_coslat_target,target_center_lon,target_center_lat,target_area,&
           output_fname,lfind_ridges, command_line_arguments,&
           lwrite_rrfac_to_topo_file,rrfac_target,str_creator,area_target,llandfrac)
    END IF
    !
    ! Additionally write a tile-based ridge topo file, in which the nrdg
    ! dimension is maxtiles (discrete ridge objects) rather than nsubr (angle
    ! bins). Written to a separate '_tiles.nc' file so the standard output
    ! above is untouched and the two can be compared side by side.
    !
    if (lridgetiles .and. lfind_ridges .and. .not.ltarget_latlon) then
      ofile = output_fname(1:LEN_TRIM(output_fname)-3)//'_tiles.nc'
      CALL wrtncdf_ridge_tiles(ntarget,ntiles_out,terr_target,landfrac_target,&
           sgh_target,sgh30_target,landm_coslat_target,target_center_lon,&
           target_center_lat,target_area,ofile,command_line_arguments,&
           str_creator,area_target,llandfrac)
    end if
    DEALLOCATE(terr_target,landfrac_target,sgh30_target,sgh_target,landm_coslat_target)
    !---ARH

    DEALLOCATE(target_center_lon, target_center_lat, target_area,area_target)
    if (lwrite_rrfac_to_topo_file) deallocate (rrfac_target,target_rrfac)
    !**********************************************************************************************************************************
    !
    ! Dual grid physics grid configuration
    !
    !**********************************************************************************************************************************
    if (lphis_gll) then
      call read_target_grid(grid_descriptor_fname_gll,lregional_refinement,ltarget_latlon,lpole,nlat,nlon,ntarget,ncorner,nrank,&
           target_corner_lon, target_corner_lat, target_center_lon, target_center_lat, target_area, target_rrfac)
      allocate (terr_target(ntarget))
      if (linterp_phis) then
        CALL bilinear_interp(ncube,ntarget,target_center_lon,target_center_lat,terr_sm(1:ncube,1:ncube,:),terr_target)
      else
        allocate (weights_all(jall_anticipated,nreconstruction),stat=alloc_error )
        allocate (weights_eul_index_all(jall_anticipated,3),stat=alloc_error )
        allocate (weights_lgr_index_all(jall_anticipated),stat=alloc_error )
        weights_all = 0.0_r8
        weights_eul_index_all = 0
        weights_lgr_index_all = 0
        jall=jall_anticipated
        
        write(*,*) "Compute overlap weights for GLL grid: "
        CALL overlap_weights(weights_lgr_index_all,weights_eul_index_all,weights_all,&
             jall,ncube,ngauss,ntarget,ncorner,jmax_segments,target_corner_lon,target_corner_lat,nreconstruction,ldbg)
        
        allocate (area_target(ntarget))
        
        area_target = 0.0
        do counti=1,jall
          i    = weights_lgr_index_all(counti)
          wt = weights_all(counti,1)
          area_target        (i) = area_target(i) + wt
        end do
        
        write(*,*) "Remapping terrain"
        
        terr_target=0.0
        do counti=1,jall        
          i    = weights_lgr_index_all(counti)!!
          !
          ix  = weights_eul_index_all(counti,1)
          iy  = weights_eul_index_all(counti,2)
          ip  = weights_eul_index_all(counti,3)
          !
          ! convert to 1D indexing of cubed-sphere
          !
          ii = (ip-1)*ncube*ncube+(iy-1)*ncube+ix!
          
          wt = weights_all(counti,1)
          
          terr_target (i) = terr_target (i) + wt*(terr_sm(ix,iy,ip))/area_target(i) 
        end do
        DEALLOCATE(weights_all,weights_eul_index_all)
      end if
      CALL wrtncdf_unstructured_append_phis(ntarget,terr_target, &
           target_center_lon,target_center_lat,output_fname)
    end if
    end program convterr
    
  subroutine print_help
    write (6,*) "THIS NEEDS TO BE UPDATED"
    write (6,*) "Usage: cube_to_target [options] ..."
    write (6,*) "Options:"
    write (6,*) " "
    write (6,*) "    STANDARD OPTIONS"
    write (6,*) " "
    write (6,*) "-u, --name_email_of_creator=<string> [required] -> name and Email address of creator"
    write (6,*) "-g, --grid_descriptor_file=<string>  [required] -> ESMF or SCRIP compliant grid descriptor file"
    write (6,*) "-i, --intermediate_cs_name=<string>  [required] -> intermediate cubed-sphere topo file (usually ncube3000)"
    write (6,*) "-o, --output_grid=<string>           [required] -> identifier for output grid (e.g. ne30np4, f09x1.25, ..)"    
    write (6,*) "-c, --smoothing_scale=<real> (in km)            -> standard 'climate' smoothing is -c=100 for 1 degree"
    write (6,*) "-q, --output_data_directory=<string>            -> data output directory (default is output)"
    write (6,*) " "
    write (6,*) "    REGIONAL REFINEMENT OPTIONS"
    write (6,*) " "
    write (6,*) "-y, --rrfac_max=<int>   [required for var res]  -> maximum refinement level"
    write (6,*) "-v, --rrfac_manipulation                        -> enable manipulation of rrfac (used for spectral-element grids)"
    write (6,*) " "
    write (6,*) "    DISTANCE WEIGHTED SMOOTHER OPTIONS (DEFAULT IS LAPLACIAN)"
    write (6,*) " "
    write (6,*) "-b, --distance_weighted_smoother                -> enable distance weighted smoother"
    write (6,*) "-p, --use_prefilter                             -> -b smoother option"
    write (6,*) "-f, --fine_radius=<int>                         -> "
    write (6,*) " "
    write (6,*) "   LAPLACIAN SMOOTHER OPTIONS"
    write (6,*) " "
    write (6,*) "-m, --smoothing_over_ocean                      -> do not restrict smoother to only smooth over land"
    write (6,*) "-e, --fine_smoothing_scale=<real> (in km)       -> band-pass: additionally low-pass terr_dev at this"
    write (6,*) "                                                   scale. Must be < smoothing_scale. <=0 disables."
    write (6,*) "-l, --smooth_phis_numcycle                      -> number of subcycles for Laplacian smoother (for stability)"
    write (6,*) " "
    write (6,*) "   MISCELLANEOUS OPTIONS"
    write (6,*) " "
    write (6,*) "-r, --no_ridges                                 -> do not compute sub-grid-scale ridges"
    write (6,*) "-w, --ridge_window_ratio=<real>                 -> scale factor on default ridge-analysis"
    write (6,*) "                                                   window half-width (default 1.0)"
    write (6,*) "-k, --ridge_iter=<int>                          -> max passes of the per-peak ridge analysis,"
    write (6,*) "                                                   re-centred on the crest each pass (default 1)"
    write (6,*) "-5, --wedge_method=<int>                        -> 3-point wedge: 1 = original node-based search,"
    write (6,*) "                                                   2 = rms_wedge (default)"
    write (6,*) "-6, --gauss_scales=<s1,s2,...>                  -> Gaussian widths (km, index space) for the ridge-scale"
    write (6,*) "                                                   analysis of terr_dev; adds gauss_scale, gauss_strength,"
    write (6,*) "                                                   gauss_angle to the topo_smooth file (max 20)"
    write (6,*) "-7, --adaptive_window=<c1,c2,...>               -> adaptive ridge window nswx = c*sigma/dx, clamped to"
    write (6,*) "                                                   [4, nsw]; one c, or one per ridge_iter pass. Needs"
    write (6,*) "                                                   --gauss_scales. ridge_window_ratio sets the ceiling nsw"
    write (6,*) "-x, --stop_after_smooth                         -> stop after smoothing"
    write (6,*) "-1, --ridge2tiles                               -> ??? "
    write (6,*) "-z, --development_diags                         -> enable development diagnostics (for developers)"
    write (6,*) " "
    write (6,*) "-t, --smooth_topo_file=<string>                 -> use pre-compured smooth topo file"
    write (6,*) "-d, --write_rrfac_to_topo_file                  -> write rrfac to final topo file (usually for debugging)"
    write (6,*) " "
    write (6,*) "-n, --source_data_identifier=<string>           -> source topo data identifier"
    write (6,*) "                                                   (default gmted2010_modis_bedmachine)"
    write (6,*) " "
    write (6,*) "-a, --grid_descriptor_file_gll=<string>         -> grid descriptor file for dual grid configurations"
    write (6,*) "-s, --interpolate_phis                          -> bilinear interpolate PHIS to target grid (instead of remapping)"
    write (6,*) "-j, --jmax_segments                             -> max number of overlap segments"


    stop
  end subroutine print_help
  !
  !
  !
  !+++ARH
  !subroutine wrtncdf_unstructured(n,terr,landfrac,sgh,sgh30,landm_coslat,lon,lat,area,output_fname,lfind_ridges)
  subroutine wrtncdf_unstructured(n,terr,landfrac,sgh,sgh30,landm_coslat,lon,lat,area,&
       output_fname,lfind_ridges,command_line_arguments,&
       lwrite_rrfac_to_topo_file,rrfac_target,str_creator,area_target,llandfrac)
    !---ARH
    use shared_vars, only : rad2deg
    use shr_kind_mod, only: r8 => shr_kind_r8
    use shared_vars, only : terr_uf_target, sgh_uf_target
    use ridge_ana, only: nsubr, mxdis_target, mxvrx_target, mxvry_target, ang22_target, &
         anglx_target, aniso_target, anixy_target, hwdth_target, wghts_target, & 
         clngt_target, cwght_target, count_target,riseq_target,grid_length_scale, &
         fallq_target, isovar_target, isowgt_target
    
    
    
    implicit none
    
#     include         <netcdf.inc>
    
    !
    ! Dummy arguments
    !
    integer, intent(in) :: n
    !+++ARH
    real(r8),dimension(n), intent(in)   :: terr,landfrac,sgh,sgh30,lon,lat,landm_coslat,area,area_target !xxx can we remove area_target?
    !---ARH
    character(len=1024),   intent(in) :: output_fname
    logical,               intent(in) :: lfind_ridges
    character(len=1024),   intent(in) :: command_line_arguments
    logical,               intent(in) :: lwrite_rrfac_to_topo_file
    real(r8),dimension(n), intent(in) :: rrfac_target
    character(len=1024),   intent(in) :: str_creator
    logical,               intent(in) :: llandfrac
    !
    ! Local variables
    !
    integer            :: foutid     ! Output file id
    integer            :: lonvid
    integer            :: latvid
    integer            :: terrid, areaid!,nid
    !+++ARH
    !integer            :: landfracid,sghid,sgh30id,landm_coslatid
    integer            :: landfracid,sghid,sgh30id,landm_coslatid
    !---ARH
    integer             :: mxdisid, ang22id, anixyid, anisoid, mxvrxid, mxvryid, hwdthid, wghtsid, anglxid, gbxarid
    integer             :: sghufid, terrufid, clngtid, cwghtid, countid,riseqid,fallqid,rrfacid,isovarid,isowgtid
    integer             :: ThisId
    
    integer            :: status    ! return value for error control of netcdf routin
    !  integer, dimension(2) :: nc_lat_vid,nc_lon_vid
    character (len=8)  :: datestring
    integer, dimension(2) :: nid
    
    real(r8), parameter :: fillvalue = 1.d36
    character(len=1024) :: str
    
    !
    !  Create NetCDF file for output
    !
    print *,"Create NetCDF file for output"
    status = nf_create (trim(output_fname), NF_64BIT_DATA, foutid)
    if (status .ne. NF_NOERR) call handle_err(status)
    !
    ! Create dimensions for output
    !
    status = nf_def_dim (foutid, 'ncol', n, nid(1))
    if (status .ne. NF_NOERR) call handle_err(status)
    !
    
    if (Lfind_ridges) then 
      status = nf_def_dim (foutid, 'nrdg', nsubr, nid(2))
      if (status .ne. NF_NOERR) call handle_err(status)
    endif
    
    !
    !
    ! Create variable for output
    !
    print *,"Create variable for output"
    status = nf_def_var (foutid,'PHIS', NF_DOUBLE, 1, nid(1), terrid)
    if (status .ne. NF_NOERR) then
      call handle_err(status)
      write(*,*) "PHIS error"
    end if

    if (lwrite_rrfac_to_topo_file) then
      status = nf_def_var (foutid,'rrfac', NF_DOUBLE, 1, nid(1), rrfacid)
      if (status .ne. NF_NOERR) then
        call handle_err(status)
        write(*,*) "RRFAC error"
      end if
    end if

    if (llandfrac) then
      !+++ARH  
      status = nf_def_var (foutid,'LANDFRAC', NF_DOUBLE, 1, nid(1), landfracid)
      if (status .ne. NF_NOERR) call handle_err(status)
      !---ARH  
    end if
    status = nf_def_var (foutid,'SGH', NF_DOUBLE, 1, nid(1), sghid)
    if (status .ne. NF_NOERR) then
      call handle_err(status)
      write(*,*) "SGH error"
    end if
    
    status = nf_def_var (foutid,'SGH30', NF_DOUBLE, 1, nid(1), sgh30id)
    if (status .ne. NF_NOERR) then
      call handle_err(status)
      write(*,*) "SGH30 error"
    end if
    
    status = nf_def_var (foutid,'LANDM_COSLAT', NF_DOUBLE, 1, nid, landm_coslatid)
    if (status .ne. NF_NOERR) then
      call handle_err(status)
      write(*,*) "LANDM_COSLAT error"
    end if
    !
    status = nf_def_var (foutid,'area', NF_DOUBLE, 1, nid(1), areaid)
    if (status .ne. NF_NOERR) then
      call handle_err(status)
      write(*,*) "area error"
    end if
    
    status = nf_def_var (foutid,'lat', NF_DOUBLE, 1, nid(1), latvid)
    if (status .ne. NF_NOERR) then
      call handle_err(status)
      write(*,*) "lat error"
    end if
    
    status = nf_def_var (foutid,'lon', NF_DOUBLE, 1, nid(1), lonvid)
    if (status .ne. NF_NOERR) then
      call handle_err(status)
      write(*,*) "lon error"
    end if
    
    if (Lfind_ridges) then 
      status = nf_def_var (foutid,'ISOVAR', NF_DOUBLE, 1, nid(1), isovarid)
      if (status .ne. NF_NOERR) then
        call handle_err(status)
        write(*,*) "ISOVAR error"
      end if      
      status = nf_def_var (foutid,'ISOWGT', NF_DOUBLE, 1, nid(1), isowgtid)
      if (status .ne. NF_NOERR) then
        call handle_err(status)
        write(*,*) "ISOWGT error"
      end if
      status = nf_def_var (foutid,'GBXAR', NF_DOUBLE, 1, nid(1), gbxarid)
      if (status .ne. NF_NOERR) then
        call handle_err(status)
        write(*,*) "GBXAR error"
      end if
      status = nf_def_var (foutid,'MXDIS', NF_DOUBLE, 2, nid , mxdisid)
      if (status .ne. NF_NOERR) then
        call handle_err(status)
        write(*,*) "MXDIS error"
      end if
      status = nf_def_var (foutid,'RISEQ', NF_DOUBLE, 2, nid , riseqid)
      if (status .ne. NF_NOERR) then
        call handle_err(status)
        write(*,*) "RISEQ error"
      end if
      status = nf_def_var (foutid,'FALLQ', NF_DOUBLE, 2, nid , fallqid)
      if (status .ne. NF_NOERR) then
        call handle_err(status)
        write(*,*) "FALLQ error"
      endif      
      status = nf_def_var (foutid,'ANGLL', NF_DOUBLE, 2, nid , ang22id)
      if (status .ne. NF_NOERR) then
        call handle_err(status)
        write(*,*) "ANGLL error"
      end if
      status = nf_def_var (foutid,'ANGLX', NF_DOUBLE, 2, nid , anglxid)
      if (status .ne. NF_NOERR) then
        call handle_err(status)
        write(*,*) "ANGLX error"
      endif
      status = nf_def_var (foutid,'ANISO', NF_DOUBLE, 2, nid , anisoid)
      if (status .ne. NF_NOERR) then
        call handle_err(status)
        write(*,*) "ANISO error"
      end if
      status = nf_def_var (foutid,'ANIXY', NF_DOUBLE, 2, nid , anixyid)
      if (status .ne. NF_NOERR) then
        call handle_err(status)
        write(*,*) "ANIXY error"
      end if
      status = nf_def_var (foutid,'HWDTH', NF_DOUBLE, 2, nid , hwdthid)
      if (status .ne. NF_NOERR) then
        call handle_err(status)
        write(*,*) "HWDTH error"
      end if
      status = nf_def_var (foutid,'CLNGT', NF_DOUBLE, 2, nid , clngtid)
      if (status .ne. NF_NOERR) then
        call handle_err(status)
        write(*,*) "CLNGT error"
      end if
      
    endif
    
    
    
    !
    ! Create attributes for output variables
    !
    status = nf_put_att_text (foutid,terrid,'long_name', 21, 'surface geopotential')
    status = nf_put_att_text (foutid,terrid,'units', 5, 'm2/s2')
    status = nf_put_att_double (foutid, terrid, 'missing_value', nf_double, 1, fillvalue)
    status = nf_put_att_double (foutid, terrid, '_FillValue'   , nf_double, 1, fillvalue)
    !        status = nf_put_att_text (foutid,terrid,'filter', 35, 'area averaged from USGS 30-sec data')
    if (lwrite_rrfac_to_topo_file) then
      status = nf_put_att_text (foutid,rrfacid,'long_name', 17, 'refinement factor')
      status = nf_put_att_text (foutid,rrfacid,'units', 0, '')
      status = nf_put_att_double (foutid, rrfacid, 'missing_value', nf_double, 1, fillvalue)
      status = nf_put_att_double (foutid, rrfacid, '_FillValue'   , nf_double, 1, fillvalue)
    end if
    
    status = nf_put_att_double (foutid, sghid, 'missing_value', nf_double, 1, fillvalue)
    status = nf_put_att_double (foutid, sghid, '_FillValue'   , nf_double, 1, fillvalue)
    status = nf_put_att_text   (foutid, sghid, 'long_name' , 48, &
         'standard deviation of 3km cubed-sphere elevation and target grid elevation')
    status = nf_put_att_text   (foutid, sghid, 'units'     , 1, 'm')
    !        status = nf_put_att_text   (foutid, sghid, 'filter'    , 4, 'none')
    
    status = nf_put_att_double (foutid, sgh30id, 'missing_value', nf_double, 1, fillvalue)
    status = nf_put_att_double (foutid, sgh30id, '_FillValue'   , nf_double, 1, fillvalue)
    status = nf_put_att_text   (foutid, sgh30id, 'long_name' , 49, &
         'standard deviation of 30s elevation from 3km cubed-sphere cell average height')
    status = nf_put_att_text   (foutid, sgh30id, 'units'     , 1, 'm')
    !        status = nf_put_att_text   (foutid, sgh30id, 'filter'    , 4, 'none')
    
    status = nf_put_att_double (foutid, landm_coslatid, 'missing_value', nf_double, 1, fillvalue)
    status = nf_put_att_double (foutid, landm_coslatid, '_FillValue'   , nf_double, 1, fillvalue)
    status = nf_put_att_text   (foutid, landm_coslatid, 'long_name' , 23, 'smoothed land fraction')
    status = nf_put_att_text   (foutid, landm_coslatid, 'filter'    , 4, 'none')
    if (llandfrac) then
      !+++ARH  
      status = nf_put_att_double (foutid, landfracid, 'missing_value', nf_double, 1, fillvalue)
      status = nf_put_att_double (foutid, landfracid, '_FillValue'   , nf_double, 1, fillvalue)
      status = nf_put_att_text   (foutid, landfracid, 'long_name', 21, 'gridbox land fraction')
      !!        status = nf_put_att_text   (foutid, landfracid, 'filter', 40, 'area averaged from 30-sec USGS raw data')
      !---ARH  
    end if
    
    status = nf_put_att_double (foutid, areaid, 'missing_value', nf_double, 1, fillvalue)
    status = nf_put_att_double (foutid, areaid, '_FillValue'   , nf_double, 1, fillvalue)
    status = nf_put_att_text   (foutid, areaid, 'long_name' , 24, &
         'area of target grid cell')
    status = nf_put_att_text   (foutid, areaid, 'units'     , 1, 'm+2')
    
    status = nf_put_att_text (foutid,latvid,'long_name', 8, 'latitude')
    if (status .ne. NF_NOERR) call handle_err(status)
    status = nf_put_att_text (foutid,latvid,'units', 13, 'degrees_north')
    if (status .ne. NF_NOERR) call handle_err(status)
    !        status = nf_put_att_text (foutid,latvid,'units', 21, 'cell center locations')
    !        if (status .ne. NF_NOERR) call handle_err(status)
    
    status = nf_put_att_text (foutid,lonvid,'long_name', 9, 'longitude')
    if (status .ne. NF_NOERR) call handle_err(status)
    status = nf_put_att_text (foutid,lonvid,'units', 12, 'degrees_east')
    if (status .ne. NF_NOERR) call handle_err(status)
    !        status = nf_put_att_text (foutid,lonvid,'units' , 21, 'cell center locations')
    !        if (status .ne. NF_NOERR) call handle_err(status)

    if (Lfind_ridges) then 
       ThisId = mxdisid
       status = nf_put_att_double (foutid, ThisId, 'missing_value', nf_double, 1, fillvalue)
       status = nf_put_att_double (foutid, ThisId, '_FillValue'   , nf_double, 1, fillvalue)
       status = nf_put_att_text   (foutid, ThisId, 'long_name' , 48, &
       'Obtsacle height diagnosed by ridge-finding alg. ')
       status = nf_put_att_text   (foutid, ThisId, 'units'     , 1, 'm')
       status = nf_put_att_text   (foutid, ThisId, 'filter'    , 4, 'none')

       ThisId = riseqid
       status = nf_put_att_double (foutid, ThisId, 'missing_value', nf_double, 1, fillvalue)
       status = nf_put_att_double (foutid, ThisId, '_FillValue'   , nf_double, 1, fillvalue)
       status = nf_put_att_text   (foutid, ThisId, 'long_name' , 38, &
       'Rise to peak from left (ridge_finding)')
       !12345678901234567890123456789012345678901234567890
       !         10        20        30        40        
       status = nf_put_att_text   (foutid, ThisId, 'units'     , 1, 'm')
       status = nf_put_att_text   (foutid, ThisId, 'filter'    , 4, 'none')

       ThisId = fallqid
       status = nf_put_att_double (foutid, ThisId, 'missing_value', nf_double, 1, fillvalue)
       status = nf_put_att_double (foutid, ThisId, '_FillValue'   , nf_double, 1, fillvalue)
       status = nf_put_att_text   (foutid, ThisId, 'long_name' , 43, &
       'Fall from peak toward right (ridge_finding)')
       !12345678901234567890123456789012345678901234567890
       !         10        20        30        40        
       status = nf_put_att_text   (foutid, ThisId, 'units'     , 1, 'm')
       status = nf_put_att_text   (foutid, ThisId, 'filter'    , 4, 'none')

       ThisId = ang22id
       status = nf_put_att_double (foutid, ThisId, 'missing_value', nf_double, 1, fillvalue)
       status = nf_put_att_double (foutid, ThisId, '_FillValue'   , nf_double, 1, fillvalue)
       status = nf_put_att_text   (foutid, ThisId, 'long_name' , 48, &
       'Ridge orientation clockwise from true north     ')
       !12345678901234567890123456789012345678901234567890
       !         10        20        30        40        
       status = nf_put_att_text   (foutid, ThisId, 'units'     , 7, 'degrees')
       status = nf_put_att_text   (foutid, ThisId, 'filter'    , 4, 'none')

       ThisId = anglxid
       status = nf_put_att_double (foutid, ThisId, 'missing_value', nf_double, 1, fillvalue)
       status = nf_put_att_double (foutid, ThisId, '_FillValue'   , nf_double, 1, fillvalue)
       status = nf_put_att_text   (foutid, ThisId, 'long_name' , 61, &
       'Ridge orientation clockwise from b-axis in cubed sphere panel')
       !1234567890123456789012345678901234567890123456789012345678901
       !         10        20        30        40        50        60
       status = nf_put_att_text   (foutid, ThisId, 'units'     , 7, 'degrees')
       status = nf_put_att_text   (foutid, ThisId, 'filter'    , 4, 'none')

       ThisId = hwdthid
       status = nf_put_att_double (foutid, ThisId, 'missing_value', nf_double, 1, fillvalue)
       status = nf_put_att_double (foutid, ThisId, '_FillValue'   , nf_double, 1, fillvalue)
       status = nf_put_att_text   (foutid, ThisId, 'long_name' , 21, &
       'Estimated Ridge width')
       !12345678901234567890123456789012345678901234567890
       !         10        20        30        40        
       status = nf_put_att_text   (foutid, ThisId, 'units'     , 2, 'km')
       status = nf_put_att_text   (foutid, ThisId, 'filter'    , 4, 'none')

       ThisId = clngtid
       status = nf_put_att_double (foutid, ThisId, 'missing_value', nf_double, 1, fillvalue)
       status = nf_put_att_double (foutid, ThisId, '_FillValue'   , nf_double, 1, fillvalue)
       status = nf_put_att_text   (foutid, ThisId, 'long_name' , 34, &
       'Estimated Ridge length along crest')
       !12345678901234567890123456789012345678901234567890
       !         10        20        30        40        
       status = nf_put_att_text   (foutid, ThisId, 'units'     , 2, 'km')
       status = nf_put_att_text   (foutid, ThisId, 'filter'    , 4, 'none')

       ThisId = anixyid
       status = nf_put_att_double (foutid, ThisId, 'missing_value', nf_double, 1, fillvalue)
       status = nf_put_att_double (foutid, ThisId, '_FillValue'   , nf_double, 1, fillvalue)
       status = nf_put_att_text   (foutid, ThisId, 'long_name' , 42, &
       'Variance ratio: cross/(cross+length) -wise')
       !12345678901234567890123456789012345678901234567890
       !         10        20        30        40        
       status = nf_put_att_text   (foutid, ThisId, 'units'     , 1, '1')
       status = nf_put_att_text   (foutid, ThisId, 'filter'    , 4, 'none')

       ThisId = anisoid
       status = nf_put_att_double (foutid, ThisId, 'missing_value', nf_double, 1, fillvalue)
       status = nf_put_att_double (foutid, ThisId, '_FillValue'   , nf_double, 1, fillvalue)
       status = nf_put_att_text   (foutid, ThisId, 'long_name' , 36, &
       'Variance fraction explained by ridge')
       !12345678901234567890123456789012345678901234567890
       !         10        20        30        40        
       status = nf_put_att_text   (foutid, ThisId, 'units'     , 1, '1')
       status = nf_put_att_text   (foutid, ThisId, 'filter'    , 4, 'none')

       ThisId = isovarid
       status = nf_put_att_double (foutid, ThisId, 'missing_value', nf_double, 1, fillvalue)
       status = nf_put_att_double (foutid, ThisId, '_FillValue'   , nf_double, 1, fillvalue)
       status = nf_put_att_text   (foutid, ThisId, 'long_name' , 45, &
       'Residual variance from topo NOT rep by ridges')
       !12345678901234567890123456789012345678901234567890
       !         10        20        30        40        
       status = nf_put_att_text   (foutid, ThisId, 'units'     , 1, 'm')
       status = nf_put_att_text   (foutid, ThisId, 'filter'    , 4, 'none')

       status = nf_put_att_double (foutid, isowgtid, 'missing_value', nf_double, 1, fillvalue)
       status = nf_put_att_double (foutid, isowgtid, '_FillValue'   , nf_double, 1, fillvalue)
       status = nf_put_att_text   (foutid, isowgtid, 'long_name' , 32, &
       'area weight of residual variance')
       !12345678901234567890123456789012345678901234567890
       !         10        20        30        40        
       status = nf_put_att_text   (foutid, isowgtid, 'units'     , 1, '1')


       ThisId=gbxarid
       status = nf_put_att_double (foutid, ThisId, 'missing_value', nf_double, 1, fillvalue)
       status = nf_put_att_double (foutid, ThisId, '_FillValue'   , nf_double, 1, fillvalue)
       status = nf_put_att_text   (foutid, ThisId, 'long_name' , 46, &
       'angular area of target grid cell from scheme')
       !12345678901234567890123456789012345678901234
       !              10        20        30        40
       status = nf_put_att_text   (foutid, ThisId, 'units'     , 7, 'm+2 m-2')
       status = nf_put_att_text   (foutid, ThisId, 'filter'    , 4, 'none')
    end if

    call wrt_cesm_meta_data(foutid,command_line_arguments,str_creator)
    !
    ! End define mode for output file
    !
    status = nf_enddef (foutid)
    if (status .ne. NF_NOERR) call handle_err(status)
    !
    ! Write variable for output
    !
    print*,"writing terrain data",MINVAL(terr),MAXVAL(terr)
#ifdef idealized_test
    status = nf_put_var_double (foutid, terrid, terr)
#else
    status = nf_put_var_double (foutid, terrid, terr*9.80616)
#endif
    if (status .ne. NF_NOERR) call handle_err(status)
    print*,"done writing terrain data"

    if (lwrite_rrfac_to_topo_file) then
      status = nf_put_var_double (foutid, rrfacid, rrfac_target)
      if (status .ne. NF_NOERR) call handle_err(status)
      print*,"done writing rrfac data"
    end if
    if (llandfrac) then
      !+++ARH  
      print*,"writing landfrac data",MINVAL(landfrac),MAXVAL(landfrac)
      status = nf_put_var_double (foutid, landfracid, landfrac)
      if (status .ne. NF_NOERR) call handle_err(status)
      print*,"done writing landfrac data"
      !---ARH  
    end if
    print*,"writing sgh data",MINVAL(sgh),MAXVAL(sgh)
    status = nf_put_var_double (foutid, sghid, sgh)
    if (status .ne. NF_NOERR) call handle_err(status)
    print*,"done writing sgh data"
    
    print*,"writing sgh30 data",MINVAL(sgh30),MAXVAL(sgh30)
    status = nf_put_var_double (foutid, sgh30id, sgh30)
    if (status .ne. NF_NOERR) call handle_err(status)
    print*,"done writing sgh30 data"
    
    print*,"writing landm_coslat data",MINVAL(landm_coslat),MAXVAL(landm_coslat)
    status = nf_put_var_double (foutid, landm_coslatid, landm_coslat)
    if (status .ne. NF_NOERR) call handle_err(status)
    print*,"done writing sgh30 data"
    !
    print*,"writing area data",MINVAL(area ),MAXVAL(area)
    status = nf_put_var_double (foutid, areaid, area)
    if (status .ne. NF_NOERR) call handle_err(status)
    print*,"done writing area data"
    
    print*,"writing lat data"
    if (maxval(lat)<45.0) then
      status = nf_put_var_double (foutid, latvid, lat*rad2deg)
    else
      status = nf_put_var_double (foutid, latvid, lat)
    endif
    if (status .ne. NF_NOERR) call handle_err(status)
    print*,"done writing lat data"
    
    print*,"writing lon data"
    if (maxval(lon)<100.0) then
      status = nf_put_var_double (foutid, lonvid, lon*rad2deg)    
    else
      status = nf_put_var_double (foutid, lonvid, lon)
    end if
    
    if (status .ne. NF_NOERR) call handle_err(status)
    print*,"done writing lon data"
    
    if (Lfind_ridges) then 
      print*,"writing MXDIS data",MINVAL(mxdis_target),MAXVAL(mxdis_target)
      status = nf_put_var_double (foutid, mxdisid, mxdis_target )
      if (status .ne. NF_NOERR) call handle_err(status)
      print*,"done writing MXDIS data"
      
      print*,"writing RISEQ  data",MINVAL(riseq_target),MAXVAL(riseq_target)
      status = nf_put_var_double (foutid, riseqid, riseq_target)
      if (status .ne. NF_NOERR) call handle_err(status)
      print*,"done writing RISEQ data"
      
      print*,"writing FALLQ  data",MINVAL(fallq_target),MAXVAL(fallq_target)
      status = nf_put_var_double (foutid, fallqid, fallq_target)
      if (status .ne. NF_NOERR) call handle_err(status)
      print*,"done writing FALLQ data"
      
      print*,"writing ANGLL data",MINVAL(ang22_target),MAXVAL(ang22_target)
      status = nf_put_var_double (foutid, ang22id, ang22_target )
      if (status .ne. NF_NOERR) call handle_err(status)
      print*,"done writing ANGLL data"
      
      print*,"writing ANGLX  data",MINVAL(anglx_target),MAXVAL(anglx_target)
      status = nf_put_var_double (foutid, anglxid, anglx_target)
      if (status .ne. NF_NOERR) call handle_err(status)
      print*,"done writing ANGLX data"
      
      print*,"writing ANISO  data",MINVAL(aniso_target),MAXVAL(aniso_target)
      status = nf_put_var_double (foutid, anisoid, aniso_target)
      if (status .ne. NF_NOERR) call handle_err(status)
      print*,"done writing ANISO data"
      
      print*,"writing ANIXY  data",MINVAL(anixy_target),MAXVAL(anixy_target)
      status = nf_put_var_double (foutid, anixyid, anixy_target)
      if (status .ne. NF_NOERR) call handle_err(status)
      print*,"done writing ANIXY data"
      
      print*,"writing HWDTH  data",MINVAL(hwdth_target),MAXVAL(hwdth_target)
      status = nf_put_var_double (foutid, hwdthid, hwdth_target)
      if (status .ne. NF_NOERR) call handle_err(status)
      print*,"done writing HWDTH data"
            
      print*,"writing CLNGT  data",MINVAL(clngt_target),MAXVAL(clngt_target)
      status = nf_put_var_double (foutid, clngtid, clngt_target)
      if (status .ne. NF_NOERR) call handle_err(status)
      print*,"done writing CLNGT data"
            
      print*,"writing ISOWGT  data",MINVAL(isowgt_target),MAXVAL(isowgt_target)
      status = nf_put_var_double (foutid, isowgtid, isowgt_target)
      if (status .ne. NF_NOERR) call handle_err(status)
      print*,"done writing ISOWGT data"
      
      print*,"writing ISOVAR  data",MINVAL(isovar_target),MAXVAL(isovar_target)
      status = nf_put_var_double (foutid, isovarid, isovar_target)
      if (status .ne. NF_NOERR) call handle_err(status)
      print*,"done writing ISOVAR data"
      
      print*,"writing GBXAR  data",MINVAL(area_target),MAXVAL(area_target)
      status = nf_put_var_double (foutid, gbxarid, area_target)
      if (status .ne. NF_NOERR) call handle_err(status)
      print*,"done writing GBXAR data"
      
    endif    
    !
    ! Close output file
    !
    print *,"close file"
    status = nf_close (foutid)
    if (status .ne. NF_NOERR) call handle_err(status)
  end subroutine wrtncdf_unstructured

!*******************************************************************************
! wrtncdf_ridge_tiles
!
! Writes a complete, CAM-readable topo file in which the ridge variables come
! from the *tile* arrays produced by remapridge2tiles, rather than from the
! angle-binned *_target arrays written by wrtncdf_unstructured.
!
! The only structural difference from wrtncdf_unstructured is that the 'nrdg'
! dimension is maxtiles (objects per target cell) instead of nsubr (angle bins).
! Variable names, types and attributes are unchanged, so CAM's ridge scheme
! reads this file exactly as it reads the existing one.
!
! Two corrections are applied here rather than in ridge_ana, so that
! Ridge_tile_map.dat keeps its native units:
!
!   1. HWDTH is scaled by grid_length_scale to convert cube-cell counts to km.
!      CLNGT is NOT: it comes from clnin_tiles, the IN-COLUMN crest length that
!      remapridge2tiles already builds in km from LnObject. The whole-ridge
!      length is written separately as CLNGT_RDG.
!   2. Unused tile slots hold -9999 and are zeroed, so that CAM never sees a
!      fill value as an obstacle height.
!
! Paste into cube_to_target.F90 after wrtncdf_unstructured.
!
! Requires in ridge_ana: mxdis_tiles, aniso_tiles, anglx_tiles, angll_tiles,
! hwdth_tiles, clngt_tiles, anixy_tiles, wghts_tiles, riseq_tiles, fallq_tiles
! and ntiles_out to be PUBLIC. See the companion patch.
!*******************************************************************************
subroutine wrtncdf_ridge_tiles(n,nrdg,terr,landfrac,sgh,sgh30,landm_coslat,lon,lat,area,&
     output_fname,command_line_arguments,str_creator,area_target,llandfrac)

  use shr_kind_mod, only: r8 => shr_kind_r8
  use shared_vars,  only: rad2deg
  use ridge_ana,    only: mxdlfw_tiles, hwdlfw_tiles, rislfw_tiles, fallfw_tiles  ! ++jtb Dec 20 2026
  use ridge_ana,    only: mxdeff_tiles, riseff_tiles, faleff_tiles                ! ++jtb Dec 20 2026
  use ridge_ana,    only: mxdis_tiles, aniso_tiles, anglx_tiles, angll_tiles, &
                          hwdth_tiles, clngt_tiles, clnin_tiles,             &
                          anixy_tiles, wghts_tiles,                          &
                          riseq_tiles, fallq_tiles, latc_tiles, lonc_tiles,   &
                          hwdeff_tiles, hwdefr_tiles, hwdeff_tiles_fall,      &
                          uniqid_tiles,                                        &
                          isovar_target, isowgt_target, grid_length_scale

  implicit none

#     include         <netcdf.inc>

  !
  ! Dummy arguments
  !
  integer,               intent(in) :: n          ! ncol  (= ntarget)
  integer,               intent(in) :: nrdg       ! ridges per column (= maxtiles)
  real(r8),dimension(n), intent(in) :: terr,landfrac,sgh,sgh30,lon,lat
  real(r8),dimension(n), intent(in) :: landm_coslat,area,area_target
  character(len=1024),   intent(in) :: output_fname
  character(len=1024),   intent(in) :: command_line_arguments
  character(len=1024),   intent(in) :: str_creator
  logical,               intent(in) :: llandfrac
  !
  ! Local variables
  !
  integer :: foutid
  integer :: nid(2)
  integer :: terrid, landfracid, sghid, sgh30id, landm_coslatid, areaid
  integer :: latvid, lonvid, isovarid, isowgtid, gbxarid
  integer :: mxdisid, ang22id, anglxid, anisoid, anixyid
  integer :: hwdthid, clngtid, clngrid, wghtsid, riseqid, fallqid
  integer :: hwdeffid, hwdefrid, hwdeffid_fall   ! ++jtb Nov 22 2026
  integer :: mxdlfwid, hwdlfwid, rislfwid, fallfwid   ! ++jtb Dec 20 2026
  integer :: mxdeffid, riseffid, faleffid             ! ++jtb Dec 20 2026
  integer :: latcid,  loncid, uniqidid
  integer :: status

  real(r8), allocatable :: tmp(:,:)

  real(r8), parameter :: fillvalue = 1.d36
  real(r8), parameter :: EMPTY_TILE = -900.0_r8   ! catches -9000 and -9999

!-------------------------------------------------------------------------------
  write(*,*) " "
  write(*,*) "wrtncdf_ridge_tiles: writing tile-based ridge topo file"
  write(*,*) "  ncol = ",n,"   nrdg (maxtiles) = ",nrdg
  write(*,*) "  file = ",TRIM(output_fname)

  if (nrdg < 1) then
     write(*,*) "wrtncdf_ridge_tiles: nrdg < 1 - remapridge2tiles was not run?"
     stop
  end if

  allocate( tmp(n,nrdg) )
  !
  !  Create NetCDF file for output
  !
  status = nf_create (TRIM(output_fname), NF_64BIT_DATA, foutid)
  if (status .ne. NF_NOERR) call handle_err(status)
  !
  ! Dimensions
  !
  status = nf_def_dim (foutid, 'ncol', n, nid(1))
  if (status .ne. NF_NOERR) call handle_err(status)
  status = nf_def_dim (foutid, 'nrdg', nrdg, nid(2))
  if (status .ne. NF_NOERR) call handle_err(status)
  !
  ! Column variables
  !
  call defvar('PHIS'        ,1,terrid)
  if (llandfrac) call defvar('LANDFRAC',1,landfracid)
  call defvar('SGH'         ,1,sghid)
  call defvar('SGH30'       ,1,sgh30id)
  call defvar('LANDM_COSLAT',1,landm_coslatid)
  call defvar('area'        ,1,areaid)
  call defvar('lat'         ,1,latvid)
  call defvar('lon'         ,1,lonvid)
  call defvar('ISOVAR'      ,1,isovarid)
  call defvar('ISOWGT'      ,1,isowgtid)
  call defvar('GBXAR'       ,1,gbxarid)
  !
  ! Ridge variables, dimensioned (ncol,nrdg)
  !
  call defvar('MXDIS',2,mxdisid)
  ! ++jtb Dec 20 2026: explicit raw ('_LFW') and visible ('_EFF') sets. The
  ! legacy MXDIS/HWDTH/RISEQ/FALLQ above are KEPT unchanged -- gw_drag.F90 and
  ! ncread_mod.F90 read those names by hand -- so these are deliberately
  ! redundant with them, and say in their own names which quantity they are.
  call defvar('MXDIS_LFW',2,mxdlfwid)
  call defvar('HWDTH_LFW',2,hwdlfwid)
  call defvar('RISEQ_LFW',2,rislfwid)
  call defvar('FALLQ_LFW',2,fallfwid)
  call defvar('MXDIS_EFF',2,mxdeffid)
  call defvar('RISEQ_EFF',2,riseffid)
  call defvar('FALLQ_EFF',2,faleffid)
  call defvar('ANGLL',2,ang22id)
  call defvar('ANGLX',2,anglxid)
  call defvar('ANISO',2,anisoid)
  call defvar('ANIXY',2,anixyid)
  call defvar('HWDTH',2,hwdthid)
  call defvar('HWDTH_EFF',2,hwdeffid)
  call defvar('HWDTH_EFF_RISE',2,hwdefrid)
  call defvar('HWDTH_EFF_FALL',2,hwdeffid_fall)
  call defvar('CLNGT',2,clngtid)
  call defvar('CLNGT_RDG',2,clngrid)
  call defvar('WGHTS',2,wghtsid)
  call defvar('RISEQ',2,riseqid)
  call defvar('FALLQ',2,fallqid)
  call defvar('latc', 2,latcid)
  call defvar('lonc', 2,loncid)
  call defvar_int('UNIQID',2,uniqidid)
  !
  ! Attributes
  !
  call put_atts(terrid        ,'surface geopotential','m2/s2')
  if (llandfrac) call put_atts(landfracid,'gridbox land fraction','1')
  call put_atts(sghid         ,'standard deviation of 3km cubed-sphere elevation and target grid elevation','m')
  call put_atts(sgh30id       ,'standard deviation of 30s elevation from 3km cubed-sphere cell average height','m')
  call put_atts(landm_coslatid,'smoothed land fraction','1')
  call put_atts(areaid        ,'area of target grid cell','m+2')
  call put_atts(latvid        ,'latitude','degrees_north')
  call put_atts(lonvid        ,'longitude','degrees_east')
  call put_atts(isovarid      ,'Residual variance from topo NOT rep by ridges','m')
  call put_atts(isowgtid      ,'area weight of residual variance','1')
  call put_atts(gbxarid       ,'angular area of target grid cell from scheme','m+2 m-2')

  call put_atts(mxdisid,'Obstacle height diagnosed by ridge-finding alg.','m')
  call put_atts(mxdlfwid,'Obstacle height, raw lowest-foot wedge (not reduced by burial)','m')
  call put_atts(hwdlfwid,'Ridge width, raw lowest-foot wedge (foot to foot)','km')
  call put_atts(rislfwid,'Rise from left foot to crest, raw lowest-foot wedge','m')
  call put_atts(fallfwid,'Fall from crest to right foot, raw lowest-foot wedge (negative)','m')
  call put_atts(mxdeffid,'Obstacle height, visible part only (layered painting); same as MXDIS','m')
  call put_atts(riseffid,'Rise to crest over visible wedge (layered painting)','m')
  call put_atts(faleffid,'Fall from crest over visible wedge (layered painting, negative)','m')
  call put_atts(ang22id,'Ridge orientation clockwise from true north','degrees')
  call put_atts(anglxid,'Ridge orientation clockwise from b-axis in cubed sphere panel','degrees')
  call put_atts(anisoid,'Variance fraction explained by ridge','1')
  call put_atts(anixyid,'Variance ratio: cross/(cross+length) -wise','1')
  call put_atts(hwdthid,'Estimated Ridge width','km')
  call put_atts(hwdeffid,'Visible ridge width from layered painting (rise+fall)','km')
  call put_atts(hwdefrid,'Visible ridge width, rise side','km')
  call put_atts(hwdeffid_fall,'Visible ridge width, fall side','km')
  call put_atts(clngtid,'Crest length of this ridge within this column','km')
  call put_atts(clngrid,'Estimated Ridge length along crest (whole ridge)','km')
  call put_atts(wghtsid,'Area of target cell covered by ridge wedge','m+2')
  call put_atts(riseqid,'Rise to peak from left (ridge_finding)','m')
  call put_atts(fallqid,'Fall from peak toward right (ridge_finding)','m')
  !
  call put_atts(latcid ,'crest cen. latitude','degrees_north')
  call put_atts(loncid ,'crest cen. longitude','degrees_east')
  status = nf_put_att_text(foutid, uniqidid, 'long_name', 55, &
           'ridge unique ID = peak index ipk in Ridge_list (0=none)')
  status = nf_put_att_text(foutid, uniqidid, 'units', 1, '1')
  !
  ! Record that this file uses tile-based ridges, so it can be told apart
  ! from a file written by wrtncdf_unstructured.
  !
  status = nf_put_att_text (foutid,NF_GLOBAL,'ridge_representation',27, &
       'tiles (remapridge2tiles)   ')
  if (status .ne. NF_NOERR) call handle_err(status)

  call wrt_cesm_meta_data(foutid,command_line_arguments,str_creator)

  status = nf_enddef (foutid)
  if (status .ne. NF_NOERR) call handle_err(status)
  !
  ! Column data
  !
  call put1d(terrid,'PHIS',terr*9.80616_r8)
  if (llandfrac) call put1d(landfracid,'LANDFRAC',landfrac)
  call put1d(sghid         ,'SGH'         ,sgh)
  call put1d(sgh30id       ,'SGH30'       ,sgh30)
  call put1d(landm_coslatid,'LANDM_COSLAT',landm_coslat)
  call put1d(areaid        ,'area'        ,area)
  call put1d(isovarid      ,'ISOVAR'      ,isovar_target)
  call put1d(isowgtid      ,'ISOWGT'      ,isowgt_target)
  call put1d(gbxarid       ,'GBXAR'       ,area_target)

  if (maxval(lat)<45.0_r8) then
     call put1d(latvid,'lat',lat*rad2deg)
  else
     call put1d(latvid,'lat',lat)
  end if
  if (maxval(lon)<100.0_r8) then
     call put1d(lonvid,'lon',lon*rad2deg)
  else
     call put1d(lonvid,'lon',lon)
  end if
  !
  ! Ridge data. clean() zeroes unused tile slots; HWDTH and CLNGT are
  ! additionally converted from cube-cell counts to km.
  !
  call put2d(mxdisid,'MXDIS',clean(mxdis_tiles))
  call put2d(mxdlfwid,'MXDIS_LFW',clean(mxdlfw_tiles))
  call put2d(hwdlfwid,'HWDTH_LFW',clean(hwdlfw_tiles)*grid_length_scale)   ! cells -> km, as HWDTH
  call put2d(rislfwid,'RISEQ_LFW',clean(rislfw_tiles))
  call put2d(fallfwid,'FALLQ_LFW',clean_signed(fallfw_tiles))
  call put2d(mxdeffid,'MXDIS_EFF',clean(mxdeff_tiles))
  call put2d(riseffid,'RISEQ_EFF',clean(riseff_tiles))
  call put2d(faleffid,'FALLQ_EFF',clean_signed(faleff_tiles))
  call put2d(ang22id,'ANGLL',clean(angll_tiles))
  call put2d(anglxid,'ANGLX',clean(anglx_tiles))
  call put2d(anisoid,'ANISO',clean(aniso_tiles))
  call put2d(anixyid,'ANIXY',clean(anixy_tiles))
  call put2d(hwdthid,'HWDTH',clean(hwdth_tiles)*grid_length_scale)
  call put2d(hwdeffid,'HWDTH_EFF',clean(hwdeff_tiles)*grid_length_scale)
  call put2d(hwdefrid,'HWDTH_EFF_RISE',clean(hwdefr_tiles)*grid_length_scale)
  call put2d(hwdeffid_fall,'HWDTH_EFF_FALL',clean(hwdeff_tiles_fall)*grid_length_scale)
  ! CLNGT is the IN-COLUMN crest length (clnin_tiles), already in km, to match
  ! the clngt_target definition CAM's ridge scheme expects. clngt_tiles holds
  ! the whole-ridge length and is written as CLNGT_RDG for diagnostics.
  call put2d(clngtid,'CLNGT',clean(clnin_tiles))
  call put2d(clngrid,'CLNGT_RDG',clean(clngt_tiles)*grid_length_scale)
  call put2d(wghtsid,'WGHTS',clean(wghts_tiles))
  call put2d(riseqid,'RISEQ',clean(riseq_tiles))
  ! ++jtb Dec 20 2026: clean_signed, not clean. EMPTY_TILE (-900) sits inside
  ! fallq's real range (to -3775 m), so clean() was zeroing the fall side of
  ! 9.03% of ridgelets -- the tallest ones. Never reached gw_drag, which does
  ! not read FALLQ, but it corrupted the diagnostic.
  call put2d(fallqid,'FALLQ',clean_signed(fallq_tiles))
  call put2d(latcid, 'latc', clean(latc_tiles))
  call put2d(loncid, 'lonc', clean(lonc_tiles))
  call put2d_int(uniqidid,'UNIQID',uniqid_tiles)

  deallocate( tmp )

  status = nf_close (foutid)
  if (status .ne. NF_NOERR) call handle_err(status)
  write(*,*) "wrtncdf_ridge_tiles: done"

contains

  !-----------------------------------------------------------------------
  subroutine defvar(name,ndims,vid)
    character(len=*), intent(in)  :: name
    integer,          intent(in)  :: ndims
    integer,          intent(out) :: vid
    integer :: st
    st = nf_def_var (foutid, name, NF_DOUBLE, ndims, nid(1:ndims), vid)
    if (st .ne. NF_NOERR) then
       write(*,*) "wrtncdf_ridge_tiles: nf_def_var failed for ",TRIM(name)
       call handle_err(st)
    end if
  end subroutine defvar

  !-----------------------------------------------------------------------
  subroutine defvar_int(name,ndims,vid)
    character(len=*), intent(in)  :: name
    integer,          intent(in)  :: ndims
    integer,          intent(out) :: vid
    integer :: st
    st = nf_def_var (foutid, name, NF_INT, ndims, nid(1:ndims), vid)
    if (st .ne. NF_NOERR) then
       write(*,*) "wrtncdf_ridge_tiles: nf_def_var failed for ",TRIM(name)
       call handle_err(st)
    end if
  end subroutine defvar_int

  !-----------------------------------------------------------------------
  subroutine put2d_int(vid,name,vals)
    integer,          intent(in) :: vid
    character(len=*), intent(in) :: name
    integer,          intent(in) :: vals(n,nrdg)
    integer :: st
    write(*,*) "  writing ",TRIM(name),MINVAL(vals),MAXVAL(vals)
    st = nf_put_var_int (foutid, vid, vals)
    if (st .ne. NF_NOERR) then
       write(*,*) "wrtncdf_ridge_tiles: write failed for ",TRIM(name)
       call handle_err(st)
    end if
  end subroutine put2d_int

  !-----------------------------------------------------------------------
  subroutine put_atts(vid,long_name,units)
    integer,          intent(in) :: vid
    character(len=*), intent(in) :: long_name, units
    integer :: st
    st = nf_put_att_double (foutid, vid, 'missing_value', nf_double, 1, fillvalue)
    st = nf_put_att_double (foutid, vid, '_FillValue'   , nf_double, 1, fillvalue)
    st = nf_put_att_text   (foutid, vid, 'long_name', LEN_TRIM(long_name), TRIM(long_name))
    st = nf_put_att_text   (foutid, vid, 'units'    , LEN_TRIM(units)    , TRIM(units))
  end subroutine put_atts

  !-----------------------------------------------------------------------
  subroutine put1d(vid,name,vals)
    integer,          intent(in) :: vid
    character(len=*), intent(in) :: name
    real(r8),         intent(in) :: vals(n)
    integer :: st
    write(*,*) "  writing ",TRIM(name),MINVAL(vals),MAXVAL(vals)
    st = nf_put_var_double (foutid, vid, vals)
    if (st .ne. NF_NOERR) then
       write(*,*) "wrtncdf_ridge_tiles: write failed for ",TRIM(name)
       call handle_err(st)
    end if
  end subroutine put1d

  !-----------------------------------------------------------------------
  subroutine put2d(vid,name,vals)
    integer,          intent(in) :: vid
    character(len=*), intent(in) :: name
    real(r8),         intent(in) :: vals(n,nrdg)
    integer :: st
    write(*,*) "  writing ",TRIM(name),MINVAL(vals),MAXVAL(vals)
    st = nf_put_var_double (foutid, vid, vals)
    if (st .ne. NF_NOERR) then
       write(*,*) "wrtncdf_ridge_tiles: write failed for ",TRIM(name)
       call handle_err(st)
    end if
  end subroutine put2d

  !-----------------------------------------------------------------------
  ! Replace fill values in unused tile slots with zero, so that CAM sees an
  ! absent ridge rather than a -9999 obstacle.
  !-----------------------------------------------------------------------
  function clean(a) result(b)
    real(r8), intent(in) :: a(n,nrdg)
    real(r8)             :: b(n,nrdg)
    b = a
    where (b < EMPTY_TILE) b = 0.0_r8
  end function clean

  ! ++jtb Dec 20 2026: clean() for quantities that are legitimately NEGATIVE.
  ! EMPTY_TILE is -900, which is fine for heights and widths but sits inside
  ! the real range of the fall-side quantities: fallq reaches -3775 m, and
  ! 9.03% of ridgelets (28,801 in v314_e01) are steeper than -900 m on the
  ! fall side -- the TALLEST ones, mean mxdis 1460 m against 428 m overall.
  ! clean() silently zeroes those. Only -9000 and -9999 are real sentinels, so
  ! this variant cuts at -8000 and leaves genuine values alone.
  function clean_signed(a) result(b)
    real(r8), intent(in) :: a(n,nrdg)
    real(r8)             :: b(n,nrdg)
    real(r8), parameter  :: EMPTY_SIGNED = -8000.0_r8
    b = a
    where (b < EMPTY_SIGNED) b = 0.0_r8
  end function clean_signed

end subroutine wrtncdf_ridge_tiles

 
  subroutine wrtncdf_unstructured_append_phis(n,terr,lon,lat,output_fname)
    !---ARH
    use shared_vars, only : rad2deg
    use shr_kind_mod, only: r8 => shr_kind_r8
    implicit none
    
#     include         <netcdf.inc>
    
    !
    ! Dummy arguments
    !
    integer, intent(in) :: n
    real(r8),dimension(n), intent(in) :: terr,lon,lat
    !---ARH
    character(len=1024),   intent(in) :: output_fname
    !
    ! Local variables
    !
    integer            :: foutid     ! Output file id
    integer            :: lonvid
    integer            :: latvid
    integer            :: terrid
    integer            :: status    ! return value for error control of netcdf routin
    integer, dimension(2) :: nid
    
    real(r8), parameter :: fillvalue = 1.d36
    character(len=1024) :: str
    
    
    !
    !  Create NetCDF file for output
    !
    print *,"Opening ",trim(output_fname)
    status = nf_open (trim(output_fname), nf_write, foutid)
    if (status .ne. NF_NOERR) call handle_err(status)

    status = nf_redef(foutid)
    if (status .ne. NF_NOERR) call handle_err(status)
    !
    ! Create dimensions for output
    !
    status = nf_def_dim (foutid, 'ncol_gll', n, nid(1))
    if (status .ne. NF_NOERR) call handle_err(status)
    !
    print *,"Create variable for output"
    status = nf_def_var (foutid,'PHIS_gll', NF_DOUBLE, 1, nid(1), terrid)
    if (status .ne. NF_NOERR) then
      call handle_err(status)
      write(*,*) "PHIS_gll error"
    end if
    
    status = nf_def_var (foutid,'lat_gll', NF_DOUBLE, 1, nid(1), latvid)
    if (status .ne. NF_NOERR) then
      call handle_err(status)
      write(*,*) "lat error"
    end if
    
    status = nf_def_var (foutid,'lon_gll', NF_DOUBLE, 1, nid(1), lonvid)
    if (status .ne. NF_NOERR) then
      call handle_err(status)
      write(*,*) "lon error"
    end if
    
    

    !
    ! Create attributes for output variables
    !
    status = nf_put_att_text (foutid,terrid,'long_name', 33, 'surface geopotential on GLL grid')
    status = nf_put_att_text (foutid,terrid,'units', 5, 'm2/s2')
    status = nf_put_att_double (foutid, terrid, 'missing_value', nf_double, 1, fillvalue)
    status = nf_put_att_double (foutid, terrid, '_FillValue'   , nf_double, 1, fillvalue)
    !        status = nf_put_att_text (foutid,terrid,'filter', 35, 'area averaged from USGS 30-sec data')
    
    status = nf_put_att_text (foutid,latvid,'long_name', 8, 'latitude')
    if (status .ne. NF_NOERR) call handle_err(status)
    status = nf_put_att_text (foutid,latvid,'units', 13, 'degrees_north')
    if (status .ne. NF_NOERR) call handle_err(status)
    !        status = nf_put_att_text (foutid,latvid,'units', 21, 'cell center locations')
    !        if (status .ne. NF_NOERR) call handle_err(status)
    
    status = nf_put_att_text (foutid,lonvid,'long_name', 9, 'longitude')
    if (status .ne. NF_NOERR) call handle_err(status)
    status = nf_put_att_text (foutid,lonvid,'units', 12, 'degrees_east')
    if (status .ne. NF_NOERR) call handle_err(status)
    !
    ! End define mode for output file
    !
    status = nf_enddef (foutid)
    if (status .ne. NF_NOERR) call handle_err(status)
    !
    ! Write variable for output
    !
    print*,"writing terrain data",MINVAL(terr),MAXVAL(terr)
    status = nf_put_var_double (foutid, terrid, terr*9.80616)
    if (status .ne. NF_NOERR) call handle_err(status)
    print*,"done writing terrain data"

    print*,"writing lat data"
    if (maxval(lat)<45.0) then
      status = nf_put_var_double (foutid, latvid, lat*rad2deg)
    else
      status = nf_put_var_double (foutid, latvid, lat)
    endif

    if (status .ne. NF_NOERR) call handle_err(status)
    print*,"done writing lat data"
    
    print*,"writing lon data"
    if (maxval(lon)<100.0) then
      status = nf_put_var_double (foutid, lonvid, lon*rad2deg)    
    else
      status = nf_put_var_double (foutid, lonvid, lon)
    end if
    
    if (status .ne. NF_NOERR) call handle_err(status)
    print*,"done writing lon data"
    
    !
    ! Close output file
    !
    print *,"close file"
    status = nf_close (foutid)
    if (status .ne. NF_NOERR) call handle_err(status)
 end subroutine wrtncdf_unstructured_append_phis

  !
  !**************************************************************     
  ! 
  ! if target grid is lat-lon output structured
  !
  !**************************************************************     
  !
  !+++ARH
  !subroutine wrtncdf_rll(nlon,nlat,lpole,n,terr_in,landfrac_in,sgh_in,sgh30_in,landm_coslat_in,lon,lat,&
  !     lprepare_fv_smoothing_routine,output_fname,Lfind_ridges)
  subroutine wrtncdf_rll(nlon,nlat,lpole,n,terr_in,landfrac_in,sgh_in,sgh30_in,landm_coslat_in,lon,lat,&
       output_fname,Lfind_ridges,str_creator,command_line_arguments,area_target,llandfrac)
    !---ARH
    use ridge_ana, only: nsubr, mxdis_target, mxvrx_target, mxvry_target, ang22_target, &
         anglx_target, aniso_target, anixy_target, hwdth_target, wghts_target, & 
         clngt_target, cwght_target, count_target,riseq_target,grid_length_scale, &
         fallq_target, isovar_target, isowgt_target    
    use shared_vars, only : terr_uf_target, sgh_uf_target, rad2deg
    use shr_kind_mod, only: r8 => shr_kind_r8
    implicit none
    
#     include         <netcdf.inc>
    
    !
    ! Dummy arguments
    !
    integer, intent(in) :: n,nlon,nlat
    character(len=1024), intent(in) :: output_fname
    logical, intent(in) :: Lfind_ridges
    logical , intent(in) :: lpole
    !+++ARH
    !real(r8),dimension(n)  , intent(in) :: terr_in, landfrac_in,sgh_in,sgh30_in,lon, lat, landm_coslat_in
    real(r8),dimension(n)  , intent(in) :: terr_in, landfrac_in,sgh_in,sgh30_in,lon,lat,landm_coslat_in,area_target
    character(len=1024), intent(in) :: str_creator, command_line_arguments
    logical, intent(in) :: llandfrac
    !---ARH
    !
    ! Local variables
    !
    character (len=1024):: fout       ! NetCDF output file
    integer             :: foutid     ! Output file id
    integer             :: lonid, lonvid
    integer             :: latid, latvid, nrdgid
    integer             :: terrid
    !+++ARH
    !integer             :: landfracid,sghid,sgh30id,landm_coslatid
    integer             :: landfracid,sghid,sgh30id,landm_coslatid
    !---ARH
    integer             :: status    ! return value for error control of netcdf routin
    
    integer             :: mxdisid, ang22id, anixyid, anisoid, mxvrxid, mxvryid, hwdthid, wghtsid, anglxid, gbxarid
    integer             :: sghufid, terrufid, clngtid, cwghtid, countid,riseqid,fallqid,isovarid,isowgtid
    integer             :: ThisId    
    !  integer, dimension(2) :: nc_lat_vid,nc_lon_vid
    character (len=8)   :: datestring
    real(r8), parameter :: fillvalue = 1.d36
    real(r8) :: ave
    
    real(r8),dimension(nlon) :: lonar       ! longitude array
    real(r8),dimension(nlat) :: latar       ! latitude array
    
    integer, dimension(3) :: rdgqdim
    !+++ARH
    integer, dimension(2) :: htopodim,landfdim,sghdim,sgh30dim,landmcoslatdim
    !integer, dimension(2) :: htopodim,sghdim,sgh30dim,landmcoslatdim
    !---ARH
    integer, dimension(1) :: londim,latdim
    !+++ARH
    !real(r8),dimension(n) :: terr, landfrac,sgh,sgh30,landm_coslat
    real(r8),dimension(n) :: terr, landfrac,sgh,sgh30,landm_coslat
    !---ARH
    integer :: i,j
    
    IF (nlon*nlat.NE.n) THEN
      WRITE(*,*) "inconsistent input for wrtncdf_rll"
      write(*,*) "nlon,nlat,n:", nlon,nlat,n
      STOP
    END IF
    !
    ! we assume that the unstructured layout of the lat-lon grid is ordered in latitude rows, that is,
    ! unstructured index n is given by
    !
    !   n = (j-1)*nlon+i
    !
    ! where j is latitude index and i longitude index
    !
    do i = 1,nlon
      lonar(i)=  lon(i)
    enddo
    do j = 1,nlat
      latar(j)= lat((j-1)*nlon+1)
    enddo
    
    terr = terr_in
    sgh=sgh_in
    sgh30 =sgh30_in
    if (llandfrac) then
      !+++ARH
      landfrac = landfrac_in
      !---ARH
    end if
    landm_coslat = landm_coslat_in
    
    if (lpole) then
      write(*,*) "average pole control volume"
      !
      ! North pole - terr
      !
      ave = 0.0
      do i=1,nlon
        ave = ave + terr_in(i)
      end do
      terr(1:nlon) = ave/DBLE(nlon)
      !
      ! South pole
      !
      ave = 0.0
      do i=n-(nlon+1),n
        ave = ave + terr_in(i)
      end do
      terr(n-(nlon+1):n) = ave/DBLE(nlon)
      
      !
      ! North pole - sgh
      !
      ave = 0.0
      do i=1,nlon
        ave = ave + sgh_in(i)
      end do
      sgh(1:nlon) = ave/DBLE(nlon)
      !
      ! South pole
      !
      ave = 0.0
      do i=n-(nlon+1),n
        ave = ave + sgh_in(i)
      end do
      sgh(n-(nlon+1):n) = ave/DBLE(nlon)
      
      !
      ! North pole - sgh30
      !
      ave = 0.0
      do i=1,nlon
        ave = ave + sgh30_in(i)
      end do
      sgh30(1:nlon) = ave/DBLE(nlon)
      !
      ! South pole
      !
      ave = 0.0
      do i=n-(nlon+1),n
        ave = ave + sgh30_in(i)
      end do
      sgh30(n-(nlon+1):n) = ave/DBLE(nlon)
      if (llandfrac) then
        !+++ARH    
        !!
        !! North pole - landfrac
        !!
        ave = 0.0
        do i=1,nlon
          ave = ave + landfrac_in(i)
        end do
        landfrac(1:nlon) = ave/DBLE(nlon)
        !
        ! South pole
        !
        ave = 0.0
        do i=n-(nlon+1),n
          ave = ave + landfrac_in(i)
        end do
        landfrac(n-(nlon+1):n) = ave/DBLE(nlon)
        !---ARH    
      end if
      !
      ! North pole - landm_coslat
      !
      ave = 0.0
      do i=1,nlon
        ave = ave + landm_coslat_in(i)
      end do
      landm_coslat(1:nlon) = ave/DBLE(nlon)
      !
      ! South pole
      !
      ave = 0.0
      do i=n-(nlon+1),n
        ave = ave + landm_coslat_in(i)
      end do
      landm_coslat(n-(nlon+1):n) = ave/DBLE(nlon)
      
    end if
    
    
    fout=TRIM(output_fname)
    !
    !  Create NetCDF file for output
    !
    print *,"Create NetCDF file for output"
    status = nf_create (fout, NF_64BIT_DATA, foutid)
    if (status .ne. NF_NOERR) call handle_err(status)
    !
    ! Create dimensions for output
    !
    print *,"Create dimensions for output"
    status = nf_def_dim (foutid, 'lon', nlon, lonid)
    if (status .ne. NF_NOERR) call handle_err(status)
    status = nf_def_dim (foutid, 'lat', nlat, latid)
    if (status .ne. NF_NOERR) call handle_err(status)
    
    if (Lfind_ridges) then 
      status = nf_def_dim (foutid, 'nrdg', nsubr, nrdgid)
      if (status .ne. NF_NOERR) call handle_err(status)
    endif
    
    
    
    !
    ! Create variable for output
    !
    print *,"Create variable for output"
    
    htopodim(1)=lonid
    htopodim(2)=latid
    
    status = nf_def_var (foutid,'PHIS', NF_DOUBLE, 2, htopodim, terrid)

    if (status .ne. NF_NOERR) call handle_err(status)
    
    !+++ARH
    landfdim(1)=lonid
    landfdim(2)=latid
    !
    if (llandfrac) then
      status = nf_def_var (foutid,'LANDFRAC', NF_DOUBLE, 2, landfdim, landfracid)
    end if

    if (status .ne. NF_NOERR) call handle_err(status)
    !---ARH  
    sghdim(1)=lonid
    sghdim(2)=latid
    
    status = nf_def_var (foutid,'SGH', NF_DOUBLE, 2, sghdim, sghid)
    if (status .ne. NF_NOERR) call handle_err(status)
    
    sgh30dim(1)=lonid
    sgh30dim(2)=latid
    
    status = nf_def_var (foutid,'SGH30', NF_DOUBLE, 2, sgh30dim, sgh30id)
    if (status .ne. NF_NOERR) call handle_err(status)
    
    landmcoslatdim(1)=lonid
    landmcoslatdim(2)=latid
    
    status = nf_def_var (foutid,'LANDM_COSLAT', NF_DOUBLE, 2, landmcoslatdim, landm_coslatid)
    if (status .ne. NF_NOERR) call handle_err(status)
    
    latdim(1) = latid
    status = nf_def_var (foutid,'lat', NF_DOUBLE, 1, latdim, latvid)!
    !  STATUS = NF_DEF_VAR (NCID, 'rh', NF_DOUBLE, 3, RHDIMS, RHID)
    
    if (status .ne. NF_NOERR) call handle_err(status)
    
    londim(1) = lonid
    status = nf_def_var (foutid,'lon', NF_DOUBLE, 1, londim, lonvid)
    if (status .ne. NF_NOERR) call handle_err(status)
    
    if (Lfind_ridges) then 
      
      
      status = nf_put_att_double (foutid,NF_GLOBAL,'grid_length_scale', NF_DOUBLE, 1, grid_length_scale )
      if (status .ne. NF_NOERR) call handle_err(status)
      
      rdgqdim(1) = lonid
      rdgqdim(2) = latid
      rdgqdim(3) = nrdgid
      
      status = nf_def_var (foutid,'TERR_UF', NF_DOUBLE, 2, rdgqdim(1:2) , terrufid)
      if (status .ne. NF_NOERR) call handle_err(status)
      status = nf_def_var (foutid,'SGH_UF', NF_DOUBLE, 2, rdgqdim(1:2) , sghufid)
      if (status .ne. NF_NOERR) call handle_err(status)

      status = nf_def_var (foutid,'ISOVAR', NF_DOUBLE, 2, rdgqdim(1:2), isovarid)
      if (status .ne. NF_NOERR) then
         call handle_err(status)
         write(*,*) "ISOVAR error"
      end if
      status = nf_def_var (foutid,'ISOWGT', NF_DOUBLE, 2, rdgqdim(1:2), isowgtid)
      if (status .ne. NF_NOERR) then
         call handle_err(status)
         write(*,*) "ISOWGT error"
      end if


      status = nf_def_var (foutid,'GBXAR', NF_DOUBLE, 2, rdgqdim(1:2) , gbxarid)
      if (status .ne. NF_NOERR) call handle_err(status)
      
      
      status = nf_def_var (foutid,'MXDIS', NF_DOUBLE, 3, rdgqdim , mxdisid)
      if (status .ne. NF_NOERR) call handle_err(status)
      
      status = nf_def_var (foutid,'RISEQ', NF_DOUBLE, 3, rdgqdim , riseqid)
      if (status .ne. NF_NOERR) call handle_err(status)
      status = nf_def_var (foutid,'FALLQ', NF_DOUBLE, 3, rdgqdim , fallqid)
      if (status .ne. NF_NOERR) call handle_err(status)
      
      
      status = nf_def_var (foutid,'MXVRX', NF_DOUBLE, 3, rdgqdim , mxvrxid)
      if (status .ne. NF_NOERR) call handle_err(status)
      status = nf_def_var (foutid,'MXVRY', NF_DOUBLE, 3, rdgqdim , mxvryid)
      if (status .ne. NF_NOERR) call handle_err(status)
      
      status = nf_def_var (foutid,'ANGLL', NF_DOUBLE, 3, rdgqdim , ang22id)
      if (status .ne. NF_NOERR) call handle_err(status)
      status = nf_def_var (foutid,'ANGLX', NF_DOUBLE, 3, rdgqdim , anglxid)
      if (status .ne. NF_NOERR) call handle_err(status)
      
      status = nf_def_var (foutid,'ANISO', NF_DOUBLE, 3, rdgqdim , anisoid)
      if (status .ne. NF_NOERR) call handle_err(status)
      
      status = nf_def_var (foutid,'ANIXY', NF_DOUBLE, 3, rdgqdim , anixyid)
      if (status .ne. NF_NOERR) call handle_err(status)
      
      status = nf_def_var (foutid,'HWDTH', NF_DOUBLE, 3, rdgqdim , hwdthid)
      if (status .ne. NF_NOERR) call handle_err(status)
      status = nf_def_var (foutid,'WGHTS', NF_DOUBLE, 3, rdgqdim , wghtsid)
      if (status .ne. NF_NOERR) call handle_err(status)
      status = nf_def_var (foutid,'CLNGT', NF_DOUBLE, 3, rdgqdim , clngtid)
      if (status .ne. NF_NOERR) call handle_err(status)
      status = nf_def_var (foutid,'CWGHT', NF_DOUBLE, 3, rdgqdim , cwghtid)
      if (status .ne. NF_NOERR) call handle_err(status)
      status = nf_def_var (foutid,'COUNT', NF_DOUBLE, 3, rdgqdim , countid)
      if (status .ne. NF_NOERR) call handle_err(status)
    endif
    
    !
    ! Create attributes for output variables
    !
    status = nf_put_att_text (foutid,terrid,'long_name', 21, 'surface geopotential')
    status = nf_put_att_text (foutid,terrid,'units', 5, 'm2/s2')
    status = nf_put_att_double (foutid, terrid, 'missing_value', nf_double, 1, fillvalue)
    status = nf_put_att_double (foutid, terrid, '_FillValue'   , nf_double, 1, fillvalue)
    !        status = nf_put_att_text (foutid,terrid,'filter', 35, 'area averaged from USGS 30-sec data')

    status = nf_put_att_double (foutid, sghid, 'missing_value', nf_double, 1, fillvalue)
    status = nf_put_att_double (foutid, sghid, '_FillValue'   , nf_double, 1, fillvalue)
    status = nf_put_att_text   (foutid, sghid, 'long_name' , 48, &
         'standard deviation of 3km cubed-sphere elevation and target grid elevation')
    status = nf_put_att_text   (foutid, sghid, 'units'     , 1, 'm')
    !        status = nf_put_att_text   (foutid, sghid, 'filter'    , 4, 'none')
    
    status = nf_put_att_double (foutid, sgh30id, 'missing_value', nf_double, 1, fillvalue)
    status = nf_put_att_double (foutid, sgh30id, '_FillValue'   , nf_double, 1, fillvalue)
    status = nf_put_att_text   (foutid, sgh30id, 'long_name' , 49, &
         'standard deviation of 30s elevation from 3km cubed-sphere cell average height')
    status = nf_put_att_text   (foutid, sgh30id, 'units'     , 1, 'm')
    !        status = nf_put_att_text   (foutid, sgh30id, 'filter'    , 4, 'none')
    
    status = nf_put_att_double (foutid, landm_coslatid, 'missing_value', nf_double, 1, fillvalue)
    status = nf_put_att_double (foutid, landm_coslatid, '_FillValue'   , nf_double, 1, fillvalue)
    status = nf_put_att_text   (foutid, landm_coslatid, 'long_name' , 23, 'smoothed land fraction')
    status = nf_put_att_text   (foutid, landm_coslatid, 'filter'    , 4, 'none')
    if (llandfrac) then
      !+++ARH  
      status = nf_put_att_double (foutid, landfracid, 'missing_value', nf_double, 1, fillvalue)
      status = nf_put_att_double (foutid, landfracid, '_FillValue'   , nf_double, 1, fillvalue)
      status = nf_put_att_text   (foutid, landfracid, 'long_name', 21, 'gridbox land fraction')
      !!        status = nf_put_att_text   (foutid, landfracid, 'filter', 40, 'area averaged from 30-sec USGS raw data')
      !---ARH  
    end if
    status = nf_put_att_text (foutid,latvid,'long_name', 8, 'latitude')
    if (status .ne. NF_NOERR) call handle_err(status)
    status = nf_put_att_text (foutid,latvid,'units', 13, 'degrees_north')
    if (status .ne. NF_NOERR) call handle_err(status)
    !        status = nf_put_att_text (foutid,latvid,'units', 21, 'cell center locations')
    !        if (status .ne. NF_NOERR) call handle_err(status)
    
    status = nf_put_att_text (foutid,lonvid,'long_name', 9, 'longitude')
    if (status .ne. NF_NOERR) call handle_err(status)
    status = nf_put_att_text (foutid,lonvid,'units', 12, 'degrees_east')
    if (status .ne. NF_NOERR) call handle_err(status)
    !        status = nf_put_att_text (foutid,lonvid,'units' , 21, 'cell center locations')
    !        if (status .ne. NF_NOERR) call handle_err(status)

    if (Lfind_ridges) then 
       ThisId = mxdisid
       status = nf_put_att_double (foutid, ThisId, 'missing_value', nf_double, 1, fillvalue)
       status = nf_put_att_double (foutid, ThisId, '_FillValue'   , nf_double, 1, fillvalue)
       status = nf_put_att_text   (foutid, ThisId, 'long_name' , 48, &
       'Obtsacle height diagnosed by ridge-finding alg. ')
       status = nf_put_att_text   (foutid, ThisId, 'units'     , 1, 'm')
       status = nf_put_att_text   (foutid, ThisId, 'filter'    , 4, 'none')

       ThisId = riseqid
       status = nf_put_att_double (foutid, ThisId, 'missing_value', nf_double, 1, fillvalue)
       status = nf_put_att_double (foutid, ThisId, '_FillValue'   , nf_double, 1, fillvalue)
       status = nf_put_att_text   (foutid, ThisId, 'long_name' , 38, &
       'Rise to peak from left (ridge_finding)')
       !12345678901234567890123456789012345678901234567890
       !         10        20        30        40        
       status = nf_put_att_text   (foutid, ThisId, 'units'     , 1, 'm')
       status = nf_put_att_text   (foutid, ThisId, 'filter'    , 4, 'none')

       ThisId = fallqid
       status = nf_put_att_double (foutid, ThisId, 'missing_value', nf_double, 1, fillvalue)
       status = nf_put_att_double (foutid, ThisId, '_FillValue'   , nf_double, 1, fillvalue)
       status = nf_put_att_text   (foutid, ThisId, 'long_name' , 43, &
       'Fall from peak toward right (ridge_finding)')
       !12345678901234567890123456789012345678901234567890
       !         10        20        30        40        
       status = nf_put_att_text   (foutid, ThisId, 'units'     , 1, 'm')
       status = nf_put_att_text   (foutid, ThisId, 'filter'    , 4, 'none')

       ThisId = ang22id
       status = nf_put_att_double (foutid, ThisId, 'missing_value', nf_double, 1, fillvalue)
       status = nf_put_att_double (foutid, ThisId, '_FillValue'   , nf_double, 1, fillvalue)
       status = nf_put_att_text   (foutid, ThisId, 'long_name' , 48, &
       'Ridge orientation clockwise from true north     ')
       !12345678901234567890123456789012345678901234567890
       !         10        20        30        40        
       status = nf_put_att_text   (foutid, ThisId, 'units'     , 7, 'degrees')
       status = nf_put_att_text   (foutid, ThisId, 'filter'    , 4, 'none')

       ThisId = anglxid
       status = nf_put_att_double (foutid, ThisId, 'missing_value', nf_double, 1, fillvalue)
       status = nf_put_att_double (foutid, ThisId, '_FillValue'   , nf_double, 1, fillvalue)
       status = nf_put_att_text   (foutid, ThisId, 'long_name' , 61, &
       'Ridge orientation clockwise from b-axis in cubed sphere panel')
       !1234567890123456789012345678901234567890123456789012345678901
       !         10        20        30        40        50        60
       status = nf_put_att_text   (foutid, ThisId, 'units'     , 7, 'degrees')
       status = nf_put_att_text   (foutid, ThisId, 'filter'    , 4, 'none')

       ThisId = hwdthid
       status = nf_put_att_double (foutid, ThisId, 'missing_value', nf_double, 1, fillvalue)
       status = nf_put_att_double (foutid, ThisId, '_FillValue'   , nf_double, 1, fillvalue)
       status = nf_put_att_text   (foutid, ThisId, 'long_name' , 21, &
       'Estimated Ridge width')
       !12345678901234567890123456789012345678901234567890
       !         10        20        30        40        
       status = nf_put_att_text   (foutid, ThisId, 'units'     , 2, 'km')
       status = nf_put_att_text   (foutid, ThisId, 'filter'    , 4, 'none')

       ThisId = clngtid
       status = nf_put_att_double (foutid, ThisId, 'missing_value', nf_double, 1, fillvalue)
       status = nf_put_att_double (foutid, ThisId, '_FillValue'   , nf_double, 1, fillvalue)
       status = nf_put_att_text   (foutid, ThisId, 'long_name' , 34, &
       'Estimated Ridge length along crest')
       !12345678901234567890123456789012345678901234567890
       !         10        20        30        40        
       status = nf_put_att_text   (foutid, ThisId, 'units'     , 2, 'km')
       status = nf_put_att_text   (foutid, ThisId, 'filter'    , 4, 'none')

       ThisId = anixyid
       status = nf_put_att_double (foutid, ThisId, 'missing_value', nf_double, 1, fillvalue)
       status = nf_put_att_double (foutid, ThisId, '_FillValue'   , nf_double, 1, fillvalue)
       status = nf_put_att_text   (foutid, ThisId, 'long_name' , 42, &
       'Variance ratio: cross/(cross+length) -wise')
       !12345678901234567890123456789012345678901234567890
       !         10        20        30        40        
       status = nf_put_att_text   (foutid, ThisId, 'units'     , 1, '1')
       status = nf_put_att_text   (foutid, ThisId, 'filter'    , 4, 'none')

       ThisId = anisoid
       status = nf_put_att_double (foutid, ThisId, 'missing_value', nf_double, 1, fillvalue)
       status = nf_put_att_double (foutid, ThisId, '_FillValue'   , nf_double, 1, fillvalue)
       status = nf_put_att_text   (foutid, ThisId, 'long_name' , 36, &
       'Variance fraction explained by ridge')
       !12345678901234567890123456789012345678901234567890
       !         10        20        30        40        
       status = nf_put_att_text   (foutid, ThisId, 'units'     , 1, '1')
       status = nf_put_att_text   (foutid, ThisId, 'filter'    , 4, 'none')

       ThisId = isovarid
       status = nf_put_att_double (foutid, ThisId, 'missing_value', nf_double, 1, fillvalue)
       status = nf_put_att_double (foutid, ThisId, '_FillValue'   , nf_double, 1, fillvalue)
       status = nf_put_att_text   (foutid, ThisId, 'long_name' , 45, &
       'Residual variance from topo NOT rep by ridges')
       !12345678901234567890123456789012345678901234567890
       !         10        20        30        40        
       status = nf_put_att_text   (foutid, ThisId, 'units'     , 1, 'm')
       status = nf_put_att_text   (foutid, ThisId, 'filter'    , 4, 'none')

       status = nf_put_att_double (foutid, isowgtid, 'missing_value', nf_double, 1, fillvalue)
       status = nf_put_att_double (foutid, isowgtid, '_FillValue'   , nf_double, 1, fillvalue)
       status = nf_put_att_text   (foutid, isowgtid, 'long_name' , 32, &
       'area weight of residual variance')
       !12345678901234567890123456789012345678901234567890
       !         10        20        30        40        
       status = nf_put_att_text   (foutid, isowgtid, 'units'     , 1, '1')


       ThisId=gbxarid
       status = nf_put_att_double (foutid, ThisId, 'missing_value', nf_double, 1, fillvalue)
       status = nf_put_att_double (foutid, ThisId, '_FillValue'   , nf_double, 1, fillvalue)
       status = nf_put_att_text   (foutid, ThisId, 'long_name' , 46, &
       'angular area of target grid cell from scheme')
       !12345678901234567890123456789012345678901234
       !              10        20        30        40
       status = nf_put_att_text   (foutid, ThisId, 'units'     , 7, 'm+2 m-2')
       status = nf_put_att_text   (foutid, ThisId, 'filter'    , 4, 'none')
    end if

    call wrt_cesm_meta_data(foutid,command_line_arguments,str_creator)   
    !
    ! End define mode for output file
    !
    status = nf_enddef (foutid)
    if (status .ne. NF_NOERR) call handle_err(status)
    !
    ! Write variable for output
    !
    print*,"writing terrain data",MINVAL(terr),MAXVAL(terr)
    status = nf_put_var_double (foutid, terrid, terr*9.80616)

    if (status .ne. NF_NOERR) call handle_err(status)
    print*,"done writing terrain data"
    
    if (llandfrac) then
      !+++ARH
      print*,"writing landfrac data",MINVAL(landfrac),MAXVAL(landfrac)
      status = nf_put_var_double (foutid, landfracid, landfrac)
      if (status .ne. NF_NOERR) call handle_err(status)
      print*,"done writing landfrac data"
      !---ARH  
    end if

    print*,"writing sgh data",MINVAL(sgh),MAXVAL(sgh)
    status = nf_put_var_double (foutid, sghid, sgh)
    if (status .ne. NF_NOERR) call handle_err(status)
    print*,"done writing sgh data"
    
    print*,"writing sgh30 data",MINVAL(sgh30),MAXVAL(sgh30)
    status = nf_put_var_double (foutid, sgh30id, sgh30)
    if (status .ne. NF_NOERR) call handle_err(status)
    print*,"done writing sgh30 data"
    
    print*,"writing landm_coslat data",MINVAL(landm_coslat),MAXVAL(landm_coslat)
    status = nf_put_var_double (foutid, landm_coslatid, landm_coslat)
    if (status .ne. NF_NOERR) call handle_err(status)
    print*,"done writing sgh30 data"
    !
    print*,"writing lat data"

    if (maxval(lat)<45.0) then
      status = nf_put_var_double (foutid, latvid, latar*rad2deg)
    else
      status = nf_put_var_double (foutid, latvid, latar)
    endif
    if (status .ne. NF_NOERR) call handle_err(status)
    print*,"done writing lat data"
    
    print*,"writing lon data"
    if (maxval(lon)<100.0) then
      status = nf_put_var_double (foutid, lonvid, lonar*rad2deg)    
    else
      status = nf_put_var_double (foutid, lonvid, lonar)
    end if
    if (status .ne. NF_NOERR) call handle_err(status)
    print*,"done writing lon data"
    
    
    if (Lfind_ridges) then 
      print*,"writing MXDIS  data",MINVAL(mxdis_target),MAXVAL(mxdis_target)
      status = nf_put_var_double (foutid, mxdisid, mxdis_target)
      if (status .ne. NF_NOERR) call handle_err(status)
      print*,"done writing MXDIS data"
      
      print*,"writing RISEQ  data",MINVAL(riseq_target),MAXVAL(riseq_target)
      status = nf_put_var_double (foutid, riseqid, riseq_target)
      if (status .ne. NF_NOERR) call handle_err(status)
      print*,"done writing RISEQ data"
      
      print*,"writing FALLQ  data",MINVAL(fallq_target),MAXVAL(fallq_target)
      status = nf_put_var_double (foutid, fallqid, fallq_target)
      if (status .ne. NF_NOERR) call handle_err(status)
      print*,"done writing FALLQ data"
      
      print*,"writing MXVRX  data",MINVAL(mxvrx_target),MAXVAL(mxvrx_target)
      status = nf_put_var_double (foutid, mxvrxid, mxvrx_target)
      if (status .ne. NF_NOERR) call handle_err(status)
      print*,"done writing MXVRX data"
      
      print*,"writing MXVRY  data",MINVAL(mxvry_target),MAXVAL(mxvry_target)
      status = nf_put_var_double (foutid, mxvryid, mxvry_target)
      if (status .ne. NF_NOERR) call handle_err(status)
      print*,"done writing MXVRY data"
      
      print*,"writing ANGLL  data",MINVAL(ang22_target),MAXVAL(ang22_target)
      status = nf_put_var_double (foutid, ang22id, ang22_target)
      if (status .ne. NF_NOERR) call handle_err(status)
      print*,"done writing ANGLL data"
      
      print*,"writing ANGLX  data",MINVAL(anglx_target),MAXVAL(anglx_target)
      status = nf_put_var_double (foutid, anglxid, anglx_target)
      if (status .ne. NF_NOERR) call handle_err(status)
      print*,"done writing ANGLX data"
      
      print*,"writing ANISO  data",MINVAL(aniso_target),MAXVAL(aniso_target)
      status = nf_put_var_double (foutid, anisoid, aniso_target)
      if (status .ne. NF_NOERR) call handle_err(status)
      print*,"done writing ANISO data"
      
      print*,"writing ANIXY  data",MINVAL(anixy_target),MAXVAL(anixy_target)
      status = nf_put_var_double (foutid, anixyid, anixy_target)
      if (status .ne. NF_NOERR) call handle_err(status)
      print*,"done writing ANIXY data"
      
      print*,"writing WGHTS  data",MINVAL(wghts_target),MAXVAL(wghts_target)
      status = nf_put_var_double (foutid, wghtsid, wghts_target)
      if (status .ne. NF_NOERR) call handle_err(status)
      print*,"done writing WGHTS data"
      
      print*,"writing HWDTH  data",MINVAL(hwdth_target),MAXVAL(hwdth_target)
      status = nf_put_var_double (foutid, hwdthid, hwdth_target)
      if (status .ne. NF_NOERR) call handle_err(status)
      print*,"done writing HWDTH data"
      
      print*,"writing CLNGT  data",MINVAL(clngt_target),MAXVAL(clngt_target)
      status = nf_put_var_double (foutid, clngtid, clngt_target)
      if (status .ne. NF_NOERR) call handle_err(status)
      print*,"done writing CLNGT data"
      
      print*,"writing CWGHT  data",MINVAL(cwght_target),MAXVAL(cwght_target)
      status = nf_put_var_double (foutid, cwghtid, cwght_target)
      if (status .ne. NF_NOERR) call handle_err(status)
      print*,"done writing CWGHT data"
      
      print*,"writing COUNT  data",MINVAL(count_target),MAXVAL(count_target)
      status = nf_put_var_double (foutid, countid, count_target)
      if (status .ne. NF_NOERR) call handle_err(status)
      print*,"done writing COUNT data"
      
      
      print*,"writing TERR_UF  data",MINVAL(terr_uf_target),MAXVAL(terr_uf_target)
      status = nf_put_var_double (foutid, terrufid, terr_uf_target)
      if (status .ne. NF_NOERR) call handle_err(status)
      print*,"done writing TERR_UF data"
      
      print*,"writing SGH_UF  data",MINVAL(sgh_uf_target),MAXVAL(sgh_uf_target)
      status = nf_put_var_double (foutid, sghufid, sgh_uf_target)
      if (status .ne. NF_NOERR) call handle_err(status)
      print*,"done writing SGH_UF data"

      print*,"writing ISOWGT  data",MINVAL(isowgt_target),MAXVAL(isowgt_target)
      status = nf_put_var_double (foutid, isowgtid, isowgt_target)
      if (status .ne. NF_NOERR) call handle_err(status)
      print*,"done writing ISOWGT data"
      
      print*,"writing ISOVAR  data",MINVAL(isovar_target),MAXVAL(isovar_target)
      status = nf_put_var_double (foutid, isovarid, isovar_target)
      if (status .ne. NF_NOERR) call handle_err(status)
      print*,"done writing ISOVAR data"
      
      print*,"writing GBXAR  data",MINVAL(area_target),MAXVAL(area_target)
      status = nf_put_var_double (foutid, gbxarid, area_target)
      if (status .ne. NF_NOERR) call handle_err(status)
      print*,"done writing GBXAR data"


    endif    
    !
    ! Close output file
    !
    print *,"close file"
    status = nf_close (foutid)
    if (status .ne. NF_NOERR) call handle_err(status)
  end subroutine wrtncdf_rll

  subroutine wrt_cesm_meta_data(foutid,command_line_arguments,str_creator)
    use git_version
    implicit none
#     include         <netcdf.inc>
    integer,               intent(in) :: foutid                              ! Output file id
    character(len=1024),   intent(in) :: command_line_arguments, str_creator ! Meta data strings

    character(len=1024) :: str
    integer             :: status    ! return value for error control of netcdf routin
    character (len=8)   :: datestring
    !
    ! Meta data for CESM compliance
    !
    !-data_summary		|	Short paragraph about the data.
    !-data_creator 		| 	Name and email of the person who created the dataset
    !-cesm_contact    	        |     	The liaison of the relevant WG
    !-creation_date    	        |     	Full date of dataset creation
    !-update_date    	        |     	Full date of most recent modification
    !-history 		        |     	Updates to changes made to the data.
    !-data_script    	        |     	script to generate data (will be available in the SVN repository ?)
    !-data_description_url 	|     	A web-page with a description if available  (this could be the climatedataguide webpage.)
    !-data_source_url  	        |     	The web page where the raw data can be downloaded
    !-data_reference   	        |     	Full reference for the dataset if available
    !-data_doi    		|     	If doi of data exists
    !-climo_years    	        |     	Year 1-year N of the climatological averaging period.
    !-data_mods    		|     	Any special substantive (non resolution) modifications that were made to the input data set purely for the purpose of using it in CESM. 
    !
    str = 'Topo file for NCAR CAM'
    status = nf_put_att_text (foutid,NF_GLOBAL,'data_summary',LEN(TRIM(str)), TRIM(str))
    if (status .ne. NF_NOERR) call handle_err(status)

    str = str_creator
    status = nf_put_att_text (foutid,NF_GLOBAL,'data_creator',LEN(TRIM(str)), TRIM(str))
    if (status .ne. NF_NOERR) call handle_err(status)
    
    call DATE_AND_TIME(DATE=datestring)
    status = nf_put_att_text (foutid,NF_GLOBAL,'creation_date',8, TRIM(datestring) )
    if (status .ne. NF_NOERR) call handle_err(status)
    
    str = 'Cecille Hannay'
    status = nf_put_att_text (foutid,NF_GLOBAL,'cesm_contact',LEN(TRIM(str)), TRIM(str))
    if (status .ne. NF_NOERR) call handle_err(status)
    
    str = 'https://github.com/NCAR/Topo.git'
    status = nf_put_att_text (foutid,NF_GLOBAL,'data_source',LEN(TRIM(str)), TRIM(str))
    if (status .ne. NF_NOERR) call handle_err(status)
    
    status = nf_put_att_text (foutid,NF_GLOBAL,'data_script',LEN(TRIM(command_line_arguments)),&
         TRIM(command_line_arguments))
    if (status .ne. NF_NOERR) call handle_err(status)
    
    str = TRIM('Lauritzen, P. H. et al.: NCAR global model topography generation software for unstructured grids, '// &
         'Geosci. Model Dev., 8, 1-12, doi:10.5194/gmd-8-3975-2015, 2015.')
    status = nf_put_att_text (foutid,NF_GLOBAL,'data_reference',LEN(TRIM(str)), TRIM(str))
    if (status .ne. NF_NOERR) call handle_err(status)

    status = nf_put_att_text (foutid,NF_GLOBAL,'GIT_DESCRIBE',LEN(TRIM(GIT_DESCRIBE)),&
         TRIM(GIT_DESCRIBE))
    if (status .ne. NF_NOERR) call handle_err(status)
    status = nf_put_att_text (foutid,NF_GLOBAL,'GIT_HASH',LEN(TRIM(GIT_DESCRIBE)),&
         TRIM(GIT_DESCRIBE))
    if (status .ne. NF_NOERR) call handle_err(status)
    status = nf_put_att_text (foutid,NF_GLOBAL,'GIT_BRANCH',LEN(TRIM(GIT_DESCRIBE)),&
         TRIM(GIT_DESCRIBE))
    if (status .ne. NF_NOERR) call handle_err(status)
    status = nf_put_att_text (foutid,NF_GLOBAL,'GIT_DATE',LEN(TRIM(GIT_DESCRIBE)),&
         TRIM(GIT_DATE))
    if (status .ne. NF_NOERR) call handle_err(status)
  end subroutine wrt_cesm_meta_data

  
  
  !************************************************************************
  !!handle_err
  !************************************************************************
  !
  !!ROUTINE:      handle_err
  !!DESCRIPTION:  error handler
  !--------------------------------------------------------------------------
  
  subroutine handle_err(status)
    
    implicit         none
    
#     include          <netcdf.inc>
    
    integer          status
    
    if (status .ne. nf_noerr) then
      print *, nf_strerror(status)
      stop 'Stopped'
    endif
    
  end subroutine handle_err
  
  
  !*******************************************************************************
  !  At this point mapping arrays are calculated
  !
  !      weights_lgr_index_all: dimension(JALL). Index of target grid cell that contains
  !                             current exchange grid cell
  ! 
  !      weights_eul_index_all: dimension(JALL,3). 3 indices of cubed-sphere grid cell that 
  !                             contains current exchange grid cell:
  !
  !                                weights_eul_index_all(:,1) = x-index
  !                                weights_eul_index_all(:,2) = y-index
  !                                weights_eul_index_all(:,3) = panel/face number 1-6
  !
  !                             These are then converted to one-dimensional indices 
  !                             for cubed sphere variables terr(n), ... etc. 
  !
  !      weights_all:           dimension(JALL,nreconstrunction). Spherical area of
  !                             exchange grid cell (steradians)
  !
  !********************************************************************************
  
  
  SUBROUTINE overlap_weights(weights_lgr_index_all,weights_eul_index_all,weights_all,&
       jall,ncube,ngauss,ntarget,ncorner,jmax_segments,target_corner_lon,target_corner_lat,nreconstruction,ldbg)
    use shr_kind_mod, only: r8 => shr_kind_r8
    use remap
    use shared_vars, only: progress_bar
    IMPLICIT NONE
    
    
    INTEGER,                                     INTENT(INOUT):: jall !anticipated number of weights
    INTEGER,                                     INTENT(IN)   :: ncube, ngauss, ntarget, jmax_segments, ncorner, nreconstruction
    
    INTEGER, DIMENSION(jall,3),                  INTENT(OUT)  :: weights_eul_index_all
    REAL(R8), DIMENSION(jall,nreconstruction)  , INTENT(OUT)  :: weights_all
    INTEGER, DIMENSION(jall)  ,                  INTENT(OUT)  :: weights_lgr_index_all
    
    REAL(R8), DIMENSION(ncorner,ntarget),        INTENT(INOUT):: target_corner_lon, target_corner_lat
    LOGICAL,                                     INTENT(IN)   :: ldbg
    
    INTEGER,  DIMENSION(9*(ncorner+1)) :: ipanel_tmp,ipanel_array
    REAL(R8), DIMENSION(ncorner)  :: lat, lon
    REAL(R8), DIMENSION(0:ncube+2):: xgno, ygno
    REAL(R8), DIMENSION(0:ncorner+1) :: xcell, ycell
    
    REAL(R8), DIMENSION(ngauss) :: gauss_weights, abscissae
    
    REAL(R8) :: da, tmp, alpha, beta
    REAL    (r8):: pi,piq,pih
    INTEGER :: i, j,ncorner_this_cell,k,ip,ipanel,ii,jx,jy,jcollect
    integer :: alloc_error, ilon,ilat
    
    REAL    (r8) :: rad2deg
    REAL    (r8) :: deps
    
    real(r8), allocatable, dimension(:,:) :: weights
    integer , allocatable, dimension(:,:) :: weights_eul_index
    
    INTEGER :: jall_anticipated, count
    
    pi = 4.D0*DATAN(1.D0)
    piq = pi/4.D0
    pih = pi*0.5D0
    rad2deg = 180.D0/pi
    
    deps = 10.0D0*pi/180.0_r8
    
    jall_anticipated = jall
    
    ipanel_array = -99
    !
    da = pih/DBLE(ncube)
    xgno(0) = -bignum
    DO i=1,ncube+1
      xgno(i) = TAN(-piq+(i-1)*da)
    END DO
    xgno(ncube+2) = bignum
    ygno = xgno
    
    CALL glwp(ngauss,gauss_weights,abscissae)
    
    
    allocate (weights(jmax_segments,nreconstruction),stat=alloc_error )
    allocate (weights_eul_index(jmax_segments,2),stat=alloc_error )
    
    tmp = 0.0
    jall = 1
    DO i=1,ntarget
      if (MOD(i,10)==0)call progress_bar("# ", i, DBLE(100*i)/DBLE(ntarget))
      !
      !---------------------------------------------------          
      !
      ! determine how many vertices the cell has
      !
      !---------------------------------------------------
      !
      CALL remove_duplicates_latlon(ncorner,target_corner_lon(:,i),target_corner_lat(:,i),&
           ncorner_this_cell,lon,lat,1.0E-10)
      
      IF (ldbg) THEN
        WRITE(*,*) "number of vertices ",ncorner_this_cell
        WRITE(*,*) "vertices locations lon,",lon(1:ncorner_this_cell)*rad2deg
        WRITE(*,*) "vertices locations lat,",lat(1:ncorner_this_cell)*rad2deg
        DO j=1,ncorner_this_cell
          WRITE(*,*) lon(j)*rad2deg, lat(j)*rad2deg
        END DO
        WRITE(*,*) "  "
      END IF
      !
      !---------------------------------------------------
      !
      ! determine how many and which panels the cell spans
      !
      !---------------------------------------------------          
      !
#ifdef old    
      DO j=1,ncorner_this_cell
        CALL CubedSphereABPFromRLL(lon(j), lat(j), alpha, beta, ipanel_tmp(j), .TRUE.)
        IF (ldbg) WRITE(*,*) "ipanel for corner ",j," is ",ipanel_tmp(j)
      END DO
      ipanel_tmp(ncorner_this_cell+1) = ipanel_tmp(1)
      ! make sure to include possible overlap areas not on the face the vertices are located
      IF (MINVAL(lat(1:ncorner_this_cell))<-pi/6.0) THEN
        ! include South-pole panel in search
        ipanel_tmp(ncorner_this_cell+1) = 5
        IF (ldbg) WRITE(*,*)  "add panel 5 to search"
      END IF
      IF (MAXVAL(lat(1:ncorner_this_cell))>pi/6.0) THEN
        ! include North-pole panel in search
        ipanel_tmp(ncorner_this_cell+1) = 6
        IF (ldbg) WRITE(*,*)  "add panel 6 to search"
      END IF
      CALL remove_duplicates_integer(ncorner_this_cell+1,ipanel_tmp(1:ncorner_this_cell+1),&
           k,ipanel_array(1:ncorner_this_cell+1))
#endif
      !
      ! make sure to include possible overlap areas not on the face the vertices are located
      ! For example, a cell could be on panel 3 and 5 but have overlap area on panel 2
      count = 0
      do ilat=-1,1
        do ilon=-1,1
          DO j=1,ncorner_this_cell
            count=count+1
            CALL CubedSphereABPFromRLL(lon(j)+ilon*deps, lat(j)+ilat*deps, alpha, beta, ipanel_tmp(count), .TRUE.)
          END DO
        end do
      end do
      
      !
      ! remove duplicates in ipanel_tmp
      !
      CALL remove_duplicates_integer(count,ipanel_tmp(1:count),&
           k,ipanel_array(1:count))
      !
      !---------------------------------------------------
      !
      ! loop over panels with possible overlap areas
      !
      !---------------------------------------------------          
      !
      DO ip = 1,k
        ipanel = ipanel_array(ip)
        DO j=1,ncorner_this_cell
          ii = ipanel
          CALL CubedSphereABPFromRLL(lon(j), lat(j), alpha, beta, ii,.FALSE.)            
          IF (j==1) THEN
            jx = CEILING((alpha + piq) / da)
            jy = CEILING((beta  + piq) / da)
          END IF
          xcell(ncorner_this_cell+1-j) = TAN(alpha)
          ycell(ncorner_this_cell+1-j) = TAN(beta)
        END DO
        xcell(0) = xcell(ncorner_this_cell)
        ycell(0) = ycell(ncorner_this_cell)
        xcell(ncorner_this_cell+1) = xcell(1)
        ycell(ncorner_this_cell+1) = ycell(1)
        
        jx = MAX(MIN(jx,ncube+1),0)
        jy = MAX(MIN(jy,ncube+1),0)
        
        CALL compute_weights_cell(xcell(0:ncorner_this_cell+1),ycell(0:ncorner_this_cell+1),&
             jx,jy,nreconstruction,xgno,ygno,&
             1, ncube+1, 1,ncube+1, tmp,&
             ngauss,gauss_weights,abscissae,weights,weights_eul_index,jcollect,jmax_segments,&
             ncube,0,ncorner_this_cell,ldbg,i)
        
        weights_all(jall:jall+jcollect-1,1:nreconstruction)  = weights(1:jcollect,1:nreconstruction)
        
        
        !weights_eul_index_all(jall:jall+jcollect-1,1:2) = weights_eul_index(1:jcollect,:)
        weights_eul_index_all(jall:jall+jcollect-1,  1) = weights_eul_index(1:jcollect,1)
        weights_eul_index_all(jall:jall+jcollect-1,  2) = weights_eul_index(1:jcollect,2)
        weights_eul_index_all(jall:jall+jcollect-1,  3) = ipanel
        weights_lgr_index_all(jall:jall+jcollect-1    ) = i
        
        jall = jall+jcollect
        IF (jall>jall_anticipated) THEN
          WRITE(*,*) "more weights than anticipated"
          WRITE(*,*) "increase jall"
          STOP
        END IF
        IF (ldbg) WRITE(*,*) "jcollect",jcollect
      END DO
    END DO
    jall = jall-1
    WRITE(*,*) "sum of all weights divided by surface area of sphere  =",tmp/(4.0*pi)
    WRITE(*,*) "actual number of weights",jall
    WRITE(*,*) "anticipated number of weights",jall_anticipated
    IF (jall>jall_anticipated) THEN
      WRITE(*,*) "anticipated number of weights < actual number of weights"
      WRITE(*,*) "increase jall!"
      STOP
    END IF
    !  WRITE(*,*) MINVAL(weights_all(1:jall,1)),MAXVAL(weights_all(1:jall,1))
    
    IF (ABS(tmp/(4.0*pi))-1.0>0.001) THEN
      WRITE(*,*) "sum of all weights does not match the surface area of the sphere"
      WRITE(*,*) "sum of all weights is : ",tmp
      WRITE(*,*) "surface area of sphere: ",4.0*pi
      STOP
    END IF
    
    
    
    
  END SUBROUTINE overlap_weights
  
  SUBROUTINE bilinear_interp(ncube,ntarget,target_center_lon,target_center_lat,terr_cube,terr_target)
    use shr_kind_mod, only: r8 => shr_kind_r8
    use shared_vars, only: progress_bar
    IMPLICIT NONE
    
    
    INTEGER,                            INTENT(IN) :: ncube, ntarget
    REAL(R8), DIMENSION(ntarget),       INTENT(IN) :: target_center_lon, target_center_lat
    REAL(R8), DIMENSION(ncube,ncube,6), INTENT(IN) :: terr_cube
    REAL(R8), DIMENSION(ntarget),       INTENT(OUT):: terr_target
    
    REAL(R8)                           :: lat, lon
    REAL(R8), DIMENSION(1:ncube+1)     :: xgno, ygno
    
    REAL(R8) :: da, alpha, beta, piq
    INTEGER  :: i,ip,jx,jy,nhalo

!    REAL(R8), DIMENSION(0:ncube+1,0:ncube+1,6) :: terr_cube_halo
    real(r8) :: x,y,x1,x2,y1,y2,w11,w12,w21,w22 !variables for bi-linear interpolation
    
    piq = DATAN(1.D0)
    da = 2.0_r8*piq/DBLE(ncube)

    DO i=1,ncube+1
      xgno(i) = TAN(-piq+(i-1)*da)
    END DO
    ygno = xgno
    DO i=1,ntarget
      if (MOD(i,10)==0)call progress_bar("# ", i, DBLE(100*i)/DBLE(ntarget))
      CALL CubedSphereABPFromRLL(target_center_lon(i), target_center_lat(i), alpha, beta, ip, .TRUE.)
      jx = CEILING((alpha + piq) / da)
      jy = CEILING((beta  + piq) / da)
      jx = MIN(MAX(1,jx),ncube-1); jy = MIN(MAX(1,jy),ncube-1)

      x = tan(alpha);y = tan(beta)

      x1 = xgno(jx); x2 = xgno(jx+1); y1 = ygno(jy); y2 = ygno(jy+1)

      w11 = (x2-x )*(y2-y )/((x2-x1)*(y2-y1))
      w12 = (x2-x )*(y -y1)/((x2-x1)*(y2-y1))
      w21 = (x -x1)*(y2-y )/((x2-x1)*(y2-y1))
      w22 = (x -x1)*(y -y1)/((x2-x1)*(y2-y1))
      terr_target(i) = w11*terr_cube(jx  ,jy,ip)+w12*terr_cube(jx  ,jy+1,ip)+&
                       w21*terr_cube(jx+1,jy,ip)+w22*terr_cube(jx+1,jy+1,ip)
    END DO
  END SUBROUTINE bilinear_interp
  
  !------------------------------------------------------------------------------
  ! SUBROUTINE CubedSphereABPFromRLL
  !
  ! Description:
  !   Determine the (alpha,beta,panel) coordinate of a point on the sphere from
  !   a given regular lat lon coordinate.
  !
  ! Parameters:
  !   lon - Coordinate longitude
  !   lat - Coordinate latitude
  !   alpha (OUT) - Alpha coordinate
  !   beta (OUT) - Beta coordinate
  !   ipanel (OUT) - Face panel
  !------------------------------------------------------------------------------
  SUBROUTINE CubedSphereABPFromRLL(lon, lat, alpha, beta, ipanel, ldetermine_panel)
    use shr_kind_mod, only: r8 => shr_kind_r8
    use shared_vars, only: rotate_cube, pi, piq
    IMPLICIT NONE
    
    REAL    (R8), INTENT(IN)  :: lon, lat
    REAL    (R8), INTENT(OUT) :: alpha, beta
    INTEGER :: ipanel
    LOGICAL, INTENT(IN) :: ldetermine_panel
    
    ! Local variables
    REAL    (R8) :: xx, yy, zz, pm
    REAL    (R8) :: sx, sy, sz
    INTEGER  :: ix, iy, iz
    
    ! Translate to (x,y,z) space
    xx = COS(lon-rotate_cube) * COS(lat)
    yy = SIN(lon-rotate_cube) * COS(lat)
    zz = SIN(lat)
    
    pm = MAX(ABS(xx), ABS(yy), ABS(zz))
    
    ! Check maximality of the x coordinate
    IF (pm == ABS(xx)) THEN
      IF (xx > 0) THEN; ix = 1; ELSE; ix = -1; ENDIF
      ELSE
        ix = 0
      ENDIF
      
      ! Check maximality of the y coordinate
      IF (pm == ABS(yy)) THEN
        IF (yy > 0) THEN; iy = 1; ELSE; iy = -1; ENDIF
      ELSE
        iy = 0
      ENDIF
        
      ! Check maximality of the z coordinate
      IF (pm == ABS(zz)) THEN
        IF (zz > 0) THEN; iz = 1; ELSE; iz = -1; ENDIF
      ELSE
        iz = 0
      ENDIF
      
      ! Panel assignments
      IF (ldetermine_panel) THEN
        IF (iz  ==  1) THEN
          ipanel = 6; sx = yy; sy = -xx; sz = zz
          
        ELSEIF (iz  == -1) THEN
          ipanel = 5; sx = yy; sy = xx; sz = -zz
          
        ELSEIF ((ix == 1) .AND. (iy /= 1)) THEN
          ipanel = 1; sx = yy; sy = zz; sz = xx
          
        ELSEIF ((ix == -1) .AND. (iy /= -1)) THEN
          ipanel = 3; sx = -yy; sy = zz; sz = -xx
          
        ELSEIF ((iy == 1) .AND. (ix /= -1)) THEN
          ipanel = 2; sx = -xx; sy = zz; sz = yy
          
        ELSEIF ((iy == -1) .AND. (ix /=  1)) THEN
          ipanel = 4; sx = xx; sy = zz; sz = -yy
          
        ELSE
          WRITE(*,*) 'Fatal Error: CubedSphereABPFromRLL failed'
          WRITE(*,*) '(xx, yy, zz) = (', xx, ',', yy, ',', zz, ')'
          WRITE(*,*) 'pm =', pm, ' (ix, iy, iz) = (', ix, ',', iy, ',', iz, ')'
          STOP
        ENDIF
      ELSE
        IF (ipanel  ==  6) THEN
          sx = yy; sy = -xx; sz = zz
        ELSEIF (ipanel  == 5) THEN
          sx = yy; sy = xx; sz = -zz
        ELSEIF (ipanel == 1) THEN
          sx = yy; sy = zz; sz = xx        
        ELSEIF (ipanel == 3) THEN
          sx = -yy; sy = zz; sz = -xx
        ELSEIF (ipanel == 2) THEN
          sx = -xx; sy = zz; sz = yy
        ELSEIF (ipanel == 4) THEN
          sx = xx; sy = zz; sz = -yy
        ELSE
          WRITE(*,*) "ipanel out of range",ipanel
          STOP
        END IF
      END IF
      
      ! Use panel information to calculate (alpha, beta) coords
      alpha = ATAN(sx / sz)
      beta = ATAN(sy / sz)
      
    END SUBROUTINE CubedSphereABPFromRLL
    
        !------------------------------------------------------------------------------
    ! SUBROUTINE EquiangularAllAreas
    !
    ! Description:
    !   Compute the area of all cubed sphere grid cells, storing the results in
    !   a two dimensional array.
    !
    ! Parameters: 
    !   icube - Resolution of the cubed sphere
    !   dA (OUT) - Output array containing the area of all cubed sphere grid cells
    !------------------------------------------------------------------------------
    SUBROUTINE EquiangularAllAreas(icube, dA)
      use shr_kind_mod, only: r8 => shr_kind_r8        
      IMPLICIT NONE
      
      INTEGER, INTENT(IN)                           :: icube
      REAL (r8), DIMENSION(icube,icube), INTENT(OUT) :: dA
      
      ! Local variables
      INTEGER                       :: k, k1, k2
      REAL (r8)                          :: a1, a2, a3, a4
      REAL (r8), DIMENSION(icube+1,icube+1)  :: ang
      REAL (r8), DIMENSION(icube+1)      :: gp
      
      REAL    (r8):: pi, piq
      
      !#ifdef DBG 
      REAL (r8)   :: dbg1 !DBG
      !#endif
      
      
      pi = 4.D0*DATAN(1.D0)
      piq = pi/4.D0
      ! Recall that we are using equi-angular spherical gridding
      !   Compute the angle between equiangular cubed sphere projection grid lines.
      DO k = 1, icube+1
        gp(k) = -piq + (pi/DBLE(2*(icube))) * DBLE(k-1)
      ENDDO
      
      DO k2=1,icube+1
        DO k1=1,icube+1
          ang(k1,k2) =ACOS(-SIN(gp(k1)) * SIN(gp(k2)))
        ENDDO
      ENDDO
      
      DO k2=1,icube
        DO k1=1,icube
          a1 =      ang(k1  , k2  )
          a2 = pi - ang(k1+1, k2  )
          a3 = pi - ang(k1  , k2+1)
          a4 =      ang(k1+1, k2+1)      
          ! area = r*r*(-2*pi+sum(interior angles))
          DA(k1,k2) = -2.D0*pi+a1+a2+a3+a4
        ENDDO
      ENDDO
      
      !#ifdef DBG 
      ! Only for debugging - test consistency
      dbg1 = 0.0                           !DBG
      DO k2=1,icube
        DO k1=1,icube
          dbg1 = dbg1 + DA(k1,k2)         !DBG
        ENDDO
      ENDDO
      write(*,*) 'DAcube consistency: ',dbg1-4.0*pi/6.0 !DBG
      !#endif
    END SUBROUTINE EquiangularAllAreas
    
    
    !------------------------------------------------------------------------------
    ! SUBROUTINE CubedSphereRLLFromABP
    !
    ! Description:
    !   Determine the lat lon coordinate of a point on a sphere given its
    !   (alpha,beta,panel) coordinate.
    !
    ! Parameters:
    !   alpha - Alpha coordinate
    !   beta - Beta coordinate
    !   panel - Cubed sphere panel id
    !   lon (OUT) - Calculated longitude
    !   lat (OUT) - Calculated latitude
    !------------------------------------------------------------------------------
    SUBROUTINE CubedSphereRLLFromABP(alpha, beta, ipanel, lon, lat)
      use shr_kind_mod, only: r8 => shr_kind_r8        
      use shared_vars, only: rotate_cube, pi, piq
      IMPLICIT NONE        
      REAL    (r8), INTENT(IN)  :: alpha, beta
      INTEGER     , INTENT(IN)  :: ipanel
      REAL    (r8), INTENT(OUT) :: lon, lat        
      ! Local variables
      REAL    (r8) :: xx, yy, zz
      
      
      ! Convert to cartesian coordinates
      CALL CubedSphereXYZFromABP(alpha, beta, ipanel, xx, yy, zz)        
      ! Convert back to lat lon
      lat = ASIN(zz)
      if (xx==0.0.and.yy==0.0) THEN
        lon = 0.0
      else
        lon = ATAN2(yy, xx) +rotate_cube 
        IF (lon<0.0) lon=lon+2.D0*pi
        IF (lon>2.D0*pi) lon=lon-2.D0*pi
      end if
    END SUBROUTINE CubedSphereRLLFromABP
    
    !------------------------------------------------------------------------------
    ! SUBROUTINE CubedSphereXYZFromABP
    !
    ! Description:
    !   Determine the Cartesian coordinate of a point on a sphere given its
    !   (alpha,beta,panel) coordinate.
    !
    ! Parameters:
    !   alpha - Alpha coordinate
    !   beta - Beta coordinate
    !   panel - Cubed sphere panel id
    !   xx (OUT) - Calculated x coordinate
    !   yy (OUT) - Calculated y coordinate
    !   zz (OUT) - Calculated z coordinate
    !------------------------------------------------------------------------------
    SUBROUTINE CubedSphereXYZFromABP(alpha, beta, ipanel, xx, yy, zz)
      use shr_kind_mod, only: r8 => shr_kind_r8        
      IMPLICIT NONE
      
      REAL    (r8), INTENT(IN)  :: alpha, beta
      INTEGER     , INTENT(IN)  :: ipanel
      REAL    (r8), INTENT(OUT) :: xx, yy, zz        
      ! Local variables
      REAL    (r8) :: a1, b1
      REAL    (r8) :: sx, sy, sz       
      
      ! Convert to Cartesian coordinates
      a1 = TAN(alpha)
      b1 = TAN(beta)
      
      sz = (1.0 + a1 * a1 + b1 * b1)**(-0.5)
      sx = sz * a1
      sy = sz * b1        
      ! Panel assignments
      IF (ipanel == 6) THEN
        yy = sx; xx = -sy; zz = sz          
      ELSEIF (ipanel == 5) THEN
        yy = sx; xx = sy; zz = -sz          
      ELSEIF (ipanel == 1) THEN
        yy = sx; zz = sy; xx = sz          
      ELSEIF (ipanel == 3) THEN
        yy = -sx; zz = sy; xx = -sz          
      ELSEIF (ipanel == 2) THEN
        xx = -sx; zz = sy; yy = sz          
      ELSEIF (ipanel == 4) THEN
        xx = sx; zz = sy; yy = -sz          
      ELSE
        WRITE(*,*) 'Fatal Error: Panel out of range in CubedSphereXYZFromABP'
        WRITE(*,*) '(alpha, beta, panel) = (', alpha, ',', beta, ',', ipanel, ')'
        STOP
      ENDIF
    END SUBROUTINE CubedSphereXYZFromABP
    
    
    SUBROUTINE remove_duplicates_integer(n_in,f_in,n_out,f_out)
      use shr_kind_mod, only: r8 => shr_kind_r8
      integer, intent(in) :: n_in
      integer,dimension(n_in), intent(in) :: f_in
      integer, intent(out) :: n_out
      integer,dimension(n_in), intent(out) :: f_out
      !
      ! local work space
      !
      integer :: k,i,j
      !
      ! remove duplicates in ipanel_tmp
      !
      k = 1
      f_out(1) = f_in(1)
      outer: do i=2,n_in
        do j=1,k
          !            if (f_out(j) == f_in(i)) then
          if (ABS(f_out(j)-f_in(i))<1.0E-10) then
            ! Found a match so start looking again
            cycle outer
          end if
        end do
        ! No match found so add it to the output
        k = k + 1
        f_out(k) = f_in(i)
      end do outer
      n_out = k
      
      !HACK FOR ANDES FILE
      do j=1,k
        if (f_out(j)>900) then
          n_out=k-1
        end if
      end do
      
    END SUBROUTINE remove_duplicates_integer
    
    SUBROUTINE remove_duplicates_latlon(n_in,lon_in,lat_in,n_out,lon_out,lat_out,tiny)
      use shr_kind_mod, only: r8 => shr_kind_r8
      integer, intent(in) :: n_in
      real(r8),dimension(n_in), intent(inout) :: lon_in,lat_in
      real, intent(in) :: tiny
      integer, intent(out) :: n_out
      real(r8),dimension(n_in), intent(out) :: lon_out,lat_out
      !
      ! local work space
      !
      integer :: k,i,j
      REAL    (r8) :: pi, pih
      
      pi = 4.D0*DATAN(1.D0)
      pih = pi*0.5D0
      !
      ! for pole points: make sure the longitudes are identical so that algorithm below works properly
      !
      do i=2,n_in
        if (abs(lat_in(i)-pih)<tiny.or.abs(lat_in(i)+pih)<tiny) then 
          lon_in(i) = lon_in(i-1)    
          write(*,*) "pole fix"
        end if
      end do
      
      lon_out = -9999999.9
      lat_out = -9999999.9
      !
      k = 1
      lon_out(1) = lon_in(1)
      lat_out(1) = lat_in(1)
      outer: do i=2,n_in
        do j=1,k
          if (ABS(lon_out(j)-lon_in(i))<tiny.AND.ABS(lat_out(j)-lat_in(i))<tiny) then
            ! Found a match so start looking again
            cycle outer
          end if
        end do
        ! No match found so add it to the output
        k = k + 1
        lon_out(k) = lon_in(i)
        lat_out(k) = lat_in(i)
      end do outer
      n_out = k
    END SUBROUTINE remove_duplicates_latlon
    
    
  

  subroutine idealized(psi,ncube)
    use shr_kind_mod, only: r8 => shr_kind_r8
    real(r8), intent(out) :: psi(ncube,ncube,6)
    integer, intent(in)   :: ncube

    real(r8) :: piq,da,alpha,beta,lon,lat
    integer  :: i,j,ip
    piq = DATAN(1.D0)
    da = 2.0_r8*piq/DBLE(ncube)
    do ip=1,6
      do j=1,ncube
        do i=1,ncube
          alpha = -piq+(i-0.5)*da; beta = -piq+(j-0.5)*da
          call CubedSphereRLLFromABP(alpha, beta, ip, lon, lat)
          psi(i,j,ip) = (cos(lat)*cos(lat)*cos(2.0*(lon)))!Y22
!          psi(i,j,ip) = (2.0+(sin(2.0*lat)**16)*cos(16.0*lon)) !Y16_32
        end do
      end do
    end do
  end subroutine idealized
