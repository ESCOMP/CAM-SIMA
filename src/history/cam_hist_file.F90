module cam_hist_file
   ! Module to define and read CAM history configuration namelist entries
   !    and associated history files

   use, intrinsic :: ISO_FORTRAN_ENV, only: REAL64
   use pio,                 only: file_desc_t, var_desc_t
   use cam_history_support, only: max_fldlen=>max_fieldname_len
   use cam_history_support, only: fieldname_suffix_len
   use cam_history_support, only: interp_info_t
   use cam_history_support, only: max_avgflag_len
   use shr_kind_mod,        only: r8 => shr_kind_r8, cl => shr_kind_cl
   use hist_field,          only: hist_field_info_t
   use hist_hash_table,     only: hist_hash_table_t
   use cam_grid_support,    only: max_split_files
   use runtime_obj,         only: UNSET_I => unset_int
   use runtime_obj,         only: UNSET_C => unset_str
   use runtime_obj,         only: UNSET_R8 => unset_real

   implicit none
   private

   public :: hist_file_t
   public :: hist_read_namelist_config
   public :: AvgflagToString
   public :: strip_suffix

   character(len=*), parameter :: hist_nl_group_name = 'hist_file_config_nl'
   integer,          parameter :: nl_gname_len = len(hist_nl_group_name)
   integer, public,  parameter :: instantaneous_file_index = 1
   integer, public,  parameter :: accumulated_file_index   = 2
   integer, public,  parameter :: restart_file_index       = 3
   character(len=fieldname_suffix_len) :: fieldname_suffix = '&IC' ! Suffix appended to field names for IC file

   logical, parameter                      :: PATCH_DEF = .true.
   integer, parameter                      :: OUTPUT_DEF = REAL64
   integer, parameter                      :: vlen = 8
   integer, parameter                      :: flen = 16
   integer, parameter                      :: tlen = 16

   integer, parameter                      :: hfile_type_default    = -1
   integer, parameter                      :: hfile_type_history    =  1
   integer, parameter                      :: hfile_type_init_value =  2
   integer, parameter                      :: hfile_type_sat_track  =  3
   integer, parameter, public              :: hfile_type_restart    =  4

   character(len=*), parameter :: rh_filename_spec = '%c.cam.r%u.%y-%m-%d-%s.nc'

   type :: pio_ids_t
      type(var_desc_t),              private :: timeid
      type(var_desc_t),              private :: dateid
      type(var_desc_t),              private :: bdateid
      type(var_desc_t),              private :: datesecid
      type(var_desc_t),              private :: tbndid
      type(var_desc_t),              private :: date_writtenid
      type(var_desc_t),              private :: time_writtenid
      type(var_desc_t),              private :: ndbaseid
      type(var_desc_t),              private :: nsbaseid
      type(var_desc_t),              private :: nbdateid
      type(var_desc_t),              private :: nbsecid
      type(var_desc_t),              private :: mdtid
      type(var_desc_t),              private :: ndcurid
      type(var_desc_t),              private :: nscurid
      type(var_desc_t),              private :: tsecid
      type(var_desc_t),              private :: nstephid
   end type pio_ids_t

   type :: hist_file_t
      ! History file configuration information
      character(len=vlen),           private :: volume = UNSET_C
      type(file_desc_t),             private :: hist_files(max_split_files) ! PIO file ids
      integer,                       private :: rl_kind = OUTPUT_DEF
      integer,                       private :: max_frames = UNSET_I
      integer,                       private :: output_freq_mult = UNSET_I
      character(len=8),              private :: output_freq_type = UNSET_C
      integer,                       private :: num_samples = 0
      real(r8),                      private :: beg_time = UNSET_R8
      real(r8),                      private :: end_time = UNSET_R8
      character(len=:), allocatable, private :: filename_spec
      character(len=max_fldlen), allocatable, private :: field_names(:)
      character(len=max_avgflag_len), allocatable, private :: accumulate_types(:)
      type(var_desc_t), allocatable, private :: file_varids(:,:)
      integer, allocatable,          private :: grids(:)
      integer,                       private :: hfile_type = hfile_type_default
      logical,                       private :: collect_patch_output = PATCH_DEF
      logical,                       private :: has_instantaneous = .false.
      logical,                       private :: has_accumulated = .false.
      logical,                       private :: write_nstep0 = .false.
      integer,                       private :: last_month_written = -1
      integer,                       private :: last_year_written = -1
      logical,                       private :: files_open = .false.
      type(interp_info_t), pointer,  private :: interp_info => NULL()
      type(pio_ids_t),               private :: hist_pio_ids
      character(len=cl), allocatable, private :: file_names(:)

      ! Field list
      type(hist_field_info_t), allocatable, private :: field_list(:)
      type(hist_hash_table_t),          private :: field_list_hash_table

      ! Restart info
      character(len=cl), allocatable, private :: restart_file_name
      type(file_desc_t),             private :: restart_file
      type(pio_ids_t),               private :: restart_pio_ids
      type(var_desc_t), allocatable, private :: restart_file_varids(:,:)
      type(var_desc_t), allocatable, private :: nacs_varids(:,:)
      type(var_desc_t), allocatable, private :: varbuff_varids(:,:)

   contains
      !--ACCESSORS--
      ! Config info
      procedure :: get_volume => config_volume
      procedure :: output_freq_separate => config_output_freq_separate
      procedure :: do_write_nstep0 => config_do_write_nstep0
      procedure :: has_accumulated_fields => config_has_accumulated_fields
      procedure :: max_frame => config_max_frame
      procedure :: get_num_samples => config_get_num_samples
      procedure :: get_last_month_written => config_get_last_month_written
      procedure :: get_last_year_written => config_get_last_year_written
      procedure :: get_filename_spec => config_get_filename_spec
      ! File info
      procedure :: filename => config_filename
      procedure :: get_filenames => config_get_filenames
      procedure :: file_is_setup => config_file_is_setup
      procedure :: are_files_open => config_files_open
      ! Accessors for restarts
      procedure :: get_restart_filename => config_get_restart_filename
      procedure :: precision => config_precision
      procedure :: get_beg_time => config_get_beg_time
      procedure :: get_field_list => config_get_field_list
      procedure :: get_averaging_flags => config_get_averaging_flags
      procedure :: get_decompositions => config_get_decompositions
      procedure :: get_num_levels => config_get_num_levels
      procedure :: get_cell_methods => config_get_cell_methods
      procedure :: get_long_names => config_get_long_names
      procedure :: get_units => config_get_units
      procedure :: get_fill_flags => config_get_fill_flags
      procedure :: get_fill_values => config_get_fill_values
      procedure :: get_dimension_indices => config_get_dimension_indices
      procedure :: get_num_dimensions => config_get_num_dimensions
      procedure :: get_num_fields => config_get_num_fields
      procedure :: output_freq => config_output_freq
      !--END ACCESSORS--

      ! ACTIONS
      !--PUBLIC API--
      procedure :: configure    => config_configure
      procedure :: find_in_field_list => config_find_in_field_list
      procedure :: define_file => config_define_file
      procedure :: write_time_dependent_variables => config_write_time_dependent_variables
      ! Setters
      procedure :: set_filenames => config_set_filenames
      procedure :: set_last_month_written => config_set_last_month_written
      procedure :: set_last_year_written => config_set_last_year_written
      procedure :: set_up_fields => config_set_up_fields
      ! Restart methods
      procedure :: overwrite_restart_info => config_overwrite_restart_info
      procedure :: read_rh_file => config_read_rh_file
      procedure :: reopen_files => config_reopen_files
      procedure :: define_restart_file => config_define_restart_file
      procedure :: write_restart_file => config_write_restart_file
      procedure :: check_restart_consistency => config_check_restart_consistency
      ! Clean-up methods
      procedure :: close_files => config_close_files
      procedure :: close_restart_file => config_close_restart_file
      procedure :: clear_buffers => config_clear_buffers
      procedure :: reset_samples => config_reset_samples
      procedure :: reset => config_reset
      !--END PUBLIC API--

      ! Private procedures
      procedure, private :: set_up_dimensions => config_set_up_dimensions
      procedure, private :: define_dimensions => config_define_dimensions
      procedure, private :: define_header_info => config_define_header_info
      procedure, private :: define_instantaneous_header_info => config_define_instantaneous_header_info
      procedure, private :: define_additional_header_info => config_define_additional_header_info
      procedure, private :: field_dimids => config_field_dimids
      procedure, private :: define_fields => config_define_fields
      procedure, private :: define_restart_fields => config_define_restart_fields
      procedure, private :: write_invariant_header => config_write_invariant_header
      procedure, private :: print_config => config_print_config
      procedure, private :: set_restart_filename => config_set_restart_filename
      procedure, private :: write_field => config_write_field
      procedure, private :: write_restart_fields => config_write_restart_fields
   end type hist_file_t

   private :: count_array         ! Number of non-blank strings in array
   private :: read_namelist_entry ! Read a namelist group and create config

contains

   ! ========================================================================

   function config_filename(this) result(cfiles)
      use cam_filenames,  only: interpret_filename_spec
      use cam_abortutils, only: check_allocate
      ! Dummy arguments
      class(hist_file_t), intent(in) :: this
      character(len=cl), allocatable :: cfiles(:)

      character(len=1) :: accum_types(max_split_files)
      integer :: file_idx, ierr
      character(len=cl) :: errmsg
      character(len=*), parameter :: subname = 'config_filename: '

      accum_types(instantaneous_file_index) = 'i'
      accum_types(accumulated_file_index)   = 'a'
      allocate(cfiles(max_split_files), stat=ierr, errmsg=errmsg)
      call check_allocate(ierr, subname, 'cfiles',             &
           file=__FILE__, line=__LINE__-1, errmsg=errmsg)

      do file_idx = 1, size(cfiles)
         cfiles(file_idx) = interpret_filename_spec(this%filename_spec, &
           unit=this%volume, accum_type=accum_types(file_idx),          &
           incomplete_ok=.false.)
      end do

   end function config_filename

   ! ========================================================================

   subroutine config_set_filenames(this)
      use cam_filenames,  only: interpret_filename_spec
      use cam_abortutils, only: check_allocate
      ! Dummy argument
      class(hist_file_t), intent(inout) :: this

      character(len=1) :: accum_types(max_split_files)
      integer          :: file_idx, ierr
      character(len=cl) :: errmsg
      character(len=*), parameter :: subname = 'config_set_filenames: '

      if (allocated(this%file_names)) then
         return
      end if
      accum_types(instantaneous_file_index) = 'i'
      accum_types(accumulated_file_index)   = 'a'
      if (.not. allocated(this%file_names)) then
         allocate(this%file_names(max_split_files), stat=ierr, errmsg=errmsg)
         call check_allocate(ierr, subname, 'this%file_names',   &
              file=__FILE__, line=__LINE__-1, errmsg=errmsg)
      end if
      do file_idx = 1, size(this%file_names)
         this%file_names(file_idx) = interpret_filename_spec(this%filename_spec, &
           unit=this%volume, accum_type=accum_types(file_idx),          &
           incomplete_ok=.false.)
      end do

   end subroutine config_set_filenames

   ! ========================================================================

   subroutine config_set_restart_filename(this)
      use cam_filenames,  only: interpret_filename_spec
      ! Dummy argument
      class(hist_file_t), intent(inout) :: this

      this%restart_file_name = interpret_filename_spec(rh_filename_spec, &
              unit=this%volume, incomplete_ok=.false.)

   end subroutine config_set_restart_filename

   ! ========================================================================

   subroutine config_set_last_month_written(this, last_month_written)
      ! Dummy arguments
      class(hist_file_t), intent(inout) :: this
      integer,               intent(in) :: last_month_written

      this%last_month_written = last_month_written

   end subroutine config_set_last_month_written

   ! ========================================================================

   subroutine config_set_last_year_written(this, last_year_written)
      ! Dummy arguments
      class(hist_file_t), intent(inout) :: this
      integer,               intent(in) :: last_year_written

      this%last_year_written = last_year_written

   end subroutine config_set_last_year_written

   ! ========================================================================

   pure function config_get_filenames(this) result(cfiles)
      ! Dummy arguments
      class(hist_file_t), intent(in) :: this
      character(len=cl)              :: cfiles(max_split_files)

      if (.not. allocated(this%file_names)) then
         cfiles = ['UNSET','UNSET']
      else
         cfiles = this%file_names
      end if

   end function config_get_filenames

   ! ========================================================================

   pure function config_get_restart_filename(this) result(rhfile)
      ! Dummy arguments
      class(hist_file_t), intent(in) :: this
      character(len=cl)              :: rhfile

      rhfile = this%restart_file_name

   end function config_get_restart_filename

   ! ========================================================================

   pure function config_get_filename_spec(this) result(filename_spec)
      ! Dummy arguments
      class(hist_file_t), intent(in) :: this
      character(len=:), allocatable  :: filename_spec

      filename_spec = this%filename_spec

   end function config_get_filename_spec

   ! ========================================================================

   pure function config_get_last_month_written(this) result(last_month_written)
      ! Dummy arguments
      class(hist_file_t), intent(in) :: this
      integer                        :: last_month_written

      last_month_written = this%last_month_written

   end function config_get_last_month_written

   ! ========================================================================

   pure function config_get_last_year_written(this) result(last_year_written)
      ! Dummy arguments
      class(hist_file_t), intent(in) :: this
      integer                        :: last_year_written

      last_year_written = this%last_year_written

   end function config_get_last_year_written

   ! ========================================================================

   pure function config_precision(this) result(cprec)
      use, intrinsic :: ISO_FORTRAN_ENV, only: REAL32
      ! Dummy arguments
      class(hist_file_t), intent(in) :: this
      character(len=vlen)                   :: cprec

      if (this%rl_kind == REAL32) then
         cprec = 'REAL32'
      else if (this%rl_kind == REAL64) then
         cprec = 'REAL64'
      else
         write(cprec, '(i0)') this%rl_kind
      end if
   end function config_precision

   ! ========================================================================

   pure function config_volume(this) result(cvol)
      ! Dummy arguments
      class(hist_file_t), intent(in) :: this
      character(len=vlen)            :: cvol

      cvol = this%volume

   end function config_volume

   ! ========================================================================

   pure function config_max_frame(this) result(max_frame)
      ! Dummy arguments
      class(hist_file_t), intent(in) :: this
      integer                        :: max_frame

      max_frame = this%max_frames
   end function config_max_frame

   ! ========================================================================

   pure function config_get_num_samples(this) result(num_samples)
      ! Dummy arguments
      class(hist_file_t), intent(in) :: this
      integer                        :: num_samples

      num_samples = this%num_samples
   end function config_get_num_samples

   ! ========================================================================

   pure function config_get_beg_time(this) result(beg_time)
      ! Dummy arguments
      class(hist_file_t), intent(in) :: this
      real(r8)                       :: beg_time

      beg_time = this%beg_time
   end function config_get_beg_time

   ! ========================================================================

   function config_get_field_list(this) result(field_list)
      ! Depending on when this is called, we may get the field_list from:
      !  1. this%field_names (fields not set up / allocated yet)
      !  2. this%field_list (fields set up / allocated)
      use cam_abortutils, only: check_allocate
      ! Dummy arguments
      class(hist_file_t), intent(in) :: this
      character(len=max_fldlen), allocatable :: field_list(:)
      ! Local variables
      character(len=cl) :: errmsg
      integer :: ierr, idx

      if (allocated(this%field_names)) then
         allocate(field_list(size(this%field_names)), stat=ierr, errmsg=errmsg)
         call check_allocate(ierr, 'config_get_field_list', 'field_list', &
              file=__FILE__, line=__LINE__-1, errmsg=errmsg)
         do idx = 1, size(this%field_names)
            field_list(idx) = this%field_names(idx)
         end do
      else
         allocate(field_list(size(this%field_list)), stat=ierr, errmsg=errmsg)
         call check_allocate(ierr, 'config_get_field_list', 'field_list', &
              file=__FILE__, line=__LINE__-1, errmsg=errmsg)
         do idx = 1, size(this%field_list)
            field_list(idx) = this%field_list(idx)%diag_name()
         end do
      end if

   end function config_get_field_list

   ! ========================================================================

   function config_get_averaging_flags(this) result(avgflags)
      ! Depending on when this is called, we may get the field_list from:
      !  1. this%accumulate_types (fields not set up / allocated yet)
      !  2. this%field_list (fields set up / allocated)
      use cam_abortutils, only: check_allocate
      ! Dummy arguments
      class(hist_file_t), intent(in) :: this
      character(len=max_avgflag_len), allocatable :: avgflags(:)
      ! Local variables
      character(len=cl) :: errmsg
      integer :: ierr, idx

      if (allocated(this%accumulate_types)) then
         allocate(avgflags(size(this%accumulate_types)), stat=ierr, errmsg=errmsg)
         call check_allocate(ierr, 'config_get_averaging_flags', 'avgflags', &
              file=__FILE__, line=__LINE__-1, errmsg=errmsg)
         do idx = 1, size(this%accumulate_types)
            avgflags(idx) = this%accumulate_types(idx)
         end do
      else
         allocate(avgflags(size(this%field_list)), stat=ierr, errmsg=errmsg)
         call check_allocate(ierr, 'config_get_averaging_flags', 'avgflags', &
              file=__FILE__, line=__LINE__-1, errmsg=errmsg)
         do idx = 1, size(this%field_list)
            avgflags(idx) = this%field_list(idx)%accumulate_type()
         end do
      end if

   end function config_get_averaging_flags

   ! ========================================================================

   function config_get_decompositions(this) result(decomps)
      use cam_abortutils, only: check_allocate
      ! Dummy arguments
      class(hist_file_t), intent(in) :: this
      integer,           allocatable :: decomps(:)
      ! Local variables
      character(len=cl) :: errmsg
      integer :: ierr, idx
      allocate(decomps(size(this%field_list)), stat=ierr, errmsg=errmsg)
      call check_allocate(ierr, 'config_get_decompositions', 'decomps', &
           file=__FILE__, line=__LINE__-1, errmsg=errmsg)
      do idx = 1, size(this%field_list)
         decomps(idx) = this%field_list(idx)%decomp()
      end do
   end function config_get_decompositions

   ! ========================================================================

   function config_get_num_levels(this) result(numlevs)
      use cam_abortutils, only: check_allocate
      ! Dummy arguments
      class(hist_file_t), intent(in) :: this
      integer,           allocatable :: numlevs(:)
      ! Local variables
      character(len=cl) :: errmsg
      integer :: ierr, idx
      allocate(numlevs(size(this%field_list)), stat=ierr, errmsg=errmsg)
      call check_allocate(ierr, 'config_get_num_levels', 'numlevs', &
           file=__FILE__, line=__LINE__-1, errmsg=errmsg)
      do idx = 1, size(this%field_list)
         numlevs(idx) = this%field_list(idx)%num_levels()
      end do
   end function config_get_num_levels

   ! ========================================================================

   function config_get_cell_methods(this) result(cell_methods)
      use cam_abortutils, only: check_allocate
      use cam_history_support, only: max_chars
      ! Dummy arguments
      class(hist_file_t), intent(in) :: this
      character(len=max_chars), allocatable :: cell_methods(:)
      ! Local variables
      character(len=cl) :: errmsg
      integer :: ierr, idx
      allocate(cell_methods(size(this%field_list)), stat=ierr, errmsg=errmsg)
      call check_allocate(ierr, 'config_get_cell_methods', 'cell_methods', &
           file=__FILE__, line=__LINE__-1, errmsg=errmsg)
      do idx = 1, size(this%field_list)
         cell_methods(idx) = this%field_list(idx)%cell_methods()
      end do
   end function config_get_cell_methods

   ! ========================================================================

   function config_get_long_names(this) result(long_names)
      use cam_abortutils, only: check_allocate
      use cam_history_support, only: max_chars
      ! Dummy arguments
      class(hist_file_t), intent(in) :: this
      character(len=max_chars), allocatable :: long_names(:)
      ! Local variables
      character(len=cl) :: errmsg
      integer :: idx, ierr
      allocate(long_names(size(this%field_list)), stat=ierr, errmsg=errmsg)
      call check_allocate(ierr, 'config_get_long_names', 'long_names', &
           file=__FILE__, line=__LINE__-1, errmsg=errmsg)
      do idx = 1, size(this%field_list)
         long_names(idx) = this%field_list(idx)%long_name()
      end do
   end function config_get_long_names

   ! ========================================================================

   function config_get_units(this) result(units)
      use cam_abortutils, only: check_allocate
      use cam_history_support, only: max_chars
      ! Dummy arguments
      class(hist_file_t), intent(in) :: this
      character(len=max_chars), allocatable :: units(:)
      ! Local variables
      character(len=cl) :: errmsg
      integer :: idx, ierr
      allocate(units(size(this%field_list)), stat=ierr, errmsg=errmsg)
      call check_allocate(ierr, 'config_get_units', 'units', &
           file=__FILE__, line=__LINE__-1, errmsg=errmsg)
      do idx = 1, size(this%field_list)
         units(idx) = this%field_list(idx)%units()
      end do
   end function config_get_units

   ! ========================================================================

   function config_get_fill_flags(this) result(flags)
      use cam_abortutils, only: check_allocate
      ! Dummy arguments
      class(hist_file_t), intent(in) :: this
      integer,           allocatable :: flags(:)
      ! Local variables
      character(len=cl) :: errmsg
      integer :: idx, ierr
      allocate(flags(size(this%field_list)), stat=ierr, errmsg=errmsg)
      call check_allocate(ierr, 'config_get_fill_flags', 'flags', &
           file=__FILE__, line=__LINE__-1, errmsg=errmsg)
      flags = 0
      do idx = 1, size(this%field_list)
         if (this%field_list(idx)%flag_xyfill()) then
            flags(idx) = 1
         end if
      end do
   end function config_get_fill_flags

   ! ========================================================================

   function config_get_fill_values(this) result(fill_values)
      use cam_abortutils, only: check_allocate
      ! Dummy arguments
      class(hist_file_t), intent(in) :: this
      real(r8),          allocatable :: fill_values(:)
      ! Local variables
      character(len=cl) :: errmsg
      integer :: idx, ierr
      allocate(fill_values(size(this%field_list)), stat=ierr, errmsg=errmsg)
      call check_allocate(ierr, 'config_get_fill_values', 'fill_values', &
           file=__FILE__, line=__LINE__-1, errmsg=errmsg)
      do idx = 1, size(this%field_list)
         fill_values(idx) = this%field_list(idx)%fill_value()
      end do
   end function config_get_fill_values

   ! ========================================================================

   function config_get_dimension_indices(this) result(dimids)
      use cam_abortutils, only: check_allocate
      use cam_history_support, only: max_dimensions
      ! Dummy arguments
      class(hist_file_t), intent(in) :: this
      integer,           allocatable :: dimids(:,:)
      ! Local variables
      character(len=cl) :: errmsg
      integer :: idx, ierr
      allocate(dimids(max_dimensions, size(this%field_list)), stat=ierr, errmsg=errmsg)
      call check_allocate(ierr, 'config_get_dimension_indices', 'dimids', &
           file=__FILE__, line=__LINE__-1, errmsg=errmsg)
      dimids = 0
      do idx = 1, size(this%field_list)
         if (size(this%field_list(idx)%dimensions()) > 0) then
            dimids(1:size(this%field_list(idx)%dimensions()), idx) = this%field_list(idx)%dimensions()
         end if
      end do
   end function config_get_dimension_indices

   ! ========================================================================

   function config_get_num_dimensions(this) result (ndims)
      use cam_abortutils, only: check_allocate
      class(hist_file_t), intent(in) :: this
      integer,           allocatable :: ndims(:)
      ! Local variables
      character(len=cl) :: errmsg
      integer :: ierr, idx

      allocate(ndims(size(this%field_list)), stat=ierr, errmsg=errmsg)
      call check_allocate(ierr, 'config_get_num_dimensions', 'ndims', &
           file=__FILE__, line=__LINE__-1, errmsg=errmsg)
      do idx = 1, size(this%field_list)
         ndims(idx) = size(this%field_list(idx)%dimensions())
      end do
   end function config_get_num_dimensions

   ! ========================================================================

   pure function config_get_num_fields(this) result(nflds)
      class(hist_file_t), intent(in)  :: this
      integer                         :: nflds

      nflds = size(this%field_list)

   end function config_get_num_fields
   ! ========================================================================

   function config_output_freq(this) result(out_freq)
      use shr_kind_mod,   only: cs => shr_kind_cs
      use shr_string_mod, only: to_lower => shr_string_toLower
      ! Dummy arguments
      class(hist_file_t), intent(in) :: this
      character(len=cl)                     :: out_freq
      ! Local variable
      character(len=cs) :: out_opt
      character(len=1)  :: plural

      select case(to_lower(trim(this%output_freq_type)))
      case ('step')
         out_opt = 'time step'
      case default
         out_opt = trim(this%output_freq_type)
      end select
      if (this%output_freq_mult > 1) then
         plural = 's'
      else
         plural = ''
      end if
      write(out_freq, '(i0,1x,2a)') this%output_freq_mult, trim(out_opt), plural

   end function config_output_freq

   ! ========================================================================

   subroutine config_output_freq_separate(this, out_freq_mult, out_freq_type)
      use shr_string_mod, only: to_lower => shr_string_toLower
      ! Dummy arguments
      class(hist_file_t), intent(in)  :: this
      integer,            intent(out) :: out_freq_mult
      character(len=8),   intent(out) :: out_freq_type

      out_freq_mult = this%output_freq_mult
      out_freq_type = this%output_freq_type

   end subroutine config_output_freq_separate

   ! ========================================================================

   pure function config_history_file(this) result(history_file)
      ! Dummy arguments
      class(hist_file_t), intent(in) :: this
      logical                        :: history_file

      history_file = this%hfile_type == hfile_type_history

   end function config_history_file

   ! ========================================================================

   pure function config_init_value_file(this) result(init_value_file)
      ! Dummy arguments
      class(hist_file_t), intent(in) :: this
      logical                        :: init_value_file

      init_value_file = this%hfile_type == hfile_type_init_value

   end function config_init_value_file

   ! ========================================================================

   pure function config_satellite_file(this) result(satellite_file)
      ! Dummy arguments
      class(hist_file_t), intent(in) :: this
      logical                        :: satellite_file

      satellite_file = this%hfile_type == hfile_type_sat_track

   end function config_satellite_file

   ! ========================================================================

   pure function config_restart_file(this) result(restart_file)
      ! Dummy arguments
      class(hist_file_t), intent(in) :: this
      logical                        :: restart_file

      restart_file = this%hfile_type == hfile_type_restart

   end function config_restart_file

   ! ========================================================================

   pure function config_do_write_nstep0(this) result(write_nstep0)
      ! Dummy arguments
      class(hist_file_t), intent(in) :: this
      logical                        :: write_nstep0

      write_nstep0 = this%write_nstep0

   end function config_do_write_nstep0

   ! ========================================================================

   pure function config_file_is_setup(this) result(file_is_setup)
      ! Dummy arguments
      class(hist_file_t), intent(in) :: this
      logical                        :: file_is_setup

      file_is_setup = allocated(this%grids)

   end function config_file_is_setup

   ! ========================================================================

   pure function config_files_open(this) result(files_open)
      ! Dummy arguments
      class(hist_file_t), intent(in) :: this
      logical                        :: files_open

      files_open = this%files_open

   end function config_files_open

   ! ========================================================================

   pure function config_has_accumulated_fields(this) result(has_accum)
      ! Dummy arguments
      class(hist_file_t), intent(in) :: this
      logical                        :: has_accum

      has_accum = this%has_accumulated
   end function config_has_accumulated_fields

   ! ========================================================================

   subroutine config_reset(this)
      ! Dummy argument
      class(hist_file_t), intent(inout) :: this

      this%collect_patch_output = PATCH_DEF
      this%rl_kind = OUTPUT_DEF
      this%max_frames = UNSET_I
      this%output_freq_mult = UNSET_I
      this%output_freq_type = UNSET_C
      this%num_samples = 0
      this%beg_time = UNSET_R8
      this%end_time = UNSET_R8
      this%hfile_type = hfile_type_default
      if (allocated(this%file_names)) then
         deallocate(this%file_names)
      end if
      if (associated(this%interp_info)) then
         deallocate(this%interp_info)
         nullify(this%interp_info)
      end if
      if (allocated(this%field_names)) then
         deallocate(this%field_names)
      end if
      if (allocated(this%accumulate_types)) then
         deallocate(this%accumulate_types)
      end if
      if (allocated(this%field_list)) then
         deallocate(this%field_list)
      end if

   end subroutine config_reset

   ! ========================================================================

   subroutine config_check_restart_consistency(this, hist_comp)
      ! Compare this history file object with another
      ! Used to confirm no history configuration has changed upon restart
      use cam_abortutils, only: endrun
      use string_utils,   only: stringify
      use shr_kind_mod,   only: cm => shr_kind_cm
      ! Dummy arguments
      class(hist_file_t),         intent(in)    :: this
      class(hist_file_t),         intent(in)    :: hist_comp
      ! Local variables
      logical :: has_error
      logical :: has_field_error
      integer :: field_idx, hist_idx
      character(len=1024) :: errstr
      character(len=cm)  :: fieldlist_str1
      character(len=cm)  :: fieldlist_str2
      character(len=max_fldlen), allocatable :: hist_field_list(:)
      character(len=max_avgflag_len), allocatable :: hist_accum_list(:)

      has_error = .false.
      has_field_error = .false.
      errstr = 'check_restart_consistency: namelist history configuration MUST match that of initial run.'

      ! Check volume name
      ! It's an immediate error if there's a volume name mismatch (not worth trying to compare the rest of the fields)
      if (trim(this%volume) /= trim(hist_comp%get_volume())) then
         errstr = trim(errstr)//new_line('')//'History volume name mismatch or missing volume.'//new_line('')//&
                  'Old: '//trim(hist_comp%get_volume())//new_line('')//'Restart: '//trim(this%volume)
         call endrun(trim(errstr))
      end if

      ! Check precision
      if (trim(this%precision()) /= trim(hist_comp%precision())) then
         errstr = trim(errstr)//new_line('')//'Precision mismatch for volume '//trim(this%volume)//new_line('')//&
                 'Old: '//trim(hist_comp%precision())//new_line('')//'Restart: '//trim(this%precision())
         has_error = .true.
      end if

      ! Check max frames
      if (this%max_frames /= hist_comp%max_frame()) then
         errstr = trim(errstr)//new_line('')//'Max frames mismatch for volume '//trim(this%volume)//new_line('')//&
                 'Old: '//stringify([hist_comp%max_frame()])//new_line('')//'Restart: '//stringify([this%max_frames])
         has_error = .true.
      end if

      ! Check frequency
      if (trim(this%output_freq()) /= trim(hist_comp%output_freq())) then
         errstr = trim(errstr)//new_line('')//'Output frequency mismatch for volume '//trim(this%volume)//new_line('')//&
                 'Old: '//trim(hist_comp%output_freq())//new_line('')//'Restart: '//trim(this%output_freq())
         has_error = .true.
      end if

      ! Check field lists and accum flags
      hist_field_list = hist_comp%get_field_list()
      hist_accum_list = hist_comp%get_averaging_flags()

      ! Check overall list size
      if (size(hist_field_list) /= size(this%field_names)) then
         has_field_error = .true.
      else
         ! Check fields and accumulate types
         do field_idx = 1, size(this%field_names)
           hist_idx = findloc(hist_field_list, this%field_names(field_idx), dim=1)
           if (hist_idx == 0) then
              ! Field not found on restart file
              has_field_error = .true.
              exit
           else
              ! Check accumulate flag
              if (trim(this%accumulate_types(field_idx)) /= trim(hist_accum_list(hist_idx))) then
                 has_field_error = .true.
                 exit
              end if
           end if
         end do
      end if

      ! If there's any field error, print out the full field list + averaging flags
      if (has_field_error) then
         fieldlist_str1 = 'Old field list: '
         fieldlist_str2 = 'Restart field list: '
         do field_idx = 1, size(this%field_names)
            if (field_idx > 1) then
               fieldlist_str2 = trim(fieldlist_str2) // ', '
            end if
            fieldlist_str2 = trim(fieldlist_str2) // trim(this%field_names(field_idx)) // ':' // trim(this%accumulate_types(field_idx))
         end do
         do field_idx = 1, size(hist_field_list)
            if (field_idx > 1) then
               fieldlist_str1 = trim(fieldlist_str1) // ', '
            end if
            fieldlist_str1 = trim(fieldlist_str1) // trim(hist_field_list(field_idx)) // ':' // trim(hist_accum_list(field_idx))
         end do
         errstr = trim(errstr)//new_line('')//'Field or accumulate flag mismatch for volume '// &
            trim(this%volume)//new_line('')//trim(fieldlist_str1)//new_line('')//trim(fieldlist_str2)
         has_error = .true.
      end if

      if (has_error) then
         call endrun(trim(errstr))
      end if

   end subroutine config_check_restart_consistency

   ! ========================================================================

   subroutine config_overwrite_restart_info(this, frames, file_names, beg_time, last_month_written, &
                   last_year_written)
      use cam_abortutils, only: check_allocate
      ! Dummy arguments
      class(hist_file_t), intent(inout) :: this
      integer,               intent(in) :: frames
      character(len=*),      intent(in) :: file_names(:)
      real(r8),              intent(in) :: beg_time
      integer,               intent(in) :: last_month_written
      integer,               intent(in) :: last_year_written
      ! Local variables
      integer :: file_idx, ierr
      character(len=cl) :: errmsg
      character(len=*), parameter :: subname = 'config_overwrite_restart_info'

      this%num_samples = frames
      this%beg_time = beg_time
      errmsg = ''
      this%last_month_written = last_month_written
      this%last_year_written = last_year_written

      ! Leave file_names unallocated so set_filenames generates
      ! the new name instead of reusing (and clobbering) the old file.
      if (frames == 0 .or. mod(frames, this%max_frames) == 0) then
         if (allocated(this%file_names)) then
            deallocate(this%file_names)
         end if
         return
      end if

      if (.not. allocated(this%file_names)) then
         allocate(this%file_names(max_split_files), stat=ierr, errmsg=errmsg)
         call check_allocate(ierr, subname, 'this%file_names',   &
           file=__FILE__, line=__LINE__-1, errmsg=errmsg)
      end if
      do file_idx = 1, size(this%file_names)
         this%file_names(file_idx) = file_names(file_idx)
      end do

   end subroutine config_overwrite_restart_info

   ! ========================================================================

   subroutine config_configure(this, volume, out_prec, max_frames,            &
        output_freq, file_type, filename_spec, collect_patch_out,             &
        inst_fields, avg_fields, min_fields, max_fields, var_fields,          &
        write_nstep0, interp_out, interp_nlat, interp_nlon, interp_grid,      &
        interp_type)
      use shr_string_mod,      only: to_lower => shr_string_toLower
      use cam_history_support, only: parse_multiplier
      use cam_abortutils,      only: endrun, check_allocate
      use shr_kind_mod,        only: CM => shr_kind_cm
      use time_manager,        only: get_step_size
      use string_utils,        only: stringify
      ! Dummy arguments
      class(hist_file_t),         intent(inout) :: this
      character(len=*),           intent(in)    :: volume
      integer,                    intent(in)    :: out_prec
      integer,                    intent(in)    :: max_frames
      character(len=*),           intent(in)    :: output_freq
      integer,                    intent(in)    :: file_type
      character(len=*),           intent(in)    :: filename_spec
      logical,                    intent(in)    :: collect_patch_out
      character(len=*),           intent(in)    :: inst_fields(:)
      character(len=*),           intent(in)    :: avg_fields(:)
      character(len=*),           intent(in)    :: min_fields(:)
      character(len=*),           intent(in)    :: max_fields(:)
      character(len=*),           intent(in)    :: var_fields(:)
      logical,                    intent(in)    :: write_nstep0
      logical,          optional, intent(in)    :: interp_out
      integer,          optional, intent(in)    :: interp_nlat
      integer,          optional, intent(in)    :: interp_nlon
      character(len=*), optional, intent(in)    :: interp_grid
      character(len=*), optional, intent(in)    :: interp_type
      ! Local variables
      character(len=cm) :: errmsg
      integer           :: last_char
      integer           :: ierr
      integer           :: num_fields
      integer           :: num_inst_fields
      integer           :: num_avg_fields
      integer           :: num_min_fields
      integer           :: num_max_fields
      integer           :: num_var_fields
      integer           :: field_index
      integer           :: idx
      integer           :: dtime
      integer           :: freq_in_seconds
      integer           :: filename_len
      character(len=*), parameter :: freq_types_to_check(3) = ['second', 'minute', 'hour  ']
      integer,          parameter :: seconds_in_minute = 60
      integer,          parameter :: seconds_in_hour = 3600
      character(len=*), parameter :: subname = 'config_configure: '
      character(len=*), parameter :: default_filename_spec = '%c.cam.%u%f.%y-%m-%d-%s.nc'

      call this%reset()

      this%volume = volume
      this%rl_kind = out_prec
      this%max_frames = max_frames
      dtime = get_step_size()
      ! Parse output frequency spec into multiplier and type
      ! Note, the allowed_set should match __TIME_PERIODS in hist_config.py
      call parse_multiplier(output_freq, this%output_freq_mult,               &
           this%output_freq_type, errmsg=errmsg,                              &
           allowed_set=['nsteps  ', 'nstep   ', 'nseconds', 'nsecond ',     &
           'nminutes', 'nminute ', 'nhours  ', 'nhour   ', 'ndays   ',        &
           'nday    ', 'nmonths ', 'nmonth  ', 'nyears  ', 'nyear   ',        &
           'steps   ', 'seconds ', 'minutes ', 'hours   ', 'days    ',        &
           'months  ', 'years   ', 'step    ', 'second  ', 'minute  ',        &
           'hour    ', 'day     ', 'month   ', 'year    '])
      if (this%output_freq_mult < 1) then
         call endrun(subname//trim(errmsg), file=__FILE__, line=__LINE__-6)
      end if
      ! Standardize frequency type
      if (to_lower(this%output_freq_type(1:1)) == 'n') then
         this%output_freq_type = this%output_freq_type(2:)
      end if
      last_char = len_trim(this%output_freq_type)
      if (to_lower(this%output_freq_type(last_char:last_char)) == 's') then
         this%output_freq_type = this%output_freq_type(1:last_char-1)
      end if
      ! It's an error to have a frequency < the timestep size
      if (any(freq_types_to_check == trim(this%output_freq_type))) then
         freq_in_seconds = this%output_freq_mult
         if (trim(this%output_freq_type) == 'hour') then
            freq_in_seconds = this%output_freq_mult * seconds_in_hour
         else if (trim(this%output_freq_type) == 'minute') then
            freq_in_seconds = this%output_freq_mult * seconds_in_minute
         end if
         if (freq_in_seconds < dtime) then
            write(errmsg,*) subname//' ERROR: output frequency "', trim(output_freq), &
                    '" cannot be less than timestep size (', stringify([dtime]),    &
                    ' seconds)'
            call endrun(errmsg, file=__FILE__)
         end if
      end if

      this%hfile_type = file_type
      this%collect_patch_output = collect_patch_out
      this%write_nstep0 = write_nstep0
      ! Append accumulation flag to user-specified filename specifier
      if (trim(filename_spec) /= default_filename_spec) then
         filename_len = len_trim(filename_spec)
         this%filename_spec = filename_spec(:filename_len-3)  // '%f.nc'
      else
         this%filename_spec = filename_spec
      end if

      if (present(interp_out)) then
         if (interp_out) then
            allocate(this%interp_info)
            ! To do: write and call interp object creator
         end if
      end if

      num_inst_fields = count_array(inst_fields)
      num_avg_fields = count_array(avg_fields)
      num_min_fields = count_array(min_fields)
      num_max_fields = count_array(max_fields)
      num_var_fields = count_array(var_fields)

      num_fields = num_inst_fields + num_avg_fields + num_min_fields + &
         num_max_fields + num_var_fields

      if (num_inst_fields > 0) then
         this%has_instantaneous = .true.
      end if

      if (num_fields - num_inst_fields > 0) then
         this%has_accumulated = .true.
      end if

      allocate(this%field_names(num_fields), stat=ierr, errmsg=errmsg)
      call check_allocate(ierr, subname, 'this%field_names',             &
           file=__FILE__, line=__LINE__-1, errmsg=errmsg)
      allocate(this%accumulate_types(num_fields), stat=ierr, errmsg=errmsg)
      call check_allocate(ierr, subname, 'this%accumulate_types',             &
           file=__FILE__, line=__LINE__-1, errmsg=errmsg)

      call this%field_list_hash_table%initialize(num_fields)
      allocate(this%field_list(num_fields), stat=ierr, errmsg=errmsg)
      call check_allocate(ierr, subname, 'this%field_list',             &
           file=__FILE__, line=__LINE__-1, errmsg=errmsg)

      field_index = 1
      ! Add the field names and associated accumulate types to the object
      do idx = 1, num_inst_fields
         this%accumulate_types(field_index) = 'lst'
         this%field_names(field_index) = inst_fields(idx)
         field_index = field_index + 1
      end do
      do idx = 1, num_avg_fields
         this%accumulate_types(field_index) = 'avg'
         this%field_names(field_index) = avg_fields(idx)
         field_index = field_index + 1
      end do
      do idx = 1, num_min_fields
         this%accumulate_types(field_index) = 'min'
         this%field_names(field_index) = min_fields(idx)
         field_index = field_index + 1
      end do
      do idx = 1, num_max_fields
         this%accumulate_types(field_index) = 'max'
         this%field_names(field_index) = max_fields(idx)
         field_index = field_index + 1
      end do
      do idx = 1, num_var_fields
         this%accumulate_types(field_index) = 'var'
         this%field_names(field_index) = var_fields(idx)
         field_index = field_index + 1
      end do

   end subroutine config_configure

   ! ========================================================================

   subroutine config_print_config(this)
      use string_utils,   only: stringify
      use spmd_utils,     only: masterproc
      use cam_logfile,    only: iulog
      use cam_abortutils, only: endrun
      use, intrinsic :: ISO_FORTRAN_ENV, only: REAL32
      ! Dummy argument
      class(hist_file_t), intent(in) :: this

      if (masterproc) then
         if (this%has_instantaneous) then
            write(iulog, '(3a)') 'Instanteous history configuration for volume = ',   &
               trim(this%volume), 'i'
         end if
         if (this%has_accumulated) then
            write(iulog, '(3a)') 'Accumulated history configuration for volume = ',   &
               trim(this%volume), 'a'
         end if
         select case(this%hfile_type)
         case (hfile_type_history)
            write(iulog, *) 'File will contain model history (diagnostics) output'
         case (hfile_type_init_value)
            write(iulog, *) 'File will contain values for model initialization'
         case (hfile_type_sat_track)
            write(iulog, *) 'File will contain satellite track values'
         case (hfile_type_restart)
            write(iulog, *) 'File contains history restart information'
         case default
            call endrun('ERROR: Unknown CAM history file type, '//            &
                 stringify([this%hfile_type]))
         end select
         if (this%rl_kind == REAL64) then
            write(iulog, '(a)') '  Output precision, 64 bits'
         else if (this%rl_kind == REAL32) then
            write(iulog, '(a)') '  Output precision, 32 bits'
         else
            call endrun('ERROR: Unknown output precision, '//                 &
                    stringify([this%rl_kind]))
         end if
         write(iulog, '(a,i0)') '  Maximum number of output frames per file = ',  &
              this%max_frames
         if (this%output_freq_mult == 1) then
            write(iulog, *) '  Writing output once per ', trim(this%output_freq_type)
         else
            write(iulog, '(a,i0,3a)') '  Writing output every ',                  &
                 this%output_freq_mult, ' ', trim(this%output_freq_type), 's'
         end if
         !!XXgoldyXX: Fix this when patch output is known
         if (this%collect_patch_output) then
            write(iulog, '(2a)') '  Output from all patches will be collected ',  &
                 'into a single variable'
         else
            write(iulog, '(2a)') '  Output from each patch will be written ',     &
                 'as a separate variable'
         end if
         ! peverwhee - add interpolation info
      end if
   end subroutine config_print_config

   ! ========================================================================

   subroutine config_set_up_fields(this, possible_field_list, day, sec)
      use hist_api,            only: hist_new_field, hist_new_buffer
      use hist_hashable,       only: hist_hashable_t
      use cam_grid_support,    only: cam_grid_num_grids
      use hist_msg_handler,    only: hist_log_messages
      use cam_history_support, only: max_chars
      use cam_logfile,         only: iulog
      use cam_abortutils,      only: check_allocate, endrun
      use shr_kind_mod,        only: CM => shr_kind_cm
      use shr_const_mod,       only: seconds_per_day=>shr_const_cday

      ! Dummy arguments
      class(hist_file_t),        intent(inout) :: this
      type(hist_hash_table_t),   intent(in)    :: possible_field_list
      integer, intent(in) :: day
      integer, intent(in) :: sec

      integer :: idx
      integer :: ierr
      integer :: num_grids, grid_idx
      integer, allocatable :: possible_grids(:)
      class(hist_field_info_t), pointer :: field_info
      class(hist_field_info_t), pointer :: field_ptr
      class(hist_hashable_t), pointer :: field_ptr_entry
      character(len=*), parameter :: subname = 'hist:config_set_up_fields: '
      integer, allocatable :: dimensions(:)
      integer, allocatable :: field_shape(:)
      integer, allocatable :: beg_dim(:)
      integer, allocatable :: end_dim(:)
      character(len=cm)    :: errmsg
      type(hist_log_messages) :: errors

      this%beg_time = day + (sec/seconds_per_day)

      allocate(possible_grids(cam_grid_num_grids() + 1), stat=ierr, errmsg=errmsg)
      call check_allocate(ierr, subname, 'possible_grids',             &
           file=__FILE__, line=__LINE__-1, errmsg=errmsg)
      possible_grids = -1
      num_grids = 0
      errmsg = ''
      do idx = 1, size(this%field_names)
         ! Find the relevant field in the possible field list
         field_ptr_entry => possible_field_list%table_value(this%field_names(idx))
         select type(field_ptr_entry)
         type is (hist_field_info_t)
            field_ptr => field_ptr_entry
         class default
            write(errmsg,'(3a)') 'ERROR Field : ',trim(this%field_names(idx)),' not available'
            call endrun(subname//errmsg, file=__FILE__, line=__LINE__)
         end select
         dimensions = field_ptr%dimensions()
         field_shape = field_ptr%shape()
         beg_dim = field_ptr%beg_dims()
         end_dim = field_ptr%end_dims()

         ! Override frequency = 1*step to instantaneous if not sampled_on_subcycle
         if (this%output_freq_type == 'step' .and. this%output_freq_mult == 1) then
            if (.not. field_ptr%sampled_on_subcycle()) then
               this%accumulate_types(idx) = 'lst'
            end if
         end if

         field_info => hist_new_field(this%field_names(idx),     &
            field_ptr%standard_name(), field_ptr%long_name(),    &
            field_ptr%units(), field_ptr%type(), field_ptr%decomp(), &
            dimensions, this%accumulate_types(idx),              &
            field_ptr%num_levels(), field_shape,                 &
            field_ptr%fill_value(), beg_dims=beg_dim,            &
            end_dims=end_dim, mixing_ratio=field_ptr%mixing_ratio(), &
            flag_xyfill=field_ptr%flag_xyfill(),                 &
            sampling_seq=field_ptr%sampling_sequence(),          &
            sampled_on_subcycle=field_ptr%sampled_on_subcycle())
         call hist_new_buffer(field_info, field_shape, &
            1, this%accumulate_types(idx), 1, errors=errors)
         if (errors%num_errors() > 0) then
            call errors%output(iulog)
            call endrun(subname//' error(s) during buffer creation')
         end if
         ! Add to field list array and hash table
         this%field_list(idx) = field_info
         call this%field_list_hash_table%add_hash_key(field_info)
         ! Add grid to possible grids if it's not already there
         if (.not. any(possible_grids(:) == field_ptr%decomp())) then
            grid_idx = findloc(possible_grids(:), -1, dim=1)
            possible_grids(grid_idx) = field_ptr%decomp()
            num_grids = num_grids + 1
         end if
         deallocate(dimensions)
         deallocate(field_shape)
         if (allocated(beg_dim)) then
            deallocate(beg_dim)
         end if
         if (allocated(end_dim)) then
            deallocate(end_dim)
         end if
      end do
      ! Finish set-up of grids for this volume
      allocate(this%grids(num_grids), stat=ierr, errmsg=errmsg)
      call check_allocate(ierr, subname, 'this%grids',             &
           file=__FILE__, line=__LINE__-1, errmsg=errmsg)
      this%grids(1:num_grids) = possible_grids(1:num_grids)
      ! The 1-step override above can change a field's accumulate type.
      ! Decide which of the instantaneous/accumulated files exist from the final types.
      this%has_instantaneous = any(this%accumulate_types == 'lst')
      this%has_accumulated = any(this%accumulate_types /= 'lst')
      ! We don't need the user-set fields arrays anymore
      deallocate(this%accumulate_types)
      deallocate(this%field_names)

   end subroutine config_set_up_fields

   ! ========================================================================

   subroutine config_find_in_field_list(this, diagnostic_name, field_info, errmsg)
      use hist_hashable,       only: hist_hashable_t
      ! Dummy arguments
      class(hist_file_t), intent(in)                 :: this
      character(len=*),   intent(in)                 :: diagnostic_name
      class(hist_field_info_t), pointer, intent(out) :: field_info
      character(len=*),   intent(out)                :: errmsg

      ! Local variables
      class(hist_hashable_t),   pointer :: field_ptr_entry
      character(len=*), parameter       :: subname = 'hist:find_in_field_list: '

      nullify(field_info)
      errmsg = ''

      field_ptr_entry => this%field_list_hash_table%table_value(diagnostic_name)
      if (.not. associated(field_ptr_entry)) then
         return   ! field not on this file
      end if

      select type(field_ptr_entry)
      type is (hist_field_info_t)
         field_info => field_ptr_entry
      class default
         write(errmsg,*) subname//'Unknown field type for "'//trim(diagnostic_name)//'"'
      end select

   end subroutine config_find_in_field_list

   !#######################################################################

   subroutine AvgflagToString(avgflag, time_op)
      use cam_history_support, only: max_chars
      use cam_abortutils,      only: endrun
      ! Dummy arguments
       character(len=max_avgflag_len), intent(in)  :: avgflag ! averaging flag
       character(len=max_chars),       intent(out) :: time_op ! time op (e.g. max)

       ! Local variable
       character(len=*), parameter             :: subname = 'AvgflagToString'

       select case (avgflag)
       case ('avg')
         time_op(:) = 'mean'
       case ('B')
         time_op(:) = 'mean00z'
       case ('N')
         time_op(:) = 'mean_over_nsteps'
       case ('lst')
         time_op(:) = 'point'
       case ('max')
         time_op(:) = 'maximum'
       case ('min')
         time_op(:) = 'minimum'
       case('L')
         time_op(:) = 'mean (over local time)'
       case ('var')
         time_op(:) = 'standard_deviation'
       case default
         call endrun(subname//': unknown avgflag = '//avgflag)
    end select
  end subroutine AvgflagToString

  !#######################################################################

   ! ========================================================================

   subroutine config_define_file(this, logname, host, model_doi_url)
      use pio,                 only: PIO_CLOBBER, pio_file_is_open
      use pio,                 only: PIO_NOERR, pio_enddef
      use cam_pio_utils,       only: cam_pio_createfile
      use cam_grid_support,    only: cam_grid_header_info_t, cam_grid_write_attr
      use cam_history_support, only: write_hist_coord_vars
      use cam_history_support, only: max_chars
      use shr_kind_mod,        only: r4 => shr_kind_r4
      use time_manager,        only: get_ref_date, timemgr_get_calendar_cf
      use time_manager,        only: get_step_size
      use cam_abortutils,      only: check_allocate, endrun
      use cam_logfile,         only: iulog
      use spmd_utils,          only: masterproc
      use shr_kind_mod,        only: CM => shr_kind_cm
      use string_utils,        only: stringify
      ! Define the metadata for the file(s) for this volume
      ! Dummy arguments
      class(hist_file_t), intent(inout) :: this
      character(len=*),   intent(in)    :: logname
      character(len=*),   intent(in)    :: host
      character(len=*),   intent(in)    :: model_doi_url

      ! Local variables
      integer :: amode, ierr
      integer :: split_file_index, idx
      integer :: yr, mon, day       ! year, month, day components of a date
      integer :: nbsec              ! time of day component of base date [seconds]
      integer :: nbdate             ! base date in yyyymmdd format
      integer :: num_hdims
      integer, allocatable :: fdims(:)
      integer :: num_patches
      integer, allocatable :: mdims(:)
      integer, parameter :: nsbase = 0 ! seconds component of base time
      integer, parameter :: ndbase = 0 ! days component of base time

      logical                  :: is_satfile
      logical                  :: is_initfile
      logical                  :: varid_set
      logical                  :: restart, split_file
      character(len=max_chars) :: calendar  ! Calendar type
      character(len=cl)        :: errmsg
      ! NetCDF dimensions
      integer :: timdim             ! unlimited dimension id
      integer :: bnddim             ! bounds dimension id
      integer :: chardim            ! character dimension id

      ! A structure to hold the horizontal dimension and coordinate info
      type(cam_grid_header_info_t), allocatable :: header_info(:)
      integer,        allocatable :: mdimids(:)
      character(len=*), parameter :: subname = 'config_define_file: '

      is_initfile = (this%hfile_type == hfile_type_init_value)
      is_satfile = (this%hfile_type == hfile_type_sat_track)

      restart = .false.
      split_file = .true.

      ! Get date and calendar info
      call get_ref_date(yr, mon, day, nbsec)
      nbdate = yr*10000 + mon*100 + day
      calendar = timemgr_get_calendar_cf()

      ! v peverwhee - remove when patch output is set up
      num_patches = 1
      ! ^ peverwhee - remove when patch output is set up

      ! Log what we're doing
      if (masterproc) then
         if (this%has_accumulated) then
            write(iulog,*) 'Opening netcdf history file for accumulated output ', &
               trim(this%file_names(accumulated_file_index))
         end if
         if (this%has_instantaneous) then
            write(iulog,*) 'Opening netcdf history file for instantaneous output ', &
               trim(this%file_names(instantaneous_file_index))
         end if
      end if

      amode = PIO_CLOBBER

      if (this%has_instantaneous) then
         call cam_pio_createfile(this%hist_files(instantaneous_file_index),   &
            this%file_names(instantaneous_file_index), amode)
      end if

      if (this%has_accumulated) then
         call cam_pio_createfile(this%hist_files(accumulated_file_index),  &
            this%file_names(accumulated_file_index), amode)
      end if

      this%files_open = .true.

      call this%set_up_dimensions(num_patches, restart, header_info, this%file_varids)

      allocate(fdims(size(this%field_list)), stat=ierr, errmsg=errmsg)
      call check_allocate(ierr, subname, 'fdims',             &
           file=__FILE__, line=__LINE__-1, errmsg=errmsg)
      do split_file_index = 1, max_split_files
         if (.not. pio_file_is_open(this%hist_files(split_file_index))) then
            cycle
         end if
         ! Define the file dimensions
         call this%define_dimensions(this%hist_files(split_file_index), restart, timdim, bnddim, chardim, mdimids)
         ! Define the header information
         call this%define_header_info(this%hist_files(split_file_index), timdim, bnddim, chardim, nbsec, nbdate, &
                 calendar, logname, host, model_doi_url, this%hist_pio_ids)

         if (.not. is_satfile) then
            call this%define_additional_header_info(this%hist_files(split_file_index), bnddim, timdim, chardim, &
                    nbsec, nbdate, calendar, this%hist_pio_ids)
            if (split_file_index == instantaneous_file_index) then
               call this%define_instantaneous_header_info(this%hist_files(split_file_index), timdim, this%hist_pio_ids)
            end if

         end if ! .not. satfile

         ! Create variables and attributes for field list
         call this%define_fields(this%hist_files(split_file_index), split_file_index, split_file, restart, mdimids, &
                   timdim, num_patches, header_info, this%file_varids)

         deallocate(mdimids)
         ierr = pio_enddef(this%hist_files(split_file_index))
         if (ierr /= PIO_NOERR) then
            call endrun(subname//'ERROR exiting define mode in PIO with error code = '//stringify([ierr]), &
                    file=__FILE__, line=__LINE__)
         end if
         if(masterproc) then
            write(iulog,*) subname//'Successfully opened netcdf file '//trim(this%file_names(split_file_index))
         end if

         ! Write time-invariant portion of history header
         if (.not. is_satfile) then
            call this%write_invariant_header(this%hist_files(split_file_index), split_file_index, &
                    ndbase, nsbase, nbdate, nbsec, restart, this%hist_pio_ids)
         end if

      end do ! end loop over files

      if (allocated(header_info)) then
         do idx = 1, size(header_info)
            call header_info(idx)%deallocate()
         end do
         deallocate(header_info)
      end if

   end subroutine config_define_file

   ! ========================================================================

   subroutine config_define_restart_file(this, logname, host, model_doi_url)
      use time_manager,        only: timemgr_get_calendar_cf, get_ref_date
      use spmd_utils,          only: masterproc
      use cam_logfile,         only: iulog
      use cam_history_support, only: max_chars, write_hist_coord_vars
      use cam_pio_utils,       only: cam_pio_createfile
      use pio,                 only: pio_clobber, pio_noerr, pio_enddef
      use cam_grid_support,    only: cam_grid_header_info_t
      use cam_abortutils,      only: endrun, check_allocate
      use string_utils,        only: stringify
      ! Define the metadata for the history restart file (rhX)
      ! Dummy arguments
      class(hist_file_t), intent(inout) :: this
      character(len=*),   intent(in)    :: logname
      character(len=*),   intent(in)    :: host
      character(len=*),   intent(in)    :: model_doi_url
      ! Local variables
      integer :: amode, ierr, idx
      integer :: yr, mon, day
      integer :: nbsec, nbdate
      integer :: num_patches
      integer :: num_hdims
      integer, allocatable :: fdims(:)
      integer :: timdim, bnddim, chardim
      logical :: varid_set
      logical :: restart, split_file
      integer, parameter :: nsbase = 0 ! seconds component of base time
      integer, parameter :: ndbase = 0 ! days component of base time
      character(len=max_chars) :: calendar  ! Calendar type
      character(len=cl)        :: errmsg
      integer, allocatable :: dimindex(:)    ! dimension ids for variable declaration
      ! A structure to hold the horizontal dimension and coordinate info
      type(cam_grid_header_info_t), allocatable :: header_info(:)
      integer,        allocatable :: mdimids(:)
      character(len=*), parameter :: subname = 'config_define_restart_file: '

      ! Set the restart filename using current timestamp
      call this%set_restart_filename()

      restart = .true.
      split_file = .false.
      ! Get date and calendar info
      call get_ref_date(yr, mon, day, nbsec)
      nbdate = yr*10000 + mon*100 + day
      calendar = timemgr_get_calendar_cf()

      ! v peverwhee - remove when patch output is set up
      num_patches = 1
      ! ^ peverwhee - remove when patch output is set up

      ! Log what we're doing
      if (masterproc) then
         write(iulog,*) 'Opening history restart file to write, ', &
                 trim(this%restart_file_name)
      end if

      amode = PIO_CLOBBER

      ! Create the restart history file
      call cam_pio_createfile(this%restart_file, this%restart_file_name, amode)

      ! Set up data structures for dimension handling
      call this%set_up_dimensions(num_patches, restart, header_info, this%restart_file_varids)

      ! Begin header definition
      !-- Define the file dimensions
      call this%define_dimensions(this%restart_file, restart, timdim, bnddim, chardim, mdimids)
      !-- Define the header information
      call this%define_header_info(this%restart_file, timdim, bnddim, chardim, nbsec, nbdate, &
              calendar, logname, host, model_doi_url, this%restart_pio_ids)
      call this%define_instantaneous_header_info(this%restart_file, timdim, this%restart_pio_ids)
      call this%define_additional_header_info(this%restart_file, bnddim, timdim, chardim, &
              nbsec, nbdate, calendar, this%restart_pio_ids)
      ! End header definition

      ! Create variables and attributes for field list
      call this%define_fields(this%restart_file, 1, split_file, restart, mdimids, &
                timdim, num_patches, header_info, this%restart_file_varids)

      ! Define additional restart fields
      call this%define_restart_fields(num_patches, header_info, mdimids)

      deallocate(mdimids)
      ierr = pio_enddef(this%restart_file)
      if (ierr /= PIO_NOERR) then
         call endrun(subname//'ERROR exiting define mode in PIO with error code = '//stringify([ierr]), &
                 file=__FILE__, line=__LINE__)
      end if
      if(masterproc) then
         write(iulog,*) subname//'Successfully opened netcdf file '//trim(this%restart_file_name)
      end if

      ! Write time-invariant header info
      call this%write_invariant_header(this%restart_file, restart_file_index, ndbase, nsbase, nbdate, nbsec, restart, &
         this%restart_pio_ids)

      ! Clean up
      if (allocated(header_info)) then
         do idx = 1, size(header_info)
            call header_info(idx)%deallocate()
         end do
         deallocate(header_info)
      end if

   end subroutine config_define_restart_file

   ! ========================================================================

   subroutine config_set_up_dimensions(this, num_patches, restart, header_info, file_varids)
      use cam_grid_support, only: cam_grid_header_info_t, cam_grid_write_attr
      use cam_abortutils,   only: check_allocate
      use pio,              only: pio_file_is_open
      ! Dummy arguments
      class(hist_file_t),                      intent(inout) :: this
      integer,                                    intent(in) :: num_patches
      logical,                                    intent(in) :: restart
      type(cam_grid_header_info_t), allocatable, intent(out) :: header_info(:)
      type(var_desc_t),             allocatable, intent(out) :: file_varids(:,:)
      ! Local variables
      integer :: ierr
      integer :: grid_index, split_file_index
      character(len=cl) :: errmsg
      character(len=*), parameter :: subname = 'config_set_up_dimensions: '

      allocate(header_info(size(this%grids)), stat=ierr, errmsg=errmsg)
      call check_allocate(ierr, subname, 'header_info',             &
           file=__FILE__, line=__LINE__-1, errmsg=errmsg)

      do grid_index = 1, size(this%grids)
         if (restart) then
            if (pio_file_is_open(this%restart_file)) then
               call cam_grid_write_attr(this%restart_file, this%grids(grid_index), &
                       header_info(grid_index), file_index=restart_file_index)
            end if
         else
            do split_file_index = 1, max_split_files
               if (pio_file_is_open(this%hist_files(split_file_index))) then
                  call cam_grid_write_attr(this%hist_files(split_file_index), &
                     this%grids(grid_index), header_info(grid_index),         &
                     file_index=split_file_index)
               end if
            end do
         end if
      end do

      ! Allocate the varid array
      if (.not. allocated(file_varids)) then
         allocate(file_varids(size(this%field_list), num_patches), stat=ierr, errmsg=errmsg)
         call check_allocate(ierr, subname, 'file_varids',             &
              file=__FILE__, line=__LINE__-1, errmsg=errmsg)
      end if

   end subroutine config_set_up_dimensions

   ! ========================================================================

   subroutine config_define_dimensions(this, hist_file, restart, timdim, &
                   bnddim, chardim, mdimids)
      use cam_pio_utils,       only: cam_pio_def_dim
      use pio,                 only: pio_unlimited
      use cam_history_support, only: write_hist_coord_attrs
      ! Dummy arguments
      class(hist_file_t), intent(inout) :: this
      type(file_desc_t),  intent(inout) :: hist_file
      logical,            intent(in)    :: restart
      integer,            intent(out)   :: timdim     ! unlimited dimension id
      integer,            intent(out)   :: bnddim     ! bounds dimension id
      integer,            intent(out)   :: chardim    ! character dimension id
      integer, allocatable, intent(out) :: mdimids(:) ! mdim ids

      ! Define the unlimited time dim
      call cam_pio_def_dim(hist_file, 'time', pio_unlimited, timdim)
      call cam_pio_def_dim(hist_file, 'nbnd', 2, bnddim, existOK=.true.)
      call cam_pio_def_dim(hist_file, 'chars', 8, chardim)
      ! Populate the history coordinate (well, mdims anyway) attributes
      ! This routine also allocates the mdimids array
      call write_hist_coord_attrs(hist_file, bnddim, mdimids, restart)

   end subroutine config_define_dimensions

   ! ========================================================================

   subroutine config_define_header_info(this, hist_file, timdim, bnddim, chardim, &
                   nbsec, nbdate, calendar, logname, host, model_doi_url, pio_ids)
      use pio,                 only: pio_def_var, pio_double, pio_int, pio_put_att, PIO_GLOBAL
      use cam_pio_utils,       only: cam_pio_handle_error
      use string_utils,        only: date2yyyymmdd, sec2hms
      use cam_history_support, only: max_chars
      use cam_control_mod,     only: caseid
      use cam_initfiles,       only: ncdata, bnd_topo
      ! Dummy arguments
      class(hist_file_t), intent(inout) :: this
      type(file_desc_t),  intent(inout) :: hist_file
      integer,            intent(in)    :: timdim    ! unlimited dimension id
      integer,            intent(in)    :: bnddim    ! bounds dimension id
      integer,            intent(in)    :: chardim   ! character dimension id
      integer,            intent(in)    :: nbsec     ! time of day component of base date [seconds]
      integer,            intent(in)    :: nbdate    ! base date in yyyymmdd format
      character(len=*),   intent(in)    :: calendar  ! Calendar type
      character(len=*),   intent(in)    :: logname
      character(len=*),   intent(in)    :: host
      character(len=*),   intent(in)    :: model_doi_url
      type(pio_ids_t),    intent(inout) :: pio_ids
      ! Local variables
      integer :: ierr
      character(len=max_chars) :: str       ! character temporary
      character(len=16)        :: time_per_freq

      ! Format frequency
      write(time_per_freq,'(2a,i0)') trim(this%output_freq_type), '_', this%output_freq_mult

      ! Define time variable
      ierr=pio_def_var (hist_file,'time',pio_double,[timdim], pio_ids%timeid)
      call cam_pio_handle_error(ierr, 'config_define_header_info: failed to define "time" variable')
      ierr=pio_put_att (hist_file, pio_ids%timeid, 'long_name', 'time')
      call cam_pio_handle_error(ierr, 'config_define_header_info: failed to add "long_name" attribute to "time" variable')
      str = 'days since ' // date2yyyymmdd(nbdate) // ' ' // sec2hms(nbsec)
      ierr=pio_put_att (hist_file, pio_ids%timeid, 'units', trim(str))
      call cam_pio_handle_error(ierr, 'config_define_header_info: failed to add "units" attribtue to "time" variable')
      ierr=pio_put_att (hist_file, pio_ids%timeid, 'calendar', trim(calendar))
      call cam_pio_handle_error(ierr, 'config_define_header_info: failed to add "calendar" attribute to "time" variable')

      ! Define date variable
      ierr=pio_def_var (hist_file,'date    ',pio_int,[timdim],pio_ids%dateid)
      call cam_pio_handle_error(ierr, 'config_define_header_info: failed to define "date" variable')
      str = 'current date (YYYYMMDD)'
      ierr=pio_put_att (hist_file, pio_ids%dateid, 'long_name', trim(str))
      call cam_pio_handle_error(ierr, 'config_define_header_info: failed to add "long_name" attribute to "date" variable')

      ! Define datesec variable
      ierr=pio_def_var (hist_file,'datesec ',pio_int,[timdim], pio_ids%datesecid)
      call cam_pio_handle_error(ierr, 'config_define_header_info: failed to define "datesec" variable')
      str = 'current seconds of current date'
      ierr=pio_put_att (hist_file, pio_ids%datesecid, 'long_name', trim(str))
      call cam_pio_handle_error(ierr, 'config_define_header_info: failed to add "long_name" attribute to "datesec" variable')
      !
      ! Character header information
      !
      str = 'CF-1.0'
      ierr=pio_put_att (hist_file, PIO_GLOBAL, 'Conventions', trim(str))
      call cam_pio_handle_error(ierr, 'config_define_header_info: failed to add "Conventions" attribtue to file')
      ierr=pio_put_att (hist_file, PIO_GLOBAL, 'source', 'CAM-SIMA')
      call cam_pio_handle_error(ierr, 'config_define_header_info: failed to add "source" attribute to file')
      ierr=pio_put_att (hist_file, PIO_GLOBAL, 'case', caseid)
      call cam_pio_handle_error(ierr, 'config_define_header_info: failed to add "case" attribute to file')
      ierr=pio_put_att (hist_file, PIO_GLOBAL, 'logname',trim(logname))
      call cam_pio_handle_error(ierr, 'config_define_header_info: failed to add "logname" attribute to file')
      ierr=pio_put_att (hist_file, PIO_GLOBAL, 'host', trim(host))
      call cam_pio_handle_error(ierr, 'config_define_header_info: failed to add "host" attribute to file')

      ierr=pio_put_att (hist_file, PIO_GLOBAL, 'initial_file', ncdata)
      call cam_pio_handle_error(ierr, 'config_define_header_info: failed to add "initial_file" attribute to file')
      ierr=pio_put_att (hist_file, PIO_GLOBAL, 'topography_file', bnd_topo)
      call cam_pio_handle_error(ierr, 'config_define_header_info: failed to add "topography_file" attribute to file')
      if (len_trim(model_doi_url) > 0) then
         ierr=pio_put_att (hist_file, PIO_GLOBAL, 'model_doi_url', model_doi_url)
         call cam_pio_handle_error(ierr, 'config_define_header_info: failed to add "model_doi_url" attribute to file')
      end if
      ierr=pio_put_att (hist_file, PIO_GLOBAL, 'time_period_freq', trim(time_per_freq))
      call cam_pio_handle_error(ierr, 'config_define_header_info: failed to add "time_period_freq" attribute to file')
   end subroutine config_define_header_info

   ! ========================================================================

   subroutine config_define_instantaneous_header_info(this, hist_file, timdim, pio_ids)
      use pio,                 only: pio_def_var, pio_int, pio_put_att
      use cam_pio_utils,       only: cam_pio_handle_error
      use cam_history_support, only: max_chars
      ! Dummy arguments
      class(hist_file_t), intent(inout) :: this
      type(file_desc_t),  intent(inout) :: hist_file
      type(pio_ids_t),    intent(inout) :: pio_ids
      integer,            intent(in)    :: timdim    ! unlimited dimension id
      ! Local variables
      integer :: ierr
      character(len=max_chars) :: str ! Temporary string

      ierr=pio_def_var (hist_file,'ndcur   ',pio_int,[timdim],pio_ids%ndcurid)
      call cam_pio_handle_error(ierr, 'config_define_instantaneous_header_info: failed to define "ndcur" variable')
      str = 'current day (from base day)'
      ierr=pio_put_att (hist_file, pio_ids%ndcurid, 'long_name', trim(str))
      call cam_pio_handle_error(ierr, &
              'config_define_instantaneous_header_info: failed to add "long_name" attribute to "ndcur" variable')

      ierr=pio_def_var (hist_file,'nscur   ',pio_int,[timdim],pio_ids%nscurid)
      call cam_pio_handle_error(ierr, 'config_define_instantaneous_header_info: failed to define "nscur" variable')
      str = 'current seconds of current day'
      ierr=pio_put_att (hist_file, pio_ids%nscurid, 'long_name', trim(str))
      call cam_pio_handle_error(ierr, &
              'config_define_instantaneous_header_info: failed to add "long_name" attribute to "nscur" variable')
      ierr=pio_def_var (hist_file,'nsteph',pio_int,[timdim],pio_ids%nstephid)
      call cam_pio_handle_error(ierr, 'config_define_instantaneous_header_info: failed to define "nsteph" variable')
      str = 'current timestep'
      ierr=pio_put_att (hist_file, pio_ids%nstephid, 'long_name', trim(str))
      call cam_pio_handle_error(ierr, &
              'config_define_instantaneous_header_info: failed to add "long_name" attribute to "nsteph" variable')

   end subroutine config_define_instantaneous_header_info

   ! ========================================================================

   subroutine config_define_additional_header_info(this, hist_file, bnddim, timdim, chardim, &
                    nbsec, nbdate, calendar, pio_ids)
      use pio,                 only: pio_def_var, pio_double, pio_put_att, pio_char, pio_int
      use cam_pio_utils,       only: cam_pio_handle_error
      use string_utils,        only: date2yyyymmdd, sec2hms
      use cam_history_support, only: max_chars
      ! Dummy arguments
      class(hist_file_t), intent(inout) :: this
      type(file_desc_t),  intent(inout) :: hist_file
      integer,            intent(in)    :: timdim    ! unlimited dimension id
      integer,            intent(in)    :: bnddim    ! bounds dimension id
      integer,            intent(in)    :: chardim   ! character dimension id
      integer,            intent(in)    :: nbsec     ! time of day component of base date [seconds]
      integer,            intent(in)    :: nbdate    ! base date in yyyymmdd format
      character(len=*),   intent(in)    :: calendar  ! Calendar type
      type(pio_ids_t),    intent(inout) :: pio_ids
      ! Local variables
      integer :: dimenchar(2)
      integer :: ierr
      character(len=max_chars) :: str       ! character temporary

      dimenchar(1) = chardim
      dimenchar(2) = timdim
      ! Define time_bounds variable
      ierr=pio_put_att (hist_file, pio_ids%timeid, 'bounds', 'time_bounds')
      call cam_pio_handle_error(ierr, 'config_define_additional_header_info: failed to add "bounds" attribute to file')
      ierr=pio_def_var (hist_file,'time_bounds',pio_double,[bnddim,timdim],pio_ids%tbndid)
      call cam_pio_handle_error(ierr, 'config_define_additional_header_info: failed to define "time_bounds" variable')
      ierr=pio_put_att (hist_file, pio_ids%tbndid, 'long_name', 'time interval endpoints')
      call cam_pio_handle_error(ierr, &
              'config_define_additional_header_info: failed to add "long_name" attribute to "time_bounds" variable')
      str = 'days since ' // date2yyyymmdd(nbdate) // ' ' // sec2hms(nbsec)
      ierr=pio_put_att (hist_file, pio_ids%tbndid, 'units', trim(str))
      call cam_pio_handle_error(ierr, &
              'config_define_additional_header_info: failed to add "units" attribute to "time_bounds" variable')
      ierr=pio_put_att (hist_file, pio_ids%tbndid, 'calendar', trim(calendar))
      call cam_pio_handle_error(ierr, &
              'config_define_additional_header_info: failed to add "calendar" attribute to "time_bounds" variable')

      !
      ! Character
      !
      ierr=pio_def_var (hist_file,'date_written',pio_char,dimenchar,pio_ids%date_writtenid)
      call cam_pio_handle_error(ierr, 'config_define_additional_header_info: failed to define "date_written" variable')
      ierr=pio_def_var (hist_file,'time_written',pio_char,dimenchar,pio_ids%time_writtenid)
      call cam_pio_handle_error(ierr, 'config_define_additional_header_info: failed to define "time_written" variable')
      !
      ! Integer header
      !
      ! Define base day variables
      ierr=pio_def_var (hist_file,'ndbase',pio_int,pio_ids%ndbaseid)
      call cam_pio_handle_error(ierr, 'config_define_additional_header_info: failed to define "ndbase" variable')
      str = 'base day'
      ierr=pio_put_att (hist_file, pio_ids%ndbaseid, 'long_name', trim(str))
      call cam_pio_handle_error(ierr, &
              'config_define_additional_header_info: failed to add "long_name" attribute to "ndbase" variable')

      ierr=pio_def_var (hist_file,'nsbase',pio_int,pio_ids%nsbaseid)
      call cam_pio_handle_error(ierr, 'config_define_additional_header_info: failed to define "nsbase" variable')
      str = 'seconds of base day'
      ierr=pio_put_att (hist_file, pio_ids%nsbaseid, 'long_name', trim(str))
      call cam_pio_handle_error(ierr, &
              'config_define_additional_header_info: failed to add "long_name" attribute to "nsbase" variable')

      ierr=pio_def_var (hist_file,'nbdate',pio_int,pio_ids%nbdateid)
      call cam_pio_handle_error(ierr, 'config_define_additional_header_info: failed to define "nbdate" variable')
      str = 'base date (YYYYMMDD)'
      ierr=pio_put_att (hist_file, pio_ids%nbdateid, 'long_name', trim(str))
      call cam_pio_handle_error(ierr, &
              'config_define_additional_header_info: failed to add "long_name" attribtue to "nbdate" variable')

      ierr=pio_def_var (hist_file,'nbsec',pio_int,pio_ids%nbsecid)
      call cam_pio_handle_error(ierr, 'config_define_additional_header_info: failed to define "nbsec" variable')
      str = 'seconds of base date'
      ierr=pio_put_att (hist_file, pio_ids%nbsecid, 'long_name', trim(str))
      call cam_pio_handle_error(ierr, &
              'config_define_additional_header_info: failed to add "long_name" attribute to "nbsec" variable')

      ierr=pio_def_var (hist_file,'mdt',pio_int,pio_ids%mdtid)
      call cam_pio_handle_error(ierr, 'config_define_additional_header_info: failed to define "mdt" variable')
      ierr=pio_put_att (hist_file, pio_ids%mdtid, 'long_name', 'timestep')
      call cam_pio_handle_error(ierr, 'config_define_additional_header_info: failed to add "long_name" attribute to "mdt" variable')
      ierr=pio_put_att (hist_file, pio_ids%mdtid, 'units', 's')
      call cam_pio_handle_error(ierr, 'config_define_additional_header_info: failed to add "units" attribute to "mdt" variable')

   end subroutine config_define_additional_header_info

   ! ========================================================================

   function config_field_dimids(this, field_index, header_info, mdimids, timdim, &
                   include_time, num_hdims) result(dimids)
      ! Return the following dimension IDs for the field at <field_index>:
      !    1. horizontal grid dims
      !    2. field (mdim) dims
      !    3. time (optional, not included for restarts)
      use cam_abortutils,   only: endrun
      use cam_grid_support, only: cam_grid_header_info_t
      ! Dummy arguments
      class(hist_file_t),                        intent(in)  :: this
      integer,                                   intent(in)  :: field_index
      type(cam_grid_header_info_t), allocatable, intent(in)  :: header_info(:)
      integer,                                   intent(in)  :: mdimids(:)
      integer,                                   intent(in)  :: timdim
      logical,                                   intent(in)  :: include_time
      integer, optional,                         intent(out) :: num_hdims
      integer, allocatable :: dimids(:)
      ! Local variables
      integer, allocatable :: mdims(:)
      integer :: grd, idx, nhdims
      character(len=cl) :: errmsg

      !  Find appropriate grid in header_info
      if (.not. allocated(header_info)) then
         ! Safety check
         call endrun('config_field_dimids: header_info not allocated', file=__FILE__, line=__LINE__)
      end if
      grd = -1
      do idx = 1, size(header_info)
         if (header_info(idx)%get_gridid() == this%field_list(field_index)%decomp()) then
            grd = idx
            exit
         end if
      end do
      if (grd < 0) then
         write(errmsg, '(a,i0,2a)') 'grid, ',this%field_list(field_index)%decomp(),', not found for ', &
            trim(this%field_list(field_index)%diag_name())
         call endrun('config_field_dimids: '//errmsg, file=__FILE__, line=__LINE__)
      end if

      nhdims = header_info(grd)%num_hdims()
      mdims = this%field_list(field_index)%dimensions()
      dimids = [(header_info(grd)%get_hdimid(idx), idx = 1, nhdims), mdimids(mdims)]
      if (include_time) then
         dimids = [dimids, timdim]
      end if
      if (present(num_hdims)) then
         num_hdims = nhdims
      end if

   end function config_field_dimids

   ! ========================================================================

   subroutine config_define_fields(this, hist_file, file_index, split_file, restart, mdimids, &
                   timdim, num_patches, header_info, file_varids)
      use string_utils,        only: stringify
      use pio,                 only: pio_def_var, pio_double, pio_real, pio_int, pio_put_att
      use cam_pio_utils,       only: cam_pio_handle_error, cam_pio_def_var
      use cam_history_support, only: max_chars
      use cam_abortutils,      only: endrun
      use cam_grid_support,    only: cam_grid_header_info_t
      use shr_kind_mod,        only: r4 => shr_kind_r4
      ! Dummy arguments
      class(hist_file_t),           intent(inout) :: this
      type(file_desc_t),            intent(inout) :: hist_file
      integer,                      intent(in)    :: file_index
      logical,                      intent(in)    :: split_file
      logical,                      intent(in)    :: restart
      integer,                      intent(in)    :: mdimids(:)
      integer,                      intent(in)    :: timdim
      integer,                      intent(in)    :: num_patches
      type(cam_grid_header_info_t), allocatable, intent(in) :: header_info(:)
      type(var_desc_t),             intent(inout) :: file_varids(:,:)

      ! Local variables
      type(var_desc_t) :: varid
      integer :: dimenchar(2)
      integer :: ierr
      integer :: field_index, idx
      integer :: ncreal
      integer :: mdimsize
      integer, allocatable :: mdims(:)
      integer, allocatable :: dimids(:)     ! dimension ids for variable declaration
      integer,   parameter :: max_netcdf_len = 256
      character(len=max_chars) :: str       ! character temporary
      character(len=cl)        :: errmsg
      character(len=max_chars) :: fname_tmp ! local copy of field name
      character(len=max_chars) :: cell_methods

      do field_index = 1, size(this%field_list)
         if (split_file) then
            if (file_index == accumulated_file_index) then
               ! this is the accumulated file of a potentially split
               ! history tape - skip instantaneous fields
               if (this%field_list(field_index)%accumulate_type() == 'lst') then
                  cycle
               end if
            else
               ! this is the instantaneous file of a potentially split
               ! history tape - skip accumulated fields
               if (this%field_list(field_index)%accumulate_type() /= 'lst') then
                  cycle
               end if
            end if
         end if

         ! Don't write instantaneous fields to the restart history file
         if (restart .and. this%field_list(field_index)%accumulate_type() == 'lst') then
            cycle
         end if

         ! Restart history (.rh) files hold the raw accumulation buffers,
         ! which must round-trip exactly, so always use double precision
         ! there
         if (restart .or. this%precision() == 'REAL64') then
            ncreal = pio_double
         else
            ncreal = pio_real
         end if
         mdims = this%field_list(field_index)%dimensions()
         mdimsize = size(mdims)
         fname_tmp = strip_suffix(this%field_list(field_index)%diag_name())
         ! Ensure that fname_tmp is not longer than the maximum length for a
         !  netcdf file
         if (len_trim(fname_tmp) > max_netcdf_len) then
            ! Endrun if the name is too long
            write(errmsg, *) 'config_define_fields: variable name ', trim(fname_tmp), &
               ' too long for NetCDF file (len=', stringify([len(trim(fname_tmp))]), ' > ', &
               stringify([max_netcdf_len]), ')'
            call endrun(errmsg, file=__FILE__, line=__LINE__)
         end if
         !
         !  Create variables and atributes for fields written out as columns
         !
         ! Get the dimension id array for this field & only add time dimension if not restart
         dimids = this%field_dimids(field_index, header_info, mdimids, timdim, &
                    include_time=.not. restart)
         do idx = 1, num_patches
            varid = file_varids(field_index, idx)
            ! peverwhee - TODO: enable patch output
            ! Define the variable
            call cam_pio_def_var(hist_file, trim(fname_tmp), ncreal, dimids, varid)

            file_varids(field_index, idx) = varid

            if (mdimsize > 0) then
               ierr = pio_put_att(hist_file, varid, 'mdims', mdims(1:mdimsize))
               call cam_pio_handle_error(ierr, 'config_define_fields: cannot define mdims for '//trim(fname_tmp))
            end if
            str = this%field_list(field_index)%sampling_sequence()
            if (len_trim(str) > 0) then
               ierr = pio_put_att(hist_file, varid, 'Sampling_Sequence', trim(str))
               call cam_pio_handle_error(ierr, 'config_define_fields: cannot define Sampling_Sequence for '//trim(fname_tmp))
            end if
            if (this%field_list(field_index)%flag_xyfill()) then
               ! Write _FillValue and missing_value attributes so that
               ! netCDF-aware tools (ncview, ncdump, etc.) recognise fill
               ! values.  The attribute type must match the variable type.
               if (ncreal == pio_double) then
                  ierr = pio_put_att(hist_file, varid, '_FillValue', this%field_list(field_index)%fill_value())
                  call cam_pio_handle_error(ierr, 'config_define_fields: cannot define _FillValue for '//trim(fname_tmp))
                  ierr = pio_put_att(hist_file, varid, 'missing_value', this%field_list(field_index)%fill_value())
                  call cam_pio_handle_error(ierr, 'config_define_fields: cannot define missing_value for '//trim(fname_tmp))
               else
                  ierr = pio_put_att(hist_file, varid, '_FillValue', real(this%field_list(field_index)%fill_value(), r4))
                  call cam_pio_handle_error(ierr, 'config_define_fields: cannot define _FillValue for '//trim(fname_tmp))
                  ierr = pio_put_att(hist_file, varid, 'missing_value', real(this%field_list(field_index)%fill_value(), r4))
                  call cam_pio_handle_error(ierr, 'config_define_fields: cannot define missing_value for '//trim(fname_tmp))
               end if
            end if
            str = this%field_list(field_index)%units()
            if (len_trim(str) > 0) then
               ierr=pio_put_att (hist_file, varid, 'units', trim(str))
               call cam_pio_handle_error(ierr, 'config_define_fields: cannot define units for '//trim(fname_tmp))
            end if
            str = this%field_list(field_index)%mixing_ratio()
            if (len_trim(str) > 0) then
               ierr=pio_put_att (hist_file, varid, 'mixing_ratio', trim(str))
               call cam_pio_handle_error(ierr, 'config_define_fields: cannot define mixing_ratio for '//trim(fname_tmp))
            end if
            str = this%field_list(field_index)%long_name()
            ierr=pio_put_att (hist_file, varid, 'long_name', trim(str))
            call cam_pio_handle_error(ierr, 'config_define_fields: cannot define long_name for '//trim(fname_tmp))
            ! Assign field attributes defining valid levels and averaging info
            cell_methods = ''
            if (len_trim(this%field_list(field_index)%cell_methods()) > 0) then
               if (len_trim(cell_methods) > 0) then
                  cell_methods = trim(cell_methods)//' '//trim(this%field_list(field_index)%cell_methods())
               else
                  cell_methods = trim(this%field_list(field_index)%cell_methods())
               end if
            end if
            ! Time cell methods is after field method because time averaging is
            ! applied later (just before output) than field method which is applied
            ! before outfld call.
            call AvgflagToString(this%field_list(field_index)%accumulate_type(), str)
            cell_methods = adjustl(trim(cell_methods)//' '//'time: '//str)
            ierr = pio_put_att(hist_file, varid, 'cell_methods', trim(cell_methods))
            call cam_pio_handle_error(ierr, 'config_define_fields: cannot define cell_methods for '//trim(fname_tmp))
         end do ! end loop over patches
         deallocate(mdims)
      end do ! end loop over fields

   end subroutine config_define_fields

   ! ========================================================================

   subroutine config_define_restart_fields(this, num_patches, header_info, mdimids)
      use cam_history_support, only: max_chars
      use cam_pio_utils,       only: cam_pio_def_var
      use pio,                 only: pio_int, pio_double
      use cam_abortutils,      only: endrun
      use cam_grid_support,    only: cam_grid_header_info_t
      class(hist_file_t),                        intent(inout) :: this
      integer,                                   intent(in)    :: num_patches
      type(cam_grid_header_info_t), allocatable, intent(in)    :: header_info(:)
      integer,                                   intent(in)    :: mdimids(:)
      ! Local variables
      integer :: ierr, field_index, idx
      integer :: nstdev, stdev_index
      integer :: num_hdims
      integer, allocatable :: dimids(:)    ! dimension ids for variable declaration
      character(len=cl) :: errmsg
      character(len=max_chars) :: str
      type(var_desc_t) :: varid

      ! Determine how many standard deviation fields we have
      nstdev = 0
      stdev_index = 1
      do field_index = 1, size(this%field_list)
         if (this%field_list(field_index)%accumulate_type() == 'var') then
            nstdev = nstdev + 1
         end if
      end do

      if (.not. allocated(this%nacs_varids)) then
         allocate(this%nacs_varids(size(this%field_list), num_patches), stat=ierr, errmsg=errmsg)
         if (ierr /= 0) then
            call endrun('config_define_restart_fields: failed to allocate this%nacs_varids; errmsg = '//trim(errmsg))
         end if
         allocate(this%varbuff_varids(nstdev, num_patches), stat=ierr, errmsg=errmsg)
         if (ierr /= 0) then
            call endrun('config_define_restart_fields: failed to allocate this%varbuff_varids; errmsg = '//trim(errmsg))
         end if
      end if
      do field_index = 1, size(this%field_list)
         if (this%field_list(field_index)%accumulate_type() == 'lst') then
            cycle
         end if
         ! Restart history tapes have no time dimension
         dimids = this%field_dimids(field_index, header_info, mdimids, -1, &
                    include_time=.false., num_hdims=num_hdims)
         do idx = 1, num_patches
            ! Define "number of samples" variable per field
            str = trim(this%field_list(field_index)%diag_name()) // '_nacs'
            call cam_pio_def_var(this%restart_file, trim(str), pio_int,      &
                     dimids(1:num_hdims), varid)
            this%nacs_varids(field_index, idx) = varid
            ! Define standard deviation buffer variable where relevant
            if (this%field_list(field_index)%accumulate_type() == 'var') then
               str = trim(this%field_list(field_index)%diag_name()) // '_var_buffer'
               call cam_pio_def_var(this%restart_file, trim(str), pio_double, &
                     dimids, varid)
               this%varbuff_varids(stdev_index, idx) = varid
               stdev_index = stdev_index + 1
            end if
         end do
      end do

   end subroutine config_define_restart_fields

   ! ========================================================================

   subroutine config_write_invariant_header(this, hist_file, file_index, ndbase, &
                    nsbase, nbdate, nbsec, restart, pio_ids)
      use pio,                 only: pio_put_var
      use cam_pio_utils,       only: cam_pio_handle_error
      use cam_grid_support,    only: cam_grid_write_var
      use time_manager,        only: get_step_size
      use cam_history_support, only: write_hist_coord_vars
      ! Dummy arguments
      class(hist_file_t),           intent(inout) :: this
      type(file_desc_t),            intent(inout) :: hist_file
      integer,                      intent(in)    :: file_index
      integer,                      intent(in)    :: ndbase
      integer,                      intent(in)    :: nsbase
      integer,                      intent(in)    :: nbdate
      integer,                      intent(in)    :: nbsec
      logical,                      intent(in)    :: restart
      type(pio_ids_t),              intent(in)    :: pio_ids
      ! Local variables
      integer :: idx, ierr
      integer :: dtime

      dtime = get_step_size()

      do idx = 1, size(this%grids)
         call cam_grid_write_var(hist_file, this%grids(idx), &
            file_index=file_index)
      end do
      ierr = pio_put_var(hist_file, pio_ids%mdtid, [dtime])
      call cam_pio_handle_error(ierr, 'config_write_invariant_header: cannot put mdt')

      !
      ! Model date info
      !
      ierr = pio_put_var(hist_file, pio_ids%ndbaseid, [ndbase])
      call cam_pio_handle_error(ierr, 'config_write_invariant_header: cannot put ndbase')
      ierr = pio_put_var(hist_file, pio_ids%nsbaseid, [nsbase])
      call cam_pio_handle_error(ierr, 'config_write_invariant_header: cannot put nsbase')

      ierr = pio_put_var(hist_file, pio_ids%nbdateid, [nbdate])
      call cam_pio_handle_error(ierr, 'config_write_invariant_header: cannot put nbdate')
      ierr = pio_put_var(hist_file, pio_ids%nbsecid, [nbsec])
      call cam_pio_handle_error(ierr, 'config_write_invariant_header: cannot put nbsec')

      ! Write the mdim variable data
      call write_hist_coord_vars(hist_file, restart)

   end subroutine config_write_invariant_header

   ! ========================================================================

   subroutine config_write_restart_file(this)
      use pio,           only: pio_put_var, pio_file_is_open
      use time_manager,  only: get_nstep, get_curr_date, get_curr_time
      use time_manager,  only: set_date_from_time_float, get_step_size
      use datetime_mod,  only: datetime
      use spmd_utils,    only: masterproc
      use perf_mod,      only: t_startf, t_stopf
      use cam_pio_utils, only: cam_pio_handle_error
      use shr_const_mod, only: cday=>shr_const_cday
      ! Dummy arguments
      class(hist_file_t), intent(inout) :: this
      ! Local variables
      integer :: ierr
      integer :: field_index, var_buffer_idx
      integer :: yr, mon, day    ! year, month, and day components of a date
      integer :: nstep
      integer :: ncdate
      integer :: ncsec
      integer :: ndcur
      integer :: nscur
      integer :: start, count1
      integer :: startc(2)         ! start values required by nf_put_vara (character)
      integer :: countc(2)         ! count values required by nf_put_vara (character)
      real(r8) :: time             ! current (or midpoint) time
      real(r8) :: time_interval(2) ! time interval boundaries
      logical :: accumulate        ! flag for write_field to indicate whether to do accumulation or not
      logical :: write_var_buffer
      character(len=8) :: cdate    ! system date
      character(len=8) :: ctime    ! system time

      accumulate = .false.
      nstep = get_nstep()
      call get_curr_date(yr, mon, day, ncsec)
      ncdate = yr*10000 + mon*100 + day
      call get_curr_time(ndcur, nscur)
      time = ndcur + nscur/cday
      time_interval(1) = this%beg_time
      time_interval(2) = time

      start = 1
      count1 = 1
      startc(1) = 1
      startc(2) = start
      countc(2) = 1

      call datetime (cdate, ctime)
     
      ierr = pio_put_var (this%restart_file,this%restart_pio_ids%ndcurid,[start],[count1],[ndcur])
      call cam_pio_handle_error(ierr, 'config_write_restart_file: cannot write "ndcur" variable')
      ierr = pio_put_var (this%restart_file,this%restart_pio_ids%nscurid,[start],[count1],[nscur])
      call cam_pio_handle_error(ierr, 'config_write_restart_file: cannot write "nscur" variable')
      ierr = pio_put_var (this%restart_file,this%restart_pio_ids%nstephid,[start],[count1],[nstep])
      call cam_pio_handle_error(ierr, 'config_write_restart_file: cannot write "nstephid" variable')

      ierr = pio_put_var (this%restart_file,this%restart_pio_ids%dateid,[start],[count1],[ncdate])
      call cam_pio_handle_error(ierr, 'config_write_restart_file: cannot write "ncdate" variable')
      ierr = pio_put_var (this%restart_file,this%restart_pio_ids%datesecid,[start],[count1],[ncsec])
      call cam_pio_handle_error(ierr, 'config_write_restart_file: cannot write "ncsec" variable')

      ierr=pio_put_var (this%restart_file, this%restart_pio_ids%timeid, [start],[count1],[time])
      call cam_pio_handle_error(ierr, 'config_write_restart_file: cannot write instantaneous "time" variable')

      countc(1) = 2
      ierr=pio_put_var (this%restart_file, this%restart_pio_ids%tbndid, startc, countc, time_interval)
      call cam_pio_handle_error(ierr, 'config_write_restart_file: cannot write "time_bounds" variable')
      countc(1) = 8
      ierr = pio_put_var (this%restart_file, this%restart_pio_ids%date_writtenid, startc, countc, [cdate])
      call cam_pio_handle_error(ierr, 'config_write_restart_file: cannot write "cdate" variable')
      ierr = pio_put_var (this%restart_file, this%restart_pio_ids%time_writtenid, startc, countc, [ctime])
      call cam_pio_handle_error(ierr, 'config_write_restart_file: cannot write "ctime" variable')

      var_buffer_idx = 0

      do field_index = 1, size(this%field_list)
         if (this%field_list(field_index)%accumulate_type() == 'lst') then
            cycle
         end if
         ! Always REAL64
         call this%write_field(this%restart_file, this%field_list(field_index), start, field_index, &
            'REAL64', accumulate, this%restart_file_varids)
         if (this%field_list(field_index)%accumulate_type() == 'var') then
            write_var_buffer = .true.
            var_buffer_idx = var_buffer_idx + 1
         else
            write_var_buffer = .false.
         end if
         call this%write_restart_fields(this%restart_file, this%field_list(field_index), field_index, write_var_buffer, &
            var_buffer_idx)
      end do

   end subroutine config_write_restart_file

   ! ========================================================================

   subroutine config_write_time_dependent_variables(this)
      use pio,           only: pio_put_var, pio_file_is_open
      use pio,           only: pio_seterrorhandling, PIO_BCAST_ERROR, PIO_INTERNAL_ERROR
      use time_manager,  only: get_nstep, get_curr_date, get_curr_time
      use time_manager,  only: set_date_from_time_float, get_step_size
      use datetime_mod,  only: datetime
      use spmd_utils,    only: masterproc
      use cam_logfile,   only: iulog
      use perf_mod,      only: t_startf, t_stopf
      use cam_pio_utils, only: cam_pio_handle_error
      ! Dummy arguments
      class(hist_file_t), intent(inout) :: this

      ! Local variables
      integer :: yr, mon, day      ! year, month, and day components of a date
      integer :: yr_mid, mon_mid, day_mid ! year, month, and day components of midpoint date
      integer :: nstep             ! current timestep number
      integer :: ncdate(max_split_files) ! current (or midpoint) date in integer format [yyyymmdd]
      integer :: ncsec(max_split_files)  ! current (or midpoint) time of day [seconds]
      integer :: ndcur             ! day component of current time
      integer :: nscur             ! seconds component of current time
      real(r8) :: time             ! current (or midpoint) time
      real(r8) :: time_interval(2) ! time interval boundaries
      integer :: ierr
      integer :: split_file_index, field_idx
      integer :: start, count1
      integer :: startc(2)          ! start values required by nf_put_vara (character)
      integer :: countc(2)          ! count values required by nf_put_vara (character)
      logical :: accumulate         ! flag for write_field to indicate whether to do accumulation or not
      logical :: is_initfile, is_satfile
      character(len=8) :: cdate  ! system date
      character(len=8) :: ctime  ! system time

      accumulate = .true.
      nstep = get_nstep()
      call get_curr_date(yr, mon, day, ncsec(instantaneous_file_index))
      ncdate(instantaneous_file_index) = yr*10000 + mon*100 + day
      call get_curr_time(ndcur, nscur)
      time = ndcur + nscur/86400._r8
      time_interval(1) = this%beg_time
      time_interval(2) = time
      call set_date_from_time_float((time_interval(1) + time_interval(2)) / 2._r8, &
                                    yr_mid, mon_mid, day_mid, ncsec(accumulated_file_index))
      ncdate(accumulated_file_index) = yr_mid*10000 + mon_mid*100 + day_mid

      ! Increment samples
      this%num_samples = this%num_samples + 1

      start = mod(this%num_samples-1, this%max_frames) + 1
      count1 = 1

      is_initfile = (this%hfile_type == hfile_type_init_value)
      is_satfile = (this%hfile_type == hfile_type_sat_track)

      startc(1) = 1
      startc(2) = start
      countc(2) = 1

      this%beg_time = time  ! update beginning time of next interval
      call datetime (cdate, ctime)

      ! peverwhee - TODO handle composed fields

      call t_startf ('write_field')
      do split_file_index = 1, max_split_files
         if (.not. pio_file_is_open(this%hist_files(split_file_index))) then
            cycle
         end if
         if (masterproc) then
            if (split_file_index == instantaneous_file_index) then
               write(iulog,200) this%num_samples,'instantaneous',trim(this%volume),yr,mon,day,ncsec(split_file_index)
            else
               write(iulog,200) this%num_samples,'accumulated',trim(this%volume),yr_mid,mon_mid,day_mid,ncsec(split_file_index)
            end if
200         format('config_write_*: writing time sample ',i3,' to ', a, ' h-file ', &
                 a,' DATE=',i4.4,'/',i2.2,'/',i2.2,' NCSEC=',i6)
         end if

         call pio_seterrorhandling(this%hist_files(split_file_index), PIO_BCAST_ERROR)
         if (split_file_index == instantaneous_file_index) then
            ierr = pio_put_var (this%hist_files(split_file_index),this%hist_pio_ids%ndcurid,[start],[count1],[ndcur])
            call cam_pio_handle_error(ierr, 'config_write_time_dependent_variables: cannot write "ndcur" variable')
            ierr = pio_put_var (this%hist_files(split_file_index),this%hist_pio_ids%nscurid,[start],[count1],[nscur])
            call cam_pio_handle_error(ierr, 'config_write_time_dependent_variables: cannot write "nscur" variable')
            ierr = pio_put_var (this%hist_files(split_file_index),this%hist_pio_ids%nstephid,[start],[count1],[nstep])
            call cam_pio_handle_error(ierr, 'config_write_time_dependent_variables: cannot write "nstephid" variable')
         end if
         ierr = pio_put_var (this%hist_files(split_file_index),this%hist_pio_ids%dateid,[start],[count1],[ncdate(split_file_index)])
         call cam_pio_handle_error(ierr, 'config_write_time_dependent_variables: cannot write "ncdate" variable')
         ierr = pio_put_var (this%hist_files(split_file_index),this%hist_pio_ids%datesecid,[start],[count1],[ncsec(split_file_index)])
         call cam_pio_handle_error(ierr, 'config_write_time_dependent_variables: cannot write "ncsec" variable')
         countc(1) = 2
         if (split_file_index == accumulated_file_index .and. .not. is_initfile) then
            ! accumulated tape - time is midpoint of time_bounds

            ierr=pio_put_var (this%hist_files(split_file_index), this%hist_pio_ids%timeid, [start],[count1], &
               [(time_interval(1) + time_interval(2)) / 2._r8])
            call cam_pio_handle_error(ierr, 'config_write_time_dependent_variables: cannot write midpoint "time" variable')
         else
            ! not an accumulated history tape - time is current time
            ierr=pio_put_var (this%hist_files(split_file_index), this%hist_pio_ids%timeid, [start],[count1],[time])
            call cam_pio_handle_error(ierr, 'config_write_time_dependent_variables: cannot write instantaneous "time" variable')
         end if
         ierr=pio_put_var (this%hist_files(split_file_index), this%hist_pio_ids%tbndid, startc, countc, time_interval)
         call cam_pio_handle_error(ierr, 'config_write_time_dependent_variables: cannot write "time_bounds" variable')
         countc(1) = 8
         ierr = pio_put_var (this%hist_files(split_file_index), this%hist_pio_ids%date_writtenid, startc, countc, [cdate])
         call cam_pio_handle_error(ierr, 'config_write_time_dependent_variables: cannot write "cdate" variable')
         ierr = pio_put_var (this%hist_files(split_file_index), this%hist_pio_ids%time_writtenid, startc, countc, [ctime])
         call cam_pio_handle_error(ierr, 'config_write_time_dependent_variables: cannot write "ctime" variable')
         fields:do field_idx = 1, size(this%field_list)
            ! we may have a history split, conditionally skip fields that are
            ! for the other file
            if ((this%field_list(field_idx)%accumulate_type() == 'lst') .and. &
               split_file_index == accumulated_file_index) then
               cycle fields
            else if ((this%field_list(field_idx)%accumulate_type() /= 'lst') .and. &
               split_file_index == instantaneous_file_index) then
               cycle fields
            end if
            call this%write_field(this%hist_files(split_file_index), this%field_list(field_idx), start, field_idx, &
               this%precision(), accumulate, this%file_varids)
            ! Clear the buffers
            call this%field_list(field_idx)%clear_buffers()
         end do fields
         call pio_seterrorhandling(this%hist_files(split_file_index), PIO_INTERNAL_ERROR)
      end do
      call t_stopf  ('write_field')

   end subroutine config_write_time_dependent_variables

   ! ========================================================================

   subroutine config_write_field(this, hist_file, field, sample_index, field_index, field_precision, &
                   accumulate, file_varids)
      use pio,                 only: PIO_OFFSET_KIND, pio_setframe
      use hist_api,            only: hist_field_norm_value
      use hist_api,            only: hist_field_value
      use cam_grid_support,    only: cam_grid_write_dist_array
      use cam_abortutils,      only: check_allocate, endrun
      use hist_field,          only: hist_field_info_t
      use shr_kind_mod,        only: r4 => shr_kind_r4
      use hist_msg_handler,    only: hist_log_messages
      use cam_logfile,         only: iulog
      ! Dummy arguments
      class(hist_file_t),      intent(inout) :: this
      type(file_desc_t),       intent(inout) :: hist_file
      type(hist_field_info_t), intent(inout) :: field
      integer,                 intent(in)    :: sample_index
      integer,                 intent(in)    :: field_index
      character(len=*),        intent(in)    :: field_precision
      logical,                 intent(in)    :: accumulate
      type(var_desc_t),        intent(in)    :: file_varids(:,:)

      ! Local variables
      integer, allocatable           :: field_shape(:) ! Field file dim sizes
      integer                        :: frank          ! Field file rank
      integer                        :: field_shape_temp
      integer, allocatable           :: dimind(:)
      integer, allocatable           :: dim_sizes(:)
      integer, allocatable           :: beg_dims(:)
      integer, allocatable           :: end_dims(:)
      integer                        :: patch_idx, num_patches, ierr
      type(var_desc_t)               :: varid
      integer                        :: field_decomp
      integer                        :: idx
      real(r8), allocatable          :: field_data(:,:,:)
      type(hist_log_messages)        :: errors
      character(len=cl)              :: errmsg
      character(len=*), parameter    :: subname = 'config_write_field: '

      !!! Get the field's shape and decomposition
      ! Shape on disk
      field_shape = field%shape()
      beg_dims = field%beg_dims()
      end_dims = field%end_dims()
      frank = size(field_shape)
      if (frank == 1) then
         allocate(field_data(end_dims(1) - beg_dims(1) + 1, 1, 1), stat=ierr, errmsg=errmsg)
         call check_allocate(ierr, subname, 'field_data', file=__FILE__, line=__LINE__-1, errmsg=errmsg)
      else if (frank == 2) then
         allocate(field_data(end_dims(1) - beg_dims(1) + 1, field_shape(2), 1), stat=ierr, errmsg=errmsg)
         call check_allocate(ierr, subname, 'field_data', file=__FILE__, line=__LINE__-1, errmsg=errmsg)
      else
         allocate(field_data(end_dims(1) - beg_dims(1) + 1, field_shape(2), field_shape(3)), stat=ierr, errmsg=errmsg)
         call check_allocate(ierr, subname, 'field_data', file=__FILE__, line=__LINE__-1, errmsg=errmsg)
      end if
      ! Initialize columns with no accumulated samples
      field_data = field%fill_value()
      ! Shape of array
      dimind = field%dimensions()

      allocate(dim_sizes(size(beg_dims)), stat=ierr, errmsg=errmsg)
      call check_allocate(ierr, subname, 'dim_sizes', file=__FILE__, line=__LINE__-1, errmsg=errmsg)
      do idx = 1, size(beg_dims)
         dim_sizes(idx) = end_dims(idx) - beg_dims(idx) + 1
      end do
      field_decomp = field%decomp()

      num_patches = 1

      do patch_idx = 1, num_patches
         varid = file_varids(field_index, patch_idx)
         call pio_setframe(hist_file, varid, int(sample_index,kind=PIO_OFFSET_KIND))
         if (frank == 1) then
            if (accumulate) then
               call hist_field_norm_value(field, field_data(:,1,1), logger=errors)
            else
               call hist_field_value(field, field_data(:,1,1), logger=errors)
            end if
            if (errors%num_errors() > 0) then
               call errors%output(iulog)
               write(errmsg, *) subname, 'ERROR writing field "', trim(field%diag_name()), '"'
               call endrun(errmsg)
            end if
            if (trim(field_precision) == 'REAL32') then
               call cam_grid_write_dist_array(hist_file, field_decomp, [dim_sizes(1)], &
                    field_shape, real(field_data(:,1,1), r4), varid)
            else
               call cam_grid_write_dist_array(hist_file, field_decomp, [dim_sizes(1)], &
                    field_shape, field_data(:,1,1), varid)
            end if
         else if (frank == 2) then
            if (accumulate) then
               call hist_field_norm_value(field, field_data(:,:,1), logger=errors)
            else
               call hist_field_value(field, field_data(:,:,1), logger=errors)
            end if
            if (errors%num_errors() > 0) then
               call errors%output(iulog)
               write(errmsg, *) subname, 'ERROR writing field "', trim(field%diag_name()), '"'
               call endrun(errmsg)
            end if
            if (trim(field_precision) == 'REAL32') then
               call cam_grid_write_dist_array(hist_file, field_decomp, dim_sizes(1:frank), &
                    field_shape, real(field_data(:,:,1), r4), varid)
            else
               call cam_grid_write_dist_array(hist_file, field_decomp, dim_sizes(1:frank), &
                    field_shape, field_data(:,:,1), varid)
            end if
         else
            if (accumulate) then
               call hist_field_norm_value(field, field_data(:,:,:), logger=errors)
            else
               call hist_field_value(field, field_data(:,:,:), logger=errors)
            end if
            if (errors%num_errors() > 0) then
               call errors%output(iulog)
               write(errmsg, *) subname, 'ERROR writing field "', trim(field%diag_name()), '"'
               call endrun(errmsg)
            end if
            if (trim(field_precision) == 'REAL32') then
               call cam_grid_write_dist_array(hist_file, field_decomp, dim_sizes(1:frank), &
                    field_shape, real(field_data(:,:,:), r4), varid)
            else
               call cam_grid_write_dist_array(hist_file, field_decomp, dim_sizes(1:frank), &
                    field_shape, field_data(:,:,:), varid)
            end if
         end if
      end do

   end subroutine config_write_field

   ! ========================================================================

   subroutine config_write_restart_fields(this, hist_file, field, field_index, write_var_buffer, &
                   var_buff_idx)
      use hist_field,       only: hist_field_info_t
      use hist_api,         only: hist_field_samples
      use hist_api,         only: hist_field_var_buffer
      use cam_abortutils,   only: check_allocate, endrun
      use pio,              only: var_desc_t
      use cam_grid_support, only: cam_grid_write_dist_array
      use hist_msg_handler, only: hist_log_messages
      use cam_logfile,      only: iulog
      use string_utils,     only: stringify
      ! Dummy arguments
      class(hist_file_t),      intent(inout) :: this
      type(file_desc_t),       intent(inout) :: hist_file
      type(hist_field_info_t), intent(inout) :: field
      integer,                 intent(in)    :: field_index
      integer,                 intent(in)    :: var_buff_idx
      logical,                 intent(in)    :: write_var_buffer
      ! Local variables
      integer, allocatable :: num_samples(:)
      integer, allocatable :: beg_dims(:)
      integer, allocatable :: end_dims(:)
      integer, allocatable :: dimind(:)
      integer, allocatable :: dim_sizes(:)
      integer, allocatable :: field_shape(:)
      real(r8), allocatable :: var_buffer(:,:)
      real(r8), allocatable :: var_buffer_3d(:,:,:)
      type(hist_log_messages) :: errors
      type(var_desc_t)     :: varid
      integer              :: idx, patch_index
      integer              :: field_decomp
      integer              :: num_patches, ierr, rank
      character(len=cl)    :: errmsg
      character(len=*), parameter :: subname = 'config_write_restart_fields: '

      beg_dims = field%beg_dims()
      end_dims = field%end_dims()
      field_shape = field%shape()
      rank = size(field_shape)

      allocate(num_samples(end_dims(1) - beg_dims(1) + 1), stat=ierr, errmsg=errmsg)
      call check_allocate(ierr, subname, 'num_samples', file=__FILE__, line=__LINE__-1, errmsg=errmsg)

      if (write_var_buffer) then
         if (rank == 1) then
            allocate(var_buffer(end_dims(1) - beg_dims(1) + 1, 1), stat=ierr, errmsg=errmsg)
            call check_allocate(ierr, subname, 'var_buffer', file=__FILE__, line=__LINE__-1, errmsg=errmsg)
         else if (rank == 2) then
            allocate(var_buffer(end_dims(1) - beg_dims(1) + 1, field_shape(2)), stat=ierr, errmsg=errmsg)
            call check_allocate(ierr, subname, 'var_buffer', file=__FILE__, line=__LINE__-1, errmsg=errmsg)
         else if (rank == 3) then
            allocate(var_buffer_3d(end_dims(1) - beg_dims(1) + 1, field_shape(2), field_shape(3)), &
                    stat=ierr, errmsg=errmsg)
            call check_allocate(ierr, subname, 'var_buffer_3d', file=__FILE__, line=__LINE__-2, errmsg=errmsg)
         else
            call endrun(subname//'unsupported rank "'//trim(stringify([rank]))//'" for variance field "'//trim(field%diag_name())//'"', &
                    file=__FILE__, line=__LINE__)
         end if
      end if

      ! Shape of array
      dimind = field%dimensions()

      allocate(dim_sizes(size(beg_dims)), stat=ierr, errmsg=errmsg)
      call check_allocate(ierr, subname, 'dim_sizes', file=__FILE__, line=__LINE__-1, errmsg=errmsg)
      do idx = 1, size(beg_dims)
         dim_sizes(idx) = end_dims(idx) - beg_dims(idx) + 1
      end do

      field_decomp = field%decomp()

      num_patches = 1

      do patch_index = 1, num_patches
         varid = this%nacs_varids(field_index, patch_index)
         call hist_field_samples(field, num_samples, logger=errors)
         if (errors%num_errors() > 0) then
            call errors%output(iulog)
            write(errmsg, *) subname, 'ERROR getting samples for field "', trim(field%diag_name()), '"'
            call endrun(errmsg)
         end if
         call cam_grid_write_dist_array(hist_file, field_decomp, [dim_sizes(1)], &
                    [field_shape(1)], num_samples, varid)
         if (write_var_buffer) then
            varid = this%varbuff_varids(var_buff_idx, patch_index)
            if (rank == 1) then
               call hist_field_var_buffer(field, var_buffer(:,1), logger=errors)
            else if (rank == 2) then
               call hist_field_var_buffer(field, var_buffer, logger=errors)
            else
               call hist_field_var_buffer(field, var_buffer_3d, logger=errors)
            end if
            if (errors%num_errors() > 0) then
               call errors%output(iulog)
               write(errmsg, *) subname, 'ERROR getting variance buffer for field "', &
                       trim(field%diag_name()), '"'
               call endrun(errmsg)
            end if
            if (rank == 1) then
               call cam_grid_write_dist_array(hist_file, field_decomp, [dim_sizes(1)], &
                       [field_shape(1)], var_buffer(:,1), varid)
            else if (rank == 2) then
               call cam_grid_write_dist_array(hist_file, field_decomp, dim_sizes(1:rank), &
                       field_shape, var_buffer, varid)
            else
               call cam_grid_write_dist_array(hist_file, field_decomp, dim_sizes(1:rank), &
                       field_shape, var_buffer_3d, varid)
            end if
         end if
      end do

   end subroutine config_write_restart_fields

   ! ========================================================================

   subroutine config_close_files(this)
      use pio,           only: pio_file_is_open
      use cam_pio_utils, only: cam_pio_closefile
      use spmd_utils,    only: masterproc
      use cam_logfile,   only: iulog
      ! Dummy arguments
      class(hist_file_t), intent(inout) :: this

      ! Local variables
      integer :: split_file_index

      do split_file_index = 1, max_split_files
         if (pio_file_is_open(this%hist_files(split_file_index))) then
            if (masterproc) then
               write(iulog,*)'config_close_files: nf_close(', trim(this%volume),')=',&
                  trim(this%file_names(split_file_index))
            end if
            call cam_pio_closefile(this%hist_files(split_file_index))
         end if
      end do

      if (allocated(this%file_names)) then
         deallocate(this%file_names)
      end if
      this%files_open = .false.

   end subroutine config_close_files

   ! ========================================================================

   subroutine config_close_restart_file(this)
      use cam_pio_utils, only: cam_pio_closefile
      use pio,           only: pio_file_is_open
      use spmd_utils,    only: masterproc
      use cam_logfile,   only: iulog
      ! Dummy arguments
      class(hist_file_t), intent(inout) :: this

      if (pio_file_is_open(this%restart_file)) then
         if (masterproc) then
            write(iulog,*) 'config_close_restart_file: nf_close(', trim(this%volume), ')=', &
                    trim(this%restart_file_name)
         end if
         call cam_pio_closefile(this%restart_file)
      end if

   end subroutine config_close_restart_file

   ! ========================================================================

   subroutine config_reopen_files(this)
      ! On a restart run, reopen this volume's partially written history
      ! file(s) and look up the IDs of the variables already defined on them,
      ! so that subsequent time samples are appended to the same file(s).
      ! This mirrors what config_define_file sets up for a new file and is
      ! the equivalent of the reopen + h_inquire done in CAM's
      ! read_restart_history.
      use pio,           only: pio_write, pio_inq_varid
      use pio,           only: pio_seterrorhandling, PIO_BCAST_ERROR
      use cam_pio_utils, only: cam_pio_openfile, cam_pio_handle_error
      use cam_abortutils, only: check_allocate, endrun
      use cam_logfile,   only: iulog
      use spmd_utils,    only: masterproc
      ! Dummy arguments
      class(hist_file_t), intent(inout) :: this
      ! Local variables
      integer :: split_file_index, field_index, idx
      integer :: ierr, err_handling
      integer :: num_patches
      logical :: open_file
      character(len=max_fldlen) :: fname_tmp
      character(len=cl) :: file_name
      character(len=cl) :: errmsg
      character(len=*), parameter :: subname = 'config_reopen_files: '

      ! Nothing to do if no samples have been written yet, the last file was
      ! filled (a new file will be created on the next write), or this is an
      ! initial-data file.
      if (this%num_samples == 0 .or. mod(this%num_samples, this%max_frames) == 0) then
         return
      end if
      if (this%hfile_type == hfile_type_init_value) then
         return
      end if
      if (.not. allocated(this%file_names)) then
         call endrun(subname//'no file names restored for volume '//trim(this%volume), &
                 file=__FILE__, line=__LINE__)
      end if

      ! v peverwhee - remove when patch output is set up
      num_patches = 1
      ! ^ peverwhee - remove when patch output is set up

      if (.not. allocated(this%file_varids)) then
         allocate(this%file_varids(size(this%field_list), num_patches), stat=ierr, errmsg=errmsg)
         call check_allocate(ierr, subname, 'this%file_varids', &
              file=__FILE__, line=__LINE__-1, errmsg=errmsg)
      end if

      split_files: do split_file_index = 1, max_split_files
         if (split_file_index == instantaneous_file_index) then
            open_file = this%has_instantaneous
         else
            open_file = this%has_accumulated
         end if
         if (.not. open_file) then
            cycle split_files
         end if

         if (masterproc) then
            write(iulog,*) subname//'reopening history file ', &
                 trim(this%file_names(split_file_index)), ' (', this%num_samples, ' samples)'
         end if
         call cam_pio_openfile(this%hist_files(split_file_index), &
              trim(this%file_names(split_file_index)), pio_write)
         call pio_seterrorhandling(this%hist_files(split_file_index), PIO_BCAST_ERROR, &
              oldmethod=err_handling)
         file_name = this%file_names(split_file_index)

         ! Header variables (same set as config_define_header_info and
         ! config_define_additional_header_info)
         ierr = pio_inq_varid(this%hist_files(split_file_index), 'time', this%hist_pio_ids%timeid)
         call cam_pio_handle_error(ierr, subname//'cannot find "time" variable on '//trim(file_name))
         ierr = pio_inq_varid(this%hist_files(split_file_index), 'date', this%hist_pio_ids%dateid)
         call cam_pio_handle_error(ierr, subname//'cannot find "date" variable on '//trim(file_name))
         ierr = pio_inq_varid(this%hist_files(split_file_index), 'datesec', this%hist_pio_ids%datesecid)
         call cam_pio_handle_error(ierr, subname//'cannot find "datesec" variable on '//trim(file_name))
         if (this%hfile_type /= hfile_type_sat_track) then
            ierr = pio_inq_varid(this%hist_files(split_file_index), 'time_bounds', this%hist_pio_ids%tbndid)
            call cam_pio_handle_error(ierr, subname//'cannot find "time_bounds" variable on '//trim(file_name))
            ierr = pio_inq_varid(this%hist_files(split_file_index), 'date_written', this%hist_pio_ids%date_writtenid)
            call cam_pio_handle_error(ierr, subname//'cannot find "date_written" variable on '//trim(file_name))
            ierr = pio_inq_varid(this%hist_files(split_file_index), 'time_written', this%hist_pio_ids%time_writtenid)
            call cam_pio_handle_error(ierr, subname//'cannot find "time_written" variable on '//trim(file_name))
            ierr = pio_inq_varid(this%hist_files(split_file_index), 'ndbase', this%hist_pio_ids%ndbaseid)
            call cam_pio_handle_error(ierr, subname//'cannot find "ndbase" variable on '//trim(file_name))
            ierr = pio_inq_varid(this%hist_files(split_file_index), 'nsbase', this%hist_pio_ids%nsbaseid)
            call cam_pio_handle_error(ierr, subname//'cannot find "nsbase" variable on '//trim(file_name))
            ierr = pio_inq_varid(this%hist_files(split_file_index), 'nbdate', this%hist_pio_ids%nbdateid)
            call cam_pio_handle_error(ierr, subname//'cannot find "nbdate" variable on '//trim(file_name))
            ierr = pio_inq_varid(this%hist_files(split_file_index), 'nbsec', this%hist_pio_ids%nbsecid)
            call cam_pio_handle_error(ierr, subname//'cannot find "nbsec" variable on '//trim(file_name))
            ierr = pio_inq_varid(this%hist_files(split_file_index), 'mdt', this%hist_pio_ids%mdtid)
            call cam_pio_handle_error(ierr, subname//'cannot find "mdt" variable on '//trim(file_name))
            ! Instantaneous-only header variables
            ! (config_define_instantaneous_header_info)
            if (split_file_index == instantaneous_file_index) then
               ierr = pio_inq_varid(this%hist_files(split_file_index), 'ndcur', this%hist_pio_ids%ndcurid)
               call cam_pio_handle_error(ierr, subname//'cannot find "ndcur" variable on '//trim(file_name))
               ierr = pio_inq_varid(this%hist_files(split_file_index), 'nscur', this%hist_pio_ids%nscurid)
               call cam_pio_handle_error(ierr, subname//'cannot find "nscur" variable on '//trim(file_name))
               ierr = pio_inq_varid(this%hist_files(split_file_index), 'nsteph', this%hist_pio_ids%nstephid)
               call cam_pio_handle_error(ierr, subname//'cannot find "nsteph" variable on '//trim(file_name))
            end if
         end if

         ! Field variables (same selection as config_define_fields)
         fields: do field_index = 1, size(this%field_list)
            if (split_file_index == accumulated_file_index) then
               if (this%field_list(field_index)%accumulate_type() == 'lst') then
                  cycle fields
               end if
            else
               if (this%field_list(field_index)%accumulate_type() /= 'lst') then
                  cycle fields
               end if
            end if
            fname_tmp = strip_suffix(this%field_list(field_index)%diag_name())
            do idx = 1, num_patches
               ! peverwhee - TODO: enable patch output
               ierr = pio_inq_varid(this%hist_files(split_file_index), trim(fname_tmp), &
                    this%file_varids(field_index, idx))
               call cam_pio_handle_error(ierr, subname//'cannot find "'//trim(fname_tmp)// &
                    '" variable on '//trim(file_name))
            end do
         end do fields

         call pio_seterrorhandling(this%hist_files(split_file_index), err_handling)
      end do split_files

      this%files_open = .true.

   end subroutine config_reopen_files

   ! ========================================================================

   subroutine config_read_rh_file(this, rh_file_path)
      ! Restore each accumulated field's buffer, sample counts, and (for
      ! 'var' fields) variance buffer from a restart history (.rhX.) file.
      !
      ! The data are read as distributed arrays using the same decomposition,
      ! array dims, and file dims used to write them (config_write_field and
      ! config_write_restart_fields), so each task gets its own columns.
      use cam_pio_utils,    only: cam_pio_openfile, cam_pio_closefile
      use cam_pio_utils,    only: cam_pio_handle_error
      use cam_grid_support, only: cam_grid_read_dist_array
      use pio,              only: pio_nowrite, pio_inq_varid
      use pio,              only: pio_seterrorhandling, PIO_BCAST_ERROR
      use hist_api,         only: hist_field_set_buffer, hist_field_set_samples
      use hist_api,         only: hist_field_set_var_buffer
      use cam_abortutils,   only: endrun, check_allocate
      use hist_msg_handler, only: hist_log_messages
      use string_utils,     only: stringify
      use cam_logfile,      only: iulog
      ! Dummy arguments
      class(hist_file_t), intent(inout) :: this
      character(len=*),      intent(in) :: rh_file_path
      ! Local variables
      integer :: ierr, err_handling
      type(var_desc_t)  :: vdesc
      type(file_desc_t) :: rh_file
      real(r8), allocatable :: tmpvar2d(:,:)
      real(r8), allocatable :: tmpvar3d(:,:,:)
      integer,  allocatable :: num_samples(:,:)
      integer,  allocatable :: field_shape(:)
      integer,  allocatable :: beg_dims(:)
      integer,  allocatable :: end_dims(:)
      integer,  allocatable :: dim_sizes(:)
      integer :: field_index, idx, frank, field_decomp, ncol_local
      character(len=max_fldlen) :: fname
      character(len=cl) :: errmsg
      type(hist_log_messages) :: errors
      character(len=*), parameter :: subname = 'config_read_rh_file: '

      ! Open the .rhX. file
      call cam_pio_openfile(rh_file, rh_file_path, pio_nowrite)
      call pio_seterrorhandling(rh_file, PIO_BCAST_ERROR, oldmethod=err_handling)

      do field_index = 1, size(this%field_list)
         ! Instantaneous fields are not written to the restart history file
         ! (see config_write_restart_file), so there is nothing to read.
         if (this%field_list(field_index)%accumulate_type() == 'lst') then
            cycle
         end if
         fname = strip_suffix(this%field_list(field_index)%diag_name())

         ! Local (array) and global (file) shapes, as in config_write_field
         field_shape = this%field_list(field_index)%shape()
         beg_dims = this%field_list(field_index)%beg_dims()
         end_dims = this%field_list(field_index)%end_dims()
         frank = size(field_shape)
         allocate(dim_sizes(size(beg_dims)), stat=ierr, errmsg=errmsg)
         call check_allocate(ierr, subname, 'dim_sizes', file=__FILE__, line=__LINE__-1, errmsg=errmsg)
         do idx = 1, size(beg_dims)
            dim_sizes(idx) = end_dims(idx) - beg_dims(idx) + 1
         end do
         ncol_local = dim_sizes(1)
         field_decomp = this%field_list(field_index)%decomp()

         ! Accumulation buffer
         ierr = pio_inq_varid(rh_file, trim(fname), vdesc)
         call cam_pio_handle_error(ierr, subname//'cannot find "'//trim(fname)//'" on "'//trim(rh_file_path)//'"')
         if (frank == 1) then
            ! There is no 1-D distributed read; read through a (n,1) array
            ! with the same decomposition used for the 1-D write.
            allocate(tmpvar2d(ncol_local, 1), stat=ierr, errmsg=errmsg)
            call check_allocate(ierr, subname, 'tmpvar2d', file=__FILE__, line=__LINE__-1, errmsg=errmsg)
            call cam_grid_read_dist_array(rh_file, field_decomp, [ncol_local], field_shape, tmpvar2d, vdesc)
            call hist_field_set_buffer(this%field_list(field_index), tmpvar2d(:,1), logger=errors)
         else if (frank == 2) then
            allocate(tmpvar2d(ncol_local, field_shape(2)), stat=ierr, errmsg=errmsg)
            call check_allocate(ierr, subname, 'tmpvar2d', file=__FILE__, line=__LINE__-1, errmsg=errmsg)
            call cam_grid_read_dist_array(rh_file, field_decomp, dim_sizes(1:frank), field_shape, tmpvar2d, vdesc)
            call hist_field_set_buffer(this%field_list(field_index), tmpvar2d, logger=errors)
         else if (frank == 3) then
            allocate(tmpvar3d(ncol_local, field_shape(2), field_shape(3)), stat=ierr, errmsg=errmsg)
            call check_allocate(ierr, subname, 'tmpvar3d', file=__FILE__, line=__LINE__-1, errmsg=errmsg)
            call cam_grid_read_dist_array(rh_file, field_decomp, dim_sizes(1:frank), field_shape, tmpvar3d, vdesc)
            call hist_field_set_buffer(this%field_list(field_index), tmpvar3d, logger=errors)
            deallocate(tmpvar3d)
         else
            call endrun(subname//'unsupported rank "'//trim(stringify([frank]))//'" for restart field "'//trim(fname)//'"', &
                    file=__FILE__, line=__LINE__)
         end if
         if (errors%num_errors() > 0) then
            call errors%output(iulog)
            write(errmsg, *) subname, 'ERROR restoring buffer for field "', trim(fname), '"'
            call endrun(errmsg)
         end if

         ! Number of samples (per column), as in config_write_restart_fields
         ierr = pio_inq_varid(rh_file, trim(fname)//'_nacs', vdesc)
         call cam_pio_handle_error(ierr, subname//'cannot find "'//trim(fname)//'_nacs" on "'//trim(rh_file_path)//'"')
         allocate(num_samples(ncol_local, 1), stat=ierr, errmsg=errmsg)
         call check_allocate(ierr, subname, 'num_samples', file=__FILE__, line=__LINE__-1, errmsg=errmsg)
         call cam_grid_read_dist_array(rh_file, field_decomp, [ncol_local], [field_shape(1)], num_samples, vdesc)
         call hist_field_set_samples(this%field_list(field_index), num_samples(:,1))
         deallocate(num_samples)

         ! Variance buffer for standard-deviation ('var') fields
         if (this%field_list(field_index)%accumulate_type() == 'var') then
            ierr = pio_inq_varid(rh_file, trim(fname)//'_var_buffer', vdesc)
            call cam_pio_handle_error(ierr, subname//'cannot find "'//trim(fname)//'_var_buffer" on '// &
                    trim(rh_file_path))
            if (frank == 1) then
               call cam_grid_read_dist_array(rh_file, field_decomp, [ncol_local], [field_shape(1)], &
                       tmpvar2d, vdesc)
               call hist_field_set_var_buffer(this%field_list(field_index), tmpvar2d(:,1), logger=errors)
            else if (frank == 2) then
               call cam_grid_read_dist_array(rh_file, field_decomp, dim_sizes(1:frank), field_shape, &
                       tmpvar2d, vdesc)
               call hist_field_set_var_buffer(this%field_list(field_index), tmpvar2d, logger=errors)
            else
               allocate(tmpvar3d(ncol_local, field_shape(2), field_shape(3)), stat=ierr, errmsg=errmsg)
               call check_allocate(ierr, subname, 'tmpvar3d', file=__FILE__, line=__LINE__-1, errmsg=errmsg)
               call cam_grid_read_dist_array(rh_file, field_decomp, dim_sizes(1:frank), field_shape, &
                       tmpvar3d, vdesc)
               call hist_field_set_var_buffer(this%field_list(field_index), tmpvar3d, logger=errors)
               deallocate(tmpvar3d)
            end if
            if (errors%num_errors() > 0) then
               call errors%output(iulog)
               write(errmsg, *) subname, 'ERROR restoring variance buffer for field "', trim(fname), '"'
               call endrun(errmsg)
            end if
         end if

         if (allocated(tmpvar2d)) then
            deallocate(tmpvar2d)
         end if
         deallocate(dim_sizes)
      end do

      call pio_seterrorhandling(rh_file, err_handling)
      call cam_pio_closefile(rh_file)

   end subroutine config_read_rh_file

   ! ========================================================================

   subroutine config_clear_buffers(this)
      use hist_msg_handler,    only: hist_log_messages
      use spmd_utils,          only: masterproc
      use cam_logfile,         only: iulog
      ! Dummy arguments
      class(hist_file_t), intent(inout) :: this
      ! Local variables
      integer :: field_idx
      type(hist_log_messages) :: errors

      do field_idx = 1, size(this%field_list)
         call this%field_list(field_idx)%clear_buffers(logger=errors)
         if (masterproc) then
            call errors%output(iulog)
         end if
      end do

   end subroutine config_clear_buffers

   ! ========================================================================

   subroutine config_reset_samples(this)

      class(hist_file_t), intent(inout) :: this

      this%num_samples = 0

   end subroutine config_reset_samples

! ========================================================================

   pure function count_array(arr_in) result(arr_count)
      ! Dummy arguments
      character(len=*), intent(in) :: arr_in(:)
      integer                      :: arr_count
      ! Local variable
      integer :: index

      arr_count = 0
      do index = 1, size(arr_in)
         if (len_trim(arr_in(index)) > 0) then
            arr_count = arr_count + 1
         else
            exit
         end if
      end do
   end function count_array

   ! ========================================================================

   subroutine read_namelist_entry(unitn, hfile_config, hist_inst_fields,      &
        hist_avg_fields, hist_min_fields, hist_max_fields, hist_var_fields,   &
        num_fields)
      use mpi,            only: MPI_CHARACTER, MPI_INTEGER, MPI_LOGICAL
      use string_utils,   only: stringify
      use spmd_utils,     only: masterproc, masterprocid, mpicom
      use shr_nl_mod,     only: shr_nl_find_group_name
      use cam_abortutils, only: endrun
      use shr_kind_mod,   only: CM => shr_kind_cm
      use, intrinsic :: ISO_FORTRAN_ENV, only: REAL32
      ! Read a history file configuration from <unitn> and process it into
      ! <hfile_config>.
      ! <hist_inst_fields>, <avg_fields>, <min_fields>, <max_fields>, & <var_fields>
      !    are provided to ensure enough room to read all namelist field entries.
      ! This routine assumes that <unitn> is positioned at the beginning of
      !    a history file configuration namelist entry
      ! Dummy arguments
      integer,           intent(inout) :: unitn
      type(hist_file_t), intent(inout) :: hfile_config
      character(len=max_fldlen), allocatable, intent(inout) :: hist_inst_fields(:)
      character(len=max_fldlen), allocatable, intent(inout) :: hist_avg_fields(:)
      character(len=max_fldlen), allocatable, intent(inout) :: hist_min_fields(:)
      character(len=max_fldlen), allocatable, intent(inout) :: hist_max_fields(:)
      character(len=max_fldlen), allocatable, intent(inout) :: hist_var_fields(:)
      integer,           intent(out)   :: num_fields
      ! Local variables (namelist)
      character(len=vlen) :: hist_volume
      character(len=vlen) :: hist_precision
      integer             :: hist_max_frames
      character(len=flen) :: hist_output_frequency
      logical             :: hist_collect_patch_output
      character(len=flen) :: hist_file_type
      character(len=cl)   :: hist_filename_spec
      logical             :: hist_write_nstep0
      ! Local variables (other)
      integer             :: ierr
      character(len=cm)   :: errmsg
      integer             :: num_fields_inst
      integer             :: num_fields_avg
      integer             :: num_fields_min
      integer             :: num_fields_max
      integer             :: num_fields_var
      integer             :: file_type
      integer             :: rl_kind
      ! XXgoldyXX: Add patch information
      logical             :: hist_interp_out
      integer             :: hist_interp_nlat
      integer             :: hist_interp_nlon
      character(len=flen) :: hist_interp_grid
      character(len=flen) :: hist_interp_type
      character(len=*), parameter :: subname = 'hist:read_namelist_entry: '

      namelist /hist_file_config_nl/ hist_inst_fields, hist_avg_fields,       &
           hist_min_fields, hist_max_fields, hist_var_fields, hist_volume,    &
           hist_precision, hist_max_frames, hist_output_frequency,            &
           hist_file_type, hist_collect_patch_output,                         &
           hist_interp_out, hist_interp_nlat, hist_interp_nlon,               &
           hist_interp_grid, hist_interp_type, hist_filename_spec,            &
           hist_write_nstep0

      ! Initialize namelist entries to default values
      hist_inst_fields(:) = ''
      hist_avg_fields(:) = ''
      hist_min_fields(:) = ''
      hist_max_fields(:) = ''
      hist_var_fields(:) = ''
      hist_volume = UNSET_C
      hist_precision = UNSET_C
      hist_max_frames = UNSET_I
      hist_output_frequency = UNSET_C
      hist_collect_patch_output = .true.
      hist_file_type = UNSET_C
      hist_interp_out = .false.
      hist_interp_nlat = 0
      hist_interp_nlon = 0
      hist_interp_grid = UNSET_C
      hist_interp_type = UNSET_C
      file_type = hfile_type_default
      hist_filename_spec = UNSET_C
      hist_write_nstep0 = .false.

      ! Read namelist entry
      if (masterproc) then
         read(unitn, hist_file_config_nl, iostat=ierr, iomsg=errmsg)
         if (ierr /= 0) then
            call endrun(subname//'ERROR '//trim(errmsg)//' (code= '//trim(stringify([ierr]))// &
                 ') reading namelist', file=__FILE__, line=__LINE__)
         end if
         ! Translate <file_type>
         select case(trim(hist_file_type))
         case(UNSET_C, 'history')
            file_type = hfile_type_history
         case('initial_value')
            file_type = hfile_type_init_value
         case('restart')
            file_type = hfile_type_restart
         case('satellite')
            file_type = hfile_type_sat_track
         case default
            call endrun(subname//'ERROR, Invalid history file type, "'//      &
                 trim(hist_file_type)//'"', file=__FILE__, line=__LINE__)
         end select
         ! Translate precision into rl_kind
         rl_kind = UNSET_I
         select case(trim(hist_precision))
         case('REAL32')
            rl_kind = REAL32
         case('REAL64')
            rl_kind = REAL64
         case default
            call endrun(subname//'ERROR, Invalid precision, "'//              &
                 trim(hist_precision)//'"', file=__FILE__, line=__LINE__)
         end select
         num_fields_inst = count_array(hist_inst_fields)
         num_fields_avg = count_array(hist_avg_fields)
         num_fields_min = count_array(hist_min_fields)
         num_fields_max = count_array(hist_max_fields)
         num_fields_var = count_array(hist_var_fields)
      end if
      call MPI_Bcast(num_fields_inst, 1, MPI_INTEGER, masterprocid, mpicom, ierr)
      call MPI_Bcast(num_fields_avg, 1, MPI_INTEGER, masterprocid, mpicom, ierr)
      call MPI_Bcast(num_fields_min, 1, MPI_INTEGER, masterprocid, mpicom, ierr)
      call MPI_Bcast(num_fields_max, 1, MPI_INTEGER, masterprocid, mpicom, ierr)
      call MPI_Bcast(num_fields_var, 1, MPI_INTEGER, masterprocid, mpicom, ierr)
      ! Broadcast namelist data
      if (num_fields_inst > 0) then
         call MPI_Bcast(hist_inst_fields(:), max_fldlen*num_fields_inst, MPI_CHARACTER,       &
              masterprocid, mpicom, ierr)
      end if
      if (num_fields_avg > 0) then
         call MPI_Bcast(hist_avg_fields(:), max_fldlen*num_fields_avg, MPI_CHARACTER,        &
              masterprocid, mpicom, ierr)
      end if
      if (num_fields_min > 0) then
         call MPI_Bcast(hist_min_fields(:), max_fldlen*num_fields_min, MPI_CHARACTER,        &
              masterprocid, mpicom, ierr)
      end if
      if (num_fields_max > 0) then
         call MPI_Bcast(hist_max_fields(:), max_fldlen*num_fields_max, MPI_CHARACTER,        &
              masterprocid, mpicom, ierr)
      end if
      if (num_fields_var > 0) then
         call MPI_Bcast(hist_var_fields(:), max_fldlen*num_fields_var, MPI_CHARACTER,        &
              masterprocid, mpicom, ierr)
      end if
      call MPI_Bcast(hist_volume, vlen, MPI_CHARACTER, masterprocid,          &
           mpicom, ierr)

      call MPI_Bcast(rl_kind, 1, MPI_INTEGER, masterprocid, mpicom, ierr)
      call MPI_Bcast(hist_max_frames, 1, MPI_INTEGER, masterprocid,           &
           mpicom, ierr)
      call MPI_Bcast(hist_output_frequency, flen, MPI_CHARACTER,              &
           masterprocid, mpicom, ierr)
      call MPI_Bcast(hist_collect_patch_output, 1, MPI_LOGICAL,               &
           masterprocid, mpicom, ierr)
      call MPI_Bcast(hist_write_nstep0, 1, MPI_LOGICAL,                       &
           masterprocid, mpicom, ierr)
      call MPI_Bcast(file_type, 1, MPI_INTEGER, masterprocid, mpicom, ierr)
      call MPI_Bcast(hist_interp_grid, flen, MPI_CHARACTER,                   &
           masterprocid, mpicom, ierr)
      call MPI_Bcast(hist_interp_type, flen, MPI_CHARACTER,                   &
           masterprocid, mpicom, ierr)
      call MPI_Bcast(hist_interp_out, 1, MPI_LOGICAL, masterprocid,           &
           mpicom, ierr)
      call MPI_Bcast(hist_interp_nlat, 1, MPI_INTEGER, masterprocid,          &
           mpicom, ierr)
      call MPI_Bcast(hist_interp_nlon, 1, MPI_INTEGER, masterprocid,          &
           mpicom, ierr)
      call MPI_Bcast(hist_filename_spec, CL, MPI_CHARACTER,                   &
           masterprocid, mpicom, ierr)
      ! Configure the history file
      call hfile_config%configure(hist_volume, rl_kind, hist_max_frames,      &
           hist_output_frequency, file_type, hist_filename_spec,              &
           hist_collect_patch_output, hist_inst_fields, hist_avg_fields,      &
           hist_min_fields, hist_max_fields, hist_var_fields,                 &
           hist_write_nstep0, interp_out=hist_interp_out,  &
           interp_nlat=hist_interp_nlat, interp_nlon=hist_interp_nlon,        &
           interp_grid=hist_interp_grid, interp_type=hist_interp_type)
      call hfile_config%print_config()
      num_fields = num_fields_inst + num_fields_avg + num_fields_min + &
              num_fields_max + num_fields_var

   end subroutine read_namelist_entry

   ! ========================================================================

   subroutine allocate_field_arrays(unitn, hist_inst_fields,                  &
        hist_avg_fields, hist_min_fields, hist_max_fields, hist_var_fields)
      use mpi,            only: MPI_INTEGER
      use shr_nl_mod,     only: shr_nl_find_group_name
      use cam_logfile,    only: iulog
      use spmd_utils,     only: mpicom, masterproc, masterprocid
      use cam_abortutils, only: check_allocate, endrun
      use shr_kind_mod,   only: CM => shr_kind_cm
      ! Read the maximum sizes of field arrays from namelist file and allocate
      !  field arrays
      ! Dummy arguments
      integer,                   intent(inout)            :: unitn
      character(len=max_fldlen), intent(out), allocatable :: hist_inst_fields(:)
      character(len=max_fldlen), intent(out), allocatable :: hist_avg_fields(:)
      character(len=max_fldlen), intent(out), allocatable :: hist_min_fields(:)
      character(len=max_fldlen), intent(out), allocatable :: hist_max_fields(:)
      character(len=max_fldlen), intent(out), allocatable :: hist_var_fields(:)
      ! Local variables
      integer                     :: ierr
      integer                     :: hist_num_inst_fields
      integer                     :: hist_num_avg_fields
      integer                     :: hist_num_min_fields
      integer                     :: hist_num_max_fields
      integer                     :: hist_num_var_fields
      character(len=cm)           :: errmsg
      character(len=cm)           :: io_errmsg
      character(len=*), parameter :: subname = 'allocate_field_arrays'

      namelist /hist_config_arrays_nl/ hist_num_inst_fields,                  &
           hist_num_avg_fields, hist_num_min_fields, hist_num_max_fields,     &
           hist_num_var_fields

      ! Initialize data
      hist_num_inst_fields = 0
      hist_num_avg_fields = 0
      hist_num_min_fields = 0
      hist_num_max_fields = 0
      hist_num_var_fields = 0
      if (allocated(hist_inst_fields)) then
         deallocate(hist_inst_fields)
      end if
      if (allocated(hist_avg_fields)) then
         deallocate(hist_avg_fields)
      end if
      if (allocated(hist_min_fields)) then
         deallocate(hist_min_fields)
      end if
      if (allocated(hist_max_fields)) then
         deallocate(hist_max_fields)
      end if
      if (allocated(hist_var_fields)) then
         deallocate(hist_var_fields)
      end if
      if (masterproc) then
         rewind(unitn)
         call shr_nl_find_group_name(unitn, 'hist_config_arrays_nl', ierr)
         if (ierr == 0) then
            read(unitn, hist_config_arrays_nl, iostat=ierr, iomsg=io_errmsg)
            if (ierr /= 0) then
               write(errmsg, '(2a,i0,4a)') subname, ': ERROR ', ierr,          &
                    ' reading namelist, hist_config_arrays_nl',                &
                    ' (error message= "', trim(io_errmsg), '")'
               call endrun(trim(errmsg))
            end if
         else
            write(iulog, *) subname, ': WARNING, no hist_config_arrays_nl ',  &
                 'namelist found'
         end if
      end if
      ! Broadcast data
      call MPI_Bcast(hist_num_inst_fields, 1, MPI_INTEGER, masterprocid,      &
           mpicom, ierr)
      call MPI_Bcast(hist_num_avg_fields,  1, MPI_INTEGER, masterprocid,      &
           mpicom, ierr)
      call MPI_Bcast(hist_num_min_fields,  1, MPI_INTEGER, masterprocid,      &
           mpicom, ierr)
      call MPI_Bcast(hist_num_max_fields,  1, MPI_INTEGER, masterprocid,      &
           mpicom, ierr)
      call MPI_Bcast(hist_num_var_fields,  1, MPI_INTEGER, masterprocid,      &
           mpicom, ierr)
      ! Allocate arrays
      allocate(hist_inst_fields(hist_num_inst_fields), stat=ierr, errmsg=errmsg)
      call check_allocate(ierr, subname, 'hist_inst_fields',                  &
           file=__FILE__, line=__LINE__-1)
      allocate(hist_avg_fields(hist_num_avg_fields), stat=ierr, errmsg=errmsg)
      call check_allocate(ierr, subname, 'hist_avg_fields',                   &
           file=__FILE__, line=__LINE__-1)
      allocate(hist_min_fields(hist_num_min_fields), stat=ierr, errmsg=errmsg)
      call check_allocate(ierr, subname, 'hist_min_fields',                   &
           file=__FILE__, line=__LINE__-1)
      allocate(hist_max_fields(hist_num_max_fields), stat=ierr, errmsg=errmsg)
      call check_allocate(ierr, subname, 'hist_max_fields',                   &
           file=__FILE__, line=__LINE__-1)
      allocate(hist_var_fields(hist_num_var_fields), stat=ierr, errmsg=errmsg)
      call check_allocate(ierr, subname, 'hist_var_fields',                   &
           file=__FILE__, line=__LINE__-1)

   end subroutine allocate_field_arrays

   ! ========================================================================

   subroutine hist_read_namelist_config(filename, config_arr, max_fields)
      use mpi,            only: MPI_CHARACTER, MPI_INTEGER
      use shr_kind_mod,   only: max_str =>shr_kind_cxx, cm => shr_kind_cm
      use shr_nl_mod,     only: shr_nl_find_group_name
      use spmd_utils,     only: masterproc, masterprocid, mpicom
      use cam_abortutils, only: check_allocate, endrun, safe_endrun
      ! Read all the history configuration namelist groups from  <filename>
      !    and return an array of config objects
      ! Note: File operations are done on the root task with results
      !       broadcast to other tasks.

      ! Dummy arguments
      character(len=*), intent(in) :: filename
      type(hist_file_t), allocatable, intent(inout) :: config_arr(:)
      integer, intent(out) :: max_fields
      ! Local variables
      integer                                :: unitn
      integer                                :: read_status
      integer                                :: ierr
      integer                                :: line_num
      integer                                :: lindex
      integer                                :: num_configs
      integer                                :: num_fields
      logical                                :: filefound
      character(len=max_fldlen), allocatable :: hist_inst_fields(:)
      character(len=max_fldlen), allocatable :: hist_avg_fields(:)
      character(len=max_fldlen), allocatable :: hist_min_fields(:)
      character(len=max_fldlen), allocatable :: hist_max_fields(:)
      character(len=max_fldlen), allocatable :: hist_var_fields(:)
      character(len=max_str)                 :: config_line
      character(len=cm)                      :: errmsg
      character(len=cm)                      :: io_errmsg
      character(len=*),          parameter   :: subname = 'read_config_file'

      ! Variables for reading a namelist entry
      unitn = -1 ! Prevent reads on error or wrong tasks
      ierr = 0
      max_fields = 0

      errmsg = ''
      if (masterproc) then
         inquire(file=trim(filename), exist=filefound)
         if (.not. filefound) then
            write(config_line, *)                                             &
                 ': ERROR: could not find history config file "',               &
                 trim(filename), '"'
            call endrun(subname//trim(config_line))
         else
            open(newunit=unitn, file=trim(filename), action='read', status='old', &
                    iostat=ierr, iomsg=io_errmsg)
            if (ierr /= 0) then
               write(errmsg, '(a,i0,4a)') ': Error ', ierr, ' opening ',      &
                     trim(filename), ' message: ', trim(io_errmsg)
               call safe_endrun(errmsg)
            end if
            line_num = 0
         end if
      end if
      ! First, count up the number of history configs in this file
      num_configs = 0
      line_num = 0
      if (masterproc .and. filefound) then
         do
            ! Look for an instance of the history configure group
            call shr_nl_find_group_name(unitn, hist_nl_group_name, read_status)
            if (read_status == 0) then
               ! We found a history config, count it
               num_configs = num_configs + 1
               ! shr_nl_find_group_name leaves the file pointer at the beginning
               !      of the namelist, move past for the next search
               read(unitn, '(a)', iostat=read_status, iomsg=io_errmsg) config_line
               ! Check that the read did not cause trouble
               if (read_status > 0) then
                  write(errmsg, '(a,i0,5a)') ': Error (', read_status,        &
                       ' - "', trim(io_errmsg), '") from "', trim(filename), '"'
                  close(unitn)
                  call endrun(subname//trim(errmsg))
               else if (read_status < 0) then
                  ! We reached the end of the file, just quit
                  exit
               end if ! No else, we just look for the next group
            else
               ! We are done with this file
               exit
            end if
         end do
      end if
      ! All tasks allocate the history config file objects
      call MPI_bcast(num_configs, 1, MPI_INTEGER, masterprocid, mpicom, ierr)
      allocate(config_arr(num_configs), stat=ierr, errmsg=errmsg)
      call check_allocate(ierr, subname, 'config_arr', file=__FILE__, line=__LINE__-1, errmsg=errmsg)
      ! Allocate the config field name arrays
      call allocate_field_arrays(unitn, hist_inst_fields, hist_avg_fields,    &
           hist_min_fields, hist_max_fields, hist_var_fields)
      ! Now, step through each config file namelist entry, read, and process
      if (masterproc) then
         ! Start from beginning of file
         rewind(unit=unitn)
      end if
      do lindex = 1, num_configs
         if (masterproc) then
            ! Look for an instance of the history configure group
            call shr_nl_find_group_name(unitn, hist_nl_group_name, read_status)
            if (read_status /= 0) then
               write(errmsg, '(2a,i0,3a)') subname,                           &
                    ': ERROR finding history config namelist #', lindex,      &
                    ' in "', trim(filename), '"'
               close(unitn)
               call endrun(trim(errmsg))
            end if
         end if
         call read_namelist_entry(unitn, config_arr(lindex),                  &
              hist_inst_fields, hist_avg_fields, hist_min_fields,             &
              hist_max_fields, hist_var_fields, num_fields)
         if (num_fields > max_fields) then
            max_fields = num_fields
         end if
      end do
      !
      ! Cleanup
      !
      ! Close unitn if it is still open
      inquire(unit=unitn, opened=filefound, iostat=ierr, iomsg=errmsg)
      if ((ierr == 0) .and. filefound) then
         close(unitn)
      end if
      if (allocated(hist_inst_fields)) then
         deallocate(hist_inst_fields)
      end if
      if (allocated(hist_avg_fields)) then
         deallocate(hist_avg_fields)
      end if
      if (allocated(hist_min_fields)) then
         deallocate(hist_min_fields)
      end if
      if (allocated(hist_max_fields)) then
         deallocate(hist_max_fields)
      end if
      if (allocated(hist_var_fields)) then
         deallocate(hist_var_fields)
      end if
   end subroutine hist_read_namelist_config

   pure function strip_suffix(name) result(stripped)
      use cam_history_support, only: fieldname_len
      !
      !----------------------------------------------------------
      !
      ! Purpose:  Strip "&IC" suffix from fieldnames if it exists
      !
      !----------------------------------------------------------
      !
      ! Arguments
      !
      character(len=*), intent(in) :: name
      character(len=max_fldlen)    :: stripped
      !
      ! Local workspace
      !
      integer :: n
      !
      !-----------------------------------------------------------------------
      !
      stripped = ' '

      do n = 1,fieldname_len
         stripped(n:n) = name(n:n)
         if(name(n+1:n+1) == ' ') return
         if(name(n+1:n+fieldname_suffix_len) == fieldname_suffix) return
      end do

      stripped(fieldname_len+1:max_fldlen) = name(fieldname_len+1:max_fldlen)

  end function strip_suffix

  !#######################################################################

end module cam_hist_file
