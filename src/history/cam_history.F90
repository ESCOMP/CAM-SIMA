module cam_history
   !----------------------------------------------------------------------------
   !
   ! The cam_history module provides the user interface for CAM's history
   !   output capabilities.
   !
   ! It maintains the list of possible fields and provides interfaces
   !   to cam_hist_file hist_file_t object
   !
   !-----------------------------------------------------------------------

   use shr_kind_mod,         only: cl=>SHR_KIND_CL, r8=>SHR_KIND_R8
   use cam_hist_file,        only: hist_file_t
   use hist_field,           only: hist_field_info_t
   use hist_hash_table,      only: hist_hash_table_t
   use cam_history_support,  only: max_string_len

   implicit none
   private

   character(len=cl) :: model_doi_url = '' ! Model DOI
   character(len=cl) :: caseid = ''        ! case ID
   character(len=cl) :: ctitle = ''        ! case title
   character(len=32) :: logname            ! user name
   character(len=32) :: host               ! host name

   ! Core functions
   public :: history_readnl         ! Namelist reader for CAM history
   public :: history_write_files    ! Write files out
   public :: history_init_files     ! Initialization
   public :: history_add_field      ! Write to list of possible history fields for this run
   public :: history_out_field      ! Accumulate field if its in use by one or more tapes
   public :: history_wrap_up        ! Process history files at end of timestep or run
   public :: init_restart_history   ! Initialize history fields on restart file, if necessary
   public :: write_restart_history  ! Write restart files, if necessary
   public :: read_restart_history   ! Read restart files, if necessary
   public :: overwrite_history

   ! Helper functions
   public :: is_history_field_active ! Check if a field is active on any history file

   interface history_out_field
      module procedure history_out_field_1d
      module procedure history_out_field_2d
      module procedure history_out_field_3d
   end interface history_out_field

   interface history_add_field
      module procedure history_add_field_1d
      module procedure history_add_field_nd
   end interface history_add_field

   ! Private data
   type(hist_file_t), allocatable   :: hist_configs(:)
   type(hist_field_info_t), pointer :: possible_field_list_head
   type(hist_hash_table_t)          :: possible_field_list
   integer                          :: num_possible_fields
   logical,           allocatable   :: just_written(:)
   integer                          :: max_num_fields
   ! Restart info
   integer, allocatable :: num_frames(:)
   logical, allocatable :: has_rh(:)
   character(len=max_string_len), allocatable :: current_files(:,:)
   character(len=max_string_len), allocatable :: rh_file_paths(:)
   real(r8), allocatable :: beg_times(:)
   integer, allocatable :: last_months_written(:)
   integer, allocatable :: last_years_written(:)

contains

   subroutine history_readnl(nlfile)
      !-----------------------------------------------------------------------
      !
      ! Purpose: Read in history namelist and set hist_configs
      !
      !-----------------------------------------------------------------------
      use cam_hist_file,  only: hist_read_namelist_config
      use cam_abortutils, only: endrun
      use shr_kind_mod,   only: cx=>shr_kind_cx

      ! Dummy argument
      character(len=*), intent(in) :: nlfile ! path of namelist input file
      integer :: ierr
      character(len=cl) :: alloc_errmsg
      character(len=cx) :: errmsg

      ! Read in CAM history configuration
      call hist_read_namelist_config(nlfile, hist_configs, max_num_fields)
      allocate(just_written(size(hist_configs)), stat=ierr, errmsg=alloc_errmsg)
      if (ierr /= 0) then
         write(errmsg,*) 'history_readnl: failed to allocate just_written; errmsg = ', trim(alloc_errmsg)
         call endrun(errmsg)
      end if
      just_written = .false.

   end subroutine history_readnl

   !===========================================================================

   subroutine history_write_files()
      !-----------------------------------------------------------------------
      !
      ! Purpose: Check if it's time to write any files and Write any active
      !          fields to those files
      !
      !-----------------------------------------------------------------------
      use time_manager,     only: get_curr_date, get_nstep
      use time_manager,     only: get_step_size
      use cam_grid_support, only: max_split_files
      use cam_logfile,      only: iulog
      use cam_abortutils,   only: endrun
      use spmd_utils,       only: masterproc
      use shr_kind_mod,     only: r8 => shr_kind_r8
      character(len=cl) :: file_names(max_split_files)
      character(len=cl) :: prev_file_names(max_split_files)
      integer           :: yr, mon, day
      integer           :: nstep, dtime, nstep_freq
      integer           :: ncsec
      integer           :: num_samples
      integer           :: file_idx, prev_file_idx, idx
      integer           :: out_frq_mult
      integer           :: last_month_written
      integer           :: last_year_written
      character(len=8)  :: out_frq_type
      logical           :: write_history, write_nstep0
      character(len=cl) :: filename_spec, prev_filename_spec
      integer           :: mon_adj ! Current month, shifted by 12 across a year boundary

      ! Get nstep
      nstep = get_nstep()

      ! Get timestep size (in seconds)
      dtime = get_step_size()

      ! Get current time
      call get_curr_date(yr, mon, day, ncsec)

      just_written = .false.

      ! Loop over history volumes
      do file_idx = 1, size(hist_configs)
         ! Determine if it's time to write!
         write_history = .false.
         call hist_configs(file_idx)%output_freq_separate(out_frq_mult, out_frq_type)
         select case(trim(out_frq_type))
            case('step')
               if (mod(nstep, out_frq_mult) == 0) then
                  write_history = .true.
               end if
            case('second')
               nstep_freq = nint(real(out_frq_mult, r8) / dtime)
               if (mod(nstep, nstep_freq) == 0) then
                  write_history = .true.
               end if
            case('minute')
               nstep_freq = nint((out_frq_mult * 60._r8) / dtime)
               if (mod(nstep, nstep_freq) == 0) then
                  write_history = .true.
               end if
            case('hour')
               nstep_freq = nint((out_frq_mult * 3600._r8) / dtime)
               if (mod(nstep, nstep_freq) == 0) then
                  write_history = .true.
               end if
            case('day')
               nstep_freq = nint((out_frq_mult * 86400._r8) / dtime)
               if (mod(nstep, nstep_freq) == 0) then
                  write_history = .true.
               end if
            case('month')
               ! Determine if it has been out_frq_mult months since the
               !  last write
               ! Use a local copy of the month so that the year-boundary
               !  shift does not leak into later history volumes
               last_month_written = hist_configs(file_idx)%get_last_month_written()
               mon_adj = mon
               if (mon_adj < last_month_written) then
                  mon_adj = mon_adj + 12
               end if
               if ((mon_adj - last_month_written == out_frq_mult) .and. ncsec == 0 .and. day == 1) then
                  write_history = .true.
                  call hist_configs(file_idx)%set_last_month_written(mon)
               end if
            case('year')
               ! Determine if it has been out_frq_mult years since the
               !  last write
               last_year_written = hist_configs(file_idx)%get_last_year_written()
               if ((yr - last_year_written == out_frq_mult) .and. ncsec == 0 .and. day == 1 .and. &
                  mon == 1) then
                  write_history = .true.
                  call hist_configs(file_idx)%set_last_year_written(yr)
               end if
         end select
         write_nstep0 = hist_configs(file_idx)%do_write_nstep0()
         if (nstep == 0) then
            if (write_nstep0) then
               write_history = .true.
            else
               write_history = .false.
               ! Zero out the history buffers so nothing gets accumulated from nstep0
               call hist_configs(file_idx)%clear_buffers()
            end if
         end if
         if (.not. write_history) then
            ! Don't write this volume!
            cycle
         end if
         num_samples = hist_configs(file_idx)%get_num_samples()
         if (mod(num_samples, hist_configs(file_idx)%max_frame()) == 0) then
            ! This is the first write to this file - set up volume
            call hist_configs(file_idx)%set_filenames()
            file_names = hist_configs(file_idx)%get_filenames()
            do prev_file_idx = 1, file_idx - 1
               prev_file_names = hist_configs(prev_file_idx)%filename()
               do idx = 1, max_split_files
                  if (prev_file_names(idx) == file_names(idx)) then
                     filename_spec = hist_configs(file_idx)%get_filename_spec()
                     prev_filename_spec = hist_configs(prev_file_idx)%get_filename_spec()
                     if (masterproc) then
                        write(iulog,*)'history_write_files: New filename same as old file = ', trim(file_names(idx))
                        write(iulog,*)'Is there an error in your filename specifiers?'
                        write(iulog,*)'filename_spec(', file_idx, ') = ', trim(filename_spec)
                        if (prev_file_idx /= file_idx) then
                           write(iulog,*)'filename_spec(', prev_file_idx, ') = ', trim(prev_filename_spec)
                        end if
                     end if
                     call endrun('history_write_files: ERROR - duplicate history file name', file=__FILE__, line=__LINE__)
                  end if
               end do
            end do
            call hist_configs(file_idx)%define_file(logname, host, model_doi_url)
         end if
         call hist_configs(file_idx)%write_time_dependent_variables()
         if (nstep == 0) then
             ! Reset samples if nstep0 was written
             call hist_configs(file_idx)%reset_samples()
         end if
         ! Flag that we've just written this volume
         just_written(file_idx) = .true.
      end do

   end subroutine history_write_files

   !===========================================================================

   subroutine history_init_files(model_doi_url_in, caseid_in, ctitle_in)

      !-----------------------------------------------------------------------
      !
      ! Purpose: Print master field list and initialize history files
      !
      !-----------------------------------------------------------------------
      use shr_sys_mod,      only: shr_sys_getenv
      use time_manager,     only: get_prev_time, get_curr_time, get_curr_date
      use spmd_utils,       only: mpicom, masterprocid, masterproc
      use mpi,              only: mpi_character
      use cam_abortutils,   only: endrun
      use string_utils,     only: stringify
      use cam_logfile,      only: iulog
      !
      !-----------------------------------------------------------------------
      !
      ! Dummy argument
      !
      character(len=cl), intent(in) :: model_doi_url_in
      character(len=cl), intent(in) :: caseid_in
      character(len=cl), intent(in) :: ctitle_in
      !
      ! Local workspace
      !
      integer :: file_idx          ! file, field indices
      integer :: day, sec          ! day and seconds from base date
      integer :: yr, mon, mday, tod ! current date
      integer :: rcode             ! shr_sys_getenv return code
      character(len=*), parameter :: subname = 'history_init_files: '

      !
      ! Save the DOI
      !
      model_doi_url = trim(model_doi_url_in)
      caseid        = caseid_in
      ctitle        = ctitle_in

      ! Print out the list of possible fields
      call print_field_list()

      ! Set up possible field list hash table
      call possible_field_list%initialize(num_possible_fields)
      call set_up_field_list_hash_table()

      !
      ! Get users logname and machine hostname
      !
      if (masterproc) then
         logname = ' '
         call shr_sys_getenv ('LOGNAME', logname, rcode)
         if (rcode == -1) then
            write(iulog,*) subname//'WARNING: user logname has been truncated to '//stringify([len(logname)])//' characters'
         else if (rcode == 1) then
            write(iulog,*) subname//'WARNING: user logname not found; defaulting to empty string'
            logname = ' '
         end if
         host = ' '
         call shr_sys_getenv ('HOST', host, rcode)
         if (rcode == -1) then
            write(iulog,*) subname//'WARNING: machine host name has been truncated to '//stringify([len(host)])//' characters'
         else if (rcode == 1) then
            write(iulog,*) subname//'WARNING: machine host name not found; defaulting to empty string'
            host = ' '
         end if
      end if
      ! PIO requires netcdf attributes have consistant values on all tasks
      call mpi_bcast(logname, len(logname), mpi_character,                    &
           masterprocid, mpicom, rcode)
      call mpi_bcast(host,    len(host),    mpi_character,                    &
           masterprocid, mpicom, rcode)

      call get_curr_time(day, sec)  ! elapased time since reference date

      ! Set up hist fields on each user-specified file
      do file_idx = 1, size(hist_configs)
         ! Set up fields and buffers
         call hist_configs(file_idx)%set_up_fields(possible_field_list, day, sec)
      end do

      ! Initialize the last month and year written to the current date
      ! On restart runs, these are overwritten with the values from the restart file.
      call get_curr_date(yr, mon, mday, tod)
      do file_idx = 1, size(hist_configs)
         call hist_configs(file_idx)%set_last_year_written(yr)
         call hist_configs(file_idx)%set_last_month_written(mon)
      end do

      ! Deallocate the possible field list hash table
      call possible_field_list%deallocate_table()


   end subroutine history_init_files

   !===========================================================================

   subroutine print_field_list()
      !-----------------------------------------------------------------------
      !
      ! Purpose: Print master field list
      !
      !-----------------------------------------------------------------------
      use cam_logfile, only: iulog
      use spmd_utils,  only: masterproc
      ! Local variables
      class(hist_field_info_t), pointer :: field_ptr

      character(len=4) :: avgflag

      field_ptr => possible_field_list_head

      if (masterproc) then
         write(iulog,*) ' '
         write(iulog,*)' ***************** HISTORY FIELD LIST ******************'
         do
            if (associated(field_ptr)) then
               avgflag = field_ptr%accumulate_type()
               if (avgflag == 'lst') then
                  avgflag = 'inst'
               end if
               write(iulog, 9000) trim(field_ptr%diag_name()), &
                  field_ptr%units(), avgflag, &
                  field_ptr%standard_name()
9000           format(a16, 1x, a12, 2x, a3, 2x, a)
               field_ptr => field_ptr%next
            else
               exit
            end if
         end do
         write(iulog,*)' *************** END HISTORY FIELD LIST ****************'
         write(iulog,*) ' '
      end if

   end subroutine print_field_list

!===========================================================================

   subroutine set_up_field_list_hash_table()
      !-----------------------------------------------------------------------
      !
      ! Purpose: Populate field list hash table from linked list
      !
      !-----------------------------------------------------------------------
      ! Local variables
      class(hist_field_info_t), pointer :: field_ptr

      field_ptr => possible_field_list_head

      if (associated(field_ptr)) then
         ! Add to end of field list
         do
            call possible_field_list%add_hash_key(field_ptr)
            if (associated(field_ptr%next)) then
               field_ptr => field_ptr%next
            else
               exit
            end if
         end do
      end if

   end subroutine set_up_field_list_hash_table

!===========================================================================

   subroutine history_add_field_1d(diagnostic_name, standard_name, vdim_name, &
      avgflag, units, gridname, flag_xyfill, fill_value, mixing_ratio, sampled_on_subcycle)
      use cam_history_support, only: get_hist_coord_index, max_chars, horiz_only
      use cam_abortutils,      only: endrun, check_allocate
      use shr_kind_mod,        only: r8 => shr_kind_r8
      !-----------------------------------------------------------------------
      !
      ! Purpose: Add a field to the master field list
      !
      ! Method: Put input arguments of field name, units, number of levels,
      !         averaging flag, and standard name into an entry in the global
      !         field linked list (possible_field_list_head).
      !
      !-----------------------------------------------------------------------

      !
      ! Arguments
      !
      character(len=*), intent(in) :: diagnostic_name ! field name (max_fieldname_len)
      character(len=*), intent(in) :: standard_name ! field standard name
      character(len=*), intent(in) :: vdim_name  ! NetCDF dimension name (or scalar coordinate)
      character(len=*), intent(in) :: avgflag    ! averaging flag
      character(len=*), intent(in) :: units      ! units of fname (max_chars)
      character(len=*), optional, intent(in) :: gridname
      logical,          optional, intent(in) :: flag_xyfill
      real(r8),         optional, intent(in) :: fill_value
      character(len=*), optional, intent(in) :: mixing_ratio
      logical,          optional, intent(in) :: sampled_on_subcycle

      !
      ! Local workspace
      !
      character(len=max_chars), allocatable :: dimnames(:)
      integer                               :: index
      integer                               :: ierr
      character(len=cl)                     :: errmsg
      character(len=*), parameter           :: subname = 'history_add_field_1d'

      if (trim(vdim_name) == trim(horiz_only)) then
         allocate(dimnames(0), stat=ierr, errmsg=errmsg)
         call check_allocate(ierr, subname, 'dimnames', &
                 file=__FILE__, line=__LINE__-1, errmsg=errmsg)
      else
         index = get_hist_coord_index(trim(vdim_name))
         if (index < 1) then
           call endrun('history_add_field_1d: Invalid coordinate, '//trim(vdim_name))
         end if
         allocate(dimnames(1), stat=ierr, errmsg=errmsg)
         call check_allocate(ierr, subname, 'dimnames', &
                 file=__FILE__, line=__LINE__-1, errmsg=errmsg)
         dimnames(1) = trim(vdim_name)
       end if
       call history_add_field(diagnostic_name, standard_name, dimnames, avgflag, units, &
            gridname=gridname, flag_xyfill=flag_xyfill, fill_value=fill_value, mixing_ratio=mixing_ratio, &
            sampled_on_subcycle=sampled_on_subcycle)
   end subroutine history_add_field_1d

!===========================================================================

   subroutine history_add_field_nd(diagnostic_name, standard_name, dimnames, avgflag, &
      units, gridname, flag_xyfill, fill_value, mixing_ratio, sampled_on_subcycle)
      !-----------------------------------------------------------------------
      !
      ! Purpose: Add a field to the master field list - generic; called from
      !          history_add_field_1d
      !
      ! Method: Put input arguments of field name, units, number of levels,
      !         averaging flag, and standard name into an entry in the global
      !         field linked list (possible_field_list_head).
      !
      !-----------------------------------------------------------------------
      use hist_api,            only: hist_new_field
      use cam_grid_support,    only: cam_grid_get_coord_names
      use cam_grid_support,    only: cam_grid_dimensions
      use cam_grid_support,    only: cam_grid_id, cam_grid_is_zonal
      use cam_grid_support,    only: cam_grid_get_array_bounds
      use cam_history_support, only: lookup_hist_coord_indices, fillvalue
      use cam_history_support, only: hist_coord_find_levels, hist_coords
      use cam_history_support, only: max_fldlen=>max_fieldname_len, max_chars, fieldname_len
      use cam_hist_file,       only: strip_suffix
      use cam_logfile,         only: iulog
      use cam_abortutils,      only: endrun, check_allocate
      use spmd_utils,          only: masterproc
      use string_utils,        only: stringify
      use shr_kind_mod,        only: r8 => shr_kind_r8, cx => shr_kind_cx

      character(len=*), intent(in) :: diagnostic_name
      character(len=*), intent(in) :: standard_name
      character(len=*), intent(in) :: dimnames(:)
      character(len=*), intent(in) :: avgflag    ! averaging flag
      character(len=*), intent(in) :: units      ! units of fname (max_chars)
      character(len=*), optional, intent(in) :: gridname
      logical,          optional, intent(in) :: flag_xyfill
      real(r8),         optional, intent(in) :: fill_value
      character(len=*), optional, intent(in) :: mixing_ratio
      logical,          optional, intent(in) :: sampled_on_subcycle

      ! Local variables
      class(hist_field_info_t), pointer :: field_ptr
      class(hist_field_info_t), pointer :: listentry
      integer                           :: grid_decomp, rank, pos
      integer                           :: grid_dims(2)
      integer                           :: num_levels
      integer,          allocatable     :: mdim_indices(:)
      integer,          allocatable     :: mdim_sizes(:)
      integer,          allocatable     :: field_shape(:)
      integer                           :: ierr, idx
      integer                           :: dimbounds(2,2)
      character(len=cx)                 :: errmsg
      character(len=max_fldlen)         :: fname_tmp ! local copy of fname
      character(len=max_fldlen)         :: coord_name ! for cell_methods
      character(len=max_fldlen)         :: cell_methods
      character(len=3)                  :: mixing_ratio_loc
      character(len=*), parameter       :: subname = 'history_add_field_nd: '
      real(r8)                          :: fill_value_local

      if (size(hist_configs) > 0) then
         if (hist_configs(1)%file_is_setup()) then
            call endrun ('history_add_field_nd: Attempt to add field '//trim(diagnostic_name)//' after history files set')
         end if
      end if

      ! Some checks for diagnostic_name
      !
      ! Ensure that the diagnostic name is not blank
      !
      if (len_trim(diagnostic_name)==0) then
         call endrun('history_add_field_nd: blank field name not allowed')
      end if
      !
      ! Ensure that new field name is not longer than allowed
      ! (strip "&IC" suffix if it exists)
      !
      fname_tmp = diagnostic_name
      fname_tmp = strip_suffix(fname_tmp)

      if (len_trim(fname_tmp) > fieldname_len) then
         if (masterproc) then
            write(iulog,*)'history_add_field_nd: field name cannot be longer than ', fieldname_len,' characters long'
            write(iulog,*)'Field name:  ',diagnostic_name
         end if
         write(errmsg, *) 'Field name, "', trim(diagnostic_name), '" is too long ', '(len=', &
                 stringify([len_trim(fname_tmp)]), ' longer than max length of ',          &
                 stringify([fieldname_len]), ')'
         call endrun('history_add_field_nd: '//trim(errmsg))
      end if

      !
      ! Ensure that new field doesn't already exist
      !
      listentry => get_entry_by_name(possible_field_list_head, diagnostic_name)
      if(associated(listentry)) then
         call endrun ('history_add_field_nd:  '//diagnostic_name//' already on list')
      end if

      if (present(mixing_ratio)) then
         mixing_ratio_loc = mixing_ratio
      else
         mixing_ratio_loc = ''
      end if

      if (present(gridname)) then
         grid_decomp = cam_grid_id(trim(gridname))
      else
         ! default to physics grid
         grid_decomp = cam_grid_id('physgrid')
      end if
      if (grid_decomp < 0) then
         write(errmsg, *) 'Invalid grid name, "', trim(gridname), '" for ', trim(diagnostic_name)
             call endrun('history_add_field_nd: '//trim(errmsg))
      end if

      if (present(fill_value)) then
         fill_value_local = fill_value
      else
         fill_value_local = fillvalue
      end if

      ! Indicate if some field pre-processing occurred (e.g., zonal mean)
      if (cam_grid_is_zonal(grid_decomp)) then
         call cam_grid_get_coord_names(grid_decomp, coord_name, errmsg)
         ! Zonal method currently hardcoded to 'mean'.
         cell_methods = trim(coord_name)//': mean'
      else
         cell_methods = ''
      end if

      ! Fill values: flag_xyfill is propagated to the hist file field_list
      ! and _FillValue / missing_value attributes are written in
      ! config_define_file (cam_hist_file.F90).
      ! TODO: fill-aware accumulation for averaged output.

      allocate(mdim_indices(size(dimnames)), stat=ierr, errmsg=errmsg)
      call check_allocate(ierr, subname, 'mdim_indices', file=__FILE__, line=__LINE__-1, errmsg=errmsg)

      call lookup_hist_coord_indices(dimnames, mdim_indices)

      ! levels
      num_levels = hist_coord_find_levels(dimnames)
      if (num_levels < 0) then
         num_levels = 1
      end if

      ! Default unmapped dimensions to 1:1 before querying grid bounds.
      dimbounds(:,1) = 1
      dimbounds(:,2) = 1
      call cam_grid_get_array_bounds(grid_decomp, dimbounds)

      call cam_grid_dimensions(grid_decomp, grid_dims, rank)
      pos = rank
      if (size(mdim_indices) > 0) then
         rank = rank + size(mdim_indices)
      end if
      allocate(field_shape(rank), stat=ierr, errmsg=errmsg)
      call check_allocate(ierr, subname, 'field_shape', file=__FILE__, line=__LINE__-1, errmsg=errmsg)
      allocate(mdim_sizes(size(mdim_indices)), stat=ierr, errmsg=errmsg)
      call check_allocate(ierr, subname, 'mdim_sizes', file=__FILE__, line=__LINE__-1, errmsg=errmsg)
      field_shape(1:pos) = grid_dims(1:pos)
      if (rank > pos) then
         do idx = 1, size(mdim_indices)
            pos = pos + 1
            mdim_sizes(idx) = hist_coords(mdim_indices(idx))%dimsize
            field_shape(pos) = mdim_sizes(idx)
         end do
      end if

      field_ptr => possible_field_list_head
      if (associated(field_ptr)) then
         ! Add to end of field list
         do
            if (associated(field_ptr%next)) then
               field_ptr => field_ptr%next
            else
               field_ptr%next => hist_new_field(diagnostic_name, &
                  standard_name, standard_name, units, 'real', grid_decomp, &
                  mdim_indices, avgflag, num_levels, field_shape, fill_value_local, &
                  mixing_ratio=mixing_ratio_loc, &
                  dim_bounds=dimbounds, mdim_sizes=mdim_sizes, cell_methods=cell_methods,    &
                  flag_xyfill=flag_xyfill, sampled_on_subcycle=sampled_on_subcycle)
               exit
            end if
         end do
      else
         possible_field_list_head => hist_new_field(diagnostic_name, &
            standard_name, standard_name, units, 'real', grid_decomp,   &
            mdim_indices, avgflag, num_levels, field_shape, fill_value_local, &
            mixing_ratio=mixing_ratio_loc, &
            dim_bounds=dimbounds, mdim_sizes=mdim_sizes, cell_methods=cell_methods,    &
            flag_xyfill=flag_xyfill, sampled_on_subcycle=sampled_on_subcycle)
      end if

      num_possible_fields = num_possible_fields + 1

   end subroutine history_add_field_nd

!===========================================================================

   subroutine history_out_field_1d(diagnostic_name, field_values)
      !-----------------------------------------------------------------------
      !
      ! Purpose: Accumulate active fields - 1d fields
      !
      !-----------------------------------------------------------------------
      use hist_api,         only: hist_field_accumulate
      use hist_msg_handler, only: hist_log_messages
      use cam_logfile,      only: iulog
      use cam_abortutils,   only: endrun
      use spmd_utils,       only: masterproc
      use shr_kind_mod,     only: r8 => shr_kind_r8
      ! Dummy variables
      character(len=*), intent(in) :: diagnostic_name
      real(r8),         intent(in) :: field_values(:)

      ! Local variables
      integer :: file_idx
      character(len=cl) :: errmsg
      type(hist_log_messages) :: logger
      character(len=*), parameter :: subname = 'history_out_field_1d: '
      class(hist_field_info_t), pointer :: field_info

      errmsg = ''

      do file_idx = 1, size(hist_configs)
         ! Check if the field is on the current file
         call hist_configs(file_idx)%find_in_field_list(diagnostic_name, field_info, errmsg)
         if (len_trim(errmsg) /= 0) then
            call endrun('ERROR: '//subname//errmsg,file=__FILE__, line=__LINE__)
         end if
         if (.not. associated(field_info)) then
            ! field is not active on this tape - do nothing!
            cycle
         end if
         ! Field is active on this file - accumulate!
         call hist_field_accumulate(field_info, field_values, 1, logger=logger)
         if (masterproc) then
            call logger%output(iulog)
            if (logger%num_errors() > 0) then
               write(errmsg, *) subname, 'Error during hist_field_accumulate for "', trim(diagnostic_name), '"'
               call endrun(errmsg)
            end if
         end if

      end do

   end subroutine history_out_field_1d

!===========================================================================

   subroutine history_out_field_2d(diagnostic_name, field_values)
      !-----------------------------------------------------------------------
      !
      ! Purpose: Accumulate active fields - 2d fields
      !
      !-----------------------------------------------------------------------
      use hist_api,         only: hist_field_accumulate
      use hist_msg_handler, only: hist_log_messages
      use cam_logfile,      only: iulog
      use cam_abortutils,   only: endrun
      use spmd_utils,       only: masterproc
      use shr_kind_mod,     only: r8 => shr_kind_r8
      ! Dummy variables
      character(len=*), intent(in) :: diagnostic_name
      real(r8),         intent(in) :: field_values(:,:)

      ! Local variables
      integer :: file_idx
      character(len=cl) :: errmsg
      type(hist_log_messages) :: logger
      character(len=*), parameter :: subname = 'history_out_field_2d: '
      class(hist_field_info_t), pointer :: field_info

      errmsg = ''

      do file_idx = 1, size(hist_configs)
         ! Check if the field is on the current file
         call hist_configs(file_idx)%find_in_field_list(diagnostic_name, field_info, errmsg)
         if (len_trim(errmsg) /= 0) then
            call endrun('ERROR: '//subname//errmsg,file=__FILE__, line=__LINE__)
         end if
         if (.not. associated(field_info)) then
            ! field is not active on this tape - do nothing!
            cycle
         end if
         ! Field is active on this file - accumulate!
         call hist_field_accumulate(field_info, field_values, 1, logger=logger)
         if (masterproc) then
            call logger%output(iulog)
            if (logger%num_errors() > 0) then
               write(errmsg, *) subname, 'Error during hist_field_accumulate for "', trim(diagnostic_name), '"'
               call endrun(errmsg)
            end if
         end if
      end do

   end subroutine history_out_field_2d

!===========================================================================

   subroutine history_out_field_3d(diagnostic_name, field_values)
      !-----------------------------------------------------------------------
      !
      ! Purpose: Accumulate active fields - 3d fields
      !
      !-----------------------------------------------------------------------
      use hist_api,         only: hist_field_accumulate
      use cam_abortutils,   only: endrun
      use hist_msg_handler, only: hist_log_messages
      use spmd_utils,       only: masterproc
      use cam_logfile,      only: iulog
      use shr_kind_mod,     only: r8 => shr_kind_r8
      ! Dummy variables
      character(len=*), intent(in) :: diagnostic_name
      real(r8),         intent(in) :: field_values(:,:,:)

      ! Local variables
      integer :: file_idx
      character(len=cl) :: errmsg
      character(len=*), parameter :: subname = 'history_out_field_3d: '
      class(hist_field_info_t), pointer :: field_info
      type(hist_log_messages) :: logger

      errmsg = ''

      do file_idx = 1, size(hist_configs)
         ! Check if the field is on the current file
         call hist_configs(file_idx)%find_in_field_list(diagnostic_name, field_info, errmsg)
         if (len_trim(errmsg) /= 0) then
            call endrun('ERROR: '//subname//errmsg,file=__FILE__, line=__LINE__)
         end if
         if (.not. associated(field_info)) then
            ! field is not active on this tape - do nothing!
            cycle
         end if
         ! Field is active on this file - accumulate!
         call hist_field_accumulate(field_info, field_values, 1, logger=logger)
         if (masterproc) then
            call logger%output(iulog)
            if (logger%num_errors() > 0) then
               write(errmsg, *) subname, 'Error during hist_field_accumulate for "', trim(diagnostic_name), '"'
               call endrun(errmsg)
            end if
         end if
      end do

   end subroutine history_out_field_3d

!==========================================================================

   subroutine history_wrap_up(restart_write, last_timestep)
      !-----------------------------------------------------------------------
      !
      ! Purpose: Close files we're done with (either last timestep
      !          or we've reached the max_frames cap for the file)
      !
      !-----------------------------------------------------------------------
      use time_manager,   only: get_curr_date, get_curr_time, get_nstep
      use cam_logfile,    only: iulog
      use spmd_utils,     only: masterproc
      use shr_kind_mod,   only: r8 => shr_kind_r8
      !
      !-----------------------------------------------------------------------
      !
      ! Purpose:
      ! Close history files.
      !
      ! Method:
      ! This routine will close any full hist. files
      ! or any hist. file that has data on it when restart files are being
      ! written.
      ! If a partially full history file was written (for restart
      ! purposes), then wrapup will open that unit back up and position
      ! it for appending new data.
      !
      ! Original version: CCM2
      !
      !-----------------------------------------------------------------------
      !
      ! Dummy arguments
      logical, intent(in) :: restart_write
      logical, intent(in) :: last_timestep

      ! Local variables
      integer  :: yr, mon, day, ncsec
      integer  :: ndcur, nscur, nstep
      integer  :: file_idx
      integer  :: num_samples, max_frames
      logical  :: full
      real(r8) :: tday ! Model day number for printout

      nstep = get_nstep()
      call get_curr_date(yr, mon, day, ncsec)
      call get_curr_time(ndcur, nscur)
      !
      !-----------------------------------------------------------------------
      ! Dispose history files.
      !-----------------------------------------------------------------------
      !
      ! Begin loop over hist_configs (the no. of declared history files - primary
      ! and auxiliary).  This loop writes a history file to disk
      ! when appropriate.
      !

      do file_idx = 1, size(hist_configs)
         !
         ! Find out if file is full
         !
         full = .false.
         num_samples = hist_configs(file_idx)%get_num_samples()
         max_frames = hist_configs(file_idx)%max_frame()
         if (nstep == 0 .or. (mod(num_samples, max_frames) == 0 .and. num_samples > 0)) then
            full = .true.
         end if
         if ((full .or. (last_timestep .and. num_samples >= 1)) .and. &
            hist_configs(file_idx)%are_files_open()) then
            !
            ! Dispose history file
            !
            call hist_configs(file_idx)%close_files()

            !
            ! Print information concerning model output.
            ! Model day number = iteration number of history file data * delta-t / (seconds per day)
            !
            tday = ndcur + nscur/86400._r8
            if(masterproc) then
               if (trim(hist_configs(file_idx)%get_volume()) == 'h0') then
                  write(iulog,*)'   Primary history file'
               else
                  write(iulog,*)'   Auxiliary history file ', hist_configs(file_idx)%get_volume()
               end if
               if (full) then
                  write(iulog,9003) nstep, max_frames, tday
               else
                  write(iulog,9003) nstep, mod(num_samples, max_frames), tday
               end if
               write(iulog,9004)
            end if
         end if
      end do
9003  format('    Output at NSTEP     = ',i10,/, &
             '    Number of time samples on this file = ',i10,/, &
             '    Model Day           = ',f10.2)
9004  format('---------------------------------------')

   end subroutine history_wrap_up

!#######################################################################

   subroutine init_restart_history(restart_file)
      use cam_hist_restart, only: hist_restart_init
      use pio,              only: file_desc_t
      ! Dummy variables
      type(file_desc_t), intent(inout) :: restart_file
      ! Local variables
      integer :: config_idx

      ! Set up history restart variables in the restart file
      ! We can skip this if we have no output for this run
      if (max_num_fields > 0) then
         call hist_restart_init(restart_file, size(hist_configs), max_num_fields)
      end if

      ! Create restart files for history configs if necessary (.rhX.)
      do config_idx = 1, size(hist_configs)
         ! Only write the rhX file if it has accumulated fields and has not just been written
         if (.not. hist_configs(config_idx)%has_accumulated_fields() .or. just_written(config_idx)) then
            cycle
         end if
         call hist_configs(config_idx)%define_restart_file(logname, host, model_doi_url)
      end do

   end subroutine init_restart_history

!#######################################################################

   subroutine write_restart_history(restart_file)
      use pio,              only: file_desc_t
      use cam_hist_restart, only: hist_restart_write
      ! Dummy variables
      type(file_desc_t), intent(inout) :: restart_file
      ! Local variables
      integer :: config_idx

      if (max_num_fields == 0) then
         ! Don't do anything if there aren't any history fields
         return
      end if

      call hist_restart_write(restart_file, hist_configs, max_num_fields, just_written)

      ! Write restart files for history configs if necessary (.rhX.)
      do config_idx = 1, size(hist_configs)
         ! Only write the rhX file if it has accumulated fields and has not just been written
         if (.not. hist_configs(config_idx)%has_accumulated_fields() .or. just_written(config_idx)) then
            cycle
         end if
         call hist_configs(config_idx)%write_restart_file()
         call hist_configs(config_idx)%close_restart_file()
      end do

   end subroutine write_restart_history

!#######################################################################

   subroutine read_restart_history(restart_file)
      use pio,              only: file_desc_t
      use cam_hist_restart, only: hist_restart_read
      ! Dummy variables
      type(file_desc_t), intent(inout) :: restart_file

      if (max_num_fields == 0) then
        ! Don't do anything if there aren't any history fields
        return
      end if

      call hist_restart_read(restart_file, hist_configs, has_rh, rh_file_paths, num_frames, current_files, &
           beg_times, last_months_written, last_years_written)

   end subroutine read_restart_history

!#######################################################################

   subroutine overwrite_history()
      ! Local variables
      integer :: config_idx

      if (.not. allocated(num_frames)) then
         return
      end if

      ! Overwrite hist configs with restart info
      do config_idx = 1, size(hist_configs)
         call hist_configs(config_idx)%overwrite_restart_info(num_frames(config_idx), current_files(config_idx,:), &
              beg_times(config_idx), last_months_written(config_idx), last_years_written(config_idx))
         ! Reopen any partially written history file(s) so that output
         ! continues to be appended to them
         call hist_configs(config_idx)%reopen_files()
      end do

      ! No need to do anything else if there are no .rhX. files!
      if (.not. any(has_rh)) then
         return
      end if

      do config_idx = 1, size(hist_configs)
         if (has_rh(config_idx)) then
            call hist_configs(config_idx)%read_rh_file(rh_file_paths(config_idx))
         end if
      end do

   end subroutine overwrite_history

!#######################################################################

   recursive function get_entry_by_name(listentry, name) result(entry)
     type(hist_field_info_t), pointer :: listentry
     character(len=*), intent(in) :: name ! variable name
     type(hist_field_info_t), pointer :: entry

     if(associated(listentry)) then
        if(listentry%diag_name() == name) then
           entry => listentry
        else
           entry=>get_entry_by_name(listentry%next, name)
        end if
     else
        nullify(entry)
     end if
   end function get_entry_by_name

!#######################################################################
! Helper functions
!#########################################################################

   logical function is_history_field_active(diagnostic_name) result(is_active)
     !-----------------------------------------------------------------------
     !
     ! Purpose: Check if a field is active on any history file
     !
     !-----------------------------------------------------------------------
     use cam_abortutils, only: endrun

     ! Input variables:
     character(len=*), intent(in) :: diagnostic_name

     ! Local variables:
     integer :: file_idx
     character(len=cl) :: errmsg
     class(hist_field_info_t), pointer :: field_info
     character(len=*), parameter :: subname = 'is_history_field_active: '

     is_active = .false.
     errmsg = ''

     do file_idx = 1, size(hist_configs)
       ! Check if the named field is on the current file
       call hist_configs(file_idx)%find_in_field_list(diagnostic_name, field_info, errmsg)
       if (len_trim(errmsg) /= 0) then
         call endrun('ERROR: '//subname//errmsg, file=__FILE__, line=__LINE__)
       end if
       if (associated(field_info)) then
         is_active = .true.
         return
       end if
     end do
   end function is_history_field_active

end module cam_history
