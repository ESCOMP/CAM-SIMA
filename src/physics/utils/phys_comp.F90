module phys_comp

   use ccpp_kinds,    only: kind_phys
   use shr_kind_mod,  only: SHR_KIND_CS, SHR_KIND_CL
   use shr_kind_mod,  only: SHR_KIND_CX
   use runtime_obj,   only: unset_str
   use physics_grid,  only: columns_on_task

   implicit none
   private

   public :: phys_readnl
   public :: phys_register
   public :: phys_init
   public :: phys_timestep_init
   public :: phys_run1
   public :: phys_run2
   public :: phys_timestep_final
   public :: phys_final

   ! Public module data
   ! suite_name: Suite we are running
   character(len=SHR_KIND_CS), public, protected :: phys_suite_name = unset_str

   ! ncdata_check: Path to file for physics_check_data to verify against
   ! at the end of every timestep (if not unset)
   character(len=SHR_KIND_CL), public, protected :: ncdata_check = unset_str

   ! Private module data
   character(len=SHR_KIND_CS), allocatable :: suite_names(:)
   character(len=SHR_KIND_CS) :: suite_parts_expect(2) = ["physics_before_coupler", "physics_after_coupler "]
   character(len=SHR_KIND_CS), allocatable :: suite_parts(:)
   logical                                 :: ncdata_check_err = .false.
   integer, parameter                      :: max_check_exclude = 200
   character(len=SHR_KIND_CL)              :: ncdata_check_exclude(max_check_exclude)
   character(len=SHR_KIND_CL)              :: cam_physics_mesh = unset_str
   character(len=SHR_KIND_CS)              :: cam_take_snapshot_before = unset_str
   character(len=SHR_KIND_CS)              :: cam_take_snapshot_after = unset_str
   real(kind_phys)                         :: min_difference = HUGE(1.0_kind_phys)
   real(kind_phys)                         :: min_relative_value = HUGE(1.0_kind_phys)

   character(len=SHR_KIND_CX) :: errmsg
   integer :: errcode

!==============================================================================
CONTAINS
!==============================================================================

   subroutine phys_readnl(nlfilename)
      ! Read physics options, such as suite to run
      use shr_nl_mod,      only: find_group_name => shr_nl_find_group_name
      use mpi,             only: mpi_character, mpi_real8, mpi_logical
      use spmd_utils,      only: masterproc, masterprocid, mpicom
      use cam_logfile,     only: iulog
      use cam_abortutils,  only: endrun
      use cam_initfiles,   only: unset_path_str
      use cam_ccpp_cap,    only: ccpp_physics_suite_list
      use physics_data,    only: set_check_field_exclusions

      ! filepath for file containing namelist input
      character(len=*), intent(in) :: nlfilename

      ! Local variables
      character(len=SHR_KIND_CS)  :: physics_suite
      character(len=SHR_KIND_CL)  :: io_errmsg

      integer                     :: unitn, ierr, i
      character(len=*), parameter :: subname = 'phys_readnl'

      namelist /physics_nl/ ncdata_check, min_difference, min_relative_value,&
         cam_take_snapshot_before, cam_take_snapshot_after, cam_physics_mesh,&
         physics_suite, ncdata_check_err, ncdata_check_exclude

      ! Initialize namelist variables to invalid values
      min_difference           = HUGE(1.0_kind_phys)
      min_relative_value       = HUGE(1.0_kind_phys)
      cam_take_snapshot_after  = unset_path_str
      cam_take_snapshot_before = unset_path_str
      cam_physics_mesh         = unset_path_str
      ncdata_check             = unset_path_str
      physics_suite            = unset_str
      ncdata_check_err         = .false.
      ncdata_check_exclude(:)  = ''

      ! Read namelist
      if (masterproc) then
         open(newunit=unitn, action='read', file=trim(nlfilename), status='old')
         call find_group_name(unitn, 'physics_nl', status=ierr)
         if (ierr == 0) then
            read(unitn, physics_nl, iostat=ierr, iomsg=io_errmsg)
            if (ierr /= 0) then
               call endrun(subname // ':: ERROR reading namelist: ' // trim(io_errmsg))
            end if
         end if
         close(unitn)
      end if
      ! Broadcast namelist variables
      call mpi_bcast(ncdata_check, len(ncdata_check), mpi_character,       &
         masterprocid, mpicom, ierr)
      call mpi_bcast(min_difference, 1, mpi_real8, masterprocid, mpicom,   &
         ierr)
      call mpi_bcast(min_relative_value, 1, mpi_real8, masterprocid,       &
         mpicom, ierr)
      call mpi_bcast(cam_physics_mesh, len(cam_physics_mesh),              &
         mpi_character, masterprocid, mpicom, ierr)
      call mpi_bcast(cam_take_snapshot_before,                             &
        len(cam_take_snapshot_before), mpi_character, masterprocid,        &
         mpicom, ierr)
      call mpi_bcast(cam_take_snapshot_after, len(cam_take_snapshot_after),&
        mpi_character, masterprocid, mpicom, ierr)
      call mpi_bcast(physics_suite, len(physics_suite),&
        mpi_character, masterprocid, mpicom, ierr)
      call mpi_bcast(ncdata_check_err, 1, mpi_logical, masterprocid,       &
        mpicom, ierr)
      call mpi_bcast(ncdata_check_exclude,                                 &
        len(ncdata_check_exclude(1))*max_check_exclude, mpi_character,     &
        masterprocid, mpicom, ierr)

      ! Store the check-exclusion patterns for use by check_field
      call set_check_field_exclusions(ncdata_check_exclude)

      ! Check that the listed physics suite is actually present
      ! in the CCPP physics suite list:
      call ccpp_physics_suite_list(suite_names)
      do i = 1, size(suite_names)
         if (trim(physics_suite) == trim(suite_names(i))) then
            phys_suite_name = trim(physics_suite)
         end if
      end do

      ! If no match is found, then end run here:
      if (phys_suite_name == unset_str) then
         call endrun(subname//": Physics suite '"//trim(physics_suite)//"' not found.")
      end if

      ! Print out namelist variables
      if (masterproc) then
         write(iulog,*) subname, ' options:'
         if (trim(ncdata_check) /= trim(unset_path_str)) then
            write(iulog,*) '  Physics data check will be performed against: ',&
               trim(ncdata_check)
            if (ncdata_check_err) then
               write(iulog,*) '    Model will endrun if the physics data check fails'
            else
               write(iulog,*) '    Model will NOT endrun if the physics data check fails'
            end if
            write(iulog,*) 'Minimum Difference considered significant: ',     &
               min_difference
            write(iulog,*) 'Value Under Which Absolute Difference Calculated: ', &
               min_relative_value
            if (any(len_trim(ncdata_check_exclude) > 0)) then
               write(iulog,*) '    Variables excluded from the check by pattern ', &
                  "(first match wins, '!' keeps):"
               do i = 1, max_check_exclude
                  if (len_trim(ncdata_check_exclude(i)) > 0) then
                     write(iulog,*) '      ', trim(ncdata_check_exclude(i))
                  end if
               end do
            end if
         else
            write(iulog,*) '  Physics data check will not be performed'
         end if
         write(iulog, *) ' CCPP Physics suite chosen: ', phys_suite_name
      end if

   end subroutine phys_readnl

   subroutine phys_register()
      use cam_ccpp_cap,         only: ccpp_register
      use cam_ccpp_cap,         only: ccpp_physics_suite_part_list
      use cam_abortutils,       only: endrun

      ! Local variables
      integer                    :: i_group

      call ccpp_physics_suite_part_list(phys_suite_name, suite_parts,         &
           errmsg, errcode)
      if (errcode /= 0) then
         call endrun('ccpp_physics_suite_part_list: '//trim(errmsg))
      end if

      ! Confirm that the suite parts are as expected
      do i_group = 1, size(suite_parts)
         if (.not. any(suite_parts(i_group) == suite_parts_expect)) then
            write(errmsg, *) 'phys_register: SDF suite groups MUST be ',      &
                'ONLY `physics_before_coupler` and/or `physics_after_coupler`'
            call endrun(errmsg)
         end if
      end do
      ! Call CCPP register phase
      call ccpp_register(suite_name=phys_suite_name, errmsg=errmsg, errcode=errcode)
      if (errcode /= 0) then
         call endrun('ccpp_register: '//trim(errmsg))
      end if

   end subroutine phys_register

   subroutine phys_init()

      use cam_abortutils,            only: endrun
      use physics_grid,              only: columns_on_task
      use vert_coord,                only: pver, pverp
      use cam_thermo,                only: cam_thermo_init
      use cam_thermo_formula,        only: cam_thermo_formula_init
      use cam_ccpp_cap,              only: ccpp_constituents_array
      use cam_ccpp_cap,              only: ccpp_model_const_properties
      use cam_constituents,          only: num_constituents
      use cam_constituents,          only: const_mark_as_initialized
      use cam_constituents,          only: const_is_initialized
      use ccpp_constituent_prop_mod, only: ccpp_constituent_prop_ptr_t
      use runtime_obj,               only: cam_runtime_opts
      use cam_ccpp_cap,              only: ccpp_init
      use cam_ccpp_cap,              only: ccpp_physics_init

      ! Local variables
      type(ccpp_constituent_prop_ptr_t), pointer :: const_props(:)
      real(kind_phys),                   pointer :: const_array(:,:,:)
      real(kind_phys)                            :: const_default
      integer                                    :: const_idx

      call cam_thermo_init(columns_on_task, pver, pverp)
      call cam_thermo_formula_init()

      !Run CCPP "init" phase:
      call ccpp_init(suite_name=phys_suite_name, errmsg=errmsg, errcode=errcode)
      if (errcode /= 0) then
         call endrun('ccpp_init: '//trim(errmsg))
      end if

      call ccpp_physics_init(suite_name=phys_suite_name, &
            group_name='all', col_start=1, col_end=columns_on_task, &
            nphys_threads=1, errmsg=errmsg, errcode=errcode)
      if (errcode /= 0) then
         call endrun('ccpp_physics_init: '//trim(errmsg))
      end if

      ! There are two ways constituents acquire their initial conditions (ICs) at this point
      ! before the physics-side IC read (see below) runs:
      ! (1) For all non-null dycores:
      !     The dycore reads advected constituent ICs (and marks them initialized)
      !     from the IC file which is on the dynamics grid.
      !     It is "pushed" to physics via the dynamics-physics coupling layer.
      ! (2) Other constituent values come from physics schemes.
      !     If physics init schemes have set values for constituents
      !     (e.g., prescribe_radiative_gas_concentrations), then we also mark it as being
      !     initialized so the physics-side IC read does not overwrite them or set them
      !     to the constituent minimum.
      !
      ! We recognize (2) by checking whether it holds the default value the
      ! constituents object initialized it to. This avoids schemes having dependencies
      ! on host-side subroutines like const_mark_as_initialized.
      !
      ! In phys_timestep_init (careful! not init), the physics-side IC read (3) runs:
      ! (3) For all uninitialized variables, the generated physics_read_data runs
      !     on the physics grid for all time steps (null dycore) or initial step.
      ! Because it runs in timestep_init phase and not init, any quantities not marked as
      ! initialized get clobbered (with qmin, if it is not in the IC file on the physics grid)
      ! in this phase.
      !   n.b.: the null dycore does NOT implement (1), and relies on (3) for all snapshot fields.
      !
      ! For null dycores, snapshots are read from the physics grid, so nothing is marked
      ! as initialized at this point.
      if (cam_runtime_opts%get_dycore() /= 'null') then
         const_props => ccpp_model_const_properties()
         const_array => ccpp_constituents_array()
         do const_idx = 1, num_constituents
            ! Constituents the dycore already marked in (1) need no value check:
            if (const_is_initialized(const_idx)) then
               cycle
            end if
            ! We call the framework default_value here because for constituents that do not have
            ! a default value, it is huge(1.0) and that magic value is private to the framework:
            call const_props(const_idx)%default_value(const_default, errcode, errmsg)
            if (errcode /= 0) then
               call endrun('phys_init: default_value: '//trim(errmsg))
            end if
            if (any(const_array(:,:,const_idx) /= const_default)) then
               call const_mark_as_initialized(const_idx)
            end if
         end do
      end if

   end subroutine phys_init

   subroutine phys_timestep_init()
      use pio,            only: file_desc_t
      use cam_initfiles,  only: initial_file_get_id
      use physics_types,  only: physics_types_tstep_init
      use physics_inputs, only: physics_read_data
      use time_manager,   only: get_nstep
      use cam_abortutils, only: endrun
      use cam_ccpp_cap,   only: ccpp_physics_timestep_init
      use time_manager,   only: is_first_step
      use runtime_obj,    only: cam_runtime_opts

      ! Local variables
      type(file_desc_t), pointer :: ncdata
      integer                    :: data_frame
      logical                    :: use_init_variables
      logical                    :: is_null_dycore

      ! Physics needs to read in all data not read in by the dycore
      ncdata => initial_file_get_id()

      ! data_frame is the next input frame for
      ! physics fields that must be read from a file:
      data_frame = get_nstep()

      ! Initialize host model variables that must be done each time step:
      call physics_types_tstep_init()

      ! Determine if we are running with the null dycore, which needs to
      ! read from the IC file every time step:
      is_null_dycore = (cam_runtime_opts%get_dycore() == 'null')

      ! Determine if we should read initialized variables from file
      use_init_variables = (.not. is_first_step())

      ! Read physics data from IC file.  For the null dycore
      ! this should be done every timestep, but for all other
      ! dycores this should only be done at the first timestep:
      if (.not. use_init_variables) then
        !First time step, so always call:
        call physics_read_data(ncdata, [phys_suite_name], data_frame,         &
                               read_initialized_variables=use_init_variables)
      else if(is_null_dycore) then
        !Using null dycore, so call every time step:
        call physics_read_data(ncdata, [phys_suite_name], data_frame,         &
                               read_initialized_variables=use_init_variables)
      end if

      ! Initialize the physics time step
      call ccpp_physics_timestep_init(suite_name=phys_suite_name, &
            group_name='all', col_start=1, col_end=columns_on_task, &
            nphys_threads=1, errmsg=errmsg, errcode=errcode)
      if (errcode /= 0) then
         call endrun('ccpp_physics_timestep_init: '//trim(errmsg))
      end if

   end subroutine phys_timestep_init

   subroutine phys_run1()
      use cam_ccpp_cap,   only: ccpp_physics_run
      use cam_abortutils, only: endrun

      ! Run before coupler group if it exists
      if (any('physics_before_coupler' == suite_parts)) then
         call ccpp_physics_run(suite_name=phys_suite_name, &
            group_name='physics_before_coupler', &
            col_start=1, col_end=columns_on_task, &
            nphys_threads=1, errmsg=errmsg, errcode=errcode)
         if (errcode /= 0) then
            call endrun('ccpp_physics_run: '//trim(errmsg))
         end if
      end if

   end subroutine phys_run1

   subroutine phys_run2()
      use cam_ccpp_cap,   only: ccpp_physics_run
      use cam_abortutils, only: endrun

      ! Run after coupler group if it exists
      if (any('physics_after_coupler' == suite_parts)) then
         call ccpp_physics_run(suite_name=phys_suite_name, &
            group_name='physics_after_coupler', &
            col_start=1, col_end=columns_on_task, &
            nphys_threads=1, errmsg=errmsg, errcode=errcode)
         if (errcode /= 0) then
            call endrun('ccpp_physics_run: '//trim(errmsg))
         end if
      end if

   end subroutine phys_run2

   subroutine phys_timestep_final(do_ncdata_check)
      use time_manager,   only: get_nstep
      use cam_abortutils, only: endrun
      use cam_initfiles,  only: unset_path_str
      use cam_ccpp_cap,   only: ccpp_physics_timestep_final
      use physics_inputs, only: physics_check_data

      ! Subroutine inputs
      logical, intent(in) :: do_ncdata_check

      ! Local variables
      integer             :: data_frame

      ! Finalize the time step
      call ccpp_physics_timestep_final(suite_name=phys_suite_name, &
            group_name='all', col_start=1, col_end=columns_on_task, &
            nphys_threads=1, errmsg=errmsg, errcode=errcode)
      if (errcode /= 0) then
         call endrun('ccpp_physics_timestep_final: '//trim(errmsg))
      end if

      ! data_frame is the next input frame for
      ! physics snapshot validation fields
      data_frame = get_nstep()

      ! Determine if physics_check should be run:
      if (trim(ncdata_check) /= trim(unset_path_str)) then
         if (do_ncdata_check) then
            call physics_check_data(ncdata_check, [phys_suite_name], data_frame, &
                                    min_difference, min_relative_value,     &
                                    ncdata_check_err)
         end if
      end if

   end subroutine phys_timestep_final

   subroutine phys_final()
      use cam_ccpp_cap,   only: ccpp_physics_final
      use cam_ccpp_cap,   only: ccpp_final
      use cam_abortutils, only: endrun

      ! Run the CCPP "final" phase of every scheme in the suite:
      call ccpp_physics_final(suite_name=phys_suite_name, &
            group_name='all', col_start=1, col_end=columns_on_task, &
            nphys_threads=1, errmsg=errmsg, errcode=errcode)
      if (errcode /= 0) then
         call endrun('ccpp_physics_final: '//trim(errmsg))
      end if

      ! Tear down the CCPP framework state for the suite:
      call ccpp_final(suite_name=phys_suite_name, errmsg=errmsg, errcode=errcode)
      if (errcode /= 0) then
         call endrun('ccpp_final: '//trim(errmsg))
      end if
      deallocate(suite_names)
      deallocate(suite_parts)

   end subroutine phys_final

end module phys_comp
