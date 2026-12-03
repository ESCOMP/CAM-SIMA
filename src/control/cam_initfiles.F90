module cam_initfiles
   !---------------------------------------------------------------------------
   !
   ! Open, close, and provide access to the initial, topography, and
   !     primary restart files.
   !
   !---------------------------------------------------------------------------

   use shr_kind_mod,     only: r8=>shr_kind_r8, cl=>shr_kind_cl, cs=>shr_kind_cs
   use spmd_utils,       only: masterproc
   use cam_control_mod,  only: initial_run, restart_run, branch_run
   use cam_control_mod,  only: caseid, brnch_retain_casename
   use cam_control_mod,  only: aqua_planet
   use cam_pio_utils,    only: cam_pio_openfile, cam_pio_closefile
   use pio,              only: file_desc_t, pio_global, pio_inq_att
   use pio,              only: pio_get_att, pio_nowrite
   use cam_logfile,      only: iulog
   use cam_abortutils,   only: endrun

   implicit none
   private

   ! Public methods

   public :: cam_initfiles_readnl      ! Read namelist
   public :: cam_initfiles_open        ! Open initial and topo files
   public :: initial_file_get_id       ! Returns filehandle for initial file
   public :: topo_file_get_id          ! Returns filehandle for topo file
   public :: cam_initfiles_get_caseid  ! Return caseid from initial restart file
   public :: cam_initfiles_get_restdir ! Return dir for initial restart file
   public :: cam_initfiles_close       ! Close initial and topo files

   ! Namelist inputs
   ! unset_path_str: string representing an unset path
   character(len=cs), public, protected :: unset_path_str = 'unset_path_str'
   ! ncdata: full pathname for initial dataset
   character(len=cl), public, protected :: ncdata = 'ncdata'
   ! bnd_topo: full pathname for topography dataset
   character(len=cl), public, protected :: bnd_topo = 'bnd_topo'

   ! pertlim: maximum abs value of scale factor used to perturb
   !          initial values
   real(r8), public, protected :: pertlim = 0.0_r8
   ! cam_branch_file: Filepath of primary restart file for a branch run
   character(len=cl) :: cam_branch_file = ' '

   real(r8), public, protected :: scale_dry_air_mass = 0.0_r8 ! Toggle and target avg air mass

   ! rest_pfile: The restart pointer file contains name of most recently
   !             written primary restart file.
   !             The contents of this file are updated by cam_write_restart
   !             as new restart files are written.
   character(len=cl), public, protected :: rest_pfile

   ! restart_file: Filename for initial restart file.
   character(len=cl) :: restart_file = ' '

   ! caseid_prev: case name read from initial restart file.
   !              This case name matches the caseid
   !              which is embedded in the filename.
   character(len=cl) :: caseid_prev = ' '

   type(file_desc_t), pointer :: fh_ini  => null()
   type(file_desc_t), pointer :: fh_topo => null()
   type(file_desc_t), target  :: fh_restart

!==============================================================================
CONTAINS
!==============================================================================

   subroutine cam_initfiles_readnl(nlfile)

      use shr_nl_mod,    only: find_group_name => shr_nl_find_group_name
      use spmd_utils,    only: mpicom, mstrid=>masterprocid
      use mpi,           only: mpi_character, mpi_logical, mpi_real8
      use pio,           only: pio_offset_kind
      use ioFileMod,     only: cam_get_file, cam_open_file
      use cam_instance,  only: inst_suffix
      use cam_filenames, only: interpret_filename_spec

      ! nlfile: filepath for file containing namelist input
      character(len=*), intent(in) :: nlfile

      ! Local variables
      integer                     :: unitn, ierr

      character(len=cl)           :: locfn
      logical                     :: filefound
      integer                     :: xtype
      integer(pio_offset_kind)    :: slen

      character(len=cl)           :: ioerrmsg
      character(len=*), parameter :: subname = 'cam_initfiles_readnl'

      namelist /cam_initfiles_nl/ ncdata, bnd_topo, pertlim, cam_branch_file, &
         unset_path_str, scale_dry_air_mass
      !------------------------------------------------------------------------

      if (masterproc) then
         open(newunit=unitn, action='read', file=trim(nlfile), status='old')
         call find_group_name(unitn, 'cam_initfiles_nl', status=ierr)
         if (ierr == 0) then
            read(unitn, cam_initfiles_nl, iostat=ierr, iomsg=ioerrmsg)
            if (ierr /= 0) then
               call endrun(subname//': ERROR: reading namelist, error: '//trim(ioerrmsg))
            end if
         end if
         close(unitn)
      end if

      call mpi_bcast(ncdata, len(ncdata), mpi_character, mstrid, mpicom, ierr)
      if (ierr /= 0) then
         call endrun(subname//': ERROR: mpi_bcast: ncdata')
      end if
      call mpi_bcast(bnd_topo, len(bnd_topo), mpi_character,                  &
           mstrid, mpicom, ierr)
      if (ierr /= 0) then
         call endrun(subname//': ERROR: mpi_bcast: bnd_topo')
      end if
      call mpi_bcast(pertlim, 1, mpi_real8, mstrid, mpicom, ierr)
      if (ierr /= 0) then
         call endrun(subname//': ERROR: mpi_bcast: pertlim')
      end if
      call mpi_bcast(cam_branch_file, len(cam_branch_file), mpi_character,    &
           mstrid, mpicom, ierr)
      if (ierr /= 0) then
         call endrun(subname//': ERROR: mpi_bcast: cam_branch_file')
      end if
      call mpi_bcast(scale_dry_air_mass, 1, mpi_real8, mstrid, mpicom, ierr)
      if (ierr /= 0) then
         call endrun(subname//': ERROR: mpi_bcast: scale_dry_air_mass')
      endif
      call mpi_bcast(unset_path_str, len(unset_path_str), mpi_character,      &
           mstrid, mpicom, ierr)
      if (ierr /= 0) then
         call endrun(subname//': ERROR: mpi_bcast: unset_path_str')
      end if

      ! Set pointer file name based on instance suffix
      rest_pfile = './rpointer.cam' //trim(inst_suffix)

      ! Set name of primary restart file
      if (restart_run) then
         ! Read name of restart file from pointer file
         if (masterproc) then
            rest_pfile = interpret_filename_spec('rpointer.cam'//trim(inst_suffix)//'.%y-%m-%d-%s', prev=.true.)
            inquire(file=trim(rest_pfile),exist=filefound)
            if(.not. filefound) then
               write(iulog,*) 'INFO : rpointer file '//trim(rest_pfile)//' not found.'
               rest_pfile = 'rpointer.cam'//trim(inst_suffix)
               write(iulog,*) '  Try looking for "'//trim(rest_pfile)//'" ...'
               inquire(file=trim(rest_pfile),exist=filefound)
               if(.not. filefound) then
                  call endrun(subname//': ERROR: rpointer file: '//trim(rest_pfile) // ' not found')
               endif
            endif
            open(newunit=unitn, action='read', file=trim(rest_pfile), status='old', iostat=ierr, iomsg=ioerrmsg)
            if (ierr /= 0) then
               call endrun(subname//' ERROR: opening rpointer file: '//trim(rest_pfile)//', error: '//trim(ioerrmsg))
            end if
            read (unitn, '(a)', iostat=ierr, iomsg=ioerrmsg) restart_file
            if (ierr /= 0) then
               call endrun(subname//': ERROR: reading rpointer file: '//trim(rest_pfile)//', error: '//trim(ioerrmsg))
            end if
            close(unitn)
         end if

         call mpi_bcast(restart_file, len(restart_file), mpi_character,       &
              mstrid, mpicom, ierr)
         if (ierr /= 0) then
            call endrun(subname//': ERROR: mpi_bcast: restart_file')
         end if

      else if (branch_run) then
         ! use namelist input
         restart_file = trim(cam_branch_file)
      end if

      ! Get caseid from restart or branch file.
      if (restart_run .or. branch_run) then
         call cam_get_file(restart_file, locfn)
         inquire(file=trim(locfn), exist=filefound)
         if (.not. filefound) then
            call endrun(subname//': ERROR: could not find restart file '//trim(locfn))
         end if

         call cam_pio_openfile(fh_restart, trim(locfn), pio_nowrite)

         ierr = pio_inq_att(fh_restart, pio_global, 'caseid', xtype, slen)
         ierr = pio_get_att(fh_restart, pio_global, 'caseid', caseid_prev)
         caseid_prev(slen+1:len(caseid_prev)) = ' '

         if (branch_run .and. (caseid_prev == caseid) .and.                   &
              (.not.brnch_retain_casename)) then
            write(iulog,*) subname, ': Must change case name on branch run'
            write(iulog,*) 'Prev case = ',caseid_prev,' current case = ', caseid
            call endrun(subname//': ERROR: Must change case name on branch run')
         end if
      end if

      if (masterproc) then
         write(iulog,*) subname, ' options:'

         if (initial_run) then
            write(iulog,*) '  Initial run will start from: ', trim(ncdata)

            if (trim(bnd_topo) /= trim(unset_path_str)) then
               write(iulog,*) '  Topography dataset is: ', trim(bnd_topo)
            else
               write(iulog,*) '  Topography dataset not used: PHIS, SGH, SGH30, LANDM_COSLAT set to zero'
            end if

         else if (restart_run) then
            write(iulog,*) '  Continuation of case:             ', trim(caseid_prev)
            write(iulog,*) '  Restart run will start from file: ', trim(restart_file)
         else if (branch_run) then
            write(iulog,*) '  Continuation of case:             ', trim(caseid_prev)
            write(iulog,*) '  Branch run will start from file:  ', trim(restart_file)
         end if

         write(iulog,*) '  Maximum abs value of scale factor used to ',       &
              'perturb initial conditions, pertlim= ', pertlim
         if (scale_dry_air_mass > 0) then
           write(iulog,*) &
                '  Initial condition dry mass will be scaled to: ',scale_dry_air_mass,' Pa'
         else
           write(iulog,*) &
              '  Initial condition dry mass will not be scaled.'
         end if
      end if

      ! Aquaplanet has no topography and should not have a topo file specified:
      if (aqua_planet .and. (trim(bnd_topo) /= trim(unset_path_str))) then
         call endrun(subname//': ERROR: bnd_topo must be unset ('//          &
              trim(unset_path_str)//') for an aqua planet run')
      end if

   end subroutine cam_initfiles_readnl

   !=======================================================================

   subroutine cam_initfiles_open()
      use ioFileMod,      only: cam_get_file
      use string_utils,   only: to_str
      use cam_abortutils, only: check_allocate

      ! Open the initial conditions and topography files.
      ! ncdata_loc: filepath of initial file on local disk
      character(len=cl) :: ncdata_loc
      ! bnd_topo_loc: filepath of topo file on local disk
      character(len=cl) :: bnd_topo_loc

      integer :: iret

      character(len=cl) :: errmsg
      character(len=*), parameter :: subname = 'cam_initfiles_open'

      !-----------------------------------------------------------------------

      ! Open initial dataset

      if (initial_run) then
         if (trim(ncdata) == 'ncdata' .or. trim(ncdata) == trim(unset_path_str)) then
            call endrun(subname//': ERROR: Missing initial dataset. '// &
                                 'Please set "ncdata" in the CAM namelist')
         end if
         call cam_get_file(ncdata, ncdata_loc)
         allocate(fh_ini, stat=iret, errmsg=errmsg)
         call check_allocate(iret, subname, 'fh_ini',                   &
                             file=__FILE__, line=__LINE__, errmsg=errmsg)
         call cam_pio_openfile(fh_ini, ncdata_loc, pio_nowrite)
      else
         fh_ini => fh_restart
      end if

      ! Open topography dataset if used.
      if (trim(bnd_topo) /= trim(unset_path_str)) then
         if ((trim(bnd_topo) /= 'bnd_topo') .and. (len_trim(bnd_topo) > 0)) then
            allocate(fh_topo, stat=iret, errmsg=errmsg)
            if (iret /= 0) then
               call endrun(subname//': allocate fh_topo failed with stat: '//&
                           to_str(iret)//', errmsg = '//trim(errmsg))
            end if

            call cam_get_file(bnd_topo, bnd_topo_loc)
            call cam_pio_openfile(fh_topo, bnd_topo_loc, pio_nowrite)
         else
            ! Allow topography data to be read from the initial file if
            ! topo file name is not provided.
            fh_topo => fh_ini
         end if
      else
         nullify(fh_topo)
      end if

   end subroutine cam_initfiles_open

   !=======================================================================

   function initial_file_get_id() result(get_id)
      type(file_desc_t), pointer :: get_id
      get_id => fh_ini
   end function initial_file_get_id

   !=======================================================================

   function topo_file_get_id() result(get_id)
      type(file_desc_t), pointer :: get_id
      get_id => fh_topo
   end function topo_file_get_id

   !=======================================================================

   subroutine cam_initfiles_close()

      if (associated(fh_ini)) then
         if (associated(fh_topo)) then
            if (.not. associated(fh_ini, target=fh_topo)) then
               ! if fh_ini and fh_topo point to different objects then
               !    close fh_topo
               call cam_pio_closefile(fh_topo)
               deallocate(fh_topo)
            end if
            ! if fh_topo is associated, but points to the same object as fh_ini
            ! then it just needs to be nullified.
            nullify(fh_topo)
         end if

         call cam_pio_closefile(fh_ini)
         deallocate(fh_ini)
         nullify(fh_ini)
      end if

   end subroutine cam_initfiles_close

   !=======================================================================

   character(len=cl) function cam_initfiles_get_caseid() result(caseid)

      ! Return the caseid of the previous case (i.e., the one read from the
      !     restart file)

      character(len=*), parameter :: subname = 'cam_initfiles_get_caseid'
      !------------------------------------------------------------------------

      if (initial_run) then
         call endrun (subname//': ERROR: caseid not read from restart file?')
      end if
      caseid = caseid_prev

   end function cam_initfiles_get_caseid

   !=======================================================================

   character(len=cl) function cam_initfiles_get_restdir() result(restdir)

      ! Return directory containing initial restart file

      use cam_filenames, only: get_dir

      character(len=*), parameter :: subname = 'cam_initfiles_get_restdir'
      !------------------------------------------------------------------------

      if (initial_run) then
         call endrun (subname//': ERROR: No restart file available')
      end if

      restdir = get_dir(restart_file)

   end function cam_initfiles_get_restdir

   !===========================================================================

end module cam_initfiles
