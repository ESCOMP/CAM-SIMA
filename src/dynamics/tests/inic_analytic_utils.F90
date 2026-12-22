module inic_analytic_utils

  !-----------------------------------------------------------------------
  !
  ! Purpose: Set analytic initial conditions based on input coordinates
  !
  !
  !-----------------------------------------------------------------------
  use cam_logfile,         only: iulog
  use shr_kind_mod,        only: r8 => shr_kind_r8
  use cam_abortutils,      only: endrun
  use shr_sys_mod,         only: shr_sys_flush

  implicit none
  private

  ! Public interfaces
  public :: analytic_ic_readnl   ! Read dyn_test_nl namelist
  public :: analytic_ic_active   ! .true. if analytic IC should be set
  public :: analytic_ic_is_moist ! .true. if IC are moist

  ! Private module variables
  integer,                   parameter         :: scheme_len = 32
  logical                                      :: moist = .false.

  ! Protected resource
  character(len=scheme_len), public, protected :: analytic_ic_type = 'none'

!==============================================================================
CONTAINS
!==============================================================================

  pure logical function analytic_ic_active() result(is_active)
    is_active = (trim(analytic_ic_type) /= 'none')
  end function analytic_ic_active

  pure logical function analytic_ic_is_moist() result(is_moist)
    is_moist = moist
  end function analytic_ic_is_moist

  subroutine analytic_ic_readnl(nlfile)

    use mpi,            only: MPI_CHARACTER, MPI_LOGICAL
    use shr_nl_mod,     only: find_group_name => shr_nl_find_group_name
    use spmd_utils,     only: masterproc, masterprocid, mpicom
    use shr_string_mod, only: shr_string_toLower
    use shr_kind_mod,   only: cl => shr_kind_cl

    ! Dummy argument
    character(len=*), intent(in)   :: nlfile  ! filepath of namelist input file

    !
    ! Local variables
    integer                        :: unitn, ierr
    logical                        :: nl_not_found
    character(len=128)             :: msg
    character(len=cl)              :: io_errmsg
    character(len=*), parameter    :: subname = 'ANALYTIC_IC_READNL'

#ifdef ANALYTIC_IC
    ! History namelist items
    namelist /analytic_ic_nl/ analytic_ic_type

    if (masterproc) then
      open(newunit=unitn, file=trim(nlfile), status='old', action='read')
      call find_group_name(unitn, 'analytic_ic_nl', status=ierr)
      if (ierr == 0) then
        nl_not_found = .false.
        write(iulog, *) 'Read in analytic_ic_nl namelist from: ',trim(nlfile)
        read(unitn, analytic_ic_nl, iostat=ierr, iomsg=io_errmsg)
        if (ierr /= 0) then
          write(msg, '(a,i0)')                                             &
               ': ERROR reading namelist, analytic_ic_nl, iostat = ', ierr
          call endrun(subname//trim(msg)//': '//trim(io_errmsg))
        end if
      else
        nl_not_found = .true.
      end if
      close(unitn)

      analytic_ic_type = shr_string_toLower(analytic_ic_type)
    end if

    ! Broadcast namelist variables
    call mpi_bcast(analytic_ic_type, len(analytic_ic_type), MPI_CHARACTER, masterprocid, mpicom, ierr)
    call mpi_bcast(nl_not_found, 1, MPI_LOGICAL, masterprocid, mpicom, ierr)

    if (nl_not_found) then
       ! If analytic IC functionality is turned on (via a configure switch), then
       ! build-namelist supplies the namelist group.  If not found then nothing
       ! to do.
       return
    else
       select case(trim(analytic_ic_type))
       case('held_suarez_1994')
          msg = 'Dynamics state will be set to Held-Suarez (1994) initial conditions.'
       case('moist_baroclinic_wave_dcmip2016')
          moist = .true.
          msg = 'Dynamics state will be set to a moist baroclinic wave initial condition used in DCMIP 2016.'
       case('dry_baroclinic_wave_dcmip2016')
          moist = .false.
          msg = 'Dynamics state will be set to a dry baroclinic wave initial condition used in DCMIP 2016.'
       case('dry_baroclinic_wave_jw2006')
          moist = .false.
          msg = 'Dynamics state will be set to a dry baroclinic wave initial condition as described in JW2006.'
       case('us_standard_atmosphere')
          moist = .false.
          msg = 'static atmospheric state (u,v)=0, standard lapse rate for T, PS is hydrostatic equilibrium with topography.'
       case('none')
          msg = subname//': ERROR: analytic_ic_type must be set'
          write(iulog, *) msg
          call endrun(msg)
       case default
          msg = subname//': ERROR: analytic_ic_type not recognized: '//trim(analytic_ic_type)
          write(iulog, *) msg
          call endrun(msg)
       end select

    end if

    ! Write out initial condition scheme info
    if (masterproc) then
       write(iulog, *) msg
    end if
#else
    analytic_ic_type = 'none'
    moist = .false.
#endif

  end subroutine analytic_ic_readnl

end module inic_analytic_utils
