! Copyright (C) 2024-2025 University Corporation for Atmospheric Research
! SPDX-License-Identifier: Apache-2.0
module orbital_data
!--------------------------------------------------------------------------
!
! Provides access to conditions calculated based on the Earth's orbit.
!
!--------------------------------------------------------------------------

  use ccpp_kinds,    only: kind_phys
  use shr_orb_mod,   only: FILL_R8 => SHR_ORB_UNDEF_REAL
  use physics_types, only: coszrs_rad
  use runtime_obj,   only: cam_runtime_opts

  implicit none
  private

  public :: orbital_data_init, orbital_data_advance

  !> \section arg_table_orbital_data Argument Table
  !! \htmlinclude arg_table_orbital_data.html
  !!
  real(kind_phys),              protected, public :: solar_declination  = FILL_R8 ! Solar declination angle [radians]
  real(kind_phys),              protected, public :: earth_sun_distance = FILL_R8 ! Earth-sun distance [AU]
  real(kind_phys), allocatable, protected, public :: solar_zenith_angle(:)        ! Solar zenith angle (column) [radians]

  ! Local parameters
  character(len=*), parameter :: module_name = '(orbital_data)'

!=======================================================================
contains
!=======================================================================

  subroutine orbital_data_init(number_of_columns)

    use cam_abortutils, only: check_allocate

    !-----------------------------------------------------------------------
    !
    ! Initialize the orbital data module.
    !
    !-----------------------------------------------------------------------

    integer, intent(in) :: number_of_columns

    integer :: error_code
    character(len=256) :: errmsg
    character(len=*), parameter :: subroutine_name = &
        trim(module_name)//':(orbital_data_init)'
   
    allocate(solar_zenith_angle(number_of_columns), source=FILL_R8, &
             stat=error_code, errmsg=errmsg)
    call check_allocate(error_code, subroutine_name, &
                        'solar_zenith_angle(number_of_columns)', &
                        file=__FILE__, line=__LINE__, errmsg=errmsg)
   
  end subroutine orbital_data_init

  !=======================================================================

  subroutine orbital_data_advance(calendar_day, latitudes, longitudes, use_rad_uniform_angle, &
               rad_uniform_angle, dt_avg)
   
    !-----------------------------------------------------------------------
    !
    ! Advance the orbital data to the current simulation time.
    !
    !-----------------------------------------------------------------------
   
    use shr_orb_mod,     only: shr_orb_decl, shr_orb_cosz
    use cam_control_mod, only: eccen, mvelpp, lambm0, obliqr
    use phys_vars_init_check, only: mark_as_initialized

    real(kind_phys), intent(in) :: calendar_day  ! Fractional Julian calendar day (1.xx to 365.xx)
    real(kind_phys), intent(in) :: latitudes(:)  ! Centered latitude (column) [radians]
    real(kind_phys), intent(in) :: longitudes(:) ! Centered longitude (column) [radians]
    real(kind_phys), intent(in) :: rad_uniform_angle
    real(kind_phys), intent(in) :: dt_avg
    logical,         intent(in) :: use_rad_uniform_angle

    integer :: i

    ! Compute the solar declination angle [radians] and Earth-sun distance [AU]
    call shr_orb_decl(calendar_day, eccen, mvelpp, lambm0, obliqr, &
                      solar_declination, earth_sun_distance)
   
    ! Compute the solar zenith angle [radians]
    do i = 1, size(latitudes)
      ! Clamp to [-1,1] so roundoff in the cosine cannot make acos return NaN
      solar_zenith_angle(i) = acos(max(-1.0_kind_phys, min(1.0_kind_phys, &
                                   shr_orb_cosz(calendar_day, latitudes(i), &
                                                longitudes(i), solar_declination))))
    end do

    ! Compute the cosine of solar zenith angle for radiation [radians]
    ! Don't compute this if we're running with snapshot files
    if (trim(cam_runtime_opts%get_dycore()) /= 'null') then
       if (use_rad_uniform_angle) then
          do i = 1, size(latitudes)
             coszrs_rad(i) = shr_orb_cosz(calendar_day, latitudes(i), longitudes(i), &
                                      solar_declination, dt_avg, uniform_angle=rad_uniform_angle)
          end do
       else
          do i = 1, size(latitudes)
             ! if dt_avg /= 0, it triggers using avg coszrs
             coszrs_rad(i) = shr_orb_cosz(calendar_day, latitudes(i), longitudes(i), &
                                      solar_declination, dt_avg)
          end do
       end if
       call mark_as_initialized('cosine_of_solar_zenith_angle_for_radiation')
    end if
   
   end subroutine orbital_data_advance

  !=======================================================================

end module orbital_data
   
