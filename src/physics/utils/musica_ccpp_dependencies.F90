! Copyright (C) 2024-2025 University Corporation for Atmospheric Research
! SPDX-License-Identifier: Apache-2.0
module musica_ccpp_dependencies
!--------------------------------------------------------------------------
!
! This module temporarily provides initial concentrations for the species
! of the MUSICA suite, which has no initial-condition data of its own.
! The values are realistic but are not based on the actual model state.
! It should be removed once those species are initialized from data.
!
! The photolysis inputs it used to prescribe now come from the model:
! the wavelength grid and extraterrestrial flux from the
! photolysis_extraterrestrial_flux scheme, and surface albedo and
! temperature from the coupler.
!
! IMPORTANT: This module must be completely removed before doing any actual
!            science with MUSICA chemistry in CAM-SIMA.
!
!--------------------------------------------------------------------------

  use ccpp_kinds,   only: kind_phys

  implicit none
  private

  public :: musica_ccpp_dependencies_init, set_initial_musica_concentrations

  !> Data structure for MUSICA species information
  type, private :: species_t
    character(len=:), allocatable :: name
    real(kind_phys)               :: initial_mixing_ratio = 0.0_kind_phys ! kg kg-1
    integer                       :: constituent_index = -1 ! index in the CCPP constituents array
  end type species_t

  interface species_t
    procedure species_t_constructor
  end interface species_t

  !> Indicator of whether MUSICA suite is being used
  logical :: is_musica_suite = .false.

  !> Set of species for TUV-x
  type(species_t), allocatable :: tuvx_species(:)

!==============================================================================
contains
!==============================================================================

  function species_t_constructor(name, initial_mixing_ratio) result(this)

    !-----------------------------------------------------------------------
    !
    ! Constructor for MUSICA species object
    !
    !-----------------------------------------------------------------------

    character(len=*), intent(in) :: name
    real(kind_phys),  intent(in) :: initial_mixing_ratio ! kg kg-1
    type(species_t)              :: this

    this%name = name
    this%initial_mixing_ratio = initial_mixing_ratio

  end function species_t_constructor

  subroutine initialize_musica_species_constituents(constituents_properties, &
              errmsg, errcode)

    !-----------------------------------------------------------------------
    !
    ! Initialize temporary MUSICA species constituents.
    !
    !-----------------------------------------------------------------------

    use ccpp_constituent_prop_mod, only: ccpp_constituent_prop_ptr_t
    use ccpp_scheme_utils,         only: ccpp_constituent_index
    use cam_logfile,               only: iulog
    use spmd_utils,                only: primary_process => masterproc

    type(ccpp_constituent_prop_ptr_t), pointer, intent(in) :: constituents_properties(:)
    character(len=512),                         intent(out) :: errmsg
    integer,                                    intent(out) :: errcode

    ! local variables
    integer, parameter           :: num_tuvx_constituents = 4
    integer                      :: position
    integer                      :: constituent_index
    integer                      :: i_species

    if (.not. associated(constituents_properties)) then
      errcode = 1
      errmsg = '[MUSICA Error] The pointer to the constituents properties object is not associated.'
      return
    end if

    allocate (tuvx_species(num_tuvx_constituents), stat=errcode, errmsg=errmsg)
    if (errcode /= 0) return

    tuvx_species(1) = species_t(&
        'cloud_liquid_water_mixing_ratio_wrt_moist_air_and_condensed_water', 0.0000060_kind_phys)
    tuvx_species(2) = species_t('air', 1.0_kind_phys)
    tuvx_species(3) = species_t('O2', 0.21_kind_phys)
    tuvx_species(4) = species_t('O3', 4.0e-6_kind_phys)

    do i_species = 1, num_tuvx_constituents
      call ccpp_constituent_index(trim(tuvx_species(i_species)%name), &
                                  tuvx_species(i_species)%constituent_index, errcode, errmsg)
      if (errcode /= 0) return
    end do

  end subroutine initialize_musica_species_constituents

  subroutine set_initial_musica_concentrations(constituents_array, constituent_properties)

    use cam_abortutils,            only: endrun
    use ccpp_constituent_prop_mod, only: ccpp_constituent_prop_ptr_t
    use musica_ccpp_species,       only: micm_species_set

    !-----------------------------------------------------------------------
    !
    ! Set initial concentrations for MUSICA species.
    !
    !-----------------------------------------------------------------------

    real(kind_phys), intent(inout) :: constituents_array(:,:,:)
    type(ccpp_constituent_prop_ptr_t), pointer, intent(inout) :: constituent_properties(:)

    ! local variables
    integer            :: i_species, i_constituent
    character(len=512) :: errmsg
    integer            :: errcode
    real(kind_phys)    :: default_value

    ! Don't do anything if MUSICA suite is not being used
    if (.not. is_musica_suite) return

    if (.not. allocated(tuvx_species)) then
      errmsg = '[MUSICA Error] MUSICA species are not initialized.'
      call endrun(errmsg, file=__FILE__, line=__LINE__)
    end if

    do i_species = 1, size(tuvx_species)
      constituents_array(:,:,tuvx_species(i_species)%constituent_index) = &
        tuvx_species(i_species)%initial_mixing_ratio
    end do

    do i_species = 1, size(micm_species_set)
      i_constituent = micm_species_set(i_species)%index_constituent_props
      call constituent_properties(i_constituent)%default_value( &
            default_value, errcode, errmsg)
      if (errcode /= 0) then
        call endrun(errmsg, file=__FILE__, line=__LINE__)
      end if
      constituents_array(:,:,i_constituent) = default_value
    end do

  end subroutine set_initial_musica_concentrations

  subroutine musica_ccpp_dependencies_init(constituents_properties, phys_suite_name)

    use cam_abortutils,            only: endrun
    use cam_logfile,               only: iulog
    use spmd_utils,                only: primary_process => masterproc
    use ccpp_constituent_prop_mod, only: ccpp_constituent_prop_ptr_t

    !-----------------------------------------------------------------------
    !
    ! Initialize the MUSICA scheme dependencies.
    !
    !-----------------------------------------------------------------------

    type(ccpp_constituent_prop_ptr_t), pointer, intent(in) :: constituents_properties(:)
    character(len=*),                           intent(in) :: phys_suite_name ! name of the physics suite being run

    ! local variables
    character(len=512)          :: errmsg
    integer                     :: errcode

    ! Check if a MUSICA configuration is being used.  If not then just exit.
    if (trim(phys_suite_name) /= 'musica') return
    is_musica_suite = .true.

    if (primary_process) then
        write(iulog,*) 'WARNING: Using placeholder initial concentrations for MUSICA chemistry.'
    end if

    call initialize_musica_species_constituents(constituents_properties, errmsg, errcode)
    if (errcode /= 0) then
      call endrun(errmsg, file=__FILE__, line=__LINE__)
    end if

  end subroutine musica_ccpp_dependencies_init

end module musica_ccpp_dependencies
