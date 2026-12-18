! Copyright (C) 2025 University Corporation for Atmospheric Research (UCAR)
! SPDX-License-Identifier: Apache-2.0

!> This module, part of the MPAS interface, integrates MPAS dynamical core with CAM-SIMA by
!> implementing the necessary APIs and managing their interaction.
!>
!> It contains the instance of MPAS dynamical core, which is used extensively throughout CAM-SIMA.
!> It provides core functionalities such as the initialization, running, and finalization of MPAS
!> dynamical core.
module dyn_comp
    ! Module(s) from MPAS.
    use dyn_mpas_subdriver, only: kind_dyn_mpas => mpas_dynamical_core_real_kind, mpas_dynamical_core_type

    implicit none

    private
    ! Provide APIs required by CAM-SIMA.
    public :: dyn_import_t
    public :: dyn_export_t
    public :: dyn_readnl
    public :: dyn_init
    public :: dyn_run
    public :: dyn_final

    public :: dyn_debug_print
    public :: advected_constituent_index
    public :: kind_dyn_mpas, mpas_dynamical_core

    ! NOTE:
    !> This derived type is not used by MPAS dynamical core. It exists only as a placeholder because CAM-SIMA requires it.
    !> Developers/Maintainers/Users who wish to interact with MPAS dynamical core may do so by using the "instance/object"
    !> below.
    type :: dyn_import_t
    end type dyn_import_t

    ! NOTE:
    !> This derived type is not used by MPAS dynamical core. It exists only as a placeholder because CAM-SIMA requires it.
    !> Developers/Maintainers/Users who wish to interact with MPAS dynamical core may do so by using the "instance/object"
    !> below.
    type :: dyn_export_t
    end type dyn_export_t

    interface
        module subroutine dyn_readnl(namelist_path)
            implicit none
            character(*), intent(in) :: namelist_path
        end subroutine dyn_readnl

        module subroutine dyn_init(cam_runtime_opts, dyn_in, dyn_out)
            use runtime_obj, only: runtime_options
            implicit none
            type(runtime_options), intent(inout) :: cam_runtime_opts
            type(dyn_import_t), intent(in) :: dyn_in
            type(dyn_export_t), intent(in) :: dyn_out
        end subroutine dyn_init

        module subroutine dyn_run()
            implicit none
        end subroutine dyn_run

        module subroutine dyn_final()
            implicit none
        end subroutine dyn_final

        module subroutine dyn_debug_print(level, message, printer)
            implicit none
            integer, intent(in) :: level
            character(*), intent(in) :: message
            integer, optional, intent(in) :: printer
        end subroutine dyn_debug_print
    end interface

    !> CAM-SIMA holds information about all constituents. However, MPAS dynamical core only knows about the advected ones.
    !> This array contains the indexes of constituents advected by MPAS dynamical core. For example, if CAM-SIMA has
    !> 5 constituents in total, and MPAS dynamical core only advects the 1st, 3rd, and 4th ones, then this array
    !> will be [1, 3, 4].
#ifdef __NVCOMPILER
    !> In Fortran, module variables are "host-associated" in their submodules rather than "use-associated". Therefore,
    !> submodule procedures are still allowed to modify `protected` module variables. However, nvfortran (as of version 26.11)
    !> implements the Fortran standard incorrectly, blocking submodule procedures from modifying `protected` module variables.
    !> Drop the `protected` attribute as a workaround.
    integer, allocatable :: advected_constituent_index(:)
#else
    !> Keep the `protected` attribute for the other compilers.
    integer, allocatable, protected :: advected_constituent_index(:)
#endif

    !> The "instance/object" of MPAS dynamical core.
    type(mpas_dynamical_core_type) :: mpas_dynamical_core
end module dyn_comp
