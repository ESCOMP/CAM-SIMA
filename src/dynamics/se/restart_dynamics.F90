module restart_dynamics

! Write and read dynamics fields from the restart file.  For exact restart
! it is necessary to write all element data, including duplicate columns,
! to the file.  The namelist option, se_write_restart_unstruct, is
! available to write just the unique columns to the restart file using the
! same unstructured grid used by the history and initial files.  This
! results in the introduction of a roundoff size difference on restart, but
! writes the fields in the unstructured grid format which is easier to
! modify if the user desires to introduce perturbations or other
! adjustments into the run.  The restart file containing the unstructured
! grid format may also be used for an initial run.


use pio,              only: var_desc_t, io_desc_t

implicit none
private

public :: init_restart_dynamics
public :: write_restart_dynamics
public :: read_restart_dynamics

! these variables are module data so they can be shared between the
! file definition and write phases
type(var_desc_t)              :: psdry_desc, udesc, vdesc, tdesc
type(var_desc_t), allocatable :: qdesc_dp(:)
type(var_desc_t)              :: dp_fvm_desc
type(var_desc_t), pointer     :: c_fvm_desc(:)

integer, private :: nelem_tot = -1 ! Correct total number of elements

! PIO decompositions for the element-layout ('nenpnp') restart fields.
type(io_desc_t)  :: iodesc2d, iodesc3d
logical :: decomps_initialized = .false.

!=========================================================================================
contains
!=========================================================================================

subroutine init_nelem_tot()
  use spmd_utils,     only: mpicom
  use mpi,            only: mpi_integer, mpi_sum
  use dimensions_mod, only: nelemd

  integer :: ierr

  if (nelem_tot < 0) then
    call MPI_Allreduce(nelemd, nelem_tot, 1, MPI_INTEGER, MPI_SUM, mpicom, ierr)
  end if
end subroutine init_nelem_tot

subroutine init_restart_dynamics(file, dyn_out)
   use hycoef,           only: init_restart_hycoef
   use cam_ccpp_cap,              only: cam_model_const_properties
   use ccpp_constituent_prop_mod, only: ccpp_constituent_prop_ptr_t
   use pio, only: file_desc_t, pio_global, pio_unlimited, pio_double, pio_seterrorhandling
   use pio, only: pio_bcast_error, pio_def_dim, pio_def_var, pio_put_att
   use dyn_comp, only: dyn_export_t, write_restart_unstruct, advected_constituent_index
   use cam_grid_support, only: cam_grid_header_info_t, cam_grid_id
   use cam_grid_support, only: cam_grid_write_attr
   use dimensions_mod,   only: np, npsq, ne, use_cslam, qsize
   use cam_abortutils,   only: check_allocate
   ! Define dimensions, variables, attributes for restart file.

   ! This is not really an "init" routine.  It is called before
   ! write_restart_dynamics every time a restart is written.

   ! arguments
   type(file_desc_t),  intent(inout) :: file
   type(dyn_export_t), intent(in)    :: dyn_out

   ! local variables
   integer :: i
   integer :: vdimids(2)
   integer :: nlev_dimid
   integer :: ncol_dimid
   integer :: ncol_fvm_dimid
   integer :: time_dimid

   integer :: ierr, err_handling

   integer :: grid_id
   type(cam_grid_header_info_t) :: info
   integer :: m_index
   integer :: num_advected_const
   type(ccpp_constituent_prop_ptr_t), pointer :: const_props(:)
   character(len=512) :: errmsg
   character(len=256) :: const_diag_name
   character(len=*), parameter :: subname = 'init_restart_dynamics'

   !----------------------------------------------------------------------------

   call init_nelem_tot()
   call init_restart_hycoef(file, vdimids)
   nlev_dimid = vdimids(1)

   call pio_seterrorhandling(File, pio_bcast_error, err_handling)

   ierr = pio_def_dim(File, 'time', pio_unlimited, time_dimid)

   ! GLL restart fields

   ! number of columns written to restart depends on whether all columns in the
   ! element structures are written, or just the unique columns (unstructured grid)
   if (write_restart_unstruct) then
      grid_id = cam_grid_id('GLL')
      call cam_grid_write_attr(File, grid_id, info)
      ncol_dimid = info%get_hdimid(1)
   else
      ierr = pio_def_dim(File,'nenpnp', nelem_tot*npsq, ncol_dimid)
      ierr = pio_put_att(File, pio_global, 'ne', ne)
      ierr = pio_put_att(File, pio_global, 'np', np)
   end if

   ierr = pio_def_var(File, 'PSDRY', pio_double, [ncol_dimid, time_dimid], psdry_desc)
   ierr = pio_def_var(File, 'U', pio_double, [ncol_dimid, nlev_dimid, time_dimid], Udesc)
   ierr = pio_def_var(File, 'V', pio_double, [ncol_dimid, nlev_dimid, time_dimid], Vdesc)
   ierr = pio_def_var(File, 'T', pio_double, [ncol_dimid, nlev_dimid, time_dimid], Tdesc)

   const_props => cam_model_const_properties()
   num_advected_const = size(advected_constituent_index)
   allocate(qdesc_dp(qsize), stat=ierr, errmsg=errmsg)
   call check_allocate(ierr, subname, 'qdesc_dp', &
                           file=__FILE__, line=__LINE__, errmsg=errmsg)
   do m_index = 1, qsize
      ! Grab constituent diagnostic name:
      call const_props(gll_const_index(m_index))%diagnostic_name(const_diag_name)
      ierr = pio_def_var(File,'dp'//trim(const_diag_name), pio_double, &
                         [ncol_dimid, nlev_dimid, time_dimid], Qdesc_dp(m_index))
   end do

   ! CSLAM restart fields

   if (use_cslam) then

      grid_id = cam_grid_id('FVM')
      call cam_grid_write_attr(File, grid_id, info)
      ncol_fvm_dimid = info%get_hdimid(1)

      ierr = pio_def_var(File, 'dp_fvm', pio_double, &
         [ncol_fvm_dimid, nlev_dimid, time_dimid], dp_fvm_desc)

      allocate(c_fvm_desc(num_advected_const), stat=ierr, errmsg=errmsg)
      call check_allocate(ierr, subname, 'c_fvm_desc', &
                           file=__FILE__, line=__LINE__, errmsg=errmsg)
      do m_index = 1, num_advected_const
         call const_props(advected_constituent_index(m_index))%diagnostic_name(const_diag_name)
         ierr = pio_def_var(File, trim(const_diag_name)//'_fvm', pio_double, &
            [ncol_fvm_dimid, nlev_dimid, time_dimid], c_fvm_desc(m_index))
      end do

   end if

   call pio_seterrorhandling(File, err_handling)

end subroutine init_restart_dynamics

!=========================================================================================

subroutine write_restart_dynamics(File, dyn_out)
   use control_mod,               only: qsplit
   use pio,                       only: file_desc_t, pio_offset_kind, io_desc_t, pio_double
   use pio,                       only: pio_initdecomp, pio_setframe, pio_write_darray
   use dyn_comp,                  only: dyn_export_t, write_restart_unstruct, advected_constituent_index
   use dyn_grid,                  only: timelevel
   use cam_grid_support,          only: cam_grid_id, cam_grid_write_var, cam_grid_get_decomp, cam_grid_dimensions
   use element_mod,               only: element_t
   use fvm_control_volume_mod,    only: fvm_struct
   use hycoef,                    only: write_restart_hycoef
   use se_dyn_time_mod,           only: TimeLevel_Qdp
   use parallel_mod,              only: par
   use dimensions_mod,            only: nc, np, npsq, ne, nelemd, use_cslam, nlev, qsize
   use cam_pio_utils,             only: pio_subsystem
   use thread_mod,                only: horz_num_threads
   use spmd_utils,                only: iam
   use shr_kind_mod,              only: r8 => shr_kind_r8
   use cam_abortutils,            only: check_allocate

   type(file_desc_t), intent(inout) :: File
   type(dyn_export_t), intent(in)   :: dyn_out

   ! local variables
   integer(pio_offset_kind), parameter :: t_idx = 1

   type(element_t),  pointer :: elem(:)
   type(fvm_struct), pointer :: fvm(:)

   integer :: tl, tlqdp
   integer :: i, ie, ii, j, k
   integer :: m_index
   integer :: ierr

   integer :: grid_id
   integer :: grid_dimlens(2)

   integer :: array_lens(3)
   integer :: file_lens(2)
   type(io_desc_t), pointer :: iodesc3d_fvm
   real(r8),    allocatable :: buf3d(:,:,:)
   character(len=256)       :: errmsg

   character(len=*), parameter :: sub = 'write_restart_dynamics'
   !----------------------------------------------------------------------------

   call write_restart_hycoef(File)

   tl = timelevel%n0
   call TimeLevel_Qdp(timelevel, qsplit, tlQdp)

   if (iam < par%nprocs) then
      elem => dyn_out%elem
      fvm => dyn_out%fvm
   else
      allocate (elem(0), fvm(0))
   end if

   ! write fields on GLL grid

   if (write_restart_unstruct) then
      call write_unstruct()
   else
      call write_elem()
   end if

   ! write CSLAM fields

   if (use_cslam) then

      grid_id = cam_grid_id('FVM')

      ! write coords for FVM grid
      call cam_grid_write_var(File, grid_id)

      call cam_grid_dimensions(grid_id, grid_dimlens)
      allocate(buf3d(nc*nc,nlev,nelemd), stat=ierr, errmsg=errmsg)
      call check_allocate(ierr, sub, 'buf3d', &
                           file=__FILE__, line=__LINE__, errmsg=errmsg)
      array_lens = [nc*nc, nlev, nelemd]
      file_lens  = [grid_dimlens(1), nlev]
      call cam_grid_get_decomp(grid_id, array_lens, file_lens, pio_double, iodesc3d_fvm)

      do ie = 1, nelemd
         do k = 1, nlev
            ii = 1
            do j = 1, nc
               do i = 1, nc
                  buf3d(ii,k,ie) = fvm(ie)%dp_fvm(i,j,k)
                  ii = ii + 1
               end do
            end do
         end do
      end do
      call pio_setframe(file, dp_fvm_desc, t_idx)
      call pio_write_darray(file, dp_fvm_desc, iodesc3d_fvm, buf3d, ierr)

      do m_index = 1, size(advected_constituent_index)
         do ie = 1, nelemd
            do k = 1, nlev
               ii = 1
               do j = 1, nc
                  do i = 1, nc
                     buf3d(ii,k,ie) = fvm(ie)%c(i,j,k,m_index)
                     ii = ii + 1
                  end do
               end do
            end do
         end do
         call pio_setframe(file, c_fvm_desc(m_index), t_idx)
         call pio_write_darray(file, c_fvm_desc(m_index), iodesc3d_fvm, buf3d, ierr)
      end do

      deallocate(c_fvm_desc)
      deallocate(buf3d)

   end if

   if (iam >= par%nprocs) then
      deallocate(elem, fvm)
   end if

!-------------------------------------------------------------------------------
contains
!-------------------------------------------------------------------------------

subroutine write_elem()

   ! local variables
   integer          :: i, ie, j, k
   integer          :: ierr
   integer, pointer :: ldof(:)

   real(kind=r8), pointer :: var3d(:,:,:,:), var2d(:,:,:)
   !----------------------------------------------------------------------------

   if (.not. decomps_initialized) then
      ldof => get_restart_decomp(elem, 1)
      call pio_initdecomp(pio_subsystem, pio_double, [nelem_tot*npsq], ldof, iodesc2d)
      deallocate(ldof)

      ldof => get_restart_decomp(elem, nlev)
      call pio_initdecomp(pio_subsystem, pio_double, [nelem_tot*npsq,nlev], ldof, iodesc3d)
      deallocate(ldof)

      decomps_initialized = .true.
   end if

   allocate(var2d(np,np,nelemd), stat=ierr, errmsg=errmsg)
   call check_allocate(ierr, sub, 'var2d', &
                        file=__FILE__, line=__LINE__, errmsg=errmsg)
   allocate(var3d(np,np,nelemd,nlev), stat=ierr, errmsg=errmsg)
   call check_allocate(ierr, sub, 'var3d', &
                        file=__FILE__, line=__LINE__, errmsg=errmsg)

   !$omp parallel do num_threads(horz_num_threads) private(ie, j, i)
   do ie = 1, nelemd
      do j = 1, np
         do i = 1, np
            var2d(i,j,ie) = elem(ie)%state%psdry(i,j)
         end do
      end do
   end do
   call pio_setframe(File, psdry_desc, t_idx)
   call pio_write_darray(File, psdry_desc, iodesc2d, var2d, ierr)

   !$omp parallel do num_threads(horz_num_threads) private(ie, k, j, i)
   do ie = 1, nelemd
      do k = 1, nlev
         do j = 1, np
            do i = 1, np
               var3d(i,j,ie,k) = elem(ie)%state%V(i,j,1,k,tl)
            end do
         end do
      end do
   end do
   call pio_setframe(File, Udesc, t_idx)
   call pio_write_darray(File, Udesc, iodesc3d, var3d, ierr)

   !$omp parallel do num_threads(horz_num_threads) private(ie, k, j, i)
   do ie = 1, nelemd
      do k = 1, nlev
         do j = 1, np
            do i = 1, np
               var3d(i,j,ie,k) = elem(ie)%state%V(i,j,2,k,tl)
            end do
         end do
      end do
   end do
   call pio_setframe(File, Vdesc, t_idx)
   call pio_write_darray(File, Vdesc, iodesc3d, var3d, ierr)

   !$omp parallel do num_threads(horz_num_threads) private(ie, k, j, i)
   do ie = 1, nelemd
      do k = 1, nlev
         do j = 1, np
            do i = 1, np
               var3d(i,j,ie,k) = elem(ie)%state%T(i,j,k,tl)
            end do
         end do
      end do
   end do
   call pio_setframe(File, Tdesc, t_idx)
   call pio_write_darray(File, Tdesc, iodesc3d, var3d, ierr)

   do m_index = 1, qsize
      !$omp parallel do num_threads(horz_num_threads) private(ie, k, j, i)
      do ie = 1, nelemd
         do k = 1, nlev
            do j = 1, np
               do i = 1, np
                  var3d(i,j,ie,k) = elem(ie)%state%Qdp(i,j,k,m_index,tlQdp)
               end do
            end do
         end do
      end do
      call pio_setframe(File, Qdesc_dp(m_index), t_idx)
      call pio_write_darray(File, Qdesc_dp(m_index), iodesc3d, var3d, ierr)
   end do

   deallocate(var2d)
   deallocate(var3d)
   deallocate(qdesc_dp)

end subroutine write_elem

!-------------------------------------------------------------------------------

subroutine write_unstruct()

   ! local variables
   integer          :: i, ie, ii, j, k
   integer          :: ierr

   integer :: array_lens_3d(3), array_lens_2d(2)
   integer :: file_lens_2d(2), file_lens_1d(1)

   type(io_desc_t), pointer :: iodesc
   real(r8),    allocatable :: var2d(:,:), var3d(:,:,:)
   !----------------------------------------------------------------------------

   grid_id = cam_grid_id('GLL')

   ! write coordinate variables for unstructured GLL grid
   call cam_grid_write_var(File, grid_id)

   ! create map for distributed write
   call cam_grid_dimensions(grid_id, grid_dimlens)

   ! create map for distributed write of 2D fields
   array_lens_2d = [npsq, nelemd]
   file_lens_1d  = [grid_dimlens(1)]
   call cam_grid_get_decomp(grid_id, array_lens_2d, file_lens_1d, pio_double, iodesc)

   allocate(var2d(npsq,nelemd), stat=ierr, errmsg=errmsg)
   call check_allocate(ierr, sub, 'var2d', &
                        file=__FILE__, line=__LINE__, errmsg=errmsg)

   do ie = 1, nelemd
      ii = 1
      do j = 1, np
         do i = 1, np
            var2d(ii,ie) = elem(ie)%state%psdry(i,j)
            ii = ii + 1
         end do
      end do
   end do
   call pio_setframe(File, psdry_desc, t_idx)
   call pio_write_darray(File, psdry_desc, iodesc, var2d, ierr)

   nullify(iodesc)
   deallocate(var2d)

   ! create map for distributed write of 3D fields
   array_lens_3d = [npsq, nlev, nelemd]
   file_lens_2d  = [grid_dimlens(1), nlev]
   call cam_grid_get_decomp(grid_id, array_lens_3d, file_lens_2d, pio_double, iodesc)

   allocate(var3d(npsq,nlev,nelemd), stat=ierr, errmsg=errmsg)
   call check_allocate(ierr, sub, 'var3d', &
                        file=__FILE__, line=__LINE__, errmsg=errmsg)

   do ie = 1, nelemd
      do k = 1, nlev
         ii = 1
         do j = 1, np
            do i = 1, np
               var3d(ii,k,ie) = elem(ie)%state%V(i,j,1,k,tl)
               ii = ii + 1
            end do
         end do
      end do
   end do
   call pio_setframe(File, Udesc, t_idx)
   call pio_write_darray(File, Udesc, iodesc, var3d, ierr)

   do ie = 1, nelemd
      do k = 1, nlev
         ii = 1
         do j = 1, np
            do i = 1, np
               var3d(ii,k,ie) = elem(ie)%state%V(i,j,2,k,tl)
               ii = ii + 1
            end do
         end do
      end do
   end do
   call pio_setframe(File, Vdesc, t_idx)
   call pio_write_darray(File, Vdesc, iodesc, var3d, ierr)

   do ie = 1, nelemd
      do k = 1, nlev
         ii = 1
         do j = 1, np
            do i = 1, np
               var3d(ii,k,ie) = elem(ie)%state%T(i,j,k,tl)
               ii = ii + 1
            end do
         end do
      end do
   end do
   call pio_setframe(File, Tdesc, t_idx)
   call pio_write_darray(File, Tdesc, iodesc, var3d, ierr)

   do m_index = 1, qsize
      !$omp parallel do num_threads(horz_num_threads) private(ie, k, j, i, ii)
      do ie = 1, nelemd
         do k = 1, nlev
            ii = 1
            do j = 1, np
               do i = 1, np
                  var3d(ii,k,ie) = elem(ie)%state%Qdp(i,j,k,m_index,tlQdp)
                  ii = ii + 1
               end do
            end do
         end do
      end do
      call pio_setframe(File, Qdesc_dp(m_index), t_idx)
      call pio_write_darray(File, Qdesc_dp(m_index), iodesc, var3d, ierr)
   end do

   deallocate(var3d)
   deallocate(qdesc_dp)

end subroutine write_unstruct

!-------------------------------------------------------------------------------

end subroutine write_restart_dynamics

!=========================================================================================

subroutine read_restart_dynamics(restart_file, dyn_in, dyn_out)
   use dyn_comp, only: dyn_import_t, dyn_export_t
   use pio,      only: file_desc_t, pio_offset_kind, io_desc_t, pio_bcast_error, &
                       pio_global, pio_noerr, pio_double, pio_inq_dimlen, &
                       pio_inq_dimid, pio_inq_varid, pio_get_att, &
                       pio_seterrorhandling, pio_read_darray, pio_setframe, &
                       pio_initdecomp, pio_freedecomp
   use cam_field_read,   only: cam_read_field
   use shr_kind_mod,     only: r8 => shr_kind_r8, i8=>shr_kind_i8
   use dyn_grid,         only: timelevel, fvm, elem, edgebuf
   use cam_grid_support, only: max_hcoordname_len, cam_grid_id, cam_grid_dimensions
   use edgetype_mod,     only: edgebuffer_t
   use edge_mod,         only: initEdgeBuffer
   use parallel_mod,     only: par
   use spmd_utils,       only: iam, masterproc
   use cam_logfile,      only: iulog
   use dimensions_mod,   only: np, npsq, ne, nc, nelemd, use_cslam, nlev, ntrac, qsize
   use cam_pio_utils,    only: pio_subsystem, cam_pio_handle_error
   use ref_pres,         only: ptop_ref
   use hycoef,           only: hybi, hyai, ps0
   use control_mod,      only: qsplit
   use bndry_mod,        only: bndry_exchange
   use cam_abortutils,   only: endrun
   use dyn_comp,         only: dyn_init, advected_constituent_index
   use dyn_comp,         only: set_advected_constituent_index
   use runtime_obj,      only: cam_runtime_opts
   use se_dyn_time_mod,  only: TimeLevel_Qdp
   use cam_ccpp_cap,     only: cam_model_const_properties, cam_ccpp_number_constituents
   use cam_abortutils,   only: check_allocate
   use shr_kind_mod,     only: cl=>shr_kind_cl, cx=>shr_kind_cx
   use ccpp_constituent_prop_mod, only: ccpp_constituent_prop_ptr_t

   type(file_desc_t),  intent(inout) :: restart_file
   type(dyn_import_t), intent(inout) :: dyn_in
   type(dyn_export_t), intent(inout) :: dyn_out

   ! local variables
   integer(pio_offset_kind), parameter :: t_idx = 1

   integer :: tl, tlQdp
   integer :: i, ie, ii, k, m, j
   integer :: ierr, err_handling
   integer :: fne, fnp, fnlev, fnc
   integer :: hdim_len, ncols_fvm

   integer :: num_advected_const

   integer :: nlev_dimid
   integer :: ncol_dimid
   integer :: ncol_fvm_dimid

   type(var_desc_t) :: udesc
   type(var_desc_t) :: vdesc
   type(var_desc_t) :: tdesc
   type(var_desc_t) :: psdry_desc
   type(var_desc_t), allocatable :: qdesc_dp(:)

   integer :: grid_id
   integer :: grid_dimlens(2)
   character(len=max_hcoordname_len) :: dimname1, dimname2

   real(r8),    allocatable :: var3d_fvm(:,:,:)

   type(ccpp_constituent_prop_ptr_t), pointer :: const_props(:)

   logical :: readvar
   logical :: advected

   character(len=cl) :: const_diag_name
   character(len=cx) :: errmsg
   character(len=*), parameter :: subname = 'read_restart_dynamics'
   !----------------------------------------------------------------------------

   ! Note1: the hybrid coefficients are read from the same location as for an
   !        initial run (e.g., dyn_grid_init).

   ! Note2: the dyn_in and dyn_out objects are not associated with the elem and fvm
   !        objects until dyn_init is called.  Until the restart is better integrated
   !        into dyn_init we just access elem and fvm directly from the dyn_grid
   !        module.

   tl = timelevel%n0
   call TimeLevel_Qdp(timelevel, qsplit, tlQdp)
   call init_nelem_tot()

   call pio_seterrorhandling(restart_file, pio_bcast_error, err_handling)

   ! some checks that the restart contains the same grid as the running model.

   ierr = PIO_Get_Att(restart_file, PIO_GLOBAL, 'ne', fne)
   ierr = PIO_Get_Att(restart_file, PIO_GLOBAL, 'np', fnp)
   if (ne /= fne .or. np /= fnp) then
      write(errmsg,*) ': Restart file np or ne does not match model. np (file, model):', &
                     fnp, np, ' ne (file, model) ', fne, ne
      call endrun(subname//trim(errmsg))
   end if

   ierr = PIO_Inq_DimID(restart_file, 'lev', nlev_dimid)
   ierr = PIO_Inq_dimlen(restart_file, nlev_dimid, fnlev)
   if (nlev /= fnlev) then
      write(errmsg,*) ': Restart file nlev does not match model. nlev (file, namelist):', &
                     fnlev, nlev
      call endrun(subname//trim(errmsg))
   end if

   ! variable descriptors of required dynamics fields
   ierr = PIO_Inq_varid(restart_file, 'U',     udesc)
   call cam_pio_handle_error(ierr, subname//': cannot find U')
   ierr = PIO_Inq_varid(restart_file, 'V',     Vdesc)
   call cam_pio_handle_error(ierr, subname//': cannot find V')
   ierr = PIO_Inq_varid(restart_file, 'T',     tdesc)
   call cam_pio_handle_error(ierr, subname//': cannot find T')
   ierr = PIO_Inq_varid(restart_file, 'PSDRY', psdry_desc)
   call cam_pio_handle_error(ierr, subname//': cannot find PSDRY')

   ! On a restart run dyn_init has not been called yet, so the advected
   ! constituent index map must be set up here before it is used.
   call set_advected_constituent_index()

   const_props => cam_model_const_properties()
   num_advected_const = size(advected_constituent_index)
   allocate(qdesc_dp(qsize), stat=ierr, errmsg=errmsg)
   call check_allocate(ierr, subname, 'qdesc_dp', &
                           file=__FILE__, line=__LINE__, errmsg=errmsg)
   do m = 1, qsize
      call const_props(gll_const_index(m))%diagnostic_name(const_diag_name)
      ierr = PIO_Inq_varid(restart_file, "dp"//trim(const_diag_name), Qdesc_dp(m))
      call cam_pio_handle_error(ierr, subname//': cannot find dp'//trim(const_diag_name))
   end do

   ! check whether the restart fields on the GLL grid contain unique columns
   ! or the element structure (nenpnp = nelem_tot*np*np columns)

   ierr = PIO_Inq_DimID(restart_file, 'nenpnp', ncol_dimid)
   if (ierr == pio_noerr) then

      call read_elem()

   else

      ! Restart was written with se_write_restart_unstruct = .true.
      ! (unique columns on the GLL grid).  Restarting from this format
      ! is not bit-for-bit; roundoff-size differences are expected.
      call read_unstruct()

   end if

   deallocate(qdesc_dp)

   ! recompute dp3d from psdry
   do ie = 1, nelemd
      do k = 1, nlev
         elem(ie)%state%dp3d(:,:,k,tl) = ((hyai(k+1) - hyai(k))*ps0) + &
                              ((hybi(k+1) - hybi(k))*elem(ie)%state%psdry(:,:))
      end do
   end do

   ! Seems like this initialization should be done somewhere else.
   do ie = 1, nelemd
      elem(ie)%derived%fM = 0._r8
      elem(ie)%derived%fT = 0._r8
      elem(ie)%derived%fQ = 0._r8
   end do

   ! read cslam fields

   if (use_cslam) then

      ! Checks that file and model dimensions agree.

      ierr = PIO_Get_Att(restart_file, PIO_GLOBAL, 'nc', fnc)
      if (nc /= fnc) then
         write(errmsg,*) ': Restart file nc does not match model. nc (file, model):',fnc,nc,&
             ' ne (file, model) ', fne, ne
         call endrun(subname//trim(errmsg))
      end if

      ierr = PIO_Inq_DimID(restart_file, 'ncol_fvm', ncol_fvm_dimid)
      call cam_pio_handle_error(ierr, subname//': cannot find ncol_fvm')
      ierr = PIO_Inq_dimlen(restart_file, ncol_fvm_dimid, ncols_fvm)

      grid_id = cam_grid_id('FVM')
      call cam_grid_dimensions(grid_id, grid_dimlens)

      if (ncols_fvm /= grid_dimlens(1)) then
         write(errmsg,*) ': Restart file ncol_fvm does not match model. ncols_fvm (file, model):',&
                        ncols_fvm, grid_dimlens(1)
         call endrun(subname//trim(errmsg))
      end if

      allocate(var3d_fvm(nc*nc,nlev,nelemd), stat=ierr, errmsg=errmsg)
      call check_allocate(ierr, subname, 'var3d_fvm', file=__FILE__, line=__LINE__, errmsg=errmsg)

      var3d_fvm = 0._r8

      ! dp_fvm
      call cam_read_field('dp_fvm', restart_file, var3d_fvm, readvar, 'lev', [1, nlev], gridname='FVM', timelevel=int(t_idx))
      if (.not. readvar) then
         call endrun(subname//': Failed to read "dp_fvm" variable from restart file')
      end if
      do ie = 1, nelemd
         do k = 1, nlev
            ii = 1
            do j = 1, nc
               do i = 1, nc
                  fvm(ie)%dp_fvm(i,j,k) = var3d_fvm(ii,k,ie)
                  ii = ii + 1
               end do
            end do
         end do
      end do

      ! tracers
      do m = 1, num_advected_const
         call const_props(advected_constituent_index(m))%diagnostic_name(const_diag_name)
         call cam_read_field(trim(const_diag_name)//'_fvm', restart_file, var3d_fvm, readvar, 'lev', [1, nlev], &
                 gridname='FVM', timelevel=int(t_idx))
         if (.not. readvar) then
            call endrun(subname//': Failed to read "'//trim(const_diag_name)//'_fvm" variable from restart file')
         end if
         do ie = 1, nelemd
            do k = 1, nlev
               ii = 1
               do j = 1, nc
                  do i = 1, nc
                     fvm(ie)%c(i,j,k,m) = var3d_fvm(ii,k,ie)
                     ii = ii + 1
                  end do
               end do
            end do
         end do
      end do

      ! compute dry surface pressure (a derived quantity)
      do ie = 1, nelemd
         do j = 1, nc
            do i = 1, nc
               fvm(ie)%psc(i,j) = sum(fvm(ie)%dp_fvm(i,j,:)) +  ptop_ref
            end do
         end do
      end do

   end if ! use_cslam

   call pio_seterrorhandling(restart_file, err_handling)

   call dyn_init(cam_runtime_opts, dyn_in, dyn_out)

!-------------------------------------------------------------------------------
contains
!-------------------------------------------------------------------------------

subroutine read_elem()
   use spmd_utils, only: masterproc

   ! local variables
   integer :: ierr
   integer :: ncol
   integer :: i, ie, ii, j, k, m

   integer, pointer :: ldof(:)

   type(io_desc_t) :: iodesc2d, iodesc3d
   real(r8), allocatable :: var3d(:), var2d(:)
   logical :: found, advected

   character(len=*), parameter :: sub='read_elem'
   !----------------------------------------------------------------------------

   ierr = PIO_Inq_dimlen(restart_file, ncol_dimid, ncol)
   call cam_pio_handle_error(ierr, sub//': reading nenpnp')

   ldof => get_restart_decomp(elem, 1)
   call PIO_InitDecomp(pio_subsystem, pio_double, [ncol], ldof, iodesc2d)
   deallocate(ldof)

   ldof => get_restart_decomp(elem, nlev)
   call PIO_InitDecomp(pio_subsystem, pio_double, [ncol,nlev], ldof, iodesc3d)
   deallocate(ldof)

   allocate(var2d(nelemd*np*np), stat=ierr, errmsg=errmsg)
   call check_allocate(ierr, 'read_elem', 'var2d', &
                        file=__FILE__, line=__LINE__, errmsg=errmsg)
   var2d = 0._r8

   call pio_setframe(restart_file, psdry_desc, t_idx)
   call pio_read_darray(restart_file, psdry_desc, iodesc2d, var2d, ierr)
   call cam_pio_handle_error(ierr, sub//': reading PSDRY')
   ii = 0
   do ie = 1, nelemd
      do j = 1, np
         do i = 1, np
            ii = ii + 1
            elem(ie)%state%psdry(i,j) = var2d(ii)
         end do
      end do
   end do

   deallocate(var2d)
   allocate(var3d(nelemd*np*np*nlev), stat=ierr, errmsg=errmsg)
   call check_allocate(ierr, 'read_elem', 'var3d', &
                        file=__FILE__, line=__LINE__, errmsg=errmsg)
   var3d = 0._r8

   call pio_setframe(restart_file, udesc, t_idx)
   call pio_read_darray(restart_file, udesc, iodesc3d, var3d, ierr)
   call cam_pio_handle_error(ierr, sub//': reading U')
   ii = 0
   do k = 1, nlev
      do ie = 1, nelemd
         do j = 1, np
            do i = 1, np
               ii = ii + 1
               elem(ie)%state%v(i,j,1,k,tl) = var3d(ii)
            end do
         end do
      end do
   end do

   call pio_setframe(restart_file, vdesc, t_idx)
   call pio_read_darray(restart_file, vdesc, iodesc3d, var3d, ierr)
   call cam_pio_handle_error(ierr, sub//': reading V')
   ii = 0
   do k = 1, nlev
      do ie = 1, nelemd
         do j = 1, np
            do i = 1, np
               ii = ii + 1
               elem(ie)%state%v(i,j,2,k,tl) = var3d(ii)
            end do
         end do
      end do
   end do

   call pio_setframe(restart_file, tdesc, t_idx)
   call pio_read_darray(restart_file, tdesc, iodesc3d, var3d, ierr)
   call cam_pio_handle_error(ierr, sub//': reading T')
   ii = 0
   do k = 1, nlev
      do ie = 1, nelemd
         do j = 1, np
            do i = 1, np
               ii = ii + 1
               elem(ie)%state%T(i,j,k,tl) = var3d(ii)
            end do
         end do
      end do
   end do

   do m = 1, qsize
      call const_props(gll_const_index(m))%diagnostic_name(const_diag_name)
      call pio_setframe(restart_file, qdesc_dp(m), t_idx)
      call pio_read_darray(restart_file, qdesc_dp(m), iodesc3d, var3d, ierr)
      call cam_pio_handle_error(ierr, sub//': reading dp'//trim(const_diag_name))
      ii = 0
      do k = 1, nlev
         do ie = 1, nelemd
            do j = 1, np
               do i = 1, np
                  ii = ii + 1
                  elem(ie)%state%Qdp(i,j,k,m,tlQdp) = var3d(ii)
               end do
            end do
         end do
      end do
   end do


   deallocate(var3d)

   call pio_freedecomp(restart_file, iodesc2d)
   call pio_freedecomp(restart_file, iodesc3d)

   if (masterproc) write(iulog,*) sub//': completed successfully'

end subroutine read_elem

!-------------------------------------------------------------------------------

subroutine read_unstruct()
   ! Read dynamics restart fields that were written on the unstructured GLL
   ! grid (unique columns only, se_write_restart_unstruct = .true.).
   !
   ! Each unique column is read into exactly one owning element; all other
   ! (duplicate) element points are zeroed.  A boundary exchange (which sums
   ! contributions from neighboring elements) then fills in the duplicates.

   use cam_grid_support, only: cam_grid_get_dim_names, cam_grid_get_gcid
   use cam_map_utils,    only: iMap
   use edge_mod,         only: edgevpack, edgevunpack, freeedgebuffer

   ! local variables
   integer :: grid_id
   integer :: dimid
   integer :: i, ie, ii, j, kptr, m

   integer(iMap), pointer :: gcid(:)
   logical,   allocatable :: unique_mask(:,:)   ! (npsq,nelemd)
   real(r8),  allocatable :: dbuf2(:,:)         ! (npsq,nelemd)
   real(r8),  allocatable :: dbuf3(:,:,:)       ! (npsq,nlev,nelemd)

   type(EdgeBuffer_t) :: edge

   character(len=*), parameter :: sub='read_unstruct'
   !----------------------------------------------------------------------------

   ! The name of the unstructured grid dimension is in the grid object
   ! since the coordinate data was written to the restart file using
   ! that object.
   grid_id = cam_grid_id('GLL')
   call cam_grid_get_dim_names(grid_id, dimname1, dimname2)

   ! Make sure the file actually has the unstructured layout; otherwise it
   ! has neither the element ('nenpnp') nor the unstructured layout.
   ierr = PIO_Inq_DimID(restart_file, trim(dimname1), dimid)
   if (ierr /= pio_noerr) then
      call endrun(subname//': restart file has neither the nenpnp dimension'// &
                  ' nor the GLL grid dimension '//trim(dimname1))
   end if

   if (masterproc) then
      write(iulog,*) sub//': reading SE dynamics restart fields on unstructured GLL grid;', &
                     ' roundoff-size differences from the original run are expected'
   end if

   ! Mask of element points that own a unique column on the file
   nullify(gcid)
   call cam_grid_get_gcid(grid_id, gcid)
   allocate(unique_mask(npsq,nelemd), stat=ierr, errmsg=errmsg)
   call check_allocate(ierr, sub, 'unique_mask', &
                       file=__FILE__, line=__LINE__, errmsg=errmsg)
   unique_mask = reshape(gcid /= 0_iMap, [npsq, nelemd])
   deallocate(gcid)
   nullify(gcid)

   ! PSDRY
   allocate(dbuf2(npsq,nelemd), stat=ierr, errmsg=errmsg)
   call check_allocate(ierr, sub, 'dbuf2', &
                       file=__FILE__, line=__LINE__, errmsg=errmsg)

   call read_2d('PSDRY', dbuf2, unique_mask)
   do ie = 1, nelemd
      ii = 1
      do j = 1, np
         do i = 1, np
            elem(ie)%state%psdry(i,j) = dbuf2(ii,ie)
            ii = ii + 1
         end do
      end do
   end do

   deallocate(dbuf2)

   ! 3D fields
   allocate(dbuf3(npsq,nlev,nelemd), stat=ierr, errmsg=errmsg)
   call check_allocate(ierr, sub, 'dbuf3', &
                       file=__FILE__, line=__LINE__, errmsg=errmsg)

   call read_3d('U', dbuf3, unique_mask)
   do ie = 1, nelemd
      ii = 1
      do j = 1, np
         do i = 1, np
            elem(ie)%state%v(i,j,1,:,tl) = dbuf3(ii,:,ie)
            ii = ii + 1
         end do
      end do
   end do

   call read_3d('V', dbuf3, unique_mask)
   do ie = 1, nelemd
      ii = 1
      do j = 1, np
         do i = 1, np
            elem(ie)%state%v(i,j,2,:,tl) = dbuf3(ii,:,ie)
            ii = ii + 1
         end do
      end do
   end do

   call read_3d('T', dbuf3, unique_mask)
   do ie = 1, nelemd
      ii = 1
      do j = 1, np
         do i = 1, np
            elem(ie)%state%T(i,j,:,tl) = dbuf3(ii,:,ie)
            ii = ii + 1
         end do
      end do
   end do

   ! Advected constituent masses (names must match init_restart_dynamics)
   do m = 1, qsize
      call const_props(gll_const_index(m))%diagnostic_name(const_diag_name)
      call read_3d('dp'//trim(const_diag_name), dbuf3, unique_mask)
      do ie = 1, nelemd
         ii = 1
         do j = 1, np
            do i = 1, np
               elem(ie)%state%Qdp(i,j,:,m,tlQdp) = dbuf3(ii,:,ie)
               ii = ii + 1
            end do
         end do
      end do
   end do

   deallocate(dbuf3)
   deallocate(unique_mask)

   ! Boundary exchange to fill the duplicate (non-unique) element points
   if (iam < par%nprocs) then
      call initEdgeBuffer(par, edge, elem, (3+qsize)*nlev + 1)
   end if
   do ie = 1, nelemd
      kptr = 0
      call edgeVpack(edge, elem(ie)%state%psdry(:,:), 1, kptr, ie)
      kptr = kptr + 1
      call edgeVpack(edge, elem(ie)%state%v(:,:,:,:,tl), 2*nlev, kptr, ie)
      kptr = kptr + (2 * nlev)
      call edgeVpack(edge, elem(ie)%state%T(:,:,:,tl), nlev, kptr, ie)
      kptr = kptr + nlev
      call edgeVpack(edge, elem(ie)%state%Qdp(:,:,:,1:qsize,tlQdp), &
                     nlev*qsize, kptr, ie)
   end do
   if (iam < par%nprocs) then
      call bndry_exchange(par, edge, location='read_restart_dynamics::read_unstruct')
   end if
   do ie = 1, nelemd
      kptr = 0
      call edgeVunpack(edge, elem(ie)%state%psdry(:,:), 1, kptr, ie)
      kptr = kptr + 1
      call edgeVunpack(edge, elem(ie)%state%v(:,:,:,:,tl), 2*nlev, kptr, ie)
      kptr = kptr + (2 * nlev)
      call edgeVunpack(edge, elem(ie)%state%T(:,:,:,tl), nlev, kptr, ie)
      kptr = kptr + nlev
      call edgeVunpack(edge, elem(ie)%state%Qdp(:,:,:,1:qsize,tlQdp), &
                       nlev*qsize, kptr, ie)
   end do

   if (iam < par%nprocs) then
      call FreeEdgeBuffer(edge)
   end if

   if (masterproc) write(iulog,*) sub//': completed successfully'

end subroutine read_unstruct

!-------------------------------------------------------------------------------

subroutine clean_buffer_2d(buffer, mask, fillvalue)
   ! Zero NaNs, fill values, and all element points not flagged in mask
   ! (i.e., the duplicate GLL points that do not own a unique column).
   use shr_infnan_mod, only: shr_infnan_isnan

   real(r8), intent(inout) :: buffer(:,:)
   logical,  intent(in)    :: mask(:,:)
   real(r8), intent(in)    :: fillvalue

   ! check for NaN first, as comparing NaN to fillvalue raises floating invalid.
   where (shr_infnan_isnan(buffer)) buffer = 0.0_r8
   if (.not. shr_infnan_isnan(fillvalue)) then
      where (buffer == fillvalue) buffer = 0.0_r8
   end if
   where (.not. mask) buffer = 0.0_r8

end subroutine clean_buffer_2d

!-------------------------------------------------------------------------------

subroutine read_2d(fieldname, buffer, mask)

   character(len=*),  intent(in)    :: fieldname
   real(r8),          intent(inout) :: buffer(:,:)
   logical,           intent(in)    :: mask(:,:)

   logical  :: found
   real(r8) :: fillvalue
   !----------------------------------------------------------------------------

   buffer = 0.0_r8
   call cam_read_field(trim(fieldname), restart_file, buffer, found, &
                       gridname='GLL', timelevel=int(t_idx), fillvalue=fillvalue)
   if (.not. found) then
      call endrun(subname//': read_unstruct: Could not find '//trim(fieldname))
   end if
   call clean_buffer_2d(buffer, mask, fillvalue)

end subroutine read_2d

!-------------------------------------------------------------------------------

subroutine read_3d(fieldname, buffer, mask)

   character(len=*),  intent(in)    :: fieldname
   real(r8),          intent(inout) :: buffer(:,:,:)
   logical,           intent(in)    :: mask(:,:)

   logical  :: found
   real(r8) :: fillvalue
   integer  :: k
   !----------------------------------------------------------------------------

   buffer = 0.0_r8
   call cam_read_field(trim(fieldname), restart_file, buffer, found, 'lev', [1, nlev], &
                       dim3_pos=2, gridname='GLL', timelevel=int(t_idx), fillvalue=fillvalue)
   if (.not. found) then
      call endrun(subname//': read_unstruct: Could not find '//trim(fieldname))
   end if
   do k = 1, nlev
      call clean_buffer_2d(buffer(:,k,:), mask, fillvalue)
   end do

end subroutine read_3d

!-------------------------------------------------------------------------------
end subroutine read_restart_dynamics

!=========================================================================================
! Private
!=========================================================================================

function get_restart_decomp(elem, lev) result(ldof)
   use dimensions_mod, only: nelemd, npsq
   use element_mod,    only: element_t
   use cam_abortutils, only: check_allocate

   ! Get the integer mapping of a variable in the dynamics decomp in memory.
   ! The canonical ordering is as on the file. A 0 value indicates that the
   ! variable is not on the file (eg halo or boundary values)

   type(element_t), intent(in) :: elem(:)
   integer,         intent(in) :: lev
   integer,         pointer    :: ldof(:)

   integer :: i, j, k, ie, ierr
   character(len=256) :: errmsg
   !----------------------------------------------------------------------------

   allocate(ldof(nelemd*npsq*lev), stat=ierr, errmsg=errmsg)
   call check_allocate(ierr, 'get_restart_decomp', 'ldof', &
                        file=__FILE__, line=__LINE__, errmsg=errmsg)

   j = 1
   do k = 1, lev
      do ie = 1, nelemd
         do i = 1, npsq
            ldof(j) = (elem(ie)%GlobalID-1)*npsq + (k-1)*nelem_tot*npsq + i
            j = j + 1
         end do
      end do
   end do

end function get_restart_decomp

!=========================================================================================

function get_restart_decomp_fvm(elem, lev) result(ldof)
   use dimensions_mod, only: nc, nelemd
   use element_mod,    only: element_t
   use cam_abortutils, only: check_allocate

   type(element_t), intent(in) :: elem(:)
   integer,         intent(in) :: lev
   integer,         pointer    :: ldof(:)

   integer :: i, j, k, ie, ierr
   character(len=256) :: errmsg
   !----------------------------------------------------------------------------

   allocate(ldof(nelemd*nc*nc*lev), stat=ierr, errmsg=errmsg)
   call check_allocate(ierr, 'get_restart_decomp_fvm', 'ldof', &
                        file=__FILE__, line=__LINE__, errmsg=errmsg)

   j = 1
   do k = 1, lev
      do ie = 1, nelemd
         do i = 1, nc*nc
            ldof(j) = (elem(ie)%GlobalID-1)*nc*nc + (k-1)*nelem_tot*nc*nc + i
            j = j + 1
         end do
      end do
   end do

end function get_restart_decomp_fvm

!=========================================================================================

integer function gll_const_index(m) result(const_idx)
   ! Return the constituent-properties index of the constituent held in
   ! GLL tracer slot m.
   ! With CSLAM, the GLL tracers are only the thermodynamically active
   ! species (qsize = thermodynamic_active_species_num)
   ! Without CSLAM, they are all of the advected constituents (qsize = num_advected).

   use dimensions_mod,  only: use_cslam
   use air_composition, only: thermodynamic_active_species_idx
   use dyn_comp,        only: advected_constituent_index

   integer, intent(in) :: m

   if (use_cslam) then
      const_idx = thermodynamic_active_species_idx(m)
   else
      const_idx = advected_constituent_index(m)
   end if

end function gll_const_index

!=========================================================================================

end module restart_dynamics
