module test_mo_poly_cases
  
  use mo_unittest, only: test_case, test_suite
  use mo_kind,   only: dp, i4
  use mo_poly, only: inpoly, areapoly, center_of_mass, orientpoly, mod_pole, mod_shift

  implicit none

  real(dp), dimension(4, 2)  :: coord_dp = reshape([&
            1.0_dp,2.0_dp,2.0_dp,1.0_dp, &
            1.0_dp,1.0_dp,2.0_dp,2.0_dp], &
          shape(coord_dp))
  integer(i4)                             :: inside
  real(dp)                                :: area_dp
  real(dp),dimension(2)                   :: com_dp

  private
  public :: run_tests

contains

  !> \brief Run the standalone test suite.
  subroutine run_tests()
    type(test_suite) :: suite
    call suite%run('poly_inpoly_dp', test_poly_inpoly_dp)
    call suite%run('poly_area_dp', test_poly_area_dp)
    call suite%run('poly_com_dp', test_poly_com_dp)
    call suite%run('poly_orient', test_poly_orient)
    call suite%run('poly_mod', test_poly_mod)
    call suite%run('poly_shift', test_poly_shift)
    call suite%finish()
  end subroutine run_tests

! Test coordinate of a point compared to polygon
  !> \brief Check point classification for a polygon.
  subroutine test_poly_inpoly_dp(test)
    type(test_case), intent(inout) :: test !< Assertion result for this case.

    call inpoly( (/1.5_dp,1.5_dp/) , coord_dp, inside)
    call test%assert_equal(inside, 1_i4)
    call inpoly( (/0.5_dp,1.5_dp/) , coord_dp, inside)
    call test%assert_equal(inside, -1_i4)
    call inpoly( (/1.5_dp,1.0_dp/) , coord_dp, inside)
    call test%assert_equal(inside, 0_i4)
    call inpoly( (/1.0_dp,1.5_dp/) , coord_dp, inside)
    call test%assert_equal(inside, 0_i4)
    call inpoly( (/1.0_dp,1.0_dp/) , coord_dp, inside)
    call test%assert_equal(inside, 0_i4)

  end subroutine test_poly_inpoly_dp

! Calculate area of polygon
  !> \brief Check polygon area.
  subroutine test_poly_area_dp(test)
    type(test_case), intent(inout) :: test !< Assertion result for this case.
  
    area_dp = areapoly(coord_dp)
    call test%assert_close(area_dp, 1.0_dp, tiny(1.0_dp), 'Unit polygon area')

  end subroutine test_poly_area_dp

! Calculate center of mass of polygon
  !> \brief Check the polygon center of mass.
  subroutine test_poly_com_dp(test)
    type(test_case), intent(inout) :: test !< Assertion result for this case.
  
    com_dp = center_of_mass(coord_dp)
    call test%assert_close(com_dp(1), 1.5_dp, tiny(1.0_dp), 'Center of mass x')
    call test%assert_close(com_dp(2), 1.5_dp, tiny(1.0_dp), 'Center of mass y')

  end subroutine test_poly_com_dp

! check for polygon orientation
  !> \brief Check polygon orientation.
  subroutine test_poly_orient(test)
    type(test_case), intent(inout) :: test !< Assertion result for this case.
    integer(i4) :: orientation
    real(dp), dimension(:, :), allocatable  :: coord_alt

    orientation = orientpoly(coord_dp)
    call test%assert_equal(orientation, -1_i4)
    ! check the reversed order coords
    orientation = orientpoly(coord_dp(size(coord_dp,1):1:-1,:))
    call test%assert_equal(orientation, 1_i4)

    allocate(coord_alt(4,2))
    ! check a polygon covering the north pole
    coord_alt(:,1) = [-90._dp,0._dp,90._dp,180._dp]
    coord_alt(:,2) = [0._dp,0._dp,0._dp,0._dp]
    orientation = orientpoly(coord_alt)
    call test%assert_equal(orientation, 0_i4)
    coord_alt(:,2) = [81._dp,82._dp,84._dp,89._dp]
    orientation = orientpoly(coord_alt)
    call test%assert_equal(orientation, -1_i4)
    ! check a polygon covering the south pole
    orientation = orientpoly(coord_alt(size(coord_alt,1):1:-1,:))
    call test%assert_equal(orientation, 1_i4)
    coord_alt(:,2) = [0._dp,0._dp,0._dp,0._dp]
    orientation = orientpoly(coord_alt)
    call test%assert_equal(orientation, 0_i4)
    deallocate(coord_alt)

  end subroutine test_poly_orient

! modify a polygon to allow for inpoly
  !> \brief Check coordinate wrapping at the poles.
  subroutine test_poly_mod(test)
    type(test_case), intent(inout) :: test !< Assertion result for this case.
    real(dp), dimension(:, :), allocatable  :: coord_out
    real(dp), dimension(:, :), allocatable  :: coord_alt
    real(dp), dimension(:, :), allocatable  :: coord_ref

    ! assume all valid polygons are counter-clockwise
    allocate(coord_alt(4,2))
    allocate(coord_ref(7,2))
    ! value == meridian
    coord_alt(:,1) = [-90._dp,0._dp,90._dp,180._dp]
    coord_alt(:,2) = [1._dp,2._dp,3._dp,0._dp]
    coord_ref(:,1) = [-90._dp,0._dp,90._dp,180._dp,180._dp,-180._dp,-180._dp]
    coord_ref(:,2) = [1._dp,2._dp,3._dp,0._dp,90._dp,90._dp,0._dp]
    coord_out = mod_pole(coord_alt)
    call test%assert_equal(coord_out, coord_ref)

    ! value == meridian and other order
    coord_alt(:,1) = [180._dp,-90._dp,0._dp,90._dp]
    coord_alt(:,2) = [0._dp,1._dp,2._dp,3._dp]
    coord_ref(:,1) = [180._dp,180._dp,-180._dp,-180._dp,-90._dp,0._dp,90._dp]
    coord_ref(:,2) = [0._dp,90._dp,90._dp,0._dp,1._dp,2._dp,3._dp]
    coord_out = mod_pole(coord_alt)
    call test%assert_equal(coord_out, coord_ref)

    ! value == meridian * (-1)
    coord_alt(:,1) = [-180._dp,-90._dp,0._dp,90._dp]
    coord_alt(:,2) = [0._dp,1._dp,2._dp,3._dp]
    coord_ref(:,1) = [-180._dp,-90._dp,0._dp,90._dp,180._dp,180._dp,-180._dp]
    coord_ref(:,2) = [0._dp,1._dp,2._dp,3._dp,0._dp,90._dp,90._dp]
    coord_out = mod_pole(coord_alt)
    call test%assert_equal(coord_out, coord_ref)

    ! value == meridian
    coord_alt(:,1) = [180._dp,90._dp,0._dp,-90._dp]
    coord_alt(:,2) = [1._dp,2._dp,3._dp,0._dp]
    coord_ref(:,1) = [180._dp,90._dp,0._dp,-90._dp,-180._dp,-180._dp,180._dp]
    coord_ref(:,2) = [1._dp,2._dp,3._dp,0._dp,1._dp,-90._dp,-90._dp]
    coord_out = mod_pole(coord_alt)
    call test%assert_equal(coord_out, coord_ref)

    ! value == meridian and other order
    coord_alt(:,1) = [90._dp,0._dp,-90._dp,180._dp]
    coord_alt(:,2) = [2._dp,3._dp,0._dp,1._dp]
    coord_ref(:,1) = [90._dp,0._dp,-90._dp,-180._dp,-180._dp,180._dp,180._dp]
    coord_ref(:,2) = [2._dp,3._dp,0._dp,1._dp,-90._dp,-90._dp,1._dp]
    coord_out = mod_pole(coord_alt)
    call test%assert_equal(coord_out, coord_ref)

    ! value == meridian * (-1)
    coord_alt(:,1) = [-180._dp,90._dp,0._dp,-90._dp]
    coord_alt(:,2) = [0._dp,1._dp,2._dp,3._dp]
    coord_ref(:,1) = [-180._dp,-180._dp,180._dp,180._dp,90._dp,0._dp,-90._dp]
    coord_ref(:,2) = [0._dp,-90._dp,-90._dp,0._dp,1._dp,2._dp,3._dp]
    coord_out = mod_pole(coord_alt)
    call test%assert_equal(coord_out, coord_ref)
    ! so if this test fails, then we cross the
    deallocate(coord_alt, coord_ref, coord_out)

  end subroutine test_poly_mod

  ! modify a given (longitude) value, so it avoids the sphere periodicity along a meridian
  !> \brief Check longitude wrapping.
  subroutine test_poly_shift(test)
    type(test_case), intent(inout) :: test !< Assertion result for this case.

    call test%assert_equal(mod_shift(-180._dp), 0._dp)
    call test%assert_equal(mod_shift(180._dp), 0._dp)
    ! sign is compiler-dependent
    call test%assert_equal(abs(mod_shift(0._dp)), 180._dp)
    call test%assert_equal(mod_shift(5._dp), -175._dp)
    call test%assert_equal(mod_shift(-5._dp), 175._dp)

  end subroutine test_poly_shift

end module test_mo_poly_cases

program test_mo_poly
  use test_mo_poly_cases, only: run_tests
  implicit none

  call run_tests()
end program test_mo_poly
