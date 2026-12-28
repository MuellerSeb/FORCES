program test_mo_julian
  
  use mo_unittest, only: test_case, test_suite
  use mo_kind,    only: i4, dp
  use mo_julian,  only: ndays, ndyin
  use mo_julian,  only: caldat, julday, date2dec, dec2date, setCalendar

  implicit none
  
  type(test_suite) :: suite
  call suite%run('julday_caldat', test_julday_caldat)
  call suite%run('ndays_ndyin', test_ndays_ndyin)
  call suite%run('date2dec', test_date2dec)
  call suite%run('date2dec_dec2date', test_date2dec_dec2date)
  call suite%run('mix', test_mix)
  call suite%run('julday_caldat_360', test_julday_caldat_360)
  call suite%run('date2dec_360', test_date2dec_360)
  call suite%run('date2dec_dec2date_360', test_date2dec_dec2date_360)
  call suite%run('mix_360', test_mix_360)
  call suite%run('julday_caldat_365', test_julday_caldat_365)
  call suite%run('date2dec_365', test_date2dec_365)
  call suite%run('date2dec_dec2date_365', test_date2dec_dec2date_365)
  call suite%run('mix_365', test_mix_365)
  call suite%finish()

contains

  ! Exhaustive loops report the first failing iteration in each loop.

  ! Test julday, caldat
  !> \brief Check Julian day conversion in both directions.
  subroutine test_julday_caldat(test)
    type(test_case), intent(inout) :: test !< Assertion result for this case.
  
    integer(i4) :: jj
    integer(i4) :: dd, mm, yy
    integer(i4) :: ss

    call setCalendar("julian")

    do jj=1, 2524594 ! 01.01.2200
      call caldat(jj, dd, mm, yy)
      ss = julday(dd, mm, yy)
      if (ss == jj) cycle
      call test%assert_equal(ss, jj)
      exit
    end do
    call test%assert_equal(julday(01, 01, 1900), 2415021)
    call caldat(2415021, dd, mm, yy)
    call test%assert_equal(dd, 1)
    call test%assert_equal(mm, 1)
    call test%assert_equal(yy, 1900)

  end subroutine test_julday_caldat

  ! Test ndays, ndyin
  !> \brief Check the conversion between dates and elapsed days.
  subroutine test_ndays_ndyin(test)
    type(test_case), intent(inout) :: test !< Assertion result for this case.

    integer(i4) :: jj
    integer(i4) :: dd, mm, yy
    integer(i4) :: ss

    call setCalendar("julian")

    do jj=0, 109573 ! 01.01.2200
      call ndyin(jj,dd,mm,yy)
      ss = ndays(dd,mm,yy)
      if (ss == jj) cycle
      call test%assert_equal(ss, jj)
      exit
    end do
    call test%assert_equal(ndays(01, 01, 1900), 0)
    call ndyin(0, dd, mm, yy)
    call test%assert_equal(dd, 1)
    call test%assert_equal(mm, 1)
    call test%assert_equal(yy, 1900)
    call test%assert_equal(ndays(1,1,-4712), -2415021)
    call ndyin(-2415021, dd, mm, yy)
    call test%assert_equal(dd, 1)
    call test%assert_equal(mm, 1)
    call test%assert_equal(yy, -4712)

  end subroutine test_ndays_ndyin

  ! Test date2dec
  !> \brief Check reference decimal dates in the Julian calendar.
  subroutine test_date2dec(test)
    type(test_case), intent(inout) :: test !< Assertion result for this case.

    call setCalendar("julian")

    call test%assert_close(date2dec(01,01,1900,12,0), 2415021.0_dp, epsilon(1.0_dp)*2415021._dp*10.0_dp)
    call test%assert_close(date2dec(01,01,1900), 2415020.5_dp, epsilon(1.0_dp)*2415020._dp*10.0_dp)

  end subroutine test_date2dec

  ! Test date2dec with dec2date
  !> \brief Check Julian decimal date round trips.
  subroutine test_date2dec_dec2date(test)
    type(test_case), intent(inout) :: test !< Assertion result for this case.
  
    integer(i4) :: jj
    integer(i4) :: dd, mm, yy
    integer(i4) :: hh, nn, ss
    integer(i4) :: dd2, mm2, yy2
    integer(i4) :: hh2, nn2, ss2
    real(dp)    :: ff, rr, gg
    integer(i4), dimension(3) :: dd1, mm1, yy1, hh1, nn1, ss1
    integer(i4), dimension(3) :: dd12, mm12, yy12, hh12, nn12, ss12
    real(dp),    dimension(3) :: dec1
    real(dp),    dimension(3) :: rr1, ff1, gg1

    call setCalendar("julian")

    ! Scalar test date2dec-dec2date
    do jj=1, 2524594 ! 01.01.2200
      call random_number(ff)
      rr = real(jj) + ff
      call dec2date(rr,dd,mm,yy,hh,nn,ss)
      gg = date2dec(dd,mm,yy,hh,nn,ss)
      call dec2date(gg,dd2,mm2,yy2,hh2,nn2,ss2)
      if (dd == dd2 .and. mm == mm2 .and. yy == yy2 .and. &
          hh == hh2 .and. nn == nn2 .and. ss == ss2) cycle
      call test%assert_equal(dd2, dd, "day after round trip")
      call test%assert_equal(mm2, mm, "month after round trip")
      call test%assert_equal(yy2, yy, "year after round trip")
      call test%assert_equal(hh2, hh, "hour after round trip")
      call test%assert_equal(nn2, nn, "minute after round trip")
      call test%assert_equal(ss2, ss, "second after round trip")
      exit
    end do
    call dec2date(date2dec(01,01,1900,12,01,02), dd, mm, yy, hh, nn, ss)
    call test%assert_equal(dd, 1)
    call test%assert_equal(mm, 1)
    call test%assert_equal(yy, 1900)
    call test%assert_equal(hh, 12)
    call test%assert_equal(nn, 01)
    call test%assert_equal(ss, 02)
    call dec2date(date2dec(01,01,1900), dd, mm, yy, hh, nn, ss)
    call test%assert_equal(dd, 1)
    call test%assert_equal(mm, 1)
    call test%assert_equal(yy, 1900)
    call test%assert_equal(hh, 00)
    call test%assert_equal(nn, 00)
    call test%assert_equal(ss, 00)
    call dec2date(date2dec(01,01,1900,23,59,59), dd, mm, yy, hh, nn, ss)
    call test%assert_equal(dd, 1)
    call test%assert_equal(mm, 1)
    call test%assert_equal(yy, 1900)
    call test%assert_equal(hh, 23)
    call test%assert_equal(nn, 59)
    call test%assert_equal(ss, 59)
    call dec2date(date2dec(01,01,01,12,12,12), dd, mm, yy, hh, nn, ss)
    call test%assert_equal(dd, 1)
    call test%assert_equal(mm, 1)
    call test%assert_equal(yy, 01)
    call test%assert_equal(hh, 12)
    call test%assert_equal(nn, 12)
    call test%assert_equal(ss, 12)
    call dec2date(date2dec(01,02,-100,11,11,11), dd, mm, yy, hh, nn, ss)
    call test%assert_equal(dd, 1)
    call test%assert_equal(mm, 2)
    call test%assert_equal(yy, -100)
    call test%assert_equal(hh, 11)
    call test%assert_equal(nn, 11)
    call test%assert_equal(ss, 11)

    ! Vector test date2dec-dec2date
    do jj=1, 2524594 ! 01.01.2200
      call random_number(ff1)
      rr1 = real(jj) + ff1
      call dec2date(rr1,dd1,mm1,yy1,hh1,nn1,ss1)
      gg1 = date2dec(dd1,mm1,yy1,hh1,nn1,ss1)
      call dec2date(gg1,dd12,mm12,yy12,hh12,nn12,ss12)
      if (all(dd1 == dd12) .and. all(mm1 == mm12) .and. all(yy1 == yy12) .and. &
          all(hh1 == hh12) .and. all(nn1 == nn12) .and. all(ss1 == ss12)) cycle
      call test%assert_equal(dd12, dd1, "day after round trip")
      call test%assert_equal(mm12, mm1, "month after round trip")
      call test%assert_equal(yy12, yy1, "year after round trip")
      call test%assert_equal(hh12, hh1, "hour after round trip")
      call test%assert_equal(nn12, nn1, "minute after round trip")
      call test%assert_equal(ss12, ss1, "second after round trip")
      exit
    end do
    dd12 = (/ 01, 10, 27 /)
    mm12 = (/ 02, 12, 03 /)
    yy12 = (/ -100, 1, 2000 /)
    hh12 = (/ 11, 23, 00 /)
    nn12 = (/ 11, 57, 47 /)
    ss12 = (/ 11, 12, 59 /)
    call dec2date(date2dec(dd12, mm12, yy12, hh12, nn12, ss12), dd1, mm1, yy1, hh1, nn1, ss1)
    call test%assert_equal(dd1, dd12)
    call test%assert_equal(mm1, mm12)
    call test%assert_equal(yy1, yy12)
    call test%assert_equal(hh1, hh12)
    call test%assert_equal(nn1, nn12)
    call test%assert_equal(ss1, ss12)

    ! Vector/scalar mix date2dec-dec2date
    ! This does not work with NAG compiler, have to have temporary array
    ! call dec2date(date2dec(01,12,2000,(/11,12,13/),11,59), &
    !      dd1, mm1, yy1, hh1, nn1, ss1)
    do jj=1, 2524594 ! 01.01.2200
      call random_number(ff1)
      rr1 = real(jj) + ff1
      call dec2date(rr1,dd1,mm1,yy1,hh1,nn1,ss1)
      gg1 = date2dec(dd1(1),mm1(1),yy1(1),hh1,nn1,ss1)
      call dec2date(gg1,dd12,mm12,yy12,hh12,nn12,ss12)
      if (all(dd1(1) == dd12) .and. all(mm1(1) == mm12) .and. all(yy1(1) == yy12) .and. &
          all(hh1 == hh12) .and. all(nn1 == nn12) .and. all(ss1 == ss12)) cycle
      call test%assert_equal(dd12, dd1(1), "day after round trip")
      call test%assert_equal(mm12, mm1(1), "month after round trip")
      call test%assert_equal(yy12, yy1(1), "year after round trip")
      call test%assert_equal(hh12, hh1, "hour after round trip")
      call test%assert_equal(nn12, nn1, "minute after round trip")
      call test%assert_equal(ss12, ss1, "second after round trip")
      exit
    end do
    dd12 = 01
    mm12 = 12
    yy12 = 2000
    hh12 = (/ 11, 12, 13 /)
    nn12 = 11
    ss12 = 59
    dec1 = date2dec(01,12,2000,(/11,12,13/),11,59)
    call dec2date(dec1, dd1, mm1, yy1, hh1, nn1, ss1)
    call test%assert_equal(dd1, dd12)
    call test%assert_equal(mm1, mm12)
    call test%assert_equal(yy1, yy12)
    call test%assert_equal(hh1, hh12)
    call test%assert_equal(nn1, nn12)
    call test%assert_equal(ss1, ss12)
 
  end subroutine test_date2dec_dec2date

  ! Test mix date2dec caldat
  !> \brief Compare Julian day numbers with decimal dates.
  subroutine test_mix(test)
    type(test_case), intent(inout) :: test !< Assertion result for this case.
  
    integer(i4) :: jj
    integer(i4) :: dd, mm, yy
    integer(i4) :: ss

    call setCalendar("julian")

    do jj=1, 2524594 ! 01.01.2200
      call caldat(jj, dd, mm, yy)
      ss = int(date2dec(dd, mm, yy, 12, 0, 0), i4)
      if (jj == ss) cycle
      call test%assert_equal(ss, jj)
      exit
    end do

  end subroutine test_mix

  ! -----------------------
  ! 360days calendar tests

  ! julday360, caldat360
  !> \brief Check day conversion in the 360-day calendar.
  subroutine test_julday_caldat_360(test)
    type(test_case), intent(inout) :: test !< Assertion result for this case.

    integer(i4) :: jj
    integer(i4) :: dd, mm, yy
    integer(i4) :: ss

    call setCalendar("360day")

    do jj=0, 792000 ! 01.01.2200
      call caldat(jj, dd, mm, yy)
      ss = julday(dd, mm, yy)
      if (jj == ss) cycle
      call test%assert_equal(ss, jj)
      exit
    end do
    call test%assert_equal(julday(01, 01, 1900), 684000)
    call caldat(684000, dd, mm, yy)
    call test%assert_equal(dd, 1)
    call test%assert_equal(mm, 1)
    call test%assert_equal(yy, 1900)

  end subroutine test_julday_caldat_360

  ! date2dec360
  !> \brief Check reference decimal dates in the 360-day calendar.
  subroutine test_date2dec_360(test)
    type(test_case), intent(inout) :: test !< Assertion result for this case.

    call setCalendar("360day")

    call test%assert_close(date2dec(01,01,1900,12,0), 684000.0_dp, epsilon(1.0_dp)*684000.0_dp*10.0_dp)
    call test%assert_close(date2dec(01,01,1900), 683999.5_dp, epsilon(1.0_dp)*683999._dp*10.0_dp)

  end subroutine test_date2dec_360

  ! Test date2dec with dec2date 360
  !> \brief Check decimal date round trips in the 360-day calendar.
  subroutine test_date2dec_dec2date_360(test)
    type(test_case), intent(inout) :: test !< Assertion result for this case.
  
    integer(i4) :: jj
    integer(i4) :: dd, mm, yy
    integer(i4) :: hh, nn, ss
    integer(i4) :: dd2, mm2, yy2
    integer(i4) :: hh2, nn2, ss2
    real(dp)    :: ff, rr, gg
    integer(i4), dimension(3) :: dd1, mm1, yy1, hh1, nn1, ss1
    integer(i4), dimension(3) :: dd12, mm12, yy12, hh12, nn12, ss12
    real(dp),    dimension(3) :: dec1
    real(dp),    dimension(3) :: rr1, ff1, gg1

    call setCalendar("360day")

    ! Scalar test date2dec-dec2date 360
    do jj=1, 109573 ! 01.01.2200
      call random_number(ff)
      rr = real(jj) + ff
      call dec2date(rr,dd,mm,yy,hh,nn,ss)
      gg = date2dec(dd,mm,yy,hh,nn,ss)
      call dec2date(gg,dd2,mm2,yy2,hh2,nn2,ss2)
      if (dd == dd2 .and. mm == mm2 .and. yy == yy2 .and. &
          hh == hh2 .and. nn == nn2 .and. ss == ss2) cycle
      call test%assert_equal(dd2, dd, "day after round trip")
      call test%assert_equal(mm2, mm, "month after round trip")
      call test%assert_equal(yy2, yy, "year after round trip")
      call test%assert_equal(hh2, hh, "hour after round trip")
      call test%assert_equal(nn2, nn, "minute after round trip")
      call test%assert_equal(ss2, ss, "second after round trip")
      exit
    end do

    call dec2date(date2dec(01, 01, 1900, 12, 01, 02), dd, mm, yy, hh, nn, ss)
    call test%assert_equal(dd, 1)
    call test%assert_equal(mm, 1)
    call test%assert_equal(yy, 1900)
    call test%assert_equal(hh, 12)
    call test%assert_equal(nn, 01)
    call test%assert_equal(ss, 02)
    call dec2date(date2dec(01, 01, 1900), dd, mm, yy, hh, nn, ss)
    call test%assert_equal(dd, 1)
    call test%assert_equal(mm, 1)
    call test%assert_equal(yy, 1900)
    call test%assert_equal(hh, 00)
    call test%assert_equal(nn, 00)
    call test%assert_equal(ss, 00)
    call dec2date(date2dec(01, 01, 1900, 23, 59, 59), dd, mm, yy, hh, nn, ss)
    call test%assert_equal(dd, 1)
    call test%assert_equal(mm, 1)
    call test%assert_equal(yy, 1900)
    call test%assert_equal(hh, 23)
    call test%assert_equal(nn, 59)
    call test%assert_equal(ss, 59)
    call dec2date(date2dec(01, 01, 01, 12, 12, 12), dd, mm, yy, hh, nn, ss)
    call test%assert_equal(dd, 1)
    call test%assert_equal(mm, 1)
    call test%assert_equal(yy, 01)
    call test%assert_equal(hh, 12)
    call test%assert_equal(nn, 12)
    call test%assert_equal(ss, 12)
    call dec2date(date2dec(01, 02, -100, 11, 11, 11), dd, mm, yy, hh, nn, ss)
    call test%assert_equal(dd, 1)
    call test%assert_equal(mm, 2)
    call test%assert_equal(yy, -100)
    call test%assert_equal(hh, 11)
    call test%assert_equal(nn, 11)
    call test%assert_equal(ss, 11)

    ! Vector test date2dec-dec2date 360
    do jj=1, 2524594 ! 01.01.2200
      call random_number(ff1)
      rr1 = real(jj) + ff1
      call dec2date(rr1,dd1,mm1,yy1,hh1,nn1,ss1)
      gg1 = date2dec(dd1,mm1,yy1,hh1,nn1,ss1)
      call dec2date(gg1,dd12,mm12,yy12,hh12,nn12,ss12)
      if (all(dd1 == dd12) .and. all(mm1 == mm12) .and. all(yy1 == yy12) .and. &
          all(hh1 == hh12) .and. all(nn1 == nn12) .and. all(ss1 == ss12)) cycle
      call test%assert_equal(dd12, dd1, "day after round trip")
      call test%assert_equal(mm12, mm1, "month after round trip")
      call test%assert_equal(yy12, yy1, "year after round trip")
      call test%assert_equal(hh12, hh1, "hour after round trip")
      call test%assert_equal(nn12, nn1, "minute after round trip")
      call test%assert_equal(ss12, ss1, "second after round trip")
      exit
    end do
    dd12 = (/ 01, 10, 27 /)
    mm12 = (/ 02, 12, 03 /)
    yy12 = (/ -100, 1, 2000 /)
    hh12 = (/ 11, 23, 00 /)
    nn12 = (/ 11, 57, 47 /)
    ss12 = (/ 11, 12, 59 /)
    call dec2date(date2dec(dd12, mm12, yy12, hh12, nn12, ss12), dd1, mm1, yy1, hh1, nn1, ss1)
    call test%assert_equal(dd1, dd12)
    call test%assert_equal(mm1, mm12)
    call test%assert_equal(yy1, yy12)
    call test%assert_equal(hh1, hh12)
    call test%assert_equal(nn1, nn12)
    call test%assert_equal(ss1, ss12)

    ! Vector/scalar mix date2dec-dec2date 360
    ! This does not work with NAG compiler, have to have temporary array
    ! call dec2date360(date2dec360(01,12,2000,(/11,12,13/),11,59), &
    !      dd1, mm1, yy1, hh1, nn1, ss1)
    do jj=1, 2524594 ! 01.01.2200
      call random_number(ff1)
      rr1 = real(jj) + ff1
      call dec2date(rr1,dd1,mm1,yy1,hh1,nn1,ss1)
      gg1 = date2dec(dd1(1),mm1(1),yy1(1),hh1,nn1,ss1)
      call dec2date(gg1,dd12,mm12,yy12,hh12,nn12,ss12)
      if (all(dd1(1) == dd12) .and. all(mm1(1) == mm12) .and. all(yy1(1) == yy12) .and. &
          all(hh1 == hh12) .and. all(nn1 == nn12) .and. all(ss1 == ss12)) cycle
      call test%assert_equal(dd12, dd1(1), "day after round trip")
      call test%assert_equal(mm12, mm1(1), "month after round trip")
      call test%assert_equal(yy12, yy1(1), "year after round trip")
      call test%assert_equal(hh12, hh1, "hour after round trip")
      call test%assert_equal(nn12, nn1, "minute after round trip")
      call test%assert_equal(ss12, ss1, "second after round trip")
      exit
    end do
    dd12 = 01
    mm12 = 12
    yy12 = 2000
    hh12 = (/ 11, 12, 13 /)
    nn12 = 11
    ss12 = 59
    dec1 = date2dec(01,12,2000,(/11,12,13/),11,59)
    call dec2date(dec1, dd1, mm1, yy1, hh1, nn1, ss1)
    call test%assert_equal(dd1, dd12)
    call test%assert_equal(mm1, mm12)
    call test%assert_equal(yy1, yy12)
    call test%assert_equal(hh1, hh12)
    call test%assert_equal(nn1, nn12)
    call test%assert_equal(ss1, ss12)

  end subroutine test_date2dec_dec2date_360

  ! Test mix date2dec caldat 360
  !> \brief Compare day numbers with decimal dates in the 360-day calendar.
  subroutine test_mix_360(test)
    type(test_case), intent(inout) :: test !< Assertion result for this case.
  
    integer(i4) :: jj
    integer(i4) :: dd, mm, yy
    integer(i4) :: ss

    call setCalendar("360day")

    do jj=1, 79200 ! 01.01.2200
      call caldat(jj, dd, mm, yy)
      ss = int(date2dec(dd, mm, yy, 12, 0, 0), i4)
      if (jj == ss) cycle
      call test%assert_equal(ss, jj)
      exit
    end do

  end subroutine test_mix_360

  ! ---------------------
  ! 365day calendar tests

  ! julday365, caldat365
  !> \brief Check day conversion in the 365-day calendar.
  subroutine test_julday_caldat_365(test)
    type(test_case), intent(inout) :: test !< Assertion result for this case.
  
    integer(i4) :: jj
    integer(i4) :: dd, mm, yy
    integer(i4) :: ss

    call setCalendar("365day")

    do jj=0, 803000 ! 01.01.2200
      call caldat(jj,dd,mm,yy)
      ss = julday(dd,mm,yy)
      if (jj == ss) cycle
      call test%assert_equal(ss, jj)
      exit
    end do
    call test%assert_equal(julday(01, 01, 1900), 693500)
    call caldat(693500, dd, mm, yy)
    call test%assert_equal(dd, 1)
    call test%assert_equal(mm, 1)
    call test%assert_equal(yy, 1900)

  end subroutine test_julday_caldat_365

  ! date2dec365
  !> \brief Check reference decimal dates in the 365-day calendar.
  subroutine test_date2dec_365(test)
    type(test_case), intent(inout) :: test !< Assertion result for this case.

    call setCalendar("365day")

    call test%assert_close(date2dec(01,01,1900,12,0), 693500.0_dp, epsilon(1.0_dp)*693500.0_dp*10.0_dp)
    call test%assert_close(date2dec(01,01,1900), 693499.5_dp, epsilon(1.0_dp)*693499._dp*10.0_dp)

  end subroutine test_date2dec_365

  ! date2dec with dec2date
  !> \brief Check decimal date round trips in the 365-day calendar.
  subroutine test_date2dec_dec2date_365(test)
    type(test_case), intent(inout) :: test !< Assertion result for this case.
  
    integer(i4) :: jj
    integer(i4) :: dd, mm, yy
    integer(i4) :: hh, nn, ss
    integer(i4) :: dd2, mm2, yy2
    integer(i4) :: hh2, nn2, ss2
    real(dp)    :: ff, rr, gg
    integer(i4), dimension(3) :: dd1, mm1, yy1, hh1, nn1, ss1
    integer(i4), dimension(3) :: dd12, mm12, yy12, hh12, nn12, ss12
    real(dp),    dimension(3) :: dec1
    real(dp),    dimension(3) :: rr1, ff1, gg1

    call setCalendar("365day")

    ! Scalar test date2dec-dec2date 365
    do jj=1, 803000 ! 01.01.2200
      call random_number(ff)
      rr = real(jj) + ff
      call dec2date(rr,dd,mm,yy,hh,nn,ss)
      gg = date2dec(dd,mm,yy,hh,nn,ss)
      call dec2date(gg,dd2,mm2,yy2,hh2,nn2,ss2)
      if (dd == dd2 .and. mm == mm2 .and. yy == yy2 .and. &
          hh == hh2 .and. nn == nn2 .and. ss == ss2) cycle
      call test%assert_equal(dd2, dd, "day after round trip")
      call test%assert_equal(mm2, mm, "month after round trip")
      call test%assert_equal(yy2, yy, "year after round trip")
      call test%assert_equal(hh2, hh, "hour after round trip")
      call test%assert_equal(nn2, nn, "minute after round trip")
      call test%assert_equal(ss2, ss, "second after round trip")
      exit
    end do

    call dec2date(date2dec(01, 01, 1900, 12, 01, 02), dd, mm, yy, hh, nn, ss)
    call test%assert_equal(dd, 1)
    call test%assert_equal(mm, 1)
    call test%assert_equal(yy, 1900)
    call test%assert_equal(hh, 12)
    call test%assert_equal(nn, 01)
    call test%assert_equal(ss, 02)
    call dec2date(date2dec(01, 01, 1900), dd, mm, yy, hh, nn, ss)
    call test%assert_equal(dd, 1)
    call test%assert_equal(mm, 1)
    call test%assert_equal(yy, 1900)
    call test%assert_equal(hh, 00)
    call test%assert_equal(nn, 00)
    call test%assert_equal(ss, 00)
    call dec2date(date2dec(01, 01, 1900, 23, 59, 59), dd, mm, yy, hh, nn, ss)
    call test%assert_equal(dd, 1)
    call test%assert_equal(mm, 1)
    call test%assert_equal(yy, 1900)
    call test%assert_equal(hh, 23)
    call test%assert_equal(nn, 59)
    call test%assert_equal(ss, 59)
    call dec2date(date2dec(01, 01, 01, 12, 12, 12), dd, mm, yy, hh, nn, ss)
    call test%assert_equal(dd, 1)
    call test%assert_equal(mm, 1)
    call test%assert_equal(yy, 01)
    call test%assert_equal(hh, 12)
    call test%assert_equal(nn, 12)
    call test%assert_equal(ss, 12)
    call dec2date(date2dec(01, 02, -100, 11, 11, 11), dd, mm, yy, hh, nn, ss)
    call test%assert_equal(dd, 1)
    call test%assert_equal(mm, 2)
    call test%assert_equal(yy, -100)
    call test%assert_equal(hh, 11)
    call test%assert_equal(nn, 11)
    call test%assert_equal(ss, 11)

    ! Vector test date2dec-dec2date 365
    do jj=1, 803000 ! 01.01.2200
      call random_number(ff1)
      rr1 = real(jj) + ff1
      call dec2date(rr1,dd1,mm1,yy1,hh1,nn1,ss1)
      gg1 = date2dec(dd1,mm1,yy1,hh1,nn1,ss1)
      call dec2date(gg1,dd12,mm12,yy12,hh12,nn12,ss12)
      if (all(dd1 == dd12) .and. all(mm1 == mm12) .and. all(yy1 == yy12) .and. &
          all(hh1 == hh12) .and. all(nn1 == nn12) .and. all(ss1 == ss12)) cycle
      call test%assert_equal(dd12, dd1, "day after round trip")
      call test%assert_equal(mm12, mm1, "month after round trip")
      call test%assert_equal(yy12, yy1, "year after round trip")
      call test%assert_equal(hh12, hh1, "hour after round trip")
      call test%assert_equal(nn12, nn1, "minute after round trip")
      call test%assert_equal(ss12, ss1, "second after round trip")
      exit
    end do
    dd12 = (/ 01, 10, 27 /)
    mm12 = (/ 02, 12, 03 /)
    yy12 = (/ -100, 1, 2000 /)
    hh12 = (/ 11, 23, 00 /)
    nn12 = (/ 11, 57, 47 /)
    ss12 = (/ 11, 12, 59 /)
    call dec2date(date2dec(dd12, mm12, yy12, hh12, nn12, ss12), dd1, mm1, yy1, hh1, nn1, ss1)
    call test%assert_equal(dd1, dd12)
    call test%assert_equal(mm1, mm12)
    call test%assert_equal(yy1, yy12)
    call test%assert_equal(hh1, hh12)
    call test%assert_equal(nn1, nn12)
    call test%assert_equal(ss1, ss12)

    ! Vector/scalar mix date2dec-dec2date 365
    ! This does not work with NAG compiler, have to have temporary array
    ! call dec2date365(date2dec365(01,12,2000,(/11,12,13/),11,59), &
    !      dd1, mm1, yy1, hh1, nn1, ss1)
    do jj=1, 803000 ! 01.01.2200
      call random_number(ff1)
      rr1 = real(jj) + ff1
      call dec2date(rr1,dd1,mm1,yy1,hh1,nn1,ss1)
      gg1 = date2dec(dd1(1),mm1(1),yy1(1),hh1,nn1,ss1)
      call dec2date(gg1,dd12,mm12,yy12,hh12,nn12,ss12)
      if (all(dd1(1) == dd12) .and. all(mm1(1) == mm12) .and. all(yy1(1) == yy12) .and. &
          all(hh1 == hh12) .and. all(nn1 == nn12) .and. all(ss1 == ss12)) cycle
      call test%assert_equal(dd12, dd1(1), "day after round trip")
      call test%assert_equal(mm12, mm1(1), "month after round trip")
      call test%assert_equal(yy12, yy1(1), "year after round trip")
      call test%assert_equal(hh12, hh1, "hour after round trip")
      call test%assert_equal(nn12, nn1, "minute after round trip")
      call test%assert_equal(ss12, ss1, "second after round trip")
      exit
    end do
    dd12 = 01
    mm12 = 12
    yy12 = 2000
    hh12 = (/ 11, 12, 13 /)
    nn12 = 11
    ss12 = 59
    dec1 = date2dec(01, 12, 2000, (/ 11, 12, 13 /), 11, 59)
    call dec2date(dec1, dd1, mm1, yy1, hh1, nn1, ss1)
    call test%assert_equal(dd1, dd12)
    call test%assert_equal(mm1, mm12)
    call test%assert_equal(yy1, yy12)
    call test%assert_equal(hh1, hh12)
    call test%assert_equal(nn1, nn12)
    call test%assert_equal(ss1, ss12)

  end subroutine test_date2dec_dec2date_365

  ! Test mix date2dec caldat 365
  !> \brief Compare day numbers with decimal dates in the 365-day calendar.
  subroutine test_mix_365(test)
    type(test_case), intent(inout) :: test !< Assertion result for this case.
  
    integer(i4) :: jj
    integer(i4) :: dd, mm, yy
    integer(i4) :: ss

    call setCalendar("365day")

    do jj=1, 803000 ! 01.01.2200
      call caldat(jj, dd, mm, yy)
      ss = int(date2dec(dd, mm, yy, 12, 0, 0), i4)
      if (jj == ss) cycle
      call test%assert_equal(ss, jj)
      exit
    end do

  end subroutine test_mix_365

end program test_mo_julian
