module cefiro

  use, intrinsic :: iso_c_binding

  implicit none
  private
  public :: calculate_shear
  public :: extrapolate_wind_speed

contains

!**********************************************************
!* Function for calculating wind shear aplha coefficient  *
!**********************************************************
  pure real(c_double) function calculate_alpha(w_low, w_high, h_low, h_high) result(res)
    real(c_double), intent(in) :: w_low, w_high
    real(c_double), intent(in) :: h_low, h_high

    if (w_low > 0 .AND. w_high > 0) then
      res = log(w_high/w_low) / log(h_high/h_low)
    else
      res = 0
    end if

  end function calculate_alpha

!**********************************************************
!* Function for calculating extrapolated wind speed       *
!**********************************************************
  pure real(c_double) function extrapolate_wind_speed(w_low, h_low, h, alpha) result(res)
    real(c_double), intent(in)  :: w_low
    real(c_double), intent(in)  :: h_low, h
    real(c_double), intent(in)  :: alpha

    res = w_low * (h/h_low)**alpha

  end function extrapolate_wind_speed
  
!**********************************************************
!* Function for calculating probability of Weibull for    *
!* a given wind speeds                                    *
!**********************************************************
  pure real(c_double) function weibull(c, k, w) result(res)
  
      real(c_double), intent(in)    :: c
      real(c_double), intent(in)    :: k
      real(c_double), intent(in)    :: w
  
      res = (k/c)*((w/c)**(k-1))*exp(-(w/c)**k)
  
  end function weibull

!**********************************************************
!* Function for calculating production for                *
!* a given wind speeds                                    *
!**********************************************************
 pure real(c_double) function production(c, k, i_ws, ws, p) result(res)
  
    real(c_double), intent(in)    :: c, k, i_ws
    real(c_double), intent(in)    :: ws(:)
    real(c_double), intent(in)    :: p(:)
  
    integer             :: i_lower, i_upper
  
    real(c_double)                :: w1, w2
  
    ! find lower node
    do i_lower = 1, size(ws) - 1
        if (i_ws >= ws(i_lower) .and. i_ws < ws(i_lower + 1)) then
            exit
        end if
    end do
  
    ! find upper node
    do i_upper = i_lower + 1, size(ws)
        if (i_ws < ws(i_upper) .and. i_ws >= ws(i_upper - 1)) then
            exit
        end if
    end do
  
    ! calculate weights
    w1 = i_ws - ws(i_lower)
    w2 = ws(i_upper) - i_ws
  
    res = (p(i_lower) * w2 + p(i_upper) * w1) / (w1 + w2)
    res = res * weibull(c, k, i_ws)
  
  end function production
 
 
!**********************************************************
!* Single signal summary                                  *
!**********************************************************
  subroutine signal_summary(n, n_unique_year_month, month, signal,&
  all_records, valid_records, coverage, mean_values, min_values, max_values)&
  &bind(C, name = "signal_summary_c")
    integer(c_int), intent(in)                :: n
    integer(c_int), intent(in)                :: n_unique_year_month
    !integer(c_int), intent(in)                :: year(n)
    integer(c_int), intent(in)                :: month(n)
    real(c_double), intent(in)                :: signal(n)
    real(c_double), intent(in out)            :: all_records(n_unique_year_month)
    real(c_double), intent(in out)            :: valid_records(n_unique_year_month)
    real(c_double), intent(in out)            :: coverage(n_unique_year_month)
    real(c_double), intent(in out)            :: mean_values(n_unique_year_month)
    real(c_double), intent(in out)            :: min_values(n_unique_year_month)
    real(c_double), intent(in out)            :: max_values(n_unique_year_month)

    integer(c_int)                            :: i
    integer(c_int)                            :: i_coverage
    real(c_double)                            :: invalid_records(n_unique_year_month)

    ! clean records tablea
    do i=1, n_unique_year_month
      !valid_records(i) = 0
      invalid_records(i) = 0
    end do

    i_coverage = 1
    do i=1, n-1
      if (signal(i) /= -7777) then
        valid_records(i_coverage) = valid_records(i_coverage) + 1
        mean_values(i_coverage) = mean_values(i_coverage) + signal(i)
        if (signal(i) < min_values(i_coverage)) then
          min_values(i_coverage) = signal(i)
        end if
        if (signal(i) > max_values(i_coverage)) then
          max_values(i_coverage) = signal(i)
        end if
      else
        invalid_records(i_coverage) = invalid_records(i_coverage) + 1
      end if

      if (month(i) /= month(i+1)) then
        i_coverage = i_coverage + 1
      end if
    end do

    ! the last record
    if (signal(n) /= -7777) then
      valid_records(i_coverage) = valid_records(i_coverage) + 1
      mean_values(i_coverage) = mean_values(i_coverage) + signal(n)
      if (signal(n) < min_values(i_coverage)) then
        min_values(i_coverage) = signal(n)
      end if
      if (signal(n) > max_values(i_coverage)) then
          max_values(i_coverage) = signal(n)
      end if
    else
        invalid_records(i_coverage) = invalid_records(i_coverage) + 1
    end if

    do i=1, n_unique_year_month
      all_records(i) = valid_records(i) + invalid_records(i)
      coverage(i) = valid_records(i) / all_records(i)
      mean_values(i) = mean_values(i) / valid_records(i)
    end do

  end subroutine signal_summary

!**********************************************************
!* Single signal daily summary                                  *
!**********************************************************
  subroutine signal_summary_daily(n, n_unique_year_month_day, day, signal,&
  all_records, valid_records, coverage, mean_values, min_values, max_values)&
  &bind(C, name = "signal_summary_daily_c")
    integer(c_int), intent(in)                :: n
    integer(c_int), intent(in)                :: n_unique_year_month_day
    integer(c_int), intent(in)                :: day(n)
    real(c_double), intent(in)                :: signal(n)
    real(c_double), intent(in out)            :: all_records(n_unique_year_month_day)
    real(c_double), intent(in out)            :: valid_records(n_unique_year_month_day)
    real(c_double), intent(in out)            :: coverage(n_unique_year_month_day)
    real(c_double), intent(in out)            :: mean_values(n_unique_year_month_day)
    real(c_double), intent(in out)            :: min_values(n_unique_year_month_day)
    real(c_double), intent(in out)            :: max_values(n_unique_year_month_day)

    integer(c_int)                            :: i
    integer(c_int)                            :: i_coverage
    real(c_double)                            :: invalid_records(n_unique_year_month_day)

    ! clean records tablea
    do i=1, n_unique_year_month_day
      !valid_records(i) = 0
      invalid_records(i) = 0
    end do

    i_coverage = 1
    do i=1, n-1
      if (signal(i) /= -7777) then
        valid_records(i_coverage) = valid_records(i_coverage) + 1
        mean_values(i_coverage) = mean_values(i_coverage) + signal(i)
        if (signal(i) < min_values(i_coverage)) then
          min_values(i_coverage) = signal(i)
        end if
        if (signal(i) > max_values(i_coverage)) then
          max_values(i_coverage) = signal(i)
        end if
      else
        invalid_records(i_coverage) = invalid_records(i_coverage) + 1
      end if

      if (day(i) /= day(i+1)) then
        i_coverage = i_coverage + 1
      end if
    end do

    ! the last record
    if (signal(n) /= -7777) then
      valid_records(i_coverage) = valid_records(i_coverage) + 1
      mean_values(i_coverage) = mean_values(i_coverage) + signal(n)
      if (signal(n) < min_values(i_coverage)) then
        min_values(i_coverage) = signal(n)
      end if
      if (signal(n) > max_values(i_coverage)) then
          max_values(i_coverage) = signal(n)
      end if
    else
        invalid_records(i_coverage) = invalid_records(i_coverage) + 1
    end if

    do i=1, n_unique_year_month_day
      all_records(i) = valid_records(i) + invalid_records(i)
      coverage(i) = valid_records(i) / all_records(i)
      mean_values(i) = mean_values(i) / valid_records(i)
    end do

  end subroutine signal_summary_daily
  
!**********************************************************
!* Calculating data coverege for singal(s)                *
!**********************************************************
  subroutine calculate_coverage(n, n_unique_year_month, month, signal, coverage)&
  &bind(C, name = "calculate_coverage_c")
    integer(c_int), intent(in)                :: n
    integer(c_int), intent(in)                :: n_unique_year_month
    !integer(c_int), intent(in)                :: year(n)
    integer(c_int), intent(in)                :: month(n)
    real(c_double), intent(in)                :: signal(n)
    real(c_double), intent(in out)            :: coverage(n_unique_year_month)

    integer(c_int)                            :: i
    integer(c_int)                            :: i_coverage
    real(c_double)                            :: valid_records(n_unique_year_month)
    real(c_double)                            :: invalid_records(n_unique_year_month)

    ! clean records tablea
    do i=1, n_unique_year_month
      valid_records(i) = 0
      invalid_records(i) = 0
    end do

    i_coverage = 1
    do i=1, n-1
      if (signal(i) /= -7777) then
        valid_records(i_coverage) = valid_records(i_coverage) + 1
      else
        invalid_records(i_coverage) = invalid_records(i_coverage) + 1
      end if

      if (month(i) /= month(i+1)) then
        i_coverage = i_coverage + 1
      end if
    end do

    ! the last record
    if (signal(n) /= -7777) then
      valid_records(i_coverage) = valid_records(i_coverage) + 1
    else
        invalid_records(i_coverage) = invalid_records(i_coverage) + 1
    end if

    do i=1, n_unique_year_month
      coverage(i) = valid_records(i) / (valid_records(i) + invalid_records(i))
    end do

  end subroutine calculate_coverage

!**********************************************************
!* Extrapolate wind speed                               *
!**********************************************************
  subroutine extrapolate_dir_shear(n, ws, dir, shear, hl, he, ws_extrapolated) &
  &bind(C, name = "extrapolate_dir_shear_c")
    integer(c_int), intent(in)            :: n
    real(c_double), intent(in)            :: ws(n), dir(n)
    real(c_double), intent(in)            :: shear(16)
    real(c_double), intent(in)            :: hl
    real(c_double), intent(in)            :: he
    real(c_double), intent(in out)        :: ws_extrapolated(n)

    integer(c_int)                        :: i
    !real(c_double)                        :: alpha

    !alpha = calculate_alpha(ws1(i), ws2(i), hl, hh)
    do i = 1, n
      if (ws(i) /= 7777 .and. dir(i) /= 7777) then
        ! N
        if ((dir(i) >= 0 .and. dir(i) < 11.25) .or. dir(i) > 348.75) then
          ws_extrapolated(i) = extrapolate_wind_speed(ws(i), hl, he, shear(1))
        end if
        ! NNW
        if (dir(i) >= 11.25 .and. dir(i) < 33.75) then
          ws_extrapolated(i) = extrapolate_wind_speed(ws(i), hl, he, shear(2))
        end if
        ! NE
        if (dir(i) >= 33.75 .and. dir(i) < 56.25) then
          ws_extrapolated(i) = extrapolate_wind_speed(ws(i), hl, he, shear(3))
        end if
        ! ENE
        if (dir(i) >= 56.25 .and. dir(i) < 78.75) then
          ws_extrapolated(i) = extrapolate_wind_speed(ws(i), hl, he, shear(4))
        end if
        ! E
        if (dir(i) >= 78.75 .and. dir(i) < 101.25) then
          ws_extrapolated(i) = extrapolate_wind_speed(ws(i), hl, he, shear(5))
        end if
        ! ESE
        if (dir(i) >= 101.25 .and. dir(i) < 123.75) then
          ws_extrapolated(i) = extrapolate_wind_speed(ws(i), hl, he, shear(6))
        end if
        ! SE
        if (dir(i) >= 123.75 .and. dir(i) < 146.25) then
          ws_extrapolated(i) = extrapolate_wind_speed(ws(i), hl, he, shear(7))
        end if
        ! SSE
        if (dir(i) >= 146.25 .and. dir(i) < 168.75) then
          ws_extrapolated(i) = extrapolate_wind_speed(ws(i), hl, he, shear(8))
        end if
        ! S
        if (dir(i) >= 168.75 .and. dir(i) < 191.25) then
          ws_extrapolated(i) = extrapolate_wind_speed(ws(i), hl, he, shear(9))
        end if
        ! SSW
        if (dir(i) >= 191.25 .and. dir(i) < 213.75) then
            ws_extrapolated(i) = extrapolate_wind_speed(ws(i), hl, he, shear(10))
        end if
        ! SW
        if (dir(i) >= 213.75 .and. dir(i) < 236.25) then
            ws_extrapolated(i) = extrapolate_wind_speed(ws(i), hl, he, shear(11))
        end if
        ! WSW
        if (dir(i) >= 236.25 .and. dir(i) < 258.75) then
            ws_extrapolated(i) = extrapolate_wind_speed(ws(i), hl, he, shear(12))
        end if
        ! W
        if (dir(i) >= 258.75.and. dir(i) < 281.25) then
            ws_extrapolated(i) = extrapolate_wind_speed(ws(i), hl, he, shear(13))
        end if
        ! WNW
        if (dir(i) >= 281.25 .and. dir(i) < 303.75) then
            ws_extrapolated(i) = extrapolate_wind_speed(ws(i), hl, he, shear(14))
        end if
        ! NW
        if (dir(i) >= 303.75 .and. dir(i) < 326.25) then
            ws_extrapolated(i) = extrapolate_wind_speed(ws(i), hl, he, shear(15))
        end if
        ! NNW
        if (dir(i) >= 326.25 .and. dir(i) < 348.75) then
            ws_extrapolated(i) = extrapolate_wind_speed(ws(i), hl, he, shear(16))
        end if
      end if
    end do

  end subroutine extrapolate_dir_shear

!**********************************************************
!* Calculate shear from wind speeds at two level,         *
!* using a direction signal                               *
!**********************************************************
  subroutine calculate_shear(n, ws1, ws2, dir, hl, hh, records, wsl, wsh, shear) &
  &bind(C, name = "calculate_shear_c")
    integer(c_int), intent(in)            :: n
    real(c_double), intent(in)            :: ws1(n), ws2(n), dir(n)
    real(c_double), intent(in)            :: hl, hh
    real(c_double), intent(in out)        :: records(16)
    real(c_double), intent(in out)        :: wsl(16)
    real(c_double), intent(in out)        :: wsh(16)
    real(c_double), intent(in out)        :: shear(16)

    real(c_double)                        :: alpha
    integer                               :: i

    real(c_double), dimension(16, 4)      :: alpha_dir

    ! clean shear table
    do i = 1, 16
      records(i) = 0
      wsl(i) = 0
      wsh(i) = 0
      shear(i) = 0
    end do

    ! clean alpha_do table
    do i=1, 16
      !alpha_dir(i, 1) = (i-1) * 22.5  ! sectors
      alpha_dir(i, 1) = 0   ! shear
      alpha_dir(i, 2) = 0   ! records
      alpha_dir(i, 3) = 0   ! wsl (wind speeds at lower level)
      alpha_dir(i, 4) = 0   ! ws2 (wind speeds at higher level)
    end do

    do i = 1, n
      alpha = calculate_alpha(ws1(i), ws2(i), hl, hh)
      if ((dir(i) >= 0 .and. dir(i) < 11.25) .or. dir(i) > 348.75) then
        alpha_dir(1, 1) = alpha_dir(1, 1) + alpha
        alpha_dir(1, 2) = alpha_dir(1, 2) + 1
        alpha_dir(1, 3) = alpha_dir(1, 3) + ws1(i)
        alpha_dir(1, 4) = alpha_dir(1, 4) + ws2(i)
      end if
      ! NNW
      if (dir(i) >= 11.25 .and. dir(i) < 33.75) then
        alpha_dir(2, 1) = alpha_dir(2, 1) + alpha
        alpha_dir(2, 2) = alpha_dir(2, 2) + 1
        alpha_dir(2, 3) = alpha_dir(2, 3) + ws1(i)
        alpha_dir(2, 4) = alpha_dir(2, 4) + ws2(i)
      end if
      ! NE
      if (dir(i) >= 33.75 .and. dir(i) < 56.25) then
        alpha_dir(3, 1) = alpha_dir(3, 1) + alpha
        alpha_dir(3, 2) = alpha_dir(3, 2) + 1
        alpha_dir(3, 3) = alpha_dir(3, 3) + ws1(i)
        alpha_dir(3, 4) = alpha_dir(3, 4) + ws2(i)
      end if
      ! ENE
      if (dir(i) >= 56.25 .and. dir(i) < 78.75) then
        alpha_dir(4, 1) = alpha_dir(4, 1) + alpha
        alpha_dir(4, 2) = alpha_dir(4, 2) + 1
        alpha_dir(4, 3) = alpha_dir(4, 3) + ws1(i)
        alpha_dir(4, 4) = alpha_dir(4, 4) + ws2(i)
      end if
      ! E
      if (dir(i) >= 78.75 .and. dir(i) < 101.25) then
        alpha_dir(5, 1) = alpha_dir(5, 1) + alpha
        alpha_dir(5, 2) = alpha_dir(5, 2) + 1
        alpha_dir(5, 3) = alpha_dir(5, 3) + ws1(i)
        alpha_dir(5, 4) = alpha_dir(5, 4) + ws2(i)
      end if
      ! ESE
      if (dir(i) >= 101.25 .and. dir(i) < 123.75) then
        alpha_dir(6, 1) = alpha_dir(6, 1) + alpha
        alpha_dir(6, 2) = alpha_dir(6, 2) + 1
        alpha_dir(6, 3) = alpha_dir(6, 3) + ws1(i)
        alpha_dir(6, 4) = alpha_dir(6, 4) + ws2(i)
      end if
      ! SE
      if (dir(i) >= 123.75 .and. dir(i) < 146.25) then
        alpha_dir(7, 1) = alpha_dir(7, 1) + alpha
        alpha_dir(7, 2) = alpha_dir(7, 2) + 1
        alpha_dir(7, 3) = alpha_dir(7, 3) + ws1(i)
        alpha_dir(7, 4) = alpha_dir(7, 4) + ws2(i)
      end if
      ! SSE
      if (dir(i) >= 146.25 .and. dir(i) < 168.75) then
        alpha_dir(8, 1) = alpha_dir(8, 1) + alpha
        alpha_dir(8, 2) = alpha_dir(8, 2) + 1
        alpha_dir(8, 3) = alpha_dir(8, 3) + ws1(i)
        alpha_dir(8, 4) = alpha_dir(8, 4) + ws2(i)
      end if
      ! S
      if (dir(i) >= 168.75 .and. dir(i) < 191.25) then
        alpha_dir(9, 1) = alpha_dir(9, 1) + alpha
        alpha_dir(9, 2) = alpha_dir(9, 2) + 1
        alpha_dir(9, 3) = alpha_dir(9, 3) + ws1(i)
        alpha_dir(9, 4) = alpha_dir(9, 4) + ws2(i)
      end if
      ! SSW
      if (dir(i) >= 191.25 .and. dir(i) < 213.75) then
        alpha_dir(10, 1) = alpha_dir(10, 1) + alpha
        alpha_dir(10, 2) = alpha_dir(10, 2) + 1
        alpha_dir(10, 3) = alpha_dir(10, 3) + ws1(i)
        alpha_dir(10, 4) = alpha_dir(10, 4) + ws2(i)
      end if
      ! SW
      if (dir(i) >= 213.75 .and. dir(i) < 236.25) then
        alpha_dir(11, 1) = alpha_dir(11, 1) + alpha
        alpha_dir(11, 2) = alpha_dir(11, 2) + 1
        alpha_dir(11, 3) = alpha_dir(11, 3) + ws1(i)
        alpha_dir(11, 4) = alpha_dir(11, 4) + ws2(i)
      end if
      ! WSW
      if (dir(i) >= 236.25 .and. dir(i) < 258.75) then
        alpha_dir(12, 1) = alpha_dir(12, 1) + alpha
        alpha_dir(12, 2) = alpha_dir(12, 2) + 1
        alpha_dir(12, 3) = alpha_dir(12, 3) + ws1(i)
        alpha_dir(12, 4) = alpha_dir(12, 4) + ws2(i)
      end if
      ! W
      if (dir(i) >= 258.75.and. dir(i) < 281.25) then
        alpha_dir(13, 1) = alpha_dir(13, 1) + alpha
        alpha_dir(13, 2) = alpha_dir(13, 2) + 1
        alpha_dir(13, 3) = alpha_dir(13, 3) + ws1(i)
        alpha_dir(13, 4) = alpha_dir(13, 4) + ws2(i)
      end if
      ! WNW
      if (dir(i) >= 281.25 .and. dir(i) < 303.75) then
        alpha_dir(14, 1) = alpha_dir(14, 1) + alpha
        alpha_dir(14, 2) = alpha_dir(14, 2) + 1
        alpha_dir(14, 3) = alpha_dir(14, 3) + ws1(i)
        alpha_dir(14, 4) = alpha_dir(14, 4) + ws2(i)
      end if
      ! NW
      if (dir(i) >= 303.75 .and. dir(i) < 326.25) then
        alpha_dir(15, 1) = alpha_dir(15, 1) + alpha
        alpha_dir(15, 2) = alpha_dir(15, 2) + 1
        alpha_dir(15, 3) = alpha_dir(15, 3) + ws1(i)
        alpha_dir(15, 4) = alpha_dir(15, 4) + ws2(i)
      end if
      ! NNW
      if (dir(i) >= 326.25 .and. dir(i) < 348.75) then
        alpha_dir(16, 1) = alpha_dir(16, 1) + alpha
        alpha_dir(16, 2) = alpha_dir(16, 2) + 1
        alpha_dir(16, 3) = alpha_dir(16, 3) + ws1(i)
        alpha_dir(16, 4) = alpha_dir(16, 4) + ws2(i)
      end if
    end do

    ! averaging, but not for records
    do i=1, 16
      shear(i) = alpha_dir(i, 1) / alpha_dir(i, 2)
      records(i) = alpha_dir(i, 2)
      wsl(i) = alpha_dir(i, 3) / alpha_dir(i, 2)
      wsh(i) = alpha_dir(i, 4) / alpha_dir(i, 2)
    end do

  end subroutine calculate_shear

!**********************************************************
!* Calculate AEP in MWh                                   *
!**********************************************************
  subroutine calculate_aep(n, c, k, ws, p, istep, energy) &
  &bind(C, name = "calculate_aep_c")
    integer(c_int), intent(in)            :: n
    real(c_double), intent(in)            :: c
    real(c_double), intent(in)            :: k
    real(c_double), intent(in)            :: ws(n)
    real(c_double), intent(in)            :: p(n)
    real(c_double), intent(in)            :: istep
    real(c_double), intent(in out)        :: energy

    integer                               :: i, niter    
    real(c_double)                        :: cut_in, cut_out
    
    ! Trapezoid integration
    cut_in = ws(1)
    cut_out = ws(n)
    niter = int((cut_out - cut_in) / istep, 4)
    energy = 0.5 * (production(c, k, cut_in, ws, p) + production(c, k, cut_out, ws, p) )
    do i = 1, niter
        energy = energy + production(c, k, cut_in + i * istep, ws, p)
    end do
    energy = energy  * istep * 8760 / 1000
 
  end subroutine
  
end module cefiro
