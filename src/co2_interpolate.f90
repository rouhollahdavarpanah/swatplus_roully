subroutine co2_interpolate(co2_ndays)
      use climate_module
      use time_module
      implicit none
      integer, intent(in) :: co2_ndays
      integer :: iday = 0
      integer :: irec = 0
      integer :: day1 = 0
      integer :: day2 = 0
      integer :: iyr = 0
      integer :: imo = 0
      integer :: idy = 0
      integer :: yr_start = 0
      integer :: yr_end = 0
      integer :: mo_start = 0
      integer :: mo_end = 0
      real :: co2_1 = 0.
      real :: co2_2 = 0.
      real :: frac = 0.
      real :: co2_sum = 0.
      integer :: co2_count = 0
      real, dimension(:), allocatable :: co2_temp

      !! ─────────────────────────────────────────────────────
      !! STEP 1 — build intermediate daily array from raw data
      !! ─────────────────────────────────────────────────────

      allocate(co2_temp(co2_ndays), source=0.)

      !! case A — daily data: copy directly
      if (co2_data_res == 1) then
        do iday = 1, co2_ndays
          if (iday <= co2_nrec) then
            co2_temp(iday) = co2_val_in(iday)
          else
            co2_temp(iday) = co2_val_in(co2_nrec)
          end if
        end do

      !! case B — annual: assign one value per year to all days
      else if (co2_data_res == 3) then
        do irec = 1, co2_nrec
          co2_yr_in(irec) = co2_day_offset(time%yrc_start, co2_yr_in(irec))
        end do
        !! fill temp array — step function by year
        do iday = 1, co2_ndays
          if (iday <= co2_yr_in(1)) then
            co2_temp(iday) = co2_val_in(1)
          else if (iday >= co2_yr_in(co2_nrec)) then
            co2_temp(iday) = co2_val_in(co2_nrec)
          else
            do irec = 1, co2_nrec - 1
              day1 = co2_yr_in(irec)
              day2 = co2_yr_in(irec + 1)
              if (iday >= day1 .and. iday < day2) then
                co2_temp(iday) = co2_val_in(irec)
                exit
              end if
            end do
          end if
        end do

      !! case B — annual: step function, one value per year
      else if (co2_data_res == 3) then
        !! assign each record to day 1 of its year
        do irec = 1, co2_nrec
          co2_yr_in(irec) = (co2_yr_in(irec) - time%yrc_start) * 365 + 1
        end do
        !! fill temp array as step function
        do iday = 1, co2_ndays
          if (iday <= co2_yr_in(1)) then
            co2_temp(iday) = co2_val_in(1)
          else if (iday >= co2_yr_in(co2_nrec)) then
            co2_temp(iday) = co2_val_in(co2_nrec)
          else
            do irec = 1, co2_nrec - 1
              day1 = co2_yr_in(irec)
              day2 = co2_yr_in(irec + 1)
              if (iday >= day1 .and. iday < day2) then
                co2_temp(iday) = co2_val_in(irec)
                exit
              end if
            end do
          end if
        end do

      !! case C — monthly: step function, one value per month
      else if (co2_data_res == 2) then
        !! assign each record to day 1 of its month (leap-aware)
        do irec = 1, co2_nrec
          if (co2_is_leap_year(co2_yr_in(irec))) then
            co2_yr_in(irec) = co2_day_offset(time%yrc_start, co2_yr_in(irec)) + &
                              ndays_leap(co2_mo_in(irec))
          else
            co2_yr_in(irec) = co2_day_offset(time%yrc_start, co2_yr_in(irec)) + &
                              ndays_noleap(co2_mo_in(irec))
          end if
        end do
        !! fill temp array as step function
        do iday = 1, co2_ndays
          if (iday <= co2_yr_in(1)) then
            co2_temp(iday) = co2_val_in(1)
          else if (iday >= co2_yr_in(co2_nrec)) then
            co2_temp(iday) = co2_val_in(co2_nrec)
          else
            do irec = 1, co2_nrec - 1
              day1 = co2_yr_in(irec)
              day2 = co2_yr_in(irec + 1)
              if (iday >= day1 .and. iday < day2) then
                co2_temp(iday) = co2_val_in(irec)
                exit
              end if
            end do
          end if
        end do

      end if

      !! ─────────────────────────────────────────────────────
      !! STEP 2 — apply use_res to fill co2_daily
      !! ─────────────────────────────────────────────────────

      !! use_res=1: daily — use temp directly
      if (co2_use_res == 1) then
        do iday = 1, co2_ndays
          co2_daily(iday) = co2_temp(iday)
        end do

      !! use_res=2: monthly — average temp to monthly, apply same value all days
      else if (co2_use_res == 2) then
        do iyr = 1, time%nbyr
          !! leap-aware offset to day 1 of this year (sum of prior years' actual day counts)
          yr_start = 0
          do irec = 1, iyr - 1
            yr_start = yr_start + co2_days_in_year(time%yrc_start + irec - 1)
          end do
          do imo = 1, 12
            !! real calendar month boundaries for this year (leap-aware)
            if (co2_is_leap_year(time%yrc_start + iyr - 1)) then
              day1 = yr_start + ndays_leap(imo) + 1
              day2 = yr_start + ndays_leap(imo + 1)
            else
              day1 = yr_start + ndays_noleap(imo) + 1
              day2 = yr_start + ndays_noleap(imo + 1)
            end if
            !! calculate average for this month
            co2_sum   = 0.
            co2_count = 0
            do idy = day1, day2
              if (idy <= co2_ndays) then
                co2_sum   = co2_sum + co2_temp(idy)
                co2_count = co2_count + 1
              end if
            end do
            !! apply monthly average to all days in month
            if (co2_count > 0) then
              do idy = day1, day2
                if (idy <= co2_ndays) then
                  co2_daily(idy) = co2_sum / co2_count
                end if
              end do
            end if
          end do
        end do

      !! use_res=3: annual — average records per year, same value all days
      else if (co2_use_res == 3) then
        yr_start = 0
        do iyr = 1, time%nbyr
          !! find records belonging to this calendar year
          !! use original year values stored before conversion
          co2_sum   = 0.
          co2_count = 0
          do irec = 1, co2_nrec
            if (co2_yr_orig(irec) == time%yrc_start + iyr - 1) then
              co2_sum   = co2_sum + co2_val_in(irec)
              co2_count = co2_count + 1
            end if
          end do

          !! if no records found use mid-year value
          if (co2_count == 0) then
            co2_sum   = co2_temp(min(yr_start + 183, co2_ndays))
            co2_count = 1
          end if
          !! apply to ALL days in year (leap-aware offsets)
          do iday = yr_start + 1, min(yr_start + co2_days_in_year(time%yrc_start + iyr - 1), co2_ndays)
            co2_daily(iday) = co2_sum / real(co2_count)
          end do
          yr_start = yr_start + co2_days_in_year(time%yrc_start + iyr - 1)

        end do

      end if

      !! cleanup
      deallocate(co2_temp)

      return
      end subroutine co2_interpolate