program day2
    use filereader
    use Strings
    integer :: lfp, limitsLength
    character(len=:), allocatable   :: fp
    character(len=:), allocatable   :: dataArray(:)
    character(len=:), allocatable   :: rangeString(:)
    fp = "day2test.dat"
    lfp = len(fp)
    
    
    call readCSStringArray(resultArray=dataArray, fromFile=fp, lfromfp=lfp, seperator=',')
    ! print*,size(dataArray)
    do l=1, size(dataArray)
        print*, l
        ! , trim(dataArray(l)), len(dataArray(l)), len(trim(dataArray(l)))
        call splitOn(results=rangeString, string=trim(dataArray(l)), strLen=len(trim(dataArray(l))), seperator='-')
        print*, rangeString(0), rangeString(1)//"-"//rangeString(2)
        read(rangeString(0), "(i10)") limitsLenth
        ! if (l == 1) then
        call examineRange(limitsLen=limitsLenth, rangeLo=rangeString(1), rangeHi=rangeString(2))
        ! end if
    end do


contains


    subroutine examineRange(limitsLen, rangeLo, rangeHi)
        integer,                  intent(in)    :: limitsLen
        character(len=limitsLen), intent(in)    :: rangeLo, rangeHi
        character(len=1024)                     :: idString
        integer :: sum, from, to, i
        read(rangeLo,"(i10)") from
        read(rangeHi,"(i10)") to
        print*, from, to
        sum = 0
        do i = from, to ! should be inclusive
            ! write (idString, '(i1024)') i
            ! if (sameTwice(idString, len(idString))) then
            !     sum = sum + i
            ! end if
        end do
    end subroutine

    pure function sameTwice(string, stringLen) result(bool)
        integer, intent(in):: stringLen
        character(len=stringLen), intent(in) :: string
        logical :: bool
        bool = .false.
    end function

end program day2