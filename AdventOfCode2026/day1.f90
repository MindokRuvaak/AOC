program day1
    use filereader
    integer :: numItems, numUniques, prod, prod2, topInds(3), botInds(3)
    integer, allocatable :: idVec(:), uniques(:), countUniques(:)
    character(len=:), allocatable :: fp
    logical :: in, new
    fp = "d1.dat"
    
    call lengthOfFile(numItems, fp, len(fp))
    print*, numItems
    print*,""

    allocate(idVec(numItems))
    call readVectorInt(idVec, numItems, fp, len(fp))

    ! count number of unique values and store uniques in a new array
    allocate(uniques(1))
    uniques(1) = idVec(1)
    numUniques = 1
    
    do ind = 1, numItems
        in = containsVal(idVec(ind), numUniques, uniques)
        new = .NOT. in
        if ( new ) then
            call dynamicAdd(numUniques, uniques, idVec(ind))
            numUniques = numUniques + 1
        end if
        print*, idVec(ind), new
    end do

    allocate(countUniques(numUniques))
    print*,""
    print*, numUniques
    print*,""

    do ind = 1, numUniques
        countUniques(ind) = countOccurence(uniques(ind), numItems, idVec)
        print*, uniques(ind), countUniques(ind)
    end do
    print*,""

    call topThree(numUniques, countUniques, topInds)
    prod = uniques(topInds(1)) * uniques(topInds(2)) * uniques(topInds(3))

    print*, "Product of top three id's"
    print*, prod


    call botThree(numUniques, countUniques, botInds)    
    prod2 = uniques(botInds(1)) * uniques(botInds(2)) * uniques(botInds(3))
    
    print*, "Product of bottom three id's"
    print*, prod2


!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
    contains

    function containsVal(v, n, arr) result(bool)
        integer, intent(in) :: v, n
        integer, intent(in), dimension(n) :: arr
        logical :: bool
    
        do i = 1, n
            if (v .EQ. arr(i)) then
                bool = .true.
                exit
            end if
        end do
        
    end function containsVal
    
    subroutine dynamicAdd(n, arr, val)
        integer, intent(in) :: n, val
        integer, intent(inout), allocatable, dimension(:) :: arr
        integer, dimension(n) :: tmp
        integer :: np
        
        np = n + 1
        do concurrent (ind = 1:n)
            tmp(ind) = arr(ind)
        end do

        deallocate(arr)
        allocate(arr(np))

        do concurrent (ind = 1:n)
            arr(ind) = tmp(ind)
        end do
        arr(np) = val
        
    end subroutine dynamicAdd

    function countOccurence(val, n, arr) result(num)
        integer, intent(in) :: val, n
        integer, intent(in), dimension(n) :: arr
        integer :: num
        num = 0

        do i = 1, n
            if ( val == arr(i) ) then
                num = num + 1
            end if
        end do
        
    end function countOccurence

    subroutine topThree(n, arr, inds)
        integer, intent(in) :: n
        integer, intent(in), dimension(n) :: arr
        integer, dimension(3) :: inds
        inds = [1,2,3]

        ! print*, n
        do i = 2,n
            ! print*, arr(i), arr(inds(1)), arr(inds(2)), arr(inds(3))
            if (arr(i) > arr(inds(1))) then
                inds(3) = inds(2)
                inds(2) = inds(1)
                inds(1) = i
            else if (arr(i) > arr(inds(2))) then
                inds(3) = inds(2)
                inds(2) = i
            else if (arr(i) > arr(inds(3))) then
                inds(3) = i
            end if
        end do
        
    end subroutine topThree

    subroutine botThree(n, arr, inds)
        integer, intent(in) :: n
        integer, intent(in), dimension(n) :: arr
        integer, dimension(3) :: inds
        inds = [1,2,3]

        do i = 2,n
            if (arr(i) < arr(inds(1))) then
                inds(3) = inds(2)
                inds(2) = inds(1)
                inds(1) = i
            else if (arr(i) < arr(inds(2))) then
                inds(3) = inds(2)
                inds(2) = i
            else if (arr(i) < arr(inds(3))) then
                inds(3) = i
            end if
        end do
        
    end subroutine botThree

end program day1