module Strings
    implicit none
    
   private

   public splitOn
contains

! splits string on the first occurence of a character, removing the seperator
    subroutine splitOn(results, strLen, string, seperator)
        character(len=:), dimension(:), allocatable, intent(out) :: results
        integer, intent(in)                 :: strLen
        character(len=strLen), intent(in)   :: string
        character, intent(in)               :: seperator
        integer                             :: resultLength, i

        do i = 1, strLen
            if (string(i:i) == seperator) then
                resultLength = max(i-1, strLen-i-1)
                allocate(character(resultLength) :: results(2))
                read(resultLength) results(0)
                results(1) = string(:(i-1))
                results(2) = string((i+1):)
                exit
            end if
        end do
    end subroutine

! splits string at index
    subroutine splitAt(results, strLen, string, at)
        character(len=:), dimension(:), allocatable, intent(out) :: results
        integer, intent(in)                 :: strLen, at
        character(len=strLen), intent(in)   :: string
        integer                             :: resLen
        
        resLen = max(at, strLen-at)
        allocate(character(len=resLen) :: results(2))
        results(1) = string(:at)
        results(2) = string(at+1:)
        
    end subroutine splitAt
    
end module Strings