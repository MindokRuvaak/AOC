! The waypoints appear in a repeating pattern of six colors: 
! red (r), orange (o), yellow (y), green (g), blue (b), and violet (v). 
! The robot starts at a red waypoint. So, the first few waypoints look like this:
! roygbvroygbvroygbvroygbvroygbvroygbvroygbvroygbv...
! (roygbv...)

program day2
    ! use filereader
    integer :: totalDistance, cycleLength, cyclePos, numEach(6) !, nextIndex, moveDist
    character(len=:), allocatable :: waypointCycle, fp, instructions
    ! character :: currentChar
    waypointCycle = "roygbv"
    fp =  "d2.dat"
    ! totalDistance = 0
    cycleLength = len(waypointCycle)
    cyclePos = 1

    ! I gave up on importing from file
    instructions = "bbvrgrbgogrbvrbgbrrbgogbvgbvrgvgbvrgovboggrovvvgvrgvrvogrrrbvgrbrggbbvbrgbgvvrrogvvobvgggrbogvvvbororobvgggbgbgrogvrgvvggbbvvbrggbgvgvggbovgbrrvrgrgggrgbrgbgbgobvbvvbbbbgbvgvrrrgrgrgrbggobbgbgvbvgrbgbrbvrovvvvbroobgvbbogovgroogbvgrvrgggvrroobgvbbgvorgvgogbobgobvvgoggrbrgbrgbgbbgogbvgrobbbvgvvgvrgbrbgbgvggrrbrovgggbrbvrgborrggvbbvbgbvrgvbvrbgggbrovgbobbvgrvbboggrrrbbrborovogvrrbororgvbrbobgovbbbvrbogvbogvgvbrorbbrbbggrogggbrgobbrggoogrogvrbvvrgvgvgggbvovobrvggvggbrbggrvboorbborbbggbrgggvgvgbogbbrogvbrggvrogrvvgvgbbvovgrgbgbgvvgvrvrbbrggbgvbbvbbbrbvborrbvvrgbrorbvvrvggboogbrvorbbovbgrrggbrvogvgvggbvbvgorggggrvrvvogbvorgvgbgggvggrgovbvgrvboovgovbbgorgovgbgoboggrvvvbgbvvvvvbbogvrbrvogrbrgvggrrrgbvgbbgrgbbggbrbgvrbgorbvbvgvgbbobrbbbobgvvvogvvvrbrgvvbgbbgogrgrgggvrrogbrbrrrbrrgbvrvbvrvovbvgbbbbgggggvbgbvgrgbbvbvgrgvrovvgvrggvvgvboborbrbobgbrbggbvrvgogbbgggvbvbvbbbrggbggvbrvbgrrbvgvgbgoogbgrrgrgrvrrvgrbbbggvvbbobobvvoobrrvvvvbrbbogrvoobogbgorvbgrbgbvbgvvvobrbbgvgborrobrrgbbrogvorggborbrgvogvrobv"


    print*, instructions

    ! do i = 1, len(instructions)
        ! currentChar = instructions(i:i)
        ! nextIndex = index(waypointCycle, currentChar)
        ! moveDist = dist(cyclePos, nextIndex, cycleLength)
        ! totalDistance = totalDistance + moveDist
        ! cyclePos = mod((cyclePos + moveDist), cycleLength)
        ! print*, currentChar, nextIndex, moveDist, totalDistance, cyclePos
    ! end do
    
    call countChars(numEach, instructions)
    print*, numEach

    totalDistance = 6*numEach(1)
    do i = 2,6
        if (numEach(i) /= 0) then
            totalDistance = totalDistance + 6*numEach(i) - 1
        else
            ! no occurences of value found first step on new
            totalDistance = totalDistance - 1
        end if
        ! 179 112 0 267 244 201
    end do


    print*, "Distance:", totalDistance


    contains

    function dist(from, to, strLen) result(retval)
        integer, intent(in) :: from, to, strLen
        integer :: retval
        if (from < to) then
            retval = to - from
        else
            retval = to + strLen - from
        end if
        
    end function dist

    subroutine countChars(resVec, instruct)
        character(*), intent(in) :: instruct
        integer, intent(out) :: resVec(6)
        integer :: char
        resVec = [0,0,0,0,0,0]
        ! roygbv
        do char = 1, len(instruct)
            select case (instruct(char:char))
            case ('r')
                resVec(1) = resVec(1) + 1
            case ('o')
                resVec(2) = resVec(2) + 1
            case ('y')
                resVec(3) = resVec(3) + 1
            case ('g')
                resVec(4) = resVec(4) + 1
            case ('b')
                resVec(5) = resVec(5) + 1
            case ('v')
                resVec(6) = resVec(6) + 1
            end select
        end do
        
    end subroutine countChars

end program day2



! totalDistTraveled
! cyclePos = totalDistTraveled % length
! 
! find y in roygbv
! if cyclePos < index(y)
! moveDist = index(y) - cyclePos
! else
! moveDist = index(y)  +  length - cyclePos