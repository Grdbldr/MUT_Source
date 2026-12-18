module StringUtilities
    !### String manipulation utilities
    ! Provides routines for string processing and manipulation
    
    use KindParameters
    use GeneralRoutines, only: MAX_STR, Msg, ErrMsg, GetUnit, FreeUnit, UnitsOfTime, UnitsOfLength
    
    implicit none
    private
    
    public :: LwrCse, UprCse, StripComments
    
    contains
    
    !----------------------------------------------------------------------
    subroutine LwrCse(string) 
        ! Make string lowercase
        implicit none
        character(*) :: string
        integer(i4) :: i, n
        
        n = len(string)
        do i = 1, n
            if(string(i:i) >= 'A' .and. string(i:i) <= 'Z') then
                string(i:i) = char(ichar(string(i:i)) + 32)
            end if
        end do
    end subroutine LwrCse
    
    !----------------------------------------------------------------------
    subroutine UprCse(string) 
        ! Make string uppercase
        implicit none
        character(*) :: string
        integer(i4) :: i, n
        
        n = len(string)
        do i = 1, n
            if(string(i:i) >= 'a' .and. string(i:i) <= 'z') then
                string(i:i) = char(ichar(string(i:i)) - 32)
            end if
        end do
    end subroutine UprCse
    
    subroutine StripComments(nin,nout)
        implicit none

        integer(i4) :: i, j, nin, nout, status, len
        integer(i4) :: FnumInclude
        character*256 line, line_i
        logical :: FileExists

        call Msg(' ')
        call Msg('Stripping comments and blank lines...')

        read_line: do
            read(nin,'(a)',iostat=status) line
            if(status /= 0) exit read_line

            len=len_trim(line)
            do i=1,len
                j=ichar(line(i:i))
                if(j == 9)  line(i:i)=' '  ! replace tabs with blanks
            end do
            line=adjustl(line)
            len=len_trim(line)

            if(line(1:1) == '!') then  ! a comment
                call Msg(trim(line))
                call EmitDamName(nout, line)
            else if(len == 0) then  ! blank line, do nothing
                continue
            else if(line(1:7) == 'include') then ! include a file
                inquire(file=line(9:len),exist=FileExists)
                if(.not. FileExists) then
                    call ErrMsg('File not found: '//trim(line(8:)))
                else
                    call getunit(FnumInclude)
                    open(FnumInclude,file=line(9:len),status='unknown',form='formatted')
                    call Msg('Include file: '//line(9:len)//'...')
                    read_include_line: do
                        read(FnumInclude,'(a)',iostat=status) line_i
                        if(status /= 0) exit read_include_line

                        len=len_trim(line_i)
                        do i=1,len
                            j=ichar(line_i(i:i))
                            if(j == 9)  line_i(i:i)=' '  ! replace tabs with blanks
                        end do
                        line_i=adjustl(line_i)
                        len=len_trim(line_i)

                        if(len == 0) then
                            continue
                        else if(line_i(1:1) == '!') then  ! a comment; keep a dam name for drain return
                            call EmitDamName(nout, line_i)
                        else ! instruction or data, write to nout
                            write(nout,'(a)') trim(line_i)
                        end if

                    end do read_include_line
                    !call Msg('Include file: '//line(9:len)//'...done')
                    call freeunit(FnumInclude)
                end if

            else if(line(1:13) == 'units of time') then ! set units of time now
                write(nout,'(a)') trim(line)
                read(nin,'(a)',iostat=status) line
                if(status /= 0) exit read_line
                
                len=len_trim(line)
                do i=1,len
                    j=ichar(line(i:i))
                    if(j == 9)  line(i:i)=' '  ! replace tabs with blanks
                end do
                line=adjustl(line)
                len=len_trim(line)
                call UprCse(line)
                
                read(line,'(a)') UnitsOfTime
                write(nout,'(a)') trim(line)
                
            else if(line(1:13) == 'units of length') then ! set units of time now
                write(nout,'(a)') trim(line)
                read(nin,'(a)',iostat=status) line
                if(status /= 0) exit read_line
                
                len=len_trim(line)
                do i=1,len
                    j=ichar(line(i:i))
                    if(j == 9)  line(i:i)=' '  ! replace tabs with blanks
                end do
                line_i=adjustl(line)
                len=len_trim(line)
                call UprCse(line)
                
                read(line,'(a)') UnitsOfLength
                write(nout,'(a)') trim(line)

            else ! instruction or data, write to nout
                write(nout,'(a)') trim(line)
            end if

        end do read_line

        rewind(nout)

        call Msg('...done stripping comments.')

    end subroutine StripComments

    !----------------------------------------------------------------------
    subroutine EmitDamName(nout, line)
        ! '! Dam: <name>  lake=...' is a comment. Write it as drain return name so the
        ! name reaches the build. The name is the text after the colon, up to ' lake='.
        implicit none
        integer(i4) :: nout
        character(*) :: line
        character(6) :: tag
        character(256) :: dname
        integer(i4) :: n, ip

        if(len_trim(line) < 6) return
        tag = line(1:6)
        call LwrCse(tag)
        if(tag /= '! dam:') return
        dname = adjustl(line(7:))
        ip = index(dname, ' lake=')
        if(ip > 1) dname = dname(1:ip-1)
        n = len_trim(dname)
        if(n < 1) return
        write(nout,'(a)') 'drain return name'
        write(nout,'(a)') dname(1:n)
    end subroutine EmitDamName

end module StringUtilities

