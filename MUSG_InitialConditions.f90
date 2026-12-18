module MUSG_InitialConditions
    !### Initial condition assignment routines for MODFLOW-USG
    ! Handles assignment of initial heads/depths from various sources:
    ! - CSV files
    ! - Tecplot files
    ! - Surface elevation
    ! - Functions of Z
    ! - Depth-saturation tables
    
    use KindParameters
    use GeneralRoutines, only: MAX_INST, MAX_STR, Msg, ErrMsg, WarnMsg, TmpSTR, FMT_R8, UnitsOfLength, status, LwrCse
    use GeneralRoutines, only: OpenAscii, FreeUnit, LengthConverter
    use ErrorHandling, only: ERR_INVALID_INPUT, HandleError
    use MUSG_Core, only: ModflowDomain, ModflowProject, cell
    use Materials, only: UnsaturatedFunctionType
    
    implicit none
    private
    
    public :: InitialHeadFromCSVFile, GWFInitialHeadFromTecplotFile
    public :: GWFInitialHeadEqualsSurfaceElevation, CLNInitialHeadEqualsSurfaceElevation, InitialHeadFunctionOfZtoGWF
    public :: CLNInitialHeadEqualsNearestGWFCell
    public :: InitialHeadFromDepthSatToGWF, SWFInitialHeadFromTecplotFile
    public :: myMOD  ! Also used in Modflow_USG.f90

    ! Minimum SWF depth when a CSV head is below the bed. Metres; converted
    ! to the model length unit before it is applied.
    real(dp), parameter :: SWF_MIN_INITIAL_DEPTH_M = 1.0e-4_dp
    
    contains
    
    !----------------------------------------------------------------------
    subroutine InitialHeadFromCSVFile(FnumMUT,domain)
        ! One header record, then free-format heads (same layout as *_FinalHeads.csv).
        ! Several reals may share a line. One value is required per cell.
        implicit none

        type(ModflowDomain), intent(inout) :: domain
        
        integer(i4) :: i
        integer(i4) :: ios, ipos, nRead, nLine
        
        integer(i4), intent(in) :: FnumMUT
        integer(i4) :: FNumRestart
        character(MAX_STR) :: FNameRestart
        character(2048) :: errmsg
        
        character(4000) :: line
        character(64) :: tok
        real(dp) :: value
        logical :: bad

        read(FnumMUT,'(a)') FNameRestart
        call OpenAscii(FNumRestart,FNameRestart)
        call Msg(TRIM(domain.name)//' starting heads from CSV file: '//trim(FNameRestart))

        read(FNumRestart,'(a)',iostat=ios) line
        if(ios /= 0) then
            call FreeUnit(FNumRestart)
            call HandleError(ERR_INVALID_INPUT, 'Missing header line in initial-head CSV '//trim(FNameRestart), 'InitialHeadFromCSVFile')
        end if
        call Msg(TRIM(domain.name)//' CSV file header: '//trim(line))
        
        nRead = 0
        nLine = 1
        read_head_lines: do
            if(domain%nCells < 1) exit read_head_lines
            read(FNumRestart,'(a)',iostat=ios) line
            if(ios < 0) exit read_head_lines
            if(ios > 0) then
                call FreeUnit(FNumRestart)
                write(errmsg,'(a,i0,a)') 'Read error on initial-head CSV line ', nLine+1, ' of '//trim(FNameRestart)
                call HandleError(ERR_INVALID_INPUT, trim(errmsg), 'InitialHeadFromCSVFile')
            end if
            nLine = nLine + 1
            if(len_trim(line) == len(line)) then
                call FreeUnit(FNumRestart)
                write(errmsg,'(a,i0,a)') 'Initial-head CSV line ', nLine, ' is longer than 4000 characters in '//trim(FNameRestart)
                call HandleError(ERR_INVALID_INPUT, trim(errmsg), 'InitialHeadFromCSVFile')
            end if

            ipos = 1
            do
                call NextCSVReal(line, ipos, value, bad, tok)
                if(.not. bad .and. len_trim(tok) == 0) exit
                if(bad) then
                    call FreeUnit(FNumRestart)
                    write(errmsg,'(a,i0,3a)') 'Non-numeric value on initial-head CSV line ', nLine, ' ("', trim(tok), '") in '//trim(FNameRestart)
                    call HandleError(ERR_INVALID_INPUT, trim(errmsg), 'InitialHeadFromCSVFile')
                end if
                nRead = nRead + 1
                domain%cell(nRead)%StartingHeads = value
                if(nRead == domain%nCells) exit read_head_lines
            end do
        end do read_head_lines

        if(nRead /= domain%nCells) then
            call FreeUnit(FNumRestart)
            write(errmsg,'(a,i0,a,i0,a)') trim(domain%name)//' initial-head CSV has ', nRead, &
                ' values; domain has ', domain%nCells, ' cells ('//trim(FNameRestart)//')'
            call HandleError(ERR_INVALID_INPUT, trim(errmsg), 'InitialHeadFromCSVFile')
        end if

        call RaiseSWFHeadBelowBed(domain)

        call Msg('First 10 starting heads:')
        do i=1,min(10,domain%nCells)
            write(TmpSTR,'(a,i5,a,'//FMT_R8//')')' Starting head cell ',i,': ',domain%cell(i)%StartingHeads
            call Msg(trim(TmpSTR))
        end do
        
        call FreeUnit(FNumRestart)
                
    end subroutine InitialHeadFromCSVFile

    !----------------------------------------------------------------------
    subroutine RaiseSWFHeadBelowBed(domain)
        ! Depth = head - bed (cell%z). That is Tecplot "SWF Initial Depth"
        ! and the depth USG starts from (STRT - FELEV). A negative depth
        ! means the water surface is below the bed. Set the surface to
        ! bed + 1e-4 m (model length units) so both the package and the
        ! Tecplot field change. Positive depths are kept. GWF and CLN
        ! are not modified.
        implicit none
        type(ModflowDomain), intent(inout) :: domain

        integer(i4) :: i, nRaised
        real(dp) :: minDepth, depth
        real(sp) :: toModel
        character(16) :: dname

        dname = domain%name
        call LwrCse(dname)
        if(trim(dname) /= 'swf') return
        if(domain%nCells < 1) return

        select case(trim(UnitsOfLength))
        case ('METERS', 'FEET', 'CENTIMETERS')
            toModel = LengthConverter(UnitsOfLength, 'METERS')
        case default
            toModel = 1.0
        end select
        minDepth = SWF_MIN_INITIAL_DEPTH_M * real(toModel, dp)

        nRaised = 0
        do i = 1, domain%nCells
            depth = domain%cell(i)%StartingHeads - domain%cell(i)%z
            if(depth < 0.0_dp) then
                domain%cell(i)%StartingHeads = domain%cell(i)%z + minDepth
                nRaised = nRaised + 1
            end if
        end do

        if(nRaised > 0) then
            write(TmpSTR,'(a,i0,a,'//FMT_R8//',3a)') &
                'SWF initial head from CSV was below the bed in ', nRaised, &
                ' cells. Those water surfaces were raised so the depth is ', &
                minDepth, ' ', trim(UnitsOfLength), '.'
            call WarnMsg(trim(TmpSTR))
        end if
    end subroutine RaiseSWFHeadBelowBed

    !----------------------------------------------------------------------
    subroutine NextCSVReal(line, ipos, value, bad, tok)
        ! Next free-format real on line. Spaces, tabs, commas, and CR are separators.
        ! An empty tok and bad=.false. means the rest of the line has no further value.
        implicit none
        character(*), intent(in) :: line
        integer(i4), intent(inout) :: ipos
        real(dp), intent(out) :: value
        logical, intent(out) :: bad
        character(*), intent(out) :: tok

        integer(i4) :: n, i1, ios
        character(1) :: ch

        bad = .false.
        tok = ''
        value = 0.0_dp
        n = len_trim(line)
        do while (ipos <= n)
            ch = line(ipos:ipos)
            if(ch /= ' ' .and. ch /= ',' .and. ch /= char(9) .and. ch /= char(13)) exit
            ipos = ipos + 1
        end do
        if(ipos > n) return

        i1 = ipos
        do while (ipos <= n)
            ch = line(ipos:ipos)
            if(ch == ' ' .or. ch == ',' .or. ch == char(9) .or. ch == char(13)) exit
            ipos = ipos + 1
        end do
        if(ipos - i1 > len(tok)) then
            bad = .true.
            tok = line(i1:i1+len(tok)-1)
            return
        end if
        tok = line(i1:ipos-1)
        read(tok, *, iostat=ios) value
        if(ios /= 0) bad = .true.
    end subroutine NextCSVReal
    
    !----------------------------------------------------------------------
    subroutine GWFInitialHeadFromTecplotFile(FnumMUT,domain)
        implicit none

        type(ModflowDomain), intent(inout) :: domain
        
        integer :: i
        
        integer(i4), intent(in) :: FnumMUT
        integer(i4) :: FNumRestart
        character(MAX_STR) :: FNameRestart
        
        character(4000) :: line

        read(FnumMUT,'(a)') FNameRestart
        call OpenAscii(FNumRestart,FNameRestart)
        call Msg( 'GWF restart from tecplot file: '//trim(FNameRestart))

        FindStartString: do
            read(FNumRestart,'(a)',iostat=status) line
            if(status /= 0) then
                call FreeUnit(FNumRestart)
                return
            end if
            
            if(index(line,'DT=(SINGLE )').gt.0) then
                read(FNumRestart,*) (domain%cell(i)%StartingHeads,i=1,domain%nCells)
                call Msg('First 10 starting heads:')
                do i=1,min(10,domain%nCells)
                    write(TmpSTR,'(a,i5,a,'//FMT_R8//')')' Starting head cell ',i,': ',domain%cell(i)%StartingHeads
                    call Msg(trim(TmpSTR))
                end do
                exit FindStartString
            end if
        end do FindStartString
        
        call FreeUnit(FNumRestart)
                
    end subroutine GWFInitialHeadFromTecplotFile
    
    !----------------------------------------------------------------------
    subroutine GWFInitialHeadEqualsSurfaceElevation(domain)
        implicit none

        type(ModflowDomain), intent(inout) :: domain
        
        integer :: i, modi, nsurf
        
        do i=1,domain%nCells
            modi=mod(i,domain%nodelay)
            if (modi==0) modi=domain%nodelay
            nsurf = modi 

            domain%cell(i)%StartingHeads = domain%cell(nsurf)%Top
        end do

                
    end subroutine GWFInitialHeadEqualsSurfaceElevation
    
    !----------------------------------------------------------------------
    subroutine CLNInitialHeadEqualsSurfaceElevation(Modflow)
        implicit none

        type(ModflowProject), intent(inout) :: Modflow
        
        integer(i4) :: i, k, nd, igwf, icol
        real(dp) :: surfTopMax, surfTopCol
        
        call Msg('CLN initial head equals surface elevation (land surface from GWF column tops)')
        
        nd = Modflow%GWF%nodelay
        if (nd < 1) nd = Modflow%GWF%nCells
        if (nd < 1 .or. Modflow%GWF%nCells < 1) then
            call Msg('CLN: GWF has no cells; cannot set surface elevation initial heads.')
            return
        end if
        nd = min(nd, Modflow%GWF%nCells)
        
        if (allocated(Modflow%CLN%CLNGWFConnGWFCell) .and. &
            allocated(Modflow%CLN%CLNGWFConnCLNCell) .and. &
            Modflow%CLN%NCLNGWC > 0) then
            do i = 1, Modflow%CLN%nCells
                surfTopMax = -1.0d300
                do k = 1, Modflow%CLN%NCLNGWC
                    if (Modflow%CLN%CLNGWFConnCLNCell(k) /= i) cycle
                    igwf = Modflow%CLN%CLNGWFConnGWFCell(k)
                    if (igwf < 1 .or. igwf > Modflow%GWF%nCells) cycle
                    icol = myMOD(igwf, nd)
                    surfTopCol = Modflow%GWF%cell(icol)%Top
                    if (surfTopCol > surfTopMax) surfTopMax = surfTopCol
                end do
                if (surfTopMax > -1.0d299) then
                    Modflow%CLN%cell(i)%StartingHeads = surfTopMax
                else
                    call CLN_SurfaceTopFromNearestGWFColumn(Modflow, i, nd)
                end if
            end do
        else
            do i = 1, Modflow%CLN%nCells
                call CLN_SurfaceTopFromNearestGWFColumn(Modflow, i, nd)
            end do
        end if
        
        do i = 1, min(10, Modflow%CLN%nCells)
            write(TmpSTR,'(a,i5,a,'//FMT_R8//')') ' CLN starting head cell ', i, ': ', Modflow%CLN%cell(i)%StartingHeads
            call Msg(trim(TmpSTR))
        end do

    end subroutine CLNInitialHeadEqualsSurfaceElevation
    
    !----------------------------------------------------------------------
    subroutine CLNInitialHeadEqualsNearestGWFCell(Modflow)
        ! Each CLN cell takes StartingHeads from the nearest GWF cell.
        ! Nearest is the smallest 3D distance. A tie keeps the lowest GWF index.
        ! The assigned value is that GWF cell's StartingHeads.
        implicit none
        type(ModflowProject), intent(inout) :: Modflow

        integer(i4) :: i, j, jbest
        real(dp) :: dx, dy, dz, d2, d2min, zcln

        call Msg('CLN initial head equals nearest GWF cell')

        if (.not. allocated(Modflow%CLN%cell)) then
            call Msg('CLN: no CLN cells; cannot set nearest-GWF initial heads.')
            return
        end if
        if (Modflow%CLN%nCells < 1) then
            call Msg('CLN: no CLN cells; cannot set nearest-GWF initial heads.')
            return
        end if
        if (.not. allocated(Modflow%GWF%cell)) then
            call Msg('CLN: GWF has no cells; cannot set nearest-GWF initial heads.')
            return
        end if
        if (Modflow%GWF%nCells < 1) then
            call Msg('CLN: GWF has no cells; cannot set nearest-GWF initial heads.')
            return
        end if

        do i = 1, Modflow%CLN%nCells
            zcln = CellZForNearest(Modflow%CLN%cell(i))
            d2min = 1.0d300
            jbest = 1
            do j = 1, Modflow%GWF%nCells
                dx = Modflow%CLN%cell(i)%x - Modflow%GWF%cell(j)%x
                dy = Modflow%CLN%cell(i)%y - Modflow%GWF%cell(j)%y
                dz = zcln - CellZForNearest(Modflow%GWF%cell(j))
                d2 = dx * dx + dy * dy + dz * dz
                if (d2 < d2min) then
                    d2min = d2
                    jbest = j
                end if
            end do
            Modflow%CLN%cell(i)%StartingHeads = Modflow%GWF%cell(jbest)%StartingHeads
        end do

        do i = 1, min(10, Modflow%CLN%nCells)
            write(TmpSTR,'(a,i5,a,'//FMT_R8//')') ' CLN starting head cell ', i, ': ', Modflow%CLN%cell(i)%StartingHeads
            call Msg(trim(TmpSTR))
        end do
    end subroutine CLNInitialHeadEqualsNearestGWFCell

    !----------------------------------------------------------------------
    function CellZForNearest(c) result(zz)
        ! Vertical coordinate for the nearest-cell search.
        ! cell%z is the stored coordinate: node elevation for nodal control
        ! volumes, element centroid otherwise (see MUSG_Mesh). -999 means that
        ! coordinate was never set. An unset z uses the cell centre
        ! (Top+Bottom)/2 when Top and Bottom differ, and Top otherwise.
        implicit none
        type(cell), intent(in) :: c
        real(dp) :: zz
        real(dp), parameter :: UNSET_Z = -999.0_dp

        if (abs(c%z - UNSET_Z) > 1.0d-3) then
            zz = c%z
        else if (abs(c%Top - c%Bottom) > 0.0_dp) then
            zz = 0.5_dp * (c%Top + c%Bottom)
        else
            zz = c%Top
        end if
    end function CellZForNearest

    !----------------------------------------------------------------------
    subroutine CLN_SurfaceTopFromNearestGWFColumn(Modflow, iCLN, nd)
        implicit none
        type(ModflowProject), intent(inout) :: Modflow
        integer(i4), intent(in) :: iCLN, nd
        
        integer(i4) :: j, jbest
        real(dp) :: d2, d2min
        
        d2min = 1.0d300
        jbest = 1
        do j = 1, nd
            d2 = (Modflow%CLN%cell(iCLN)%x - Modflow%GWF%cell(j)%x)**2 + &
                 (Modflow%CLN%cell(iCLN)%y - Modflow%GWF%cell(j)%y)**2
            if (d2 < d2min) then
                d2min = d2
                jbest = j
            end if
        end do
        Modflow%CLN%cell(iCLN)%StartingHeads = Modflow%GWF%cell(jbest)%Top
    end subroutine CLN_SurfaceTopFromNearestGWFColumn
    
    !----------------------------------------------------------------------
    subroutine InitialHeadFunctionOfZtoGWF(FNumMUT,domain)
        implicit none
        integer(i4), intent(in) :: FNumMUT
        type(ModflowDomain), intent(inout) :: domain

        integer(i4) :: i, j
        integer(i4) :: npairs
        real(dp) :: t
                
        character(256) :: instruction

        real(dp) :: zp(1000)
        real(dp) :: InitHead(1000)
        zp(:) = 0
        InitHead(:) = 0


        call Msg('                Z              Head')

        npairs=0
        read_zhead_pairs:do
            read(FNumMUT,'(a)',iostat=status) instruction
            if(status /= 0) exit

            call LwrCse(instruction)

            if(index(instruction,'end') /= 0) then
                call Msg('end gwf initial head function of z')
                exit read_zhead_pairs
            else
                npairs=npairs+1
                read(instruction,*,iostat=status) zp(npairs),InitHead(npairs)

                if(npairs > 1) then
                    if(zp(npairs) <= zp(npairs-1)) then
                        call HandleError(ERR_INVALID_INPUT, 'Z values must be entered in ascending order', 'InitialHeadFunctionOfZtoGWF')
                    endif
                endif

                if(status /= 0) then
                    call HandleError(ERR_INVALID_INPUT, 'Bad z-head pair', 'InitialHeadFunctionOfZtoGWF')
                endif
                
                write(TmpSTR,'(i8,2x,2('//FMT_R8//'))') npairs,zp(npairs),InitHead(npairs)
                call Msg(trim(TmpSTR))

            endif
        end do read_zhead_pairs

        do i=1,domain%nCells
            do j=1,npairs-1
                if(domain%cell(i)%z >= zp(j) .and. domain%cell(i)%z <= zp(j+1)) then  ! interpolate
                    t=(domain%cell(i)%z-zp(j))/(zp(j+1)-zp(j))
                    domain%cell(i)%StartingHeads=(1.0-t)*InitHead(j)+t*InitHead(j+1)
                end if
            end do
        end do
        
        call Msg('Assumed units of length are '//TRIM(UnitsOfLength))


    end subroutine InitialHeadFunctionOfZtoGWF
    
    !----------------------------------------------------------------------
    subroutine InitialHeadFromDepthSatToGWF(FNumMUT,domain)
        implicit none
        integer(i4), intent(in) :: FNumMUT
        type(ModflowDomain), intent(inout) :: domain

        integer(i4) :: i
        integer(i4) :: npairs
        
        integer(i4) :: iCell
        real(dp) :: depth
        real(dp) :: sw
                
        character(256) :: instruction

        real(dp) :: dpth(1000)
        real(dp) :: satn(1000)
        dpth(:) = 0
        satn(:) = 0


        call Msg('                Depth               Sat')

        npairs=0
        read_DepthSaturation_pairs:do
            read(FNumMUT,'(a)',iostat=status) instruction
            if(status /= 0) exit

            call LwrCse(instruction)

            if(index(instruction,'end') /= 0) then
                call Msg('end gwf initial head function of z')
                exit read_DepthSaturation_pairs
            else
                npairs=npairs+1
                read(instruction,*,iostat=status) dpth(npairs),satn(npairs)

                if(npairs > 1) then
                    if(dpth(npairs) <= dpth(npairs-1)) then
                        call HandleError(ERR_INVALID_INPUT, 'Depth values must be entered in ascending order', 'InitialHeadFromDepthSatToGWF')
                    endif
                endif

                if(status /= 0) then
                    call HandleError(ERR_INVALID_INPUT, 'Bad z-saturation pair', 'InitialHeadFromDepthSatToGWF')
                endif
                
                write(TmpSTR,'(i8,2x,2('//FMT_R8//'))') npairs,dpth(npairs),satn(npairs)
                call Msg(trim(TmpSTR))

            endif
        end do read_DepthSaturation_pairs
        
        
        do i=1,domain%nCells
            
            !find the cell number on the surface that corresponds to cell i
            iCell = myMOD(i,domain%nodelay)
            depth=domain%cell(iCell)%Top-domain%cell(i)%z

            call interpol_table(npairs,dpth,satn,depth,sw)
            
            domain%cell(i)%StartingHeads=pw_from_sw(i,sw,domain)

        end do
        
        call Msg('Assumed units of length are '//TRIM(UnitsOfLength))


    end subroutine InitialHeadFromDepthSatToGWF
    
    !----------------------------------------------------------------------
    subroutine SWFInitialHeadFromTecplotFile(FnumMUT,domain)
        implicit none

        type(ModflowDomain), intent(inout) :: domain
        
        integer :: i
        
        integer(i4), intent(in) :: FnumMUT
        integer(i4) :: FNumRestart
        character(MAX_STR) :: FNameRestart
        
        character(4000) :: line

        read(FnumMUT,'(a)') FNameRestart
        call OpenAscii(FNumRestart,FNameRestart)
        call Msg( 'SWF restart from tecplot file: '//trim(FNameRestart))

        FindStartString: do
            read(FNumRestart,'(a)',iostat=status) line
            if(status /= 0) then
                call FreeUnit(FNumRestart)
                return
            end if
            
            if(index(line,'DT=(SINGLE )').gt.0) then
                read(FNumRestart,*) (domain%cell(i)%StartingHeads,i=1,domain%nCells)
                call Msg('First 10 starting heads:')
                do i=1,min(10,domain%nCells)
                    write(TmpSTR,'(a,i5,a,'//FMT_R8//')')' Starting head cell ',i,': ',domain%cell(i)%StartingHeads
                    call Msg(trim(TmpSTR))
                end do
                exit FindStartString
            end if
        end do FindStartString
        
        call FreeUnit(FNumRestart)
                
    end subroutine SWFInitialHeadFromTecplotFile
    
    !----------------------------------------------------------------------
    ! Helper functions (these are used by InitialHeadFromDepthSatToGWF)
    ! Note: These are currently in Modflow_USG.f90 and may need to be moved
    ! or made accessible
    
    !----------------------------------------------------------------------
    function myMOD(i, n) result(mod_result)
        ! Custom modulo function that returns n when mod(i,n) == 0, otherwise returns mod(i,n)
        implicit none
        integer(i4), intent(in) :: i, n
        integer(i4) :: mod_result
        integer(i4) :: modi
        
        modi = mod(i, n)
        if (modi == 0) then
            mod_result = n
        else
            mod_result = modi
        end if
    end function myMOD
    
    !----------------------------------------------------------------------
    subroutine interpol_table(nsize,xtable,ytable,xval,yval)
        implicit none

        integer(i4), intent(in) :: nsize
        real(dp), intent(in) :: xval
        real(dp), intent(out) :: yval
        real(dp), intent(in) :: xtable(1000)
        real(dp), intent(in) :: ytable(1000)

        integer(i4) :: j, jlower, jupper, jmid

        jlower=0
        jupper=nsize+1
        10    if(jupper-jlower.gt.1)then
            jmid=(jupper+jlower)/2
            if((xtable(nsize).gt.xtable(1)).eqv.(xval.gt.xtable(jmid)))then
                jlower=jmid
            else
                jupper=jmid
            endif
            go to 10
        endif
        j=jlower


        if(j==0) then
            yval=ytable(1)
        else if (j==nsize) then
            yval=ytable(nsize)
        else
            yval = ytable(j) + (xval-xtable(j))*(ytable(j+1)-ytable(j)) / (xtable(j+1)-xtable(j))
        endif

        return
    end subroutine interpol_table
    
    !----------------------------------------------------------------------
    function pw_from_sw(iCell,sw,domain)
        !
        !  ...Compute the pressure for water saturation, sw
        !     Written by Kerry MacQuarrie, Nov. 1995
        !
        ! rgm 2025  modfied for Modflow unsat functions
    
        ! *** only implemented for van Genuchten or Brooks-Corey functions (method 4 in modflow)

        !
        implicit none
        type(ModflowDomain), intent(in) :: domain

        integer(i4), intent(in) :: iCell   ! cell number
        real(dp) :: pw_from_sw
        !
        real(dp), intent(in) :: sw
        real(dp) :: c1, eps_conv, aconstant, se
        real(dp) :: v_gamma, v_beta, v_alpha, gamma
        real(dp) :: sat_1, sat_2, sat_shift, pres_1, pres_2, dp_ds

        parameter (c1 = 1.0d0, eps_conv = 1.0d-4)
        parameter (sat_shift = 1.0d-6)
        parameter (aconstant = c1-eps_conv)


        ! Compute effective saturation
        se = (sw - domain%Cell(iCell)%Sr) / (c1 - domain%Cell(iCell)%Sr)
        ! Compute some constants
        gamma = 1.-1./domain%Cell(iCell)%Beta
        v_gamma = c1/gamma
        v_beta  = c1/domain%Cell(iCell)%Beta
        v_alpha = c1/domain%Cell(iCell)%Alpha

        if (se .gt. aconstant) then ! use linear interpolation

            sat_1  = aconstant
            pres_1 = v_alpha * ( (sat_1)**(-v_gamma) - c1 )**(v_beta)
            sat_2  = c1 ! note that the pressure at sat=1.0 is 0.0
            dp_ds  = pres_1/eps_conv
            pw_from_sw = dp_ds*(se-sat_1) + pres_1

        else if(se .lt. eps_conv) then ! use linear interpolation

            sat_1  = eps_conv
            pres_1 = v_alpha * ( (sat_1)**(-v_gamma) - c1 )**(v_beta)
            sat_2  = eps_conv + sat_shift
            pres_2 = v_alpha * ( (sat_2)**(-v_gamma) - c1 )**(v_beta)
            dp_ds  = (pres_2 - pres_1)/sat_shift
            pw_from_sw = dp_ds*(se-sat_1) + pres_1

        else ! invert van Genuchten relation directly
            pw_from_sw = v_alpha * ( (se)**(-v_gamma) - c1 )**(v_beta)

        end if

        ! Substract air entry pressure (which is actually "-") and change sign

        if(UnsaturatedFunctionType(domain%cell(iCell)%idZone) == 'Van Genuchten') then
            pw_from_sw = -pw_from_sw
        else if(UnsaturatedFunctionType(domain%cell(iCell)%idZone) == 'Brooks-Corey') then
            pw_from_sw = -(pw_from_sw - domain%cell(icell)%Brooks)
        endif

    end function pw_from_sw

end module MUSG_InitialConditions

