module MUSG_Transport
    ! Solute transport instructions and the BCT / hydrograph writers.
    use KindParameters
    use GeneralRoutines, only: MAX_INST, MAX_STR, Msg, ErrMsg, TmpSTR, FMT_R4, FMT_R8, LwrCse
    use GeneralRoutines, only: FileCreateSTR, MUTVersion, bcheck, chosen, GetUnit, OpenAscii, FreeUnit, WarnMsg
    use ErrorHandling, only: ERR_INVALID_INPUT, ERR_FILE_IO, ERR_LOGIC, HandleError
    use ArrayUtilities, only: AllocChk
    use MUSG_Core, only: ModflowProject, ModflowDomain, MAX_SOLUTE, MAX_PARENT

    implicit none
    private

    integer(i4), parameter :: iGWF = 1
    integer(i4), parameter :: iSWF = 2
    integer(i4), parameter :: MAX_HYDG = 8

    public :: HandleTransportInstruction
    public :: TransportInstruction
    public :: WriteTransportFiles
    public :: LoadTransportSpecies
    public :: WriteChainProfile
    public :: WriteMassBudgetToTecplot
    public :: ConcentrationVariableName

    integer(i4), parameter :: MAX_BUDGET_COLS = 100

contains

    subroutine HandleTransportInstruction(instruction, FNumMUT, ActiveDomain, Modflow)
        character(*), intent(in) :: instruction
        integer(i4), intent(in) :: FNumMUT
        integer(i4), intent(in) :: ActiveDomain
        type(ModflowProject), intent(inout) :: Modflow

        if(index(instruction, 'do transport') /= 0) then
            Modflow%DoTransport = .true.
            call Msg('Transport is on')
        else if(index(instruction, 'free-solution diffusion coefficient') /= 0) then
            read(FNumMUT,*) Modflow%FreeSolutionDm
            write(TmpSTR,'(a,1pe12.4)') 'Free-solution diffusion coefficient ', Modflow%FreeSolutionDm
            call Msg(trim(TmpSTR))
        else if(index(instruction, 'transport closure') /= 0) then
            read(FNumMUT,*) Modflow%TransportClosure
            if(Modflow%TransportClosure < 1.0d-20) then
                call HandleError(ERR_INVALID_INPUT, &
                    'transport closure must be at least 1e-20 or the simulator resets it to 1e-6', &
                    'HandleTransportInstruction')
            end if
            write(TmpSTR,'(a,1pe12.4)') 'Transport closure ', Modflow%TransportClosure
            call Msg(trim(TmpSTR))
        else if(index(instruction, 'transport time weighting') /= 0) then
            read(FNumMUT,*) Modflow%TransportTimeWeight
            write(TmpSTR,'(a,f8.3)') 'Transport time weighting ', Modflow%TransportTimeWeight
            call Msg(trim(TmpSTR))
        else if(index(instruction, 'transport tvd') /= 0) then
            read(FNumMUT,*) Modflow%TransportTvd
            if(Modflow%TransportTvd < 0) then
                call HandleError(ERR_INVALID_INPUT, &
                    'transport tvd is the number of flux-limiter passes', 'HandleTransportInstruction')
            end if
            write(TmpSTR,'(a,i0)') 'Transport TVD passes ', Modflow%TransportTvd
            call Msg(trim(TmpSTR))
        else if(index(instruction, 'decay constant') /= 0) then
            call ReadDecayConstant(FNumMUT, Modflow)
        else if(index(instruction, 'distribution coefficient') /= 0) then
            call ReadDistributionCoefficient(FNumMUT, Modflow)
        else if(index(instruction, 'parents') /= 0) then
            call ReadParents(FNumMUT, Modflow)
        else if(index(instruction, 'bulk density') /= 0) then
            call ReadBulkDensity(FNumMUT, ActiveDomain, Modflow)
        else if(index(instruction, 'specified concentration') /= 0) then
            call ReadSpecifiedConcentration(FNumMUT, ActiveDomain, Modflow)
        else if(index(instruction, 'solute') /= 0) then
            call ReadSolute(FNumMUT, Modflow)
        else if(index(instruction, 'longitudinal dispersivity') /= 0) then
            call ReadDispersivity(FNumMUT, ActiveDomain, Modflow, 1)
        else if(index(instruction, 'vertical transverse dispersivity') /= 0) then
            call ReadDispersivity(FNumMUT, ActiveDomain, Modflow, 3)
        else if(index(instruction, 'transverse dispersivity') /= 0) then
            call ReadDispersivity(FNumMUT, ActiveDomain, Modflow, 2)
        else if(index(instruction, 'coupling dispersivity') /= 0) then
            call ReadDispersivity(FNumMUT, ActiveDomain, Modflow, 4)
        else if(index(instruction, 'initial concentration') /= 0) then
            call ReadDispersivity(FNumMUT, ActiveDomain, Modflow, 5)
        else if(index(instruction, 'set hydrograph cells') /= 0) then
            call ReadHydrograph(FNumMUT, Modflow)
        else if(index(instruction, 'recharge concentration') /= 0) then
            call HandleError(ERR_INVALID_INPUT, &
                'recharge concentration must be the next instruction after swf recharge', &
                'HandleTransportInstruction')
        end if
    end subroutine HandleTransportInstruction

    subroutine EnsureTransportArrays(domain)
        type(ModflowDomain), intent(inout) :: domain
        integer(i4) :: ialloc

        if(.not. allocated(domain%AlphaL)) then
            allocate(domain%AlphaL(domain%nCells), domain%AlphaT(domain%nCells), &
                     domain%AlphaV(domain%nCells), domain%AlphaCpl(domain%nCells), &
                     domain%Conc0(domain%nCells), stat=ialloc)
            call AllocChk(ialloc, 'Transport arrays '//trim(domain%name))
            domain%AlphaL = 0.0d0
            domain%AlphaT = 0.0d0
            domain%AlphaV = 0.0d0
            domain%AlphaCpl = 0.0d0
            domain%Conc0 = 0.0d0
            allocate(domain%BulkDensity(domain%nCells), stat=ialloc)
            call AllocChk(ialloc, 'Bulk density '//trim(domain%name))
            domain%BulkDensity = 0.0d0
        end if
    end subroutine EnsureTransportArrays

    subroutine RequireCurrentSolute(Modflow, what)
        type(ModflowProject), intent(in) :: Modflow
        character(*), intent(in) :: what
        if(Modflow%iSolute < 1 .or. Modflow%iSolute > Modflow%nSolute) then
            call HandleError(ERR_INVALID_INPUT, trim(what)//' needs a solute', 'RequireCurrentSolute')
        end if
    end subroutine RequireCurrentSolute

    subroutine ReadSolute(FNumMUT, Modflow)
        integer(i4), intent(in) :: FNumMUT
        type(ModflowProject), intent(inout) :: Modflow
        character(MAX_STR) :: name
        integer(i4) :: n

        if(Modflow%nSolute >= MAX_SOLUTE) then
            call HandleError(ERR_INVALID_INPUT, 'Too many solutes', 'ReadSolute')
        end if
        read(FNumMUT,'(a)') name
        name = adjustl(name)
        if(len_trim(name) < 1) then
            call HandleError(ERR_INVALID_INPUT, 'solute needs a name on the next line', 'ReadSolute')
        end if
        n = Modflow%nSolute + 1
        Modflow%nSolute = n
        Modflow%iSolute = n
        Modflow%Solute(n)%name = trim(name)
        if(n == 1) Modflow%SoluteName = trim(name)
        call Msg('Solute '//trim(Modflow%Solute(n)%name))
    end subroutine ReadSolute

    subroutine ReadDecayConstant(FNumMUT, Modflow)
        integer(i4), intent(in) :: FNumMUT
        type(ModflowProject), intent(inout) :: Modflow
        real(dp) :: value

        call RequireCurrentSolute(Modflow, 'decay constant')
        read(FNumMUT,*) value
        Modflow%Solute(Modflow%iSolute)%decay = value
        write(TmpSTR,'(a,1pe12.4)') 'Decay constant '//trim(Modflow%Solute(Modflow%iSolute)%name)//' ', value
        call Msg(trim(TmpSTR))
    end subroutine ReadDecayConstant

    subroutine ReadDistributionCoefficient(FNumMUT, Modflow)
        integer(i4), intent(in) :: FNumMUT
        type(ModflowProject), intent(inout) :: Modflow
        real(dp) :: value

        call RequireCurrentSolute(Modflow, 'distribution coefficient')
        read(FNumMUT,*) value
        Modflow%Solute(Modflow%iSolute)%kd = value
        write(TmpSTR,'(a,1pe12.4)') 'Distribution coefficient '//trim(Modflow%Solute(Modflow%iSolute)%name)//' ', value
        call Msg(trim(TmpSTR))
    end subroutine ReadDistributionCoefficient

    subroutine ReadParents(FNumMUT, Modflow)
        integer(i4), intent(in) :: FNumMUT
        type(ModflowProject), intent(inout) :: Modflow
        integer(i4) :: n, i, parent
        real(dp) :: fraction

        call RequireCurrentSolute(Modflow, 'parents')
        read(FNumMUT,*) n
        if(n < 0 .or. n > MAX_PARENT) then
            call HandleError(ERR_INVALID_INPUT, 'Parent count is out of range', 'ReadParents')
        end if
        Modflow%Solute(Modflow%iSolute)%nParent = n
        do i = 1, n
            read(FNumMUT,*) parent, fraction
            if(parent < 1 .or. parent >= Modflow%iSolute) then
                call HandleError(ERR_INVALID_INPUT, &
                    'A parent must be an earlier solute', 'ReadParents')
            end if
            Modflow%Solute(Modflow%iSolute)%parent(i) = parent
            Modflow%Solute(Modflow%iSolute)%fraction(i) = fraction
            write(TmpSTR,'(a,i0,a,i0,a,1pe12.4)') trim(Modflow%Solute(Modflow%iSolute)%name)// &
                ' parent ', i, ' is solute ', parent, ' mass fraction ', fraction
            call Msg(trim(TmpSTR))
        end do
    end subroutine ReadParents

    subroutine ReadBulkDensity(FNumMUT, ActiveDomain, Modflow)
        integer(i4), intent(in) :: FNumMUT, ActiveDomain
        type(ModflowProject), intent(inout) :: Modflow
        real(dp) :: value
        integer(i4) :: i, nset

        if(ActiveDomain /= iGWF) then
            call HandleError(ERR_INVALID_INPUT, 'bulk density applies to the active GWF domain', 'ReadBulkDensity')
        end if
        read(FNumMUT,*) value
        if(Modflow%GWF%nCells < 1) then
            call HandleError(ERR_INVALID_INPUT, 'bulk density needs a generated GWF domain', 'ReadBulkDensity')
        end if
        call EnsureTransportArrays(Modflow%GWF)
        nset = 0
        do i = 1, Modflow%GWF%nCells
            if(.not. bcheck(Modflow%GWF%cell(i)%is, chosen)) cycle
            nset = nset + 1
            Modflow%GWF%BulkDensity(i) = value
        end do
        if(nset == 0) then
            call HandleError(ERR_INVALID_INPUT, 'No chosen cells for bulk density', 'ReadBulkDensity')
        end if
        write(TmpSTR,'(a,i8,a,1pe12.4)') 'GWF cells ', nset, ' bulk density ', value
        call Msg(trim(TmpSTR))
    end subroutine ReadBulkDensity

    subroutine ReadSpecifiedConcentration(FNumMUT, ActiveDomain, Modflow)
        integer(i4), intent(in) :: FNumMUT, ActiveDomain
        type(ModflowProject), intent(inout) :: Modflow
        real(dp) :: cval(MAX_SOLUTE)
        integer(i4) :: i, ispec, iPer, nset

        if(ActiveDomain /= iGWF) then
            call HandleError(ERR_INVALID_INPUT, &
                'specified concentration applies to the active GWF domain', 'ReadSpecifiedConcentration')
        end if
        if(Modflow%nSolute < 1) then
            call HandleError(ERR_INVALID_INPUT, &
                'specified concentration needs at least one solute', 'ReadSpecifiedConcentration')
        end if
        read(FNumMUT,*) (cval(ispec), ispec = 1, Modflow%nSolute)
        iPer = max(1, Modflow%nPeriods)
        nset = 0
        do i = 1, Modflow%GWF%nCells
            if(.not. bcheck(Modflow%GWF%cell(i)%is, chosen)) cycle
            nset = nset + 1
            do ispec = 1, Modflow%nSolute
                call AppendPCB(Modflow, iPer, i, ispec, cval(ispec))
            end do
        end do
        if(nset == 0) then
            call HandleError(ERR_INVALID_INPUT, 'No chosen cells for specified concentration', &
                'ReadSpecifiedConcentration')
        end if
        write(TmpSTR,'(a,i8,a,i0)') 'Specified concentration on ', nset, ' GWF cells, stress period ', iPer
        call Msg(trim(TmpSTR))
    end subroutine ReadSpecifiedConcentration

    subroutine AppendPCB(Modflow, iPer, cell, species, value)
        type(ModflowProject), intent(inout) :: Modflow
        integer(i4), intent(in) :: iPer, cell, species
        real(dp), intent(in) :: value
        integer(i4) :: n, cap, ialloc
        integer(i4), allocatable :: iperNew(:), icellNew(:), ispecNew(:)
        real(dp), allocatable :: ivalNew(:)

        n = Modflow%nPCB + 1
        if(.not. allocated(Modflow%PCBPeriod)) then
            cap = 64
            allocate(Modflow%PCBPeriod(cap), Modflow%PCBCell(cap), Modflow%PCBSpecies(cap), &
                     Modflow%PCBValue(cap), stat=ialloc)
            call AllocChk(ialloc, 'PCB records')
        else if(n > size(Modflow%PCBPeriod)) then
            cap = max(2*size(Modflow%PCBPeriod), n)
            allocate(iperNew(cap), icellNew(cap), ispecNew(cap), ivalNew(cap), stat=ialloc)
            call AllocChk(ialloc, 'PCB record growth')
            iperNew(1:Modflow%nPCB) = Modflow%PCBPeriod(1:Modflow%nPCB)
            icellNew(1:Modflow%nPCB) = Modflow%PCBCell(1:Modflow%nPCB)
            ispecNew(1:Modflow%nPCB) = Modflow%PCBSpecies(1:Modflow%nPCB)
            ivalNew(1:Modflow%nPCB) = Modflow%PCBValue(1:Modflow%nPCB)
            call move_alloc(iperNew, Modflow%PCBPeriod)
            call move_alloc(icellNew, Modflow%PCBCell)
            call move_alloc(ispecNew, Modflow%PCBSpecies)
            call move_alloc(ivalNew, Modflow%PCBValue)
        end if
        Modflow%nPCB = n
        Modflow%PCBPeriod(n) = iPer
        Modflow%PCBCell(n) = cell
        Modflow%PCBSpecies(n) = species
        Modflow%PCBValue(n) = value
    end subroutine AppendPCB

    subroutine ReadDispersivity(FNumMUT, ActiveDomain, Modflow, which)
        integer(i4), intent(in) :: FNumMUT, ActiveDomain, which
        type(ModflowProject), intent(inout) :: Modflow
        real(dp) :: value
        integer(i4) :: nset

        read(FNumMUT,*) value
        if(ActiveDomain == iGWF) then
            call ApplyTransportValue(Modflow%GWF, which, value, nset)
        else if(ActiveDomain == iSWF) then
            call ApplyTransportValue(Modflow%SWF, which, value, nset)
        else
            call HandleError(ERR_INVALID_INPUT, &
                'Transport properties apply to the active GWF or SWF domain', &
                'ReadDispersivity')
        end if
    end subroutine ReadDispersivity

    subroutine ApplyTransportValue(domain, which, value, nset)
        type(ModflowDomain), intent(inout) :: domain
        integer(i4), intent(in) :: which
        real(dp), intent(in) :: value
        integer(i4), intent(out) :: nset
        integer(i4) :: i

        if(domain%nCells < 1) then
            call HandleError(ERR_INVALID_INPUT, &
                'Transport properties need a generated '//trim(domain%name)//' domain', &
                'ApplyTransportValue')
        end if
        call EnsureTransportArrays(domain)
        nset = 0
        do i = 1, domain%nCells
            if(.not. bcheck(domain%cell(i)%is, chosen)) cycle
            nset = nset + 1
            if(which == 1) domain%AlphaL(i) = value
            if(which == 2) domain%AlphaT(i) = value
            if(which == 3) domain%AlphaV(i) = value
            if(which == 4) domain%AlphaCpl(i) = value
            if(which == 5) domain%Conc0(i) = value
        end do
        if(nset == 0) then
            call HandleError(ERR_INVALID_INPUT, &
                'No chosen cells for a transport property on '//trim(domain%name), &
                'ApplyTransportValue')
        end if
        write(TmpSTR,'(a,i8,a,1pe12.4)') trim(domain%name)//' cells ', nset, ' set to ', value
        call Msg(trim(TmpSTR))
    end subroutine ApplyTransportValue

    subroutine ReadHydrograph(FNumMUT, Modflow)
        integer(i4), intent(in) :: FNumMUT
        type(ModflowProject), intent(inout) :: Modflow
        integer(i4) :: n

        if(Modflow%nHydrograph >= MAX_HYDG) then
            call HandleError(ERR_INVALID_INPUT, 'Too many hydrograph cell sets', 'ReadHydrograph')
        end if
        n = Modflow%nHydrograph + 1
        read(FNumMUT,'(a)') Modflow%HydroName(n)
        Modflow%HydroName(n) = adjustl(Modflow%HydroName(n))
        read(FNumMUT,'(a)') Modflow%HydroNchos(n)
        Modflow%HydroNchos(n) = adjustl(Modflow%HydroNchos(n))
        Modflow%nHydrograph = n
        call Msg('Hydrograph '//trim(Modflow%HydroName(n))//' from '//trim(Modflow%HydroNchos(n)))
    end subroutine ReadHydrograph

    logical function TransportInstruction(instruction)
        character(*), intent(in) :: instruction
        TransportInstruction = index(instruction, 'do transport') /= 0 .or. &
            index(instruction, 'free-solution diffusion coefficient') /= 0 .or. &
            index(instruction, 'transport closure') /= 0 .or. &
            index(instruction, 'transport time weighting') /= 0 .or. &
            index(instruction, 'transport tvd') /= 0 .or. &
            index(instruction, 'decay constant') /= 0 .or. &
            index(instruction, 'distribution coefficient') /= 0 .or. &
            index(instruction, 'parents') /= 0 .or. &
            index(instruction, 'bulk density') /= 0 .or. &
            index(instruction, 'specified concentration') /= 0 .or. &
            index(instruction, 'solute') /= 0 .or. &
            index(instruction, 'longitudinal dispersivity') /= 0 .or. &
            index(instruction, 'vertical transverse dispersivity') /= 0 .or. &
            index(instruction, 'transverse dispersivity') /= 0 .or. &
            index(instruction, 'coupling dispersivity') /= 0 .or. &
            index(instruction, 'initial concentration') /= 0 .or. &
            index(instruction, 'set hydrograph cells') /= 0 .or. &
            index(instruction, 'recharge concentration') /= 0
    end function TransportInstruction

    subroutine WriteTransportFiles(Modflow)
        type(ModflowProject), intent(inout) :: Modflow
        if(.not. Modflow%DoTransport) return
        call WriteBCTFile(Modflow)
        call WritePCBFile(Modflow)
        call WriteHydrographFile(Modflow)
    end subroutine WriteTransportFiles

    subroutine WriteLayerArray(iu, label, n0, n1, values)
        integer(i4), intent(in) :: iu, n0, n1
        character(*), intent(in) :: label
        real(dp), intent(in) :: values(:)
        write(iu,'(a)') 'INTERNAL  1.0  (FREE)  -1  '//trim(label)
        write(iu,'(5('//FMT_R8//'))') values(n0:n1)
    end subroutine WriteLayerArray

    subroutine TransportFlags(Modflow, mcomp, iadsorb, ifod, anyParent)
        type(ModflowProject), intent(in) :: Modflow
        integer(i4), intent(out) :: mcomp, iadsorb, ifod
        logical, intent(out) :: anyParent
        integer(i4) :: i
        logical :: anyKd, anyDecay

        mcomp = max(Modflow%nSolute, 1)
        anyKd = .false.
        anyDecay = .false.
        anyParent = .false.
        do i = 1, Modflow%nSolute
            if(Modflow%Solute(i)%kd /= 0.0d0) anyKd = .true.
            if(Modflow%Solute(i)%decay /= 0.0d0) anyDecay = .true.
            if(Modflow%Solute(i)%nParent > 0) anyParent = .true.
        end do
        iadsorb = 0
        if(anyKd) iadsorb = 1
        ifod = 0
        if(anyDecay) then
            if(iadsorb /= 0) then
                ifod = 3
            else
                ifod = 1
            end if
        end if
    end subroutine TransportFlags

    subroutine WriteBCTFile(Modflow)
        type(ModflowProject), intent(inout) :: Modflow
        integer(i4) :: k, n0, n1, idisp, ialloc, i, mcomp, iadsorb, ifod
        real(dp), allocatable :: work(:)
        logical :: anisotropic, anyParent

        if(Modflow%GWF%nCells < 1 .or. Modflow%GWF%nodelay < 1) then
            call HandleError(ERR_INVALID_INPUT, 'BCT needs a GWF domain', 'WriteBCTFile')
        end if
        call EnsureTransportArrays(Modflow%GWF)
        if(Modflow%SWF%nCells > 0) call EnsureTransportArrays(Modflow%SWF)
        call TransportFlags(Modflow, mcomp, iadsorb, ifod, anyParent)
        if(Modflow%SWF%nCells > 0 .and. (Modflow%nSolute > 1 .or. iadsorb /= 0 .or. ifod /= 0 .or. anyParent)) then
            call HandleError(ERR_LOGIC, &
                'SWF transport is one species without sorption or decay', 'WriteBCTFile')
        end if
        if(iadsorb /= 0) then
            if(any(Modflow%GWF%BulkDensity <= 0.0d0)) then
                call HandleError(ERR_INVALID_INPUT, &
                    'bulk density is required on every GWF cell when a distribution coefficient is set', &
                    'WriteBCTFile')
            end if
        end if

        anisotropic = .false.
        if(any(abs(Modflow%GWF%AlphaV - Modflow%GWF%AlphaT) > 1.0d-12)) anisotropic = .true.
        if(anisotropic) then
            idisp = 2
        else
            idisp = 1
        end if

        Modflow%FNameBCT = trim(Modflow%Prefix)//'.bct'
        call OpenAscii(Modflow%iBCT, Modflow%FNameBCT)
        call Msg(FileCreateSTR//'Modflow project file: '//trim(Modflow%FNameBCT))
        write(Modflow%iNAM,'(a,i4,a)') 'BCT  ', Modflow%iBCT, ' '//trim(Modflow%FNameBCT)
        write(Modflow%iBCT,'(a,a)') '# MODFLOW-USG BCT file written by Modflow-User-Tools version ', trim(MUTVersion)
        do i = 1, Modflow%nSolute
            write(Modflow%iBCT,'(a)') '# SOLUTE '//trim(Modflow%Solute(i)%name)
        end do
        if(anyParent) then
            write(Modflow%iBCT,'(a,f8.3,a)') 'TIMEWEIGHT ', Modflow%TransportTimeWeight, &
                ' FACEANGLES FROMXY CHAINDECAY'
        else
            write(Modflow%iBCT,'(a,f8.3,a)') 'TIMEWEIGHT ', Modflow%TransportTimeWeight, ' FACEANGLES FROMXY'
        end if
        write(Modflow%iBCT,'(7i3,1x,es11.4,1x,es11.4,1x,i3,1x,i3,1x,es11.4,7i3)') &
            1, 0, mcomp, 1, Modflow%TransportTvd, iadsorb, 0, 0.0d0, Modflow%TransportClosure, idisp, 0, &
            Modflow%FreeSolutionDm, 0, ifod, 0, 0, 0, 0, 1

        allocate(work(Modflow%GWF%nodelay), stat=ialloc)
        call AllocChk(ialloc, 'BCT work array')
        n0 = 1
        do k = 1, Modflow%GWF%nLayers
            n1 = n0 + Modflow%GWF%nodelay - 1
            work = Modflow%GWF%cell(n0:n1)%Porosity
            call WriteLayerArray(Modflow%iBCT, 'POROSITY', 1, Modflow%GWF%nodelay, work)
            n0 = n1 + 1
        end do

        if(iadsorb /= 0) then
            n0 = 1
            do k = 1, Modflow%GWF%nLayers
                n1 = n0 + Modflow%GWF%nodelay - 1
                work = Modflow%GWF%BulkDensity(n0:n1)
                call WriteLayerArray(Modflow%iBCT, 'BULK DENSITY', 1, Modflow%GWF%nodelay, work)
                n0 = n1 + 1
            end do
        end if

        n0 = 1
        do k = 1, Modflow%GWF%nLayers
            n1 = n0 + Modflow%GWF%nodelay - 1
            work = Modflow%GWF%cell(n0:n1)%x
            call WriteLayerArray(Modflow%iBCT, 'NODE X', 1, Modflow%GWF%nodelay, work)
            n0 = n1 + 1
        end do
        n0 = 1
        do k = 1, Modflow%GWF%nLayers
            n1 = n0 + Modflow%GWF%nodelay - 1
            work = Modflow%GWF%cell(n0:n1)%y
            call WriteLayerArray(Modflow%iBCT, 'NODE Y', 1, Modflow%GWF%nodelay, work)
            n0 = n1 + 1
        end do

        if(idisp == 1) then
            call WriteGWFDisp(Modflow, work, .false.)
        else
            call WriteGWFDisp(Modflow, work, .true.)
        end if

        if(Modflow%nSolute < 1) then
            call WriteInitialConcentration(Modflow, work)
        else
            do i = 1, Modflow%nSolute
                call WriteSpeciesRecords(Modflow, work, i, iadsorb, ifod, anyParent)
            end do
        end if
        deallocate(work)

        if(Modflow%SWF%nCells > 0) then
            call WriteLayerArray(Modflow%iBCT, 'LONG DISPERSIVITY', 1, Modflow%SWF%nCells, Modflow%SWF%AlphaL)
            call WriteLayerArray(Modflow%iBCT, 'TRNS DISPERSIVITY', 1, Modflow%SWF%nCells, Modflow%SWF%AlphaT)
            call WriteLayerArray(Modflow%iBCT, 'COUPLING DISPERSIVITY', 1, Modflow%SWF%nCells, Modflow%SWF%AlphaCpl)
            call WriteLayerArray(Modflow%iBCT, 'NODE X', 1, Modflow%SWF%nCells, Modflow%SWF%cell(:)%x)
            call WriteLayerArray(Modflow%iBCT, 'NODE Y', 1, Modflow%SWF%nCells, Modflow%SWF%cell(:)%y)
            call WriteLayerArray(Modflow%iBCT, 'CONCENTRATION', 1, Modflow%SWF%nCells, Modflow%SWF%Conc0)
        end if

        Modflow%GWF%FNameCON = trim(Modflow%Prefix)//'.GWF.CON'
        call GetUnit(Modflow%GWF%iCON)
        write(Modflow%iNAM,'(a,i4,a)') 'DATA(BINARY) ', Modflow%GWF%iCON, ' '//trim(Modflow%GWF%FNameCON)
        if(Modflow%SWF%nCells > 0) then
            Modflow%SWF%FNameCON = trim(Modflow%Prefix)//'.SWF.CON'
            call GetUnit(Modflow%SWF%iCON)
            write(Modflow%iNAM,'(a,i4,a)') 'DATA(BINARY) ', Modflow%SWF%iCON, ' '//trim(Modflow%SWF%FNameCON)
        end if
    end subroutine WriteBCTFile

    subroutine WriteInitialConcentration(Modflow, work)
        type(ModflowProject), intent(inout) :: Modflow
        real(dp), intent(inout) :: work(:)
        integer(i4) :: k, n0, n1

        n0 = 1
        do k = 1, Modflow%GWF%nLayers
            n1 = n0 + Modflow%GWF%nodelay - 1
            work = Modflow%GWF%Conc0(n0:n1)
            call WriteLayerArray(Modflow%iBCT, 'CONCENTRATION', 1, Modflow%GWF%nodelay, work)
            n0 = n1 + 1
        end do
    end subroutine WriteInitialConcentration

    subroutine WriteConstantLayers(Modflow, work, value, label)
        type(ModflowProject), intent(inout) :: Modflow
        real(dp), intent(inout) :: work(:)
        real(dp), intent(in) :: value
        character(*), intent(in) :: label
        integer(i4) :: k, n0, n1

        n0 = 1
        do k = 1, Modflow%GWF%nLayers
            n1 = n0 + Modflow%GWF%nodelay - 1
            work = value
            call WriteLayerArray(Modflow%iBCT, label, 1, Modflow%GWF%nodelay, work)
            n0 = n1 + 1
        end do
    end subroutine WriteConstantLayers

    subroutine WriteSpeciesRecords(Modflow, work, icomp, iadsorb, ifod, anyParent)
        type(ModflowProject), intent(inout) :: Modflow
        real(dp), intent(inout) :: work(:)
        integer(i4), intent(in) :: icomp, iadsorb, ifod
        logical, intent(in) :: anyParent
        integer(i4) :: n, ip

        if(anyParent) then
            n = Modflow%Solute(icomp)%nParent
            write(Modflow%iBCT,*) n
            if(n > 0) then
                write(Modflow%iBCT,'(a)') 'INTERNAL  1  (FREE)  -1  PARENT'
                write(Modflow%iBCT,'(10i8)') (Modflow%Solute(icomp)%parent(ip), ip = 1, n)
                write(Modflow%iBCT,'(a)') 'INTERNAL  1.0  (FREE)  -1  GENERATION FACTOR'
                write(Modflow%iBCT,'(5('//FMT_R8//'))') (Modflow%Solute(icomp)%fraction(ip), ip = 1, n)
            end if
        end if
        if(iadsorb /= 0) then
            call WriteConstantLayers(Modflow, work, Modflow%Solute(icomp)%kd, 'ADSORPTION COEFFICIENT')
        end if
        if(ifod == 1 .or. ifod == 3) then
            call WriteConstantLayers(Modflow, work, Modflow%Solute(icomp)%decay, 'FIRST-ORDER DECAY WATER')
        end if
        if(ifod == 3) then
            call WriteConstantLayers(Modflow, work, Modflow%Solute(icomp)%decay, 'FIRST-ORDER DECAY SOIL')
        end if
        call WriteInitialConcentration(Modflow, work)
    end subroutine WriteSpeciesRecords

    subroutine WritePCBFile(Modflow)
        type(ModflowProject), intent(inout) :: Modflow
        integer(i4) :: iper, nper, i, nthis

        if(Modflow%nPCB < 1) return
        call OpenAscii(Modflow%iPCB, trim(Modflow%Prefix)//'.pcb')
        write(Modflow%iNAM,'(a,i4,a)') 'PCB  ', Modflow%iPCB, ' '//trim(Modflow%Prefix)//'.pcb'
        write(Modflow%iPCB,'(a,a)') '# MODFLOW-USG PCB file written by Modflow-User-Tools version ', trim(MUTVersion)
        write(Modflow%iPCB,'(2i10)') Modflow%nPCB, 0
        nper = max(1, Modflow%nPeriods)
        do iper = 1, nper
            nthis = 0
            do i = 1, Modflow%nPCB
                if(Modflow%PCBPeriod(i) == iper) nthis = nthis + 1
            end do
            write(Modflow%iPCB,'(i10)') nthis
            do i = 1, Modflow%nPCB
                if(Modflow%PCBPeriod(i) /= iper) cycle
                write(Modflow%iPCB,'(i8,1x,i4,1x,es14.6)') Modflow%PCBCell(i), Modflow%PCBSpecies(i), &
                    Modflow%PCBValue(i)
            end do
        end do
        call Msg(FileCreateSTR//'Modflow project file: '//trim(Modflow%Prefix)//'.pcb')
    end subroutine WritePCBFile

    subroutine LoadTransportSpecies(Modflow)
        ! Post-processing does not re-read the instruction file. Solute names are the
        ! BCT comment lines, and the species count is MCOMP on the scalar record.
        type(ModflowProject), intent(inout) :: Modflow
        integer(i4) :: iu, ios, ipos, mcomp, itmp, ibctcb
        character(MAX_STR) :: line, low, name

        if(Modflow%nSolute > 0 .or. len_trim(Modflow%FNameBCT) < 1) return
        call GetUnit(iu)
        open(iu, file=trim(Modflow%FNameBCT), status='old', action='read', iostat=ios)
        if(ios /= 0) then
            call FreeUnit(iu)
            return
        end if
        mcomp = 0
        do
            read(iu,'(a)',iostat=ios) line
            if(ios /= 0) exit
            low = line
            call LwrCse(low)
            if(len_trim(low) < 1) cycle
            if(low(1:1) == '#') then
                ipos = index(low, 'solute')
                if(ipos > 0 .and. Modflow%nSolute < MAX_SOLUTE) then
                    name = adjustl(line(ipos+6:))
                    if(len_trim(name) > 0) then
                        Modflow%nSolute = Modflow%nSolute + 1
                        Modflow%Solute(Modflow%nSolute)%name = trim(name)
                    end if
                end if
                cycle
            end if
            if(index(low, 'timeweight') > 0) cycle
            read(line,*,iostat=ios) itmp, ibctcb, mcomp
            exit
        end do
        call FreeUnit(iu)
        if(mcomp > Modflow%nSolute .and. mcomp > 0) then
            do itmp = Modflow%nSolute + 1, min(mcomp, MAX_SOLUTE)
                write(Modflow%Solute(itmp)%name,'(a,i2.2)') 'Species', itmp
            end do
            Modflow%nSolute = min(mcomp, MAX_SOLUTE)
        end if
    end subroutine LoadTransportSpecies

    function ConcentrationVariableName(domain, ispec) result(vname)
        type(ModflowDomain), intent(in) :: domain
        integer(i4), intent(in) :: ispec
        character(64) :: vname

        if(domain%nSpecies <= 1) then
            vname = trim(domain%name)//' Concentration'
        else if(ispec >= 1 .and. ispec <= MAX_SOLUTE .and. len_trim(domain%SpeciesName(ispec)) > 0) then
            vname = trim(domain%SpeciesName(ispec))
        else
            write(vname,'(a,i2.2)') 'Species', ispec
        end if
    end function ConcentrationVariableName

    subroutine WriteChainProfile(Modflow, domain)
        type(ModflowProject), intent(in) :: Modflow
        type(ModflowDomain), intent(in) :: domain
        integer(i4) :: iu, i, j, itime, ispec, n, ialloc, kept
        integer(i4), allocatable :: order(:)
        character(MAX_STR) :: fname, vlist

        if(domain%name /= 'GWF' .or. domain%nSpecies < 2) return
        if(.not. allocated(domain%Concentration) .or. Modflow%ntime < 1) return
        n = domain%nCells
        allocate(order(n), stat=ialloc)
        call AllocChk(ialloc, 'Chain profile order')
        do i = 1, n
            order(i) = i
        end do
        do i = 2, n
            j = i
            do while(j > 1)
                if(domain%cell(order(j-1))%x <= domain%cell(order(j))%x) exit
                kept = order(j-1)
                order(j-1) = order(j)
                order(j) = kept
                j = j - 1
            end do
        end do
        fname = trim(Modflow%MUTPrefix)//'o.GWF.ChainProfile.tecplot.dat'
        call OpenAscii(iu, fname)
        vlist = 'variables="Distance (m)"'
        do ispec = 1, domain%nSpecies
            vlist = trim(vlist)//',"'//trim(ConcentrationVariableName(domain, ispec))//'"'
        end do
        write(iu,'(a)') 'TITLE = "GWF chain-decay profile"'
        write(iu,'(a)') trim(vlist)
        do itime = 1, Modflow%ntime
            write(iu,'(a,i0,a,1pg16.8)') 'ZONE T="profile" I=', n, &
                ' DATAPACKING=POINT SOLUTIONTIME=', Modflow%TIMOT(itime)
            do i = 1, n
                write(iu,'(1p,8e16.8)') domain%cell(order(i))%x, &
                    (real(domain%Concentration(order(i),ispec,itime), kind=dp), ispec = 1, domain%nSpecies)
            end do
        end do
        call Msg(FileCreateSTR//'chain profile: '//trim(fname))
        call FreeUnit(iu)
        deallocate(order)
    end subroutine WriteChainProfile

    subroutine WriteOneDisp(Modflow, work, src, label)
        type(ModflowProject), intent(inout) :: Modflow
        real(dp), intent(inout) :: work(:)
        real(dp), intent(in) :: src(:)
        character(*), intent(in) :: label
        integer(i4) :: k, n0, n1

        n0 = 1
        do k = 1, Modflow%GWF%nLayers
            n1 = n0 + Modflow%GWF%nodelay - 1
            work = src(n0:n1)
            call WriteLayerArray(Modflow%iBCT, label, 1, Modflow%GWF%nodelay, work)
            n0 = n1 + 1
        end do
    end subroutine WriteOneDisp

    subroutine WriteGWFDisp(Modflow, work, anisotropic)
        type(ModflowProject), intent(inout) :: Modflow
        real(dp), intent(inout) :: work(:)
        logical, intent(in) :: anisotropic

        call WriteOneDisp(Modflow, work, Modflow%GWF%AlphaL, 'LONG DISPERSIVITY')
        if(anisotropic) then
            call WriteOneDisp(Modflow, work, Modflow%GWF%AlphaL, 'LONG DISPERSIVITY Y')
            call WriteOneDisp(Modflow, work, Modflow%GWF%AlphaL, 'LONG DISPERSIVITY Z')
        end if
        call WriteOneDisp(Modflow, work, Modflow%GWF%AlphaT, 'TRNS DISPERSIVITY')
        if(anisotropic) then
            call WriteOneDisp(Modflow, work, Modflow%GWF%AlphaV, 'TRNS DISPERSIVITY YZ')
            call WriteOneDisp(Modflow, work, Modflow%GWF%AlphaV, 'TRNS DISPERSIVITY XZ')
        end if
    end subroutine WriteGWFDisp

    subroutine WriteHydrographFile(Modflow)
        type(ModflowProject), intent(inout) :: Modflow
        integer(i4) :: i, n, iu, ntrue, ios
        integer(i4), allocatable :: cells(:)
        character(80) :: dummy

        if(Modflow%nHydrograph < 1) return
        if(Modflow%SWF%nCells < 1) then
            call HandleError(ERR_INVALID_INPUT, 'Hydrographs need an SWF domain', 'WriteHydrographFile')
        end if
        Modflow%FNameHYDG = trim(Modflow%Prefix)//'.hydg'
        call OpenAscii(Modflow%iHYDG, Modflow%FNameHYDG)
        write(Modflow%iNAM,'(a,i4,a)') 'HYDG ', Modflow%iHYDG, ' '//trim(Modflow%FNameHYDG)
        write(Modflow%iHYDG,'(i8)') Modflow%nHydrograph

        allocate(cells(Modflow%SWF%nCells))
        do i = 1, Modflow%nHydrograph
            call GetUnit(iu)
            open(iu, file=trim(Modflow%HydroNchos(i)), status='old', form='unformatted', iostat=ios)
            if(ios /= 0) then
                call HandleError(ERR_FILE_IO, 'No file found: '//trim(Modflow%HydroNchos(i)), 'WriteHydrographFile')
            end if
            read(iu, iostat=ios) dummy
            call NodeChoiceToSWFCells(iu, Modflow%SWF, cells, ntrue, ios)
            close(iu)
            call FreeUnit(iu)
            if(ios /= 0) then
                call HandleError(ERR_FILE_IO, 'While reading: '//trim(Modflow%HydroNchos(i)), 'WriteHydrographFile')
            end if
            if(ntrue < 1) then
                call HandleError(ERR_INVALID_INPUT, &
                    'Hydrograph '//trim(Modflow%HydroName(i))//' has no cells', 'WriteHydrographFile')
            end if
            call GetUnit(Modflow%HydroUnit(i))
            Modflow%HydroOut(i) = trim(Modflow%Prefix)//'.'//trim(Modflow%HydroName(i))//'.hydg.dat'
            write(Modflow%iNAM,'(a,i4,a)') 'DATA ', Modflow%HydroUnit(i), ' '//trim(Modflow%HydroOut(i))
            write(Modflow%iHYDG,'(a,1x,i8,1x,i8)') "'"//trim(Modflow%HydroName(i))//"'", ntrue, &
                Modflow%HydroUnit(i)
            write(Modflow%iHYDG,'(10i8)') (cells(n), n = 1, ntrue)
        end do
        deallocate(cells)
    end subroutine WriteHydrographFile

    subroutine NodeChoiceToSWFCells(iu, domain, cells, ntrue, ios)
        ! A node-choice file stores one logical per template node.
        ! Mesh-centred SWF has one cell per element, so a cell is in the
        ! set when any of its nodes is chosen. An element-choice file stores
        ! one logical per element and selects those cells directly.
        ! Node-centred SWF matches the logicals to cells directly.
        integer(i4), intent(in) :: iu
        type(ModflowDomain), intent(in) :: domain
        integer(i4), intent(out) :: cells(:)
        integer(i4), intent(out) :: ntrue, ios
        logical, allocatable :: togon(:)
        integer(i4) :: j, k, inode, nper
        logical :: hit

        ntrue = 0
        if(domain%nCells == domain%nNodes) then
            allocate(togon(domain%nCells))
            read(iu, iostat=ios) (togon(j), j = 1, domain%nCells)
            if(ios /= 0) return
            do j = 1, domain%nCells
                if(togon(j)) then
                    ntrue = ntrue + 1
                    cells(ntrue) = j
                end if
            end do
        else
            ! Element-choice files store one logical per element. On a
            ! mesh-centred SWF that record is the cell set. A node-choice
            ! record is shorter, so the longer read fails and the node
            ! rule below is used.
            if(domain%nElements == domain%nCells .and. domain%nElements > domain%nNodes) then
                allocate(togon(domain%nElements))
                read(iu, iostat=ios) (togon(j), j = 1, domain%nElements)
                if(ios == 0) then
                    do j = 1, domain%nCells
                        if(togon(j)) then
                            ntrue = ntrue + 1
                            cells(ntrue) = j
                        end if
                    end do
                    deallocate(togon)
                    return
                end if
                backspace(iu)
                deallocate(togon)
            end if
            allocate(togon(domain%nNodes))
            read(iu, iostat=ios) (togon(j), j = 1, domain%nNodes)
            if(ios /= 0) return
            nper = domain%nNodesPerCell
            if(nper < 1) nper = domain%nNodesPerElement
            do j = 1, domain%nCells
                hit = .false.
                do k = 1, nper
                    inode = domain%idNode(k, j)
                    if(inode >= 1 .and. inode <= domain%nNodes) then
                        if(togon(inode)) hit = .true.
                    end if
                end do
                if(hit) then
                    ntrue = ntrue + 1
                    cells(ntrue) = j
                end if
            end do
        end if
        deallocate(togon)
    end subroutine NodeChoiceToSWFCells

    subroutine WriteMassBudgetToTecplot(Modflow)
        ! One Tecplot zone per solute. Columns are the listing-file mass rates.
        type(ModflowProject), intent(inout) :: Modflow
        integer(i4) :: nSpecies, nVar, nkeep, nrowMax, ispec, irow, iu, i
        integer(i4) :: nRow(MAX_SOLUTE)
        character(40) :: varName(MAX_BUDGET_COLS)
        character(MAX_STR) :: fname, zname
        character(8000) :: varLine
        character(4000) :: outputLine
        character(800) :: zoneLine
        logical :: tooMany, mismatch, scanned, listOpen
        real(dp), allocatable :: totTime(:,:)
        real(dp), allocatable :: rate(:,:,:)

        nSpecies = 0
        nVar = 0
        nRow = 0
        tooMany = .false.
        mismatch = .false.
        inquire(unit=Modflow%iLIST, opened=listOpen)
        if(.not. listOpen) then
            call Msg('Listing file is not open; MassBudget file not written')
            return
        end if
        call LoadTransportSpecies(Modflow)
        call WalkMassBudgets(Modflow, .false., nSpecies, nVar, varName, nRow, tooMany, mismatch, scanned)
        nkeep = 0
        nrowMax = 0
        do ispec = 1, nSpecies
            nkeep = nkeep + nRow(ispec)
            if(nRow(ispec) > nrowMax) nrowMax = nRow(ispec)
        end do
        if(nSpecies < 1 .or. nVar < 1 .or. nkeep < 1) then
            call Msg('No transport mass budget in the listing; MassBudget file not written')
            return
        end if
        if(tooMany) then
            write(TmpSTR,'(a,i0,a)') 'Mass budget listing has more than ', MAX_SOLUTE, &
                ' solutes; later solutes are omitted'
            call WarnMsg(trim(TmpSTR))
        end if
        if(mismatch) then
            call WarnMsg('A mass-budget table did not match the first table; extra terms were dropped')
        end if
        allocate(totTime(nrowMax, nSpecies))
        allocate(rate(nVar, nrowMax, nSpecies))
        totTime = 0.0d0
        rate = 0.0d0
        call WalkMassBudgets(Modflow, .true., nSpecies, nVar, varName, nRow, tooMany, mismatch, scanned, &
            totTime, rate)

        fname = trim(Modflow%MUTPrefix)//'o.'//trim(Modflow%Prefix)//'.MassBudget.tecplot.dat'
        call OpenAscii(iu, fname)
        call Msg('To File: '//trim(fname))
        write(iu,'(a)') 'Title = "Modflow Mass Budget"'
        varLine = 'VARIABLES = "TOTAL TIME('//trim(adjustl(Modflow%STR_TimeUnit))//')",'
        do i = 1, nVar
            varLine = trim(varLine)//'"'//trim(varName(i))//'",'
        end do
        i = len_trim(varLine)
        if(i > 0) then
            if(varLine(i:i) == ',') varLine(i:i) = ' '
        end if
        write(iu,'(a)') trim(varLine)
        do ispec = 1, nSpecies
            if(nRow(ispec) < 1) cycle
            zname = MassBudgetZoneName(Modflow, ispec)
            write(zoneLine,'(a,i0,a)') 'zone t="'//trim(zname)// &
                '", AUXDATA TimeUnits = "'//trim(adjustl(Modflow%STR_TimeUnit))// &
                '", AUXDATA LengthUnits = "'//trim(adjustl(Modflow%STR_LengthUnit))// &
                '", AUXDATA MUTVersion = "'//trim(MUTVersion)// &
                '", AUXDATA Species = "', ispec, '"'
            write(iu,'(a)') trim(zoneLine)
            do irow = 1, nRow(ispec)
                write(outputLine,'('//FMT_R8//')') totTime(irow, ispec)
                do i = 1, nVar
                    nkeep = len_trim(outputLine) + 1
                    write(outputLine(nkeep:), '('//FMT_R8//')') rate(i, irow, ispec)
                end do
                write(iu,'(a)') trim(outputLine)
            end do
        end do
        call FreeUnit(iu)
        deallocate(totTime)
        deallocate(rate)
    end subroutine WriteMassBudgetToTecplot

    subroutine WalkMassBudgets(Modflow, store, nSpecies, nVar, varName, nRow, tooMany, mismatch, scanned, &
            totTime, rate)
        type(ModflowProject), intent(inout) :: Modflow
        logical, intent(in) :: store
        integer(i4), intent(inout) :: nSpecies, nVar
        character(40), intent(inout) :: varName(:)
        integer(i4), intent(inout) :: nRow(:)
        logical, intent(inout) :: tooMany, mismatch
        logical, intent(out) :: scanned
        real(dp), intent(inout), optional :: totTime(:,:)
        real(dp), intent(inout), optional :: rate(:,:,:)
        integer(i4) :: ios, ipos, ispec, nextSpec, nFound, irow, nkeep
        integer(i4) :: fillRow(MAX_SOLUTE)
        character(4000) :: line
        character(40) :: blockName(MAX_BUDGET_COLS)
        real(dp) :: blockRate(MAX_BUDGET_COLS)
        real(dp) :: totalTime
        logical :: ok, capped, takeNames, listOpen

        scanned = .false.
        inquire(unit=Modflow%iLIST, opened=listOpen)
        if(.not. listOpen) return
        scanned = .true.
        rewind(Modflow%iLIST)
        ispec = 1
        fillRow = 0
        do
            read(Modflow%iLIST,'(a)',iostat=ios) line
            if(ios /= 0) exit
            if(index(line,'MODEL TIME UNIT IS') > 0) then
                ipos = index(line,'MODEL TIME UNIT IS')
                Modflow%STR_TimeUnit = adjustl(line(ipos+19:))
            else if(index(line,'MODEL LENGTH UNIT IS') > 0) then
                ipos = index(line,'MODEL LENGTH UNIT IS')
                Modflow%STR_LengthUnit = adjustl(line(ipos+21:))
            else if(index(line,'COMPONENT SPECIES NUMBER') > 0) then
                ipos = index(line,'COMPONENT SPECIES NUMBER')
                read(line(ipos+24:),*,iostat=ios) nextSpec
                if(ios == 0 .and. nextSpec > 0) ispec = nextSpec
            else if(index(line,'MASS BUDGET FOR ENTIRE MODEL') > 0) then
                takeNames = (.not. store) .and. nVar < 1
                call ReadOneMassBudget(Modflow%iLIST, Modflow%STR_TimeUnit, takeNames, blockName, &
                    blockRate, nFound, totalTime, ok, capped)
                if(.not. ok) exit
                if(capped) mismatch = .true.
                if(ispec < 1 .or. ispec > MAX_SOLUTE) then
                    tooMany = .true.
                    cycle
                end if
                if(.not. store) then
                    if(nVar < 1 .and. nFound > 0) then
                        nVar = nFound
                        varName(1:nVar) = blockName(1:nVar)
                    else if(nVar > 0 .and. nFound /= nVar) then
                        mismatch = .true.
                    end if
                    nRow(ispec) = nRow(ispec) + 1
                    if(ispec > nSpecies) nSpecies = ispec
                else if(present(totTime) .and. present(rate)) then
                    if(nFound /= nVar) mismatch = .true.
                    fillRow(ispec) = fillRow(ispec) + 1
                    irow = fillRow(ispec)
                    if(ispec <= nSpecies .and. irow <= nRow(ispec) .and. irow <= size(totTime,1)) then
                        totTime(irow, ispec) = totalTime
                        nkeep = nVar
                        if(nFound < nkeep) nkeep = nFound
                        if(nkeep > size(rate,1)) nkeep = size(rate,1)
                        if(nkeep > 0) rate(1:nkeep, irow, ispec) = blockRate(1:nkeep)
                    end if
                end if
            end if
        end do
    end subroutine WalkMassBudgets

    subroutine ReadOneMassBudget(Fnum, timeUnit, takeNames, varName, varRate, nFound, totalTime, ok, capped)
        integer(i4), intent(in) :: Fnum
        character(*), intent(in) :: timeUnit
        logical, intent(in) :: takeNames
        character(40), intent(inout) :: varName(:)
        real(dp), intent(inout) :: varRate(:)
        integer(i4), intent(out) :: nFound
        real(dp), intent(out) :: totalTime
        logical, intent(out) :: ok, capped
        integer(i4) :: ios
        character(4000) :: line

        nFound = 0
        totalTime = 0.0d0
        ok = .false.
        capped = .false.
        varRate = 0.0d0
        do
            read(Fnum,'(a)',iostat=ios) line
            if(ios /= 0) return
            if(index(line,'           ---                                      ---') > 0) exit
        end do
        do
            read(Fnum,'(a)',iostat=ios) line
            if(ios /= 0) return
            if(index(line,'OUT:') > 0) exit
            call TakeBudgetTerm(line, 1, takeNames, nFound, varName, varRate, capped)
        end do
        do
            read(Fnum,'(a)',iostat=ios) line
            if(ios /= 0) return
            if(index(line,'TOTAL OUT =') > 0) then
                backspace(Fnum)
                exit
            end if
            call TakeBudgetTerm(line, 2, takeNames, nFound, varName, varRate, capped)
        end do
        do
            read(Fnum,'(a)',iostat=ios) line
            if(ios /= 0) return
            if(index(line,'TOTAL TIME') > 0) then
                call ReadListingTotalTime(line, timeUnit, totalTime)
                ok = .true.
                exit
            else if(index(line,'=') > 0) then
                call TakeBudgetTerm(line, 3, takeNames, nFound, varName, varRate, capped)
            end if
        end do
    end subroutine ReadOneMassBudget

    subroutine TakeBudgetTerm(line, section, takeNames, nFound, varName, varRate, capped)
        character(*), intent(in) :: line
        integer(i4), intent(in) :: section
        logical, intent(in) :: takeNames
        integer(i4), intent(inout) :: nFound
        character(40), intent(inout) :: varName(:)
        real(dp), intent(inout) :: varRate(:)
        logical, intent(inout) :: capped
        integer(i4) :: eq1, eq2
        character(40) :: term
        character(512) :: rest

        eq1 = index(line,'=')
        if(eq1 <= 0) return
        if(nFound >= size(varRate)) then
            capped = .true.
            return
        end if
        nFound = nFound + 1
        if(takeNames) then
            term = ''
            if(eq1 > 2) term = adjustl(line(1:eq1-2))
            if(section == 1) then
                term = 'IN_'//trim(term)
            else if(section == 2) then
                term = 'OUT_'//trim(term)
            end if
            varName(nFound) = trim(term)
        end if
        rest = line(eq1+1:)
        eq2 = index(rest,'=')
        if(eq2 > 0) then
            varRate(nFound) = ReadBudgetNumber(rest(eq2+1:))
        else
            varRate(nFound) = ReadBudgetNumber(rest)
        end if
    end subroutine TakeBudgetTerm

    function ReadBudgetNumber(text) result(number)
        ! Listing values such as 3.3095-165 omit the exponent letter.
        character(*), intent(in) :: text
        real(dp) :: number
        character(64) :: token
        integer(i4) :: i, n, ios, first, last, signAt

        number = 0.0d0
        n = len(text)
        first = 1
        do while(first <= n .and. text(first:first) == ' ')
            first = first + 1
        end do
        if(first > n) return
        last = first
        do while(last <= n .and. text(last:last) /= ' ')
            last = last + 1
        end do
        last = last - 1
        token = text(first:last)
        n = len_trim(token)
        if(n < 1) return
        if(scan(token(1:n),'eEdD') == 0) then
            signAt = 0
            do i = n, 2, -1
                if(token(i:i) == '+' .or. token(i:i) == '-') then
                    signAt = i
                    exit
                end if
            end do
            if(signAt > 1) then
                if(token(signAt-1:signAt-1) >= '0' .and. token(signAt-1:signAt-1) <= '9') then
                    token = token(1:signAt-1)//'E'//token(signAt:n)
                end if
            end if
        end if
        read(token,*,iostat=ios) number
        if(ios /= 0) number = 0.0d0
    end function ReadBudgetNumber

    subroutine ReadListingTotalTime(line, timeUnit, totalTime)
        character(*), intent(in) :: line
        character(*), intent(in) :: timeUnit
        real(dp), intent(out) :: totalTime
        integer(i4) :: ipos, ios
        real(dp) :: d1, d2, d3, d4

        totalTime = 0.0d0
        ipos = index(line,'TOTAL TIME')
        if(ipos <= 0) return
        if(index(timeUnit,'SECONDS') > 0) then
            read(line(ipos+10:),*,iostat=ios) totalTime
        else if(index(timeUnit,'MINUTES') > 0) then
            read(line(ipos+10:),*,iostat=ios) d1, totalTime
        else if(index(timeUnit,'HOURS') > 0) then
            read(line(ipos+10:),*,iostat=ios) d1, d2, totalTime
        else if(index(timeUnit,'DAYS') > 0) then
            read(line(ipos+10:),*,iostat=ios) d1, d2, d3, totalTime
        else if(index(timeUnit,'YEARS') > 0) then
            read(line(ipos+10:),*,iostat=ios) d1, d2, d3, d4, totalTime
        else
            read(line(ipos+10:),*,iostat=ios) totalTime
        end if
        if(ios /= 0) totalTime = 0.0d0
    end subroutine ReadListingTotalTime

    function MassBudgetZoneName(Modflow, ispec) result(zname)
        type(ModflowProject), intent(in) :: Modflow
        integer(i4), intent(in) :: ispec
        character(MAX_STR) :: zname
        character(32) :: generated
        integer(i4) :: i

        zname = ''
        generated = ''
        if(ispec >= 1 .and. ispec <= Modflow%nSolute) zname = trim(Modflow%Solute(ispec)%name)
        write(generated,'(a,i2.2)') 'Species', ispec
        ! LoadTransportSpecies fills Species01 when the BCT file has no solute comment.
        if(len_trim(zname) < 1 .or. trim(zname) == trim(generated)) then
            write(zname,'(a,i0)') 'Species ', ispec
        end if
        do i = 1, len_trim(zname)
            if(zname(i:i) == '"') zname(i:i) = "'"
        end do
    end function MassBudgetZoneName

end module MUSG_Transport
