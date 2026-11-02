module MUSG_Mesh
    !### Mesh operations for MODFLOW-USG
    ! Handles mesh generation, domain building, and mesh-related operations

    use KindParameters
    use GeneralRoutines, only: MAX_STR, MAX_CNCTS, ialloc, AllocChk, Msg, OpenAscii, FreeUnit, &
                               FMT_R8, MUTVersion, FileCreateSTR, TmpSTR, str2, bcheck, BoundaryNode, &
                               area_triangle, WriteAsciiTecplot
    use MUSG_Core, only: ModflowProject, ModflowDomain, NodalControlVolume
    use NumericalMesh, only: mesh, MinSeparationDistance, BuildFaceTopologyFrommesh, &
                             BuildMeshCentredIaJa, FlagOuterBoundaryNodes
    use MUSG_InitialConditions, only: myMOD
    use Tecplot, only: zc, nVar, VarSTR, ZoneSTR, CellCenteredSTR, Line3DSegment_Tecplot, &
                       TecIO_FileName, TecIO_VarsFromHeader, TecIO_DeleteIfExists, TecIO_DeleteStalePlt, &
                       TecIO_Open, TecIO_ZoneFE, TecIO_ZoneAux, TecIO_WriteXYZ, TecIO_WriteI, TecIO_WriteD, &
                       TecIO_WriteNodes, TecIO_Close
    use ErrorHandling, only: ERR_INVALID_INPUT, HandleError

    implicit none
    private

    public :: BuildModflowCLNDomain, BuildModflowGWFDomain, BuildModflowSWFDomain
    public :: TemplateBuild

    ! Mesh command strings (would be moved from Modflow_USG.f90)
    ! MeshFromGb_CMD, ReadMesh_CMD, GenerateLayeredGWFDomain_CMD, etc.

    contains

    !----------------------------------------------------------------------
    subroutine BuildModflowCLNDomain(Modflow)
        implicit none
    
        type (ModflowProject) Modflow

        integer(i4) :: i, j

        Modflow%CLN%name='CLN'

        ! CLN cells are mesh-centred (one cell per line element) even when
        ! GWF uses nodal control volumes; Cell is allocated to nElements.
        Modflow%CLN%nCells=Modflow%CLN%nElements
        
        Modflow%CLN%nNodesPerCell=Modflow%CLN%nNodesPerElement

        ! Modflow CLN cell coordinate (element-centred)
        do i=1,Modflow%CLN%nCells
            Modflow%CLN%cell(i)%x=Modflow%CLN%element(i)%x
            Modflow%CLN%cell(i)%y=Modflow%CLN%element(i)%y

            ! zc from centroid of the idNode array coordinates
            zc=0.0
            do j=1,Modflow%CLN%nNodesPerCell
                zc=zc+Modflow%CLN%node(Modflow%CLN%idNode(j,i))%z
            end do
            Modflow%CLN%cell(i)%z=zc/Modflow%CLN%nNodesPerCell
        end do
        
        ! Modflow CLN cell layer number
        do i=1,Modflow%CLN%nCells
            Modflow%CLN%cell(i)%iLayer = 1
        end do


        ! Cell zone number
        do i=1,Modflow%CLN%nCells
            Modflow%CLN%cell(i)%idZone=Modflow%CLN%Element(i)%idZone
        end do
        
        ! Cell Geometry
        !if(NodalControlVolume) then
        !    call NodeCentredCLNCellGeometry(Modflow, Modflow%CLN,TMPLT)
        !else
            call MeshCentredCLNCellGeometry(Modflow)  ! Only mesh centred for now
        !end if
        
        ! Modflow CLN material properties (cell-based)
        Modflow%CLN%cell%Sgcl=0.001
        Modflow%CLN%cell%CriticalDepthLength=0.d0
        Modflow%CLN%cell%StartingHeads=-999.d0
        Modflow%CLN%cell%FSKIN=-999.0
        
        ! Modflow CLN material properties (zone-based)
       allocate(Modflow%CLN%Geometry(Modflow%CLN%nZones), &                    
                Modflow%CLN%Direction(Modflow%CLN%nZones), &    
                Modflow%CLN%CircularRadius(Modflow%CLN%nZones), &  
                Modflow%CLN%RectangularWidth(Modflow%CLN%nZones), &  
                Modflow%CLN%RectangularHeight(Modflow%CLN%nZones), &  
                Modflow%CLN%LongitudinalK(Modflow%CLN%nZones), &  
                Modflow%CLN%InfillPorosity(Modflow%CLN%nZones), &  
                Modflow%CLN%FlowTreatment(Modflow%CLN%nZones), &  
            stat=ialloc)
        call AllocChk(ialloc,'CLN zoned material property arrays') 
        Modflow%CLN%NCONDUITYP = 0
        Modflow%CLN%NRECTYP = 0
        Modflow%CLN%NGENSHPTYP = 0
        Modflow%CLN%NGENTABROWS = 0
        Modflow%CLN%Geometry(:)=-999
        Modflow%CLN%Direction(:)=-999
        Modflow%CLN%CircularRadius(:)=-999.d0
        Modflow%CLN%RectangularWidth(:)=-999.d0
        Modflow%CLN%RectangularHeight(:)=-999.d0
        Modflow%CLN%LongitudinalK(:)=-999.d0
        Modflow%CLN%InfillPorosity(:)=1.0
        Modflow%CLN%FlowTreatment(:)=-999

        
        Modflow%CLN%Cell%is=0
   
    end subroutine BuildModflowCLNDomain

    !----------------------------------------------------------------------
    subroutine BuildModflowGWFDomain(FnumMUT,Modflow,TMPLT,GWFDomain)
        implicit none
    
        integer(i4) :: FNumMUT
        type (ModflowProject) Modflow
        type (mesh) TMPLT
        type (ModflowDomain) GWFDomain

        integer(i4) :: i, j, k

        ! For modflow cell connection and area calculations
        integer(i4) :: icell, iNode
        
        integer(i4) :: iElement, iLay
        
        Modflow%GWF%name='GWF'

        if(NodalControlVolume) then
            Modflow%GWF%nCells=TMPLT%nNodes*(GWFDomain%nLayers+1)
            Modflow%GWF%nLayers=GWFDomain%nLayers+1

        else
            Modflow%GWF%nCells=GWFDomain%nElements
            Modflow%GWF%nLayers=GWFDomain%nLayers
        end if       
        
        allocate(GWFDomain%cell(GWFDomain%nCells),stat=ialloc)
        call AllocChk(ialloc,'GWFDomain cell array')

        
        Modflow%GWF%nNodesPerCell=GWFDomain%nNodesPerElement

        ! Modflow GWF cell coordinate 
        if(NodalControlVolume) then
            Modflow%GWF%Cell%Top=0.0d0
            Modflow%GWF%Cell%Bottom=0.0d0

            icell=0
            do j=1,Modflow%GWF%nLayers
                do i=1,TMPLT%nNodes
                    icell=icell+1
                    iNode=i+(j-1)*TMPLT%nNodes
                    Modflow%GWF%cell(iCell)%x=GWFDomain%node(iNode)%x
                    Modflow%GWF%cell(iCell)%y=GWFDomain%node(iNode)%y
                    Modflow%GWF%cell(icell)%z=GWFDomain%node(iNode)%z
                    
                    if(j==1) then
                        Modflow%GWF%Cell(icell)%Top=GWFDomain%node(iNode)%z
                        Modflow%GWF%Cell(icell)%Bottom=(GWFDomain%node(iNode)%z+GWFDomain%node(iNode+TMPLT%nNodes)%z)/2.0d0
                    else if(j==Modflow%GWF%nLayers) then
                        Modflow%GWF%Cell(icell)%Top=   (GWFDomain%node(iNode)%z+GWFDomain%node(iNode-TMPLT%nNodes)%z)/2.0d0
                        Modflow%GWF%Cell(icell)%Bottom=GWFDomain%node(iNode)%z 
                    else
                        Modflow%GWF%Cell(icell)%Top=   (GWFDomain%node(iNode)%z+GWFDomain%node(iNode-TMPLT%nNodes)%z)/2.0d0
                        Modflow%GWF%Cell(icell)%Bottom=(GWFDomain%node(iNode)%z+GWFDomain%node(iNode+TMPLT%nNodes)%z)/2.0d0
                    end if
                end do
            end do
        else
            do i=1,Modflow%GWF%nCells
                iElement = myMOD(i,TMPLT%nElements)
                Modflow%GWF%cell(i)%x=TMPLT%Element(iElement)%x
                Modflow%GWF%cell(i)%y=TMPLT%Element(iElement)%y

                ! zc from centroid of the iNode array coordinates
                zc=0.0
                do j=1,Modflow%GWF%nNodesPerCell
                    zc=zc+GWFDomain%node(GWFDomain%idNode(j,i))%z
                end do
                Modflow%GWF%cell(i)%z=zc/GWFDomain%nNodesPerElement
            end do
        end if
        
        !
        !! Element node list
        !Modflow%GWF%idNode(:,:) = GWFDomain%idNode(:,:)

        ! Element top and bottom
        if(.not. NodalControlVolume) then
            Modflow%GWF%Cell%Top=0.0d0
            Modflow%GWF%Cell%Bottom=0.0d0
            do i=1,GWFDomain%nElements
                if(GWFDomain%nNodesPerElement == 6) then
                    ! zc from centroid of the iNode array z-coordinates for top face
                    zc=0.0
                    do j=4,6
                        zc=zc+GWFDomain%node(GWFDomain%idNode(j,i))%z
                    end do
                    Modflow%GWF%Cell(i)%Top=zc/3
        
                    ! zc from centroid of the iNode array z-coordinates for bottom face
                    zc=0.0
                    do j=1,3
                        zc=zc+GWFDomain%node(GWFDomain%idNode(j,i))%z
                    end do
                    Modflow%GWF%Cell(i)%Bottom=zc/3
            
                else if(GWFDomain%nNodesPerElement == 8) then
                    ! zc from centroid of the iNode array z-coordinates for top face
                    zc=0.0
                    do j=5,8
                        zc=zc+GWFDomain%node(GWFDomain%idNode(j,i))%z
                    end do
                    Modflow%GWF%Cell(i)%Top=zc/4
        
                    ! zc from centroid of the iNode array z-coordinates for top face
                    zc=0.0
                    do j=1,4
                        zc=zc+GWFDomain%node(GWFDomain%idNode(j,i))%z
                    end do
                    Modflow%GWF%Cell(i)%Bottom=zc/4
                end if
            end do
        end if

            
        ! Modflow GWF cell layer number
        !allocate(Modflow%GWF%iLayer(Modflow%GWF%nCells),stat=ialloc)
        if(NodalControlVolume) then
            !call AllocChk(ialloc,trim(Modflow%GWF%name)//' cell layer number array')
            do i=1,Modflow%GWF%nCells
                if(myMod(i,TMPLT%nNodes) == TMPLT%nNodes) then
                    iLay = i/(TMPLT%nNodes)
                else 
                    iLay = i/(TMPLT%nNodes)+1
                end if
                   
                Modflow%GWF%cell(i)%iLayer = iLay
            end do
        else
            !call AllocChk(ialloc,trim(Modflow%GWF%name)//' cell layer number array')
            do i=1,Modflow%GWF%nCells
                Modflow%GWF%cell(i)%iLayer = GWFDomain%Element(i)%iLayer
            end do
        end if
        
        ! Layer has quasi-3D confining bed below if non-zero
        allocate(Modflow%GWF%Laybcd(Modflow%GWF%nLayers),stat=ialloc)
        call AllocChk(ialloc,trim(Modflow%GWF%name)//'.Laybcd array')
        Modflow%GWF%Laybcd(:)=0
        
        ! Cell zone number
        Modflow%GWF%nZones=GWFDomain%nZones
        If(NodalControlVolume) then
            CellLoop: do k=1,Modflow%GWF%nCells
                do i=1,GWFDomain%nElements
                    do j=1,GWFDomain%nNodesPerElement
                        if(GWFDomain%idNode(j,i) == k) then
                            Modflow%GWF%cell(k)%idZone=GWFDomain%element(i)%idZone
                            cycle CellLoop
                        end if
                    end do
                end do
            end do CellLoop
        else
            do i=1,Modflow%GWF%nCells
                Modflow%GWF%cell(i)%idZone=GWFDomain%Element(i)%idZone
            end do
        end if

        ! Cell Geometry
        if(NodalControlVolume) then
            call NodeCentredGWFCellGeometry(FnumMUT,Modflow, TMPLT)
        else
            call MeshCentredGWFCellGeometry(Modflow, GWFDomain,TMPLT)
        end if
        
        ! Modflow GWF material properties (cell-based)
        Modflow%GWF%cell%Kh=-999.d0
        Modflow%GWF%cell%Kh=-999.d0
        Modflow%GWF%cell%Ss=-999.d0
        Modflow%GWF%cell%Sy=-999.d0
        Modflow%GWF%cell%Alpha=-999.d0
        Modflow%GWF%cell%Beta=-999.d0
        Modflow%GWF%cell%Sr=-999.d0
        Modflow%GWF%cell%Brooks=-999.d0
        Modflow%GWF%cell%Porosity=1.0
        Modflow%GWF%cell%StartingHeads=-999.d0

        Modflow%GWF%Cell%is=0
    
    end subroutine BuildModflowGWFDomain

    !----------------------------------------------------------------------
    subroutine BuildModflowSWFDomain(Modflow)
        implicit none
    
        type (ModflowProject) Modflow

        integer(i4) :: i, j

        Modflow%SWF%name='SWF'
                
        if(NodalControlVolume) then
            Modflow%SWF%nCells=Modflow%SWF%nNodes
            Modflow%SWF%nodelay=Modflow%SWF%nNodes

        else
            Modflow%SWF%nCells=Modflow%SWF%nElements
            Modflow%SWF%nodelay=Modflow%SWF%nElements
        end if   
        
        allocate(Modflow%SWF%cell(Modflow%SWF%nCells),stat=ialloc)
        call AllocChk(ialloc,'Modflow%SWF cell array')

        
        Modflow%SWF%nNodesPerCell=Modflow%SWF%nNodesPerElement

        ! Modflow SWF cell coordinate 
        if(NodalControlVolume) then
            do i=1,Modflow%SWF%nCells
                Modflow%SWF%cell(i)%x=Modflow%SWF%node(i)%x
                Modflow%SWF%cell(i)%y=Modflow%SWF%node(i)%y
                Modflow%SWF%cell(i)%z=Modflow%SWF%node(i)%z
            end do
        else
            do i=1,Modflow%SWF%nCells
                Modflow%SWF%cell(i)%x=Modflow%SWF%Element(i)%x
                Modflow%SWF%cell(i)%y=Modflow%SWF%Element(i)%y
 
                ! zc from centroid of the iNode array coordinates
                zc=0.0d0
                do j=1,Modflow%SWF%nNodesPerCell
                    zc=zc+Modflow%SWF%Node(Modflow%SWF%idNode(j,i))%z
                end do
                Modflow%SWF%cell(i)%z=zc/float(Modflow%SWF%nNodesPerCell)
            end do
        end if
        
        ! Modflow SWF cell layer number
        do i=1,Modflow%SWF%nCells
            Modflow%SWF%cell(i)%iLayer = 1
        end do


        ! Cell zone number
        If(NodalControlVolume) then
            ! Must account for element-based zone numbers in Modflow%SWF
            do i=1,Modflow%SWF%nElements
                do j=1,Modflow%SWF%nNodesPerElement
                    Modflow%SWF%cell(Modflow%SWF%idNode(j,i))%idZone=Modflow%SWF%element(i)%idZone
                end do
            end do
        else
            do i=1,Modflow%SWF%nCells
                Modflow%SWF%cell(i)%idZone=Modflow%SWF%element(i)%idZone
            end do
        end if
        
        ! Cell Geometry
        if(NodalControlVolume) then
            call NodeCentredSWFCellGeometry(Modflow)
        else
            call MeshCentredSWFCellGeometry(Modflow)
        end if
        
        ! Modflow SWF material properties (cell-based)
        Modflow%SWF%cell%Sgcl=0.001d0
        Modflow%SWF%cell%CriticalDepthLength=0.d0
        Modflow%SWF%cell%StartingHeads=-999.d0
        
        ! Modflow SWF material properties (zone-based)
       allocate(Modflow%SWF%Manning(Modflow%SWF%nZones), &                   
                Modflow%SWF%DepressionStorageHeight(Modflow%SWF%nZones), &   
                Modflow%SWF%ObstructionStorageHeight(Modflow%SWF%nZones), &  
                Modflow%SWF%H1DepthForSmoothing(Modflow%SWF%nZones), &       
                Modflow%SWF%H2DepthForSmoothing(Modflow%SWF%nZones), &       
            stat=ialloc)
        call AllocChk(ialloc,'SWF zoned material property arrays')            
        Modflow%SWF%Manning(:)=-999.d0
        Modflow%SWF%DepressionStorageHeight(:)=-999.d0
        Modflow%SWF%ObstructionStorageHeight(:)=-999.d0
        Modflow%SWF%H1DepthForSmoothing(:)=-999.d0
        Modflow%SWF%H2DepthForSmoothing(:)=-999.d0

        
        Modflow%SWF%Cell%is=0

        Modflow%SWF%node%is=0
   
    end subroutine BuildModflowSWFDomain

    !-------------------------------------------------------------
    subroutine TemplateBuild(Modflow,TMPLT)
        implicit none
        type(ModflowProject) Modflow
        type (mesh) TMPLT

        call TemplateToTecplot(Modflow,TMPLT)
        
        ! These routines required for both node- and mesh-centred control volume cases
        call BuildFaceTopologyFrommesh(TMPLT)  
        call FlagOuterBoundaryNodes(TMPLT) ! From faces connected to only 1 element 
        
        call BuildMeshCentredIaJa(TMPLT) 

        
        
        continue
    end subroutine TemplateBuild

    !----------------------------------------------------------------------
    subroutine MeshCentredCLNCellGeometry(Modflow)
        implicit none
    
        type (ModflowProject) Modflow
        integer(i4) :: i

        ! For modflow cell connection and area calculations
        
        ! Generate cell connections manually
        call CLN_IaJaStructure(Modflow%CLN)

        ! Cell horizontal areas not used so for now set to -999
        do i=1,Modflow%CLN%nCells
            Modflow%CLN%Cell(i)%Area=-999.
        end do
        
        Modflow%CLN%njag = 0
        do i=1,Modflow%CLN%nCells
            Modflow%CLN%njag=Modflow%CLN%njag + Modflow%CLN%ia(i)
        end do

    end subroutine MeshCentredCLNCellGeometry

    !-------------------------------------------------------------
    subroutine CLN_IaJaStructure(CLNDomain)
        implicit none
        type(ModflowDomain) CLNDomain
        
        integer(i4) :: i, k, l
        integer(i4) :: iEl, jEl
        integer(i4) :: iNd, jNd
        
        real(dp) :: SeparationDistance
        
      
        call Msg(' ')
        call Msg('  Generating cell connection arrays for domain '//trim(CLNDomain%name)//'...')
        
        allocate(CLNDomain%ia(CLNDomain%nElements), &
                 CLNDomain%ConnectionList(MAX_CNCTS,CLNDomain%nElements),stat=ialloc)
        call AllocChk(ialloc,trim(CLNDomain%name)//'CLN iConnectionList arrays')
        CLNDomain%ia=0
        !CLNDomain%element%ConnectionLength=0
        
        do i=1,CLNDomain%nElements   ! First element connection is to itself
            CLNDomain%ia(i)=1
            CLNDomain%ConnectionList(CLNDomain%ia(i),i)=-i     ! Negative entry shows start of element i list 
        end do


        ! Brute force search for CLN neighbours
        do iEl=1,CLNDomain%nElements ! Loop over elements
            do k=1,CLNDomain%nNodesPerElement ! Loop over nodes in element
                iNd=CLNDomain%idNode(k,iEl)
                
                do jEl=iEl+1,CLNDomain%nElements ! Loop over rest of elements
                    do l=1,CLNDomain%nNodesPerElement ! Loop over nodes in next element
                        jNd=CLNDomain%idNode(l,jEl)
                        SeparationDistance=sqrt((CLNDomain%node(iNd)%x - CLNDomain%node(jNd)%x)**2 + &
                            (CLNDomain%node(iNd)%y - CLNDomain%node(jNd)%y)**2 + &
                            (CLNDomain%node(iNd)%z - CLNDomain%node(jNd)%z)**2 )
                        if(SeparationDistance < MinSeparationDistance) then
                            ! iEl is neighbour of jEl
                            CLNDomain%ia(iEl)=CLNDomain%ia(iEl)+1
                            CLNDomain%ConnectionList(CLNDomain%ia(iEl),iEl)=jEl
                            
                            ! jEl is neighbour of iEl
                            CLNDomain%ia(jEl)=CLNDomain%ia(jEl)+1
                            CLNDomain%ConnectionList(CLNDomain%ia(jEl),jEl)=iEl
                        endif
                    end do
                end do
            end do
        end do
        
        return
    end subroutine CLN_IaJaStructure

    !----------------------------------------------------------------------
    subroutine MeshCentredGWFCellGeometry(Modflow, GWFDomain,TMPLT)
        implicit none
    
        type (ModflowProject) Modflow
        type (mesh) TMPLT
        type (ModflowDomain) GWFDomain
        integer(i4) :: i, j
        
        ! For modflow cell connection and area calculations
        integer(i4) :: icell
        
        ! use existing TMPLT%CellArea (e.g. area of triangle)  
        do i=1,Modflow%GWF%nCells
            iCell = myMOD(i,TMPLT%nElements)
            Modflow%GWF%Cell(i)%xyArea=TMPLT%Element(iCell)%xyArea
        end do
    
        !allocate(Modflow%GWF%ConnectionLength(MAX_CNCTS,Modflow%GWF%nCells), &
        !         Modflow%GWF%PerpendicularArea(MAX_CNCTS,Modflow%GWF%nCells),stat=ialloc)
        !call AllocChk(ialloc,'GWF Cell connection arrays')
        Modflow%GWF%ConnectionLength(:,:)=0.0d0
        Modflow%GWF%PerpendicularArea(:,:)=0.0d0
        
        Modflow%GWF%nodelay=TMPLT%nElements
        
        do i=1,Modflow%GWF%nCells
            iCell = myMOD(i,TMPLT%nElements)

            do j=2,Modflow%GWF%ia(i)
                ! GWF neighbour in same column (above or below)
                if(myMOD(i,Modflow%GWF%nodelay) == myMOD(Modflow%GWF%ConnectionList(j,i),Modflow%GWF%nodelay)) then 
                    Modflow%GWF%ConnectionLength(j,i)=(Modflow%GWF%Cell(i)%Top-Modflow%GWF%Cell(i)%Bottom)/2.0d0
                    Modflow%GWF%PerpendicularArea(j,i)=Modflow%GWF%Cell(i)%xyArea
                
                ! GWF neighbour in different column (adjacent)
                else  
                    if(TMPLT%nFacesPerElement == 3) then
                        select case (GWFDomain%ThroughFace(j,i))
                        case ( 1 )
                            Modflow%GWF%PerpendicularArea(j,i)=TMPLT%Element(iCell)%SideLength(1)   
                        case ( 2 )
                            Modflow%GWF%PerpendicularArea(j,i)=TMPLT%Element(iCell)%SideLength(2)   
                        case ( 3 )
                            Modflow%GWF%PerpendicularArea(j,i)=TMPLT%Element(iCell)%SideLength(3)   
                        end select
                        Modflow%GWF%ConnectionLength(j,i)=TMPLT%Element(iCell)%rCircle
                        Modflow%GWF%PerpendicularArea(j,i)=Modflow%GWF%PerpendicularArea(j,i)*(Modflow%GWF%Cell(i)%Top-Modflow%GWF%Cell(i)%Bottom)
                        !!!fred temp debug outputs
                        !!if(i==5) then
                        !!    write(TMPStr,'(a,i5,a,i5,a,i5)') 'Connection between cell i ',i,' and cell Modflow%GWF%ConnectionList(j,i) ',Modflow%GWF%ConnectionList(j,i),' j ',j
                        !!    call msg(TMPStr)
                        !!    write(TMPStr,'(a,f15.5)') ' Modflow%GWF%ConnectionLength(j,i) ',Modflow%GWF%ConnectionLength(j,i)
                        !!    call msg(TMPStr)
                        !!    write(TMPStr,'(a,f15.5)') ' Modflow%GWF%PerpendicularArea(j,i) ',Modflow%GWF%PerpendicularArea(j,i)
                        !!    call msg(TMPStr)
                        !!endif
                    else if(TMPLT%nFacesPerElement == 4) then
                        select case (GWFDomain%ThroughFace(j,i))
                        case ( 1 )
                            Modflow%GWF%PerpendicularArea(j,i)=TMPLT%Element(iCell)%SideLength(1)   
                            Modflow%GWF%ConnectionLength(j,i)=sqrt((TMPLT%Element(iCell)%x-TMPLT%FaceCentroidX(1,iCell))**2 + &
                                                                   (TMPLT%Element(iCell)%y-TMPLT%FaceCentroidY(1,iCell))**2)
                        case ( 2 )
                            Modflow%GWF%PerpendicularArea(j,i)=TMPLT%Element(iCell)%SideLength(2)   
                            Modflow%GWF%ConnectionLength(j,i)=sqrt((TMPLT%Element(iCell)%x-TMPLT%FaceCentroidX(2,iCell))**2 + &
                                                                   (TMPLT%Element(iCell)%y-TMPLT%FaceCentroidY(2,iCell))**2)
                        case ( 3 )
                            Modflow%GWF%PerpendicularArea(j,i)=TMPLT%Element(iCell)%SideLength(3)
                            Modflow%GWF%ConnectionLength(j,i)=sqrt((TMPLT%Element(iCell)%x-TMPLT%FaceCentroidX(3,iCell))**2 + &
                                                                   (TMPLT%Element(iCell)%y-TMPLT%FaceCentroidY(3,iCell))**2)
                        case ( 4 )
                            Modflow%GWF%PerpendicularArea(j,i)=TMPLT%Element(iCell)%SideLength(4)
                            Modflow%GWF%ConnectionLength(j,i)=sqrt((TMPLT%Element(iCell)%x-TMPLT%FaceCentroidX(4,iCell))**2 + &
                                                                   (TMPLT%Element(iCell)%y-TMPLT%FaceCentroidY(4,iCell))**2)
                        end select
                        Modflow%GWF%PerpendicularArea(j,i)=Modflow%GWF%PerpendicularArea(j,i)*(Modflow%GWF%Cell(i)%Top-Modflow%GWF%Cell(i)%Bottom)
                    end if
                end if
            end do
        end do
        
        Modflow%GWF%njag=0
        do i=1,Modflow%GWF%nCells
            Modflow%GWF%njag=Modflow%GWF%njag + Modflow%GWF%ia(i)
        end do

    end subroutine MeshCentredGWFCellGeometry

    !----------------------------------------------------------------------
    subroutine MeshCentredSWFCellGeometry(Modflow)
        implicit none
    
        type (ModflowProject) Modflow
        integer(i4) :: i

        ! Cell horizontal areas
        ! use existing TMPLT%CellArea (e.g. area of triangle)  
        do i=1,Modflow%SWF%nCells
            Modflow%SWF%Cell(i)%xyArea=Modflow%SWF%Element(i)%xyArea
        end do

        Modflow%SWF%njag=0
        do i=1,Modflow%SWF%nCells
            Modflow%SWF%njag=Modflow%SWF%njag + Modflow%SWF%ia(i)
        end do
    end subroutine MeshCentredSWFCellGeometry

   !----------------------------------------------------------------------
    subroutine NodeCentredGWFCellGeometry(FnumMUT,Modflow, TMPLT)
        implicit none
    
        integer(i4) :: FNumMUT
        type (ModflowProject) Modflow
        type (mesh) TMPLT
        
        integer(i4) :: i, j

        ! For modflow cell connection and area calculations
        integer(i4) :: j1, j2, iCell
        real(dp) :: TriangleArea
        
        integer(i4) :: FnumTecplot
        character(MAX_STR) :: FNameTecplot
        if (.false.) write(*,*) FNumMUT  ! caller passes the instruction unit; geometry does not read it

        FNameTecplot=trim(Modflow.MUTPrefix)//'o.'//trim(Modflow.Prefix)//'.GWF.CellGeometry.tecplot.dat'
        call OpenAscii(FNumTecplot,FNameTecplot)
        call Msg( 'To File: '//trim(FNameTecplot))

        write(FNumTecplot,*) 'Title = "Modflow GWF Cell Geometry"'
        
        ! calculate node-centred cell area based on TMPLT%CellArea
        ! do top layer first
        Modflow%GWF%Cell%xyArea=0.0d0
        do i=1,TMPLT%nElements
            do j=1,TMPLT%nNodesPerElement
                j1=TMPLT%idNode(j,i)
                if(j < TMPLT%nNodesPerElement) then
                    j2=TMPLT%idNode(j+1,i)
                else
                    j2=TMPLT%idNode(1,i)
                end if
                
                
                if(TMPLT%nNodesPerElement == 3) then
                    call area_triangle(TMPLT%node(j1)%x,            TMPLT%node(j1)%y,           0.0d0, &
                            &          Modflow%GWF%Element(i)%xSide(j),   Modflow%GWF%Element(i)%ySide(j),  0.0d0, &
                            &          TMPLT%Element(i)%xCircle,    TMPLT%Element(i)%yCircle,   0.0d0, &
                            &          TriangleArea)
                    Modflow%GWF%Cell(j1)%xyArea=Modflow%GWF%Cell(j1)%xyArea+TriangleArea
                    call Line3DSegment_Tecplot(FNumTecplot,Modflow%GWF%Element(i)%xSide(j),   Modflow%GWF%Element(i)%ySide(j),  Modflow%GWF%node(j1)%z, &
                                                           TMPLT%Element(i)%xCircle,    TMPLT%Element(i)%yCircle,   Modflow%GWF%node(j1)%z)
                    if(bcheck(TMPLT%node(j1)%is,BoundaryNode)) then 
                        call Line3DSegment_Tecplot(FNumTecplot,TMPLT%node(j1)%x,         TMPLT%node(j1)%y,         Modflow%GWF%node(j1)%z, &
                                                               Modflow%GWF%Element(i)%xSide(j),Modflow%GWF%Element(i)%ySide(j),Modflow%GWF%node(j1)%z)
                    endif
        
                    call area_triangle(TMPLT%node(j2)%x,            TMPLT%node(j2)%y,           0.0d0, &
                            &          TMPLT%Element(i)%xCircle,    TMPLT%Element(i)%yCircle,   0.0d0, &
                            &          Modflow%GWF%Element(i)%xSide(j),   Modflow%GWF%Element(i)%ySide(j),  0.0d0, &
                            &          TriangleArea)
                    Modflow%GWF%Cell(j2)%xyArea=Modflow%GWF%Cell(j2)%xyArea+TriangleArea
                    call Line3DSegment_Tecplot(FNumTecplot,TMPLT%Element(i)%xCircle,    TMPLT%Element(i)%yCircle,   0.0d0, &
                                                           Modflow%GWF%Element(i)%xSide(j),   Modflow%GWF%Element(i)%ySide(j),  0.0d0)
                    if(bcheck(TMPLT%node(j2)%is,BoundaryNode)) then 
                        call Line3DSegment_Tecplot(FNumTecplot,TMPLT%node(j2)%x,            TMPLT%node(j2)%y,          Modflow%GWF%node(j2)%z, &
                                                               Modflow%GWF%Element(i)%xSide(j),   Modflow%GWF%Element(i)%ySide(j), Modflow%GWF%node(j2)%z)
                    endif
                    
                
                else if(TMPLT%nNodesPerElement == 4) then
                    call area_triangle(Modflow%GWF%node(j1)%x,            Modflow%GWF%node(j1)%y,           0.0d0, &
                            &          Modflow%GWF%Element(i)%xSide(j),   Modflow%GWF%Element(i)%ySide(j),  0.0d0, &
                            &          Modflow%GWF%Element(i)%x,          Modflow%GWF%Element(i)%y,         0.0d0, &
                            &          TriangleArea)
                    Modflow%GWF%Cell(j1)%xyArea=Modflow%GWF%Cell(j1)%xyArea+TriangleArea
                    call Line3DSegment_Tecplot(FNumTecplot,Modflow%GWF%Element(i)%xSide(j),   Modflow%GWF%Element(i)%ySide(j),  0.0d0, &
                                                           Modflow%GWF%Element(i)%x,      Modflow%GWF%Element(i)%y,     0.0d0)
                    if(bcheck(TMPLT%node(j1)%is,BoundaryNode)) then 
                        call Line3DSegment_Tecplot(FNumTecplot,TMPLT%node(j1)%x,         TMPLT%node(j1)%y,         Modflow%GWF%node(j1)%z, &
                                                               Modflow%GWF%Element(i)%xSide(j),Modflow%GWF%Element(i)%ySide(j),Modflow%GWF%node(j1)%z)
                    endif
        
                    call area_triangle(Modflow%GWF%node(j2)%x,         Modflow%GWF%node(j2)%y,         0.0d0, &
                            &          Modflow%GWF%Element(i)%x,       Modflow%GWF%Element(i)%y,       0.0d0, &
                            &          Modflow%GWF%Element(i)%xSide(j),Modflow%GWF%Element(i)%ySide(j),0.0d0, &
                            &          TriangleArea)
                    Modflow%GWF%Cell(j2)%xyArea=Modflow%GWF%Cell(j2)%xyArea+TriangleArea
                    call Line3DSegment_Tecplot(FNumTecplot,Modflow%GWF%Element(i)%x,       Modflow%GWF%Element(i)%y,       0.0d0, &
                                                           Modflow%GWF%Element(i)%xSide(j),Modflow%GWF%Element(i)%ySide(j),0.0d0)
                    if(bcheck(TMPLT%node(j2)%is,BoundaryNode)) then 
                        call Line3DSegment_Tecplot(FNumTecplot,TMPLT%node(j2)%x,         TMPLT%node(j2)%y,         Modflow%GWF%node(j2)%z, &
                                                               Modflow%GWF%Element(i)%xSide(j),Modflow%GWF%Element(i)%ySide(j),Modflow%GWF%node(j2)%z)
                    endif
                end if
                
            end do
        end do
        
        call freeunit(FNumTecplot)

                
        ! copy through all layers
        do i=1,TMPLT%nNodes
            do j=2,Modflow%GWF%nLayers
                iCell = (j-1)*TMPLT%nNodes+i
                Modflow%GWF%Cell(icell)%xyArea=Modflow%GWF%Cell(i)%xyArea
            end do
        end do
        
        !Modflow%GWF%ConnectionLength(:,:)=0.0d0
        !Modflow%GWF%PerpendicularArea(:,:)=0.0d0
        !
        #ifdef _DEBUG
            if(i==5) then
                write(TMPStr,'(a,i5,a,i5,a,i5)') 'vConnection between cell i ',i,' and cell Modflow%GWF%ConnectionList(j,i) ',Modflow%GWF%ConnectionList(j,i),' j ',j
                call msg(TMPStr)
                !write(TMPStr,'(a,f15.5)') ' Modflow%GWF%ConnectionLength(j,i) ',Modflow%GWF%ConnectionLength(j,i)
                !call msg(TMPStr)
                write(TMPStr,'(a,f15.5)') ' Modflow%GWF%PerpendicularArea(j,i) ',Modflow%GWF%PerpendicularArea(j,i)
                call msg(TMPStr)
            endif
        #endif


        Modflow%GWF%nodelay=TMPLT%nNodes
        do i=1,Modflow%GWF%nCells
            iCell = myMOD(i,Modflow%GWF%nodelay)
                   
            do j=2,Modflow%GWF%ia(i)
                if(myMOD(i,Modflow%GWF%nodelay) == myMOD(Modflow%GWF%ConnectionList(j,i),Modflow%GWF%nodelay)) then ! GWF neighbour in same column
                    Modflow%GWF%ConnectionLength(j,i)=Modflow%GWF%Cell(i)%Top-Modflow%GWF%Cell(i)%Bottom
                    Modflow%GWF%PerpendicularArea(j,i)=Modflow%GWF%Cell(i)%xyArea
                    
                    #ifdef _DEBUG
                        if(i==5) then
                            write(TMPStr,'(a,i5,a,i5,a,i5)') 'vConnection between cell i ',i,' and cell Modflow%GWF%ConnectionList(j,i) ',Modflow%GWF%ConnectionList(j,i),' j ',j
                            call msg(TMPStr)
                            !write(TMPStr,'(a,f15.5)') ' Modflow%GWF%ConnectionLength(j,i) ',Modflow%GWF%ConnectionLength(j,i)
                            !call msg(TMPStr)
                            write(TMPStr,'(a,f15.5)') ' Modflow%GWF%PerpendicularArea(j,i) ',Modflow%GWF%PerpendicularArea(j,i)
                            call msg(TMPStr)
                        endif
                    #endif
                else  ! SWF or GWF neighbour in adjacent column
                    Modflow%GWF%ConnectionLength(j,i)=Modflow%GWF%ConnectionLength(j,i)
                    Modflow%GWF%PerpendicularArea(j,i)=Modflow%GWF%PerpendicularArea(j,i)*(Modflow%GWF%Cell(i)%Top-Modflow%GWF%Cell(i)%Bottom)
                    
                    #ifdef _DEBUG
                        if(i==5) then
                            write(TMPStr,'(a,i5,a,i5,a,i5)') 'hConnection between cell i ',i,' and cell Modflow%GWF%ConnectionList(j,i) ',Modflow%GWF%ConnectionList(j,i),' j ',j
                            call msg(TMPStr)
                            !write(TMPStr,'(a,f15.5)') ' Modflow%GWF%ConnectionLength(j,i) ',Modflow%GWF%ConnectionLength(j,i)
                            !call msg(TMPStr)
                            write(TMPStr,'(a,f15.5)') ' Modflow%GWF%PerpendicularArea(j,i) ',Modflow%GWF%PerpendicularArea(j,i)
                            call msg(TMPStr)
                            write(TMPStr,'(a,f15.5)') ' Modflow%GWF%PerpendicularArea(j,i) ',Modflow%GWF%PerpendicularArea(j,i)
                            call msg(TMPStr)
                            write(TMPStr,'(a,f15.5)') ' Modflow%GWF%Cell(i)%Top ',Modflow%GWF%Cell(i)%Top
                            call msg(TMPStr)                        
                            write(TMPStr,'(a,f15.5)') ' Modflow%GWF%Cell(i)%Bottom ',Modflow%GWF%Cell(i)%Bottom
                            call msg(TMPStr)                        
                        endif
                    #endif
                end if
            end do
        end do
        
        Modflow%GWF%njag=0
        do i=1,Modflow%GWF%nCells
            Modflow%GWF%njag=Modflow%GWF%njag +Modflow%GWF%ia(i)
        end do


    end subroutine NodeCentredGWFCellGeometry

   !----------------------------------------------------------------------
    subroutine NodeCentredSWFCellGeometry(Modflow)
        implicit none
    
        type (ModflowProject) Modflow
        integer(i4) :: i, j

        ! For modflow cell connection and area calculations
        integer(i4) :: j1, j2
        real(dp) :: TriangleArea

        integer(i4) :: FnumTecplot
        character(MAX_STR) :: FNameTecplot
        
        FNameTecplot=trim(Modflow.MUTPrefix)//'o.'//trim(Modflow.Prefix)//'.SWF.CellGeometry.tecplot.dat'
        call OpenAscii(FNumTecplot,FNameTecplot)
        call Msg( 'To File: '//trim(FNameTecplot))

        write(FNumTecplot,*) 'Title = "Modflow SWF Cell Geometry"'
        
        ! Cell horizontal areas
        ! calculate node-centred cell area based on Modflow%SWF%CellArea
        Modflow%SWF%Cell%Area=0.0d0
        do i=1,Modflow%SWF%nElements
            do j=1,Modflow%SWF%nFacesPerElement
                j1=Modflow%SWF%idNode(Modflow%SWF%LocalFaceNodes(1,j),i)
                j2=Modflow%SWF%idNode(Modflow%SWF%LocalFaceNodes(2,j),i)
                
                if(Modflow%SWF%nNodesPerElement == 3) then
                    call area_triangle(Modflow%SWF%node(j1)%x,               Modflow%SWF%node(j1)%y,                  0.0d0, &
                            &          Modflow%SWF%element(i)%xSide(j), Modflow%SWF%element(i)%ySide(j),    0.0d0, &
                            &          Modflow%SWF%element(i)%xCircle,  Modflow%SWF%element(i)%yCircle,     0.0d0, &
                            &          TriangleArea)
                    Modflow%SWF%cell(j1)%xyArea=Modflow%SWF%cell(j1)%xyArea+TriangleArea
                    call Line3DSegment_Tecplot(FNumTecplot, &
                        Modflow%SWF%element(i)%xSide(j),    Modflow%SWF%element(i)%ySide(j),    Modflow%SWF%node(j1)%z, &
                        Modflow%SWF%element(i)%xCircle,     Modflow%SWF%element(i)%yCircle,     Modflow%SWF%node(j1)%z)
        
                    call area_triangle(Modflow%SWF%node(j2)%x,               Modflow%SWF%node(j2)%y,                  0.0d0, &
                            &          Modflow%SWF%element(i)%xCircle,  Modflow%SWF%element(i)%yCircle,     0.0d0, &
                            &          Modflow%SWF%element(i)%xSide(j), Modflow%SWF%element(i)%ySide(j),    0.0d0, &
                            &          TriangleArea)
                    Modflow%SWF%cell(j2)%xyArea=Modflow%SWF%cell(j2)%xyArea+TriangleArea
                    call Line3DSegment_Tecplot(FNumTecplot, &
                        Modflow%SWF%element(i)%xCircle,     Modflow%SWF%element(i)%yCircle,     Modflow%SWF%node(j2)%z, &
                        Modflow%SWF%element(i)%xSide(j),    Modflow%SWF%element(i)%ySide(j),    Modflow%SWF%node(j2)%z)
                    
                    if(Modflow%SWF%FaceNeighbour(j,i) == 0) then ! face on boundary
                        write(FNumTecplot,'(a,i5)') '# boundary j1',j1
                        call Line3DSegment_Tecplot(FNumTecplot, &
                            Modflow%SWF%node(j1)%x,                  Modflow%SWF%node(j1)%y,                  Modflow%SWF%node(j1)%z, &
                            Modflow%SWF%element(i)%xSide(j),    Modflow%SWF%element(i)%ySide(j),    Modflow%SWF%node(j1)%z)
                        write(FNumTecplot,'(a,i5)') '# boundary j2',j2
                        call Line3DSegment_Tecplot(FNumTecplot, &
                            Modflow%SWF%node(j2)%x,                  Modflow%SWF%node(j2)%y,                  Modflow%SWF%node(j2)%z, &
                            Modflow%SWF%element(i)%xSide(j),    Modflow%SWF%element(i)%ySide(j),    Modflow%SWF%node(j2)%z)
                    endif

                else if(Modflow%SWF%nNodesPerElement == 4) then
                    call area_triangle(Modflow%SWF%node(j1)%x,                   Modflow%SWF%node(j1)%y,        0.0d0, &
                            &          Modflow%SWF%element(i)%xSide(j),     Modflow%SWF%element(i)%ySide(j),    0.0d0, &
                            &          Modflow%SWF%element(i)%x,Modflow%SWF%Element(i)%y,0.0d0, &
                            &          TriangleArea)
                    Modflow%SWF%cell(j1)%xyArea=Modflow%SWF%cell(j1)%xyArea+TriangleArea
                    call Line3DSegment_Tecplot(FNumTecplot, &
                        Modflow%SWF%element(i)%xSide(j),    Modflow%SWF%element(i)%ySide(j),    Modflow%SWF%node(j1)%z,&
                        Modflow%SWF%Element(i)%x,           Modflow%SWF%Element(i)%y,           Modflow%SWF%node(j1)%z)
       
                    call area_triangle(Modflow%SWF%node(j2)%x,              Modflow%SWF%node(j2)%y,             0.0d0, &
                            &          Modflow%SWF%Element(i)%x,            Modflow%SWF%Element(i)%y,           0.0d0, &
                            &          Modflow%SWF%element(i)%xSide(j),     Modflow%SWF%element(i)%ySide(j),    0.0d0, &
                            &          TriangleArea)
                    Modflow%SWF%cell(j2)%xyArea=Modflow%SWF%cell(j2)%xyArea+TriangleArea
                    call Line3DSegment_Tecplot(FNumTecplot,&
                        Modflow%SWF%Element(i)%x,           Modflow%SWF%Element(i)%y,           Modflow%SWF%node(j2)%z, &
                        Modflow%SWF%element(i)%xSide(j),    Modflow%SWF%element(i)%ySide(j),    Modflow%SWF%node(j2)%z)
                    if(Modflow%SWF%FaceNeighbour(j,i) == 0) then ! face on boundary
                        write(FNumTecplot,'(a,i5)') '# boundary j1',j1
                        call Line3DSegment_Tecplot(FNumTecplot, &
                            Modflow%SWF%node(j1)%x,             Modflow%SWF%node(j1)%y,             Modflow%SWF%node(j1)%z, &
                            Modflow%SWF%element(i)%xSide(j),    Modflow%SWF%element(i)%ySide(j),    Modflow%SWF%node(j1)%z)
                        write(FNumTecplot,'(a,i5)') '# boundary j2',j2
                        call Line3DSegment_Tecplot(FNumTecplot, &
                            Modflow%SWF%node(j2)%x,             Modflow%SWF%node(j2)%y,             Modflow%SWF%node(j2)%z, &
                            Modflow%SWF%element(i)%xSide(j),    Modflow%SWF%element(i)%ySide(j),    Modflow%SWF%node(j2)%z)
                    endif

                end if

            end do
        end do
        call freeunit(FNumTecplot)
        
        Modflow%SWF%njag=0
        do i=1,Modflow%SWF%nCells
            Modflow%SWF%njag=Modflow%SWF%njag + Modflow%SWF%ia(i)
        end do

   
    end subroutine NodeCentredSWFCellGeometry

 !-------------------------------------------------------------
    subroutine TemplateToTecplot(Modflow,TMPLT)
        implicit none
        type(ModflowProject) Modflow
        type(mesh) TMPLT

        integer(i4) :: Fnum
        character(MAX_STR) :: FName
        integer(i4) :: i, j

        ! tecplot output file
        FName=trim(Modflow.MUTPrefix)//'o.'//trim(TMPLT%name)//'.tecplot.dat'

        ! static variables
        VarSTR='variables="X","Y","Z","'//trim(TMPLT%name)//' Zone","'//trim(TMPLT%name)//' Element Area",'
        nVar=5

        if(TMPLT%TecplotTyp=='fetriangle') then
            VarSTR=trim(VarSTR)//'"'//trim(TMPLT%name)//'Inner circle radius",'
            nVar=nVar+1
        end if

        if(.not. WriteAsciiTecplot) then
            call TemplateToTecplotBinary(Modflow, TMPLT)
            return
        end if

        call OpenAscii(FNum,FName)
        call Msg('  ')
        call Msg(FileCreateSTR//'Tecplot file: '//trim(FName))
        write(FNum,*) 'Title = "'//trim(TMPLT%name)//'"'
        write(FNum,'(a)') trim(VarSTR)


        write(ZoneSTR,'(a,i8,a,i8,a)')'ZONE t="'//trim(TMPLT%name)//'"  ,N=',TMPLT%nNodes,', E=',TMPLT%nElements,&
        ', datapacking=block, zonetype='//trim(TMPLT%TecplotTyp)
        
        CellCenteredSTR=', VARLOCATION=([4,5'
        if(nVar.ge.6) then
            do j=6,nVar
                write(str2,'(i2)') j
                CellCenteredSTR=trim(CellCenteredSTR)//','//str2
            end do
        end if
        CellCenteredSTR=trim(CellCenteredSTR)//']=CELLCENTERED)'
        write(FNum,'(a)') trim(ZoneSTR)//trim(CellCenteredSTR)

        write(FNum,'(a)') '# x'
        write(FNum,'(5('//FMT_R8//'))') (TMPLT%node(i)%x,i=1,TMPLT%nNodes)
        write(FNum,'(a)') '# y'
        write(FNum,'(5('//FMT_R8//'))') (TMPLT%node(i)%y,i=1,TMPLT%nNodes)
        write(FNum,'(a)') '# z'
        write(FNum,'(5('//FMT_R8//'))') (TMPLT%node(i)%z,i=1,TMPLT%nNodes)
        
        write(FNum,'(a)') '# zone'
        write(FNum,'(5i8)') (TMPLT%element(i)%idZone,i=1,TMPLT%nElements)
            
        write(FNum,'(a)') '# element area'
        write(FNum,'(5('//FMT_R8//'))') (TMPLT%Element(i)%xyArea,i=1,TMPLT%nElements)
            
        if(TMPLT%TecplotTyp=='fetriangle') then
            write(FNum,'(a)') '# circle radius'
            write(FNum,'(5('//FMT_R8//'))') (TMPLT%Element(i)%rCircle,i=1,TMPLT%nElements)
        end if
            
        
        do i=1,TMPLT%nElements
            if(TMPLT%nNodesPerElement==3) then ! 3-node triangle
                write(FNum,'(8i8)') (TMPLT%idNode(j,i),j=1,3)
            else if(TMPLT%nNodesPerElement==4) then ! 4-node quadrilateral
                if(TMPLT%idNode(4,i) > 0) then
                    write(FNum,'(8i8)') (TMPLT%idNode(j,i),j=1,4) 
                else
                    write(FNum,'(8i8)') (TMPLT%idNode(j,i),j=1,3), TMPLT%idNode(3,i) 
                end if
            else
                write(TmpSTR,'(i2)')TMPLT%nNodesPerElement
                call HandleError(ERR_INVALID_INPUT, trim(TMPLT%name)//': '//trim(TmpSTR)//' Nodes Per Element not supported yet', 'TemplateScatterToTecplot')
            end if

        end do
       
        call FreeUnit(FNum)
        
    end subroutine TemplateToTecplot

    subroutine TemplateToTecplotBinary(Modflow, TMPLT)
        implicit none
        type(ModflowProject), intent(in) :: Modflow
        type(mesh), intent(in) :: TMPLT
        character(MAX_STR) :: FName, tecVars
        integer(i4) :: i, nPer, nEls
        integer(i4), allocatable :: ibuf(:)
        real(dp), allocatable :: buf(:)

        nEls = TMPLT%nElements
        nPer = TMPLT%nNodesPerElement
        FName = TecIO_FileName(trim(Modflow%MUTPrefix)//'o.'//trim(TMPLT%name)//'.tecplot.dat')
        tecVars = TecIO_VarsFromHeader(VarSTR)
        call TecIO_DeleteIfExists(FName)
        call TecIO_DeleteStalePlt(FName)
        call TecIO_Open(trim(TMPLT%name), tecVars, FName)
        call TecIO_ZoneFE(trim(TMPLT%name), TMPLT%TecplotTyp, nPer, TMPLT%nNodes, nEls, &
                          nVar, 3, 0, 0.0_dp, 0)
        call TecIO_ZoneAux(Modflow%STR_TimeUnit, Modflow%STR_LengthUnit, MUTVersion)
        call TecIO_WriteXYZ(TMPLT%node, TMPLT%nNodes)
        allocate(ibuf(nEls), buf(nEls))
        do i = 1, nEls
            ibuf(i) = TMPLT%element(i)%idZone
        end do
        call TecIO_WriteI(nEls, ibuf)
        do i = 1, nEls
            buf(i) = TMPLT%element(i)%xyArea
        end do
        call TecIO_WriteD(nEls, buf)
        if (TMPLT%TecplotTyp == 'fetriangle') then
            do i = 1, nEls
                buf(i) = TMPLT%element(i)%rCircle
            end do
            call TecIO_WriteD(nEls, buf)
        end if
        deallocate(ibuf, buf)
        call TecIO_WriteNodes(TMPLT%idNode, nPer, nEls)
        call TecIO_Close()
    end subroutine TemplateToTecplotBinary

end module MUSG_Mesh
