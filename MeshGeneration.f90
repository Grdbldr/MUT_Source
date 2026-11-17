Module MeshGen
    use GeneralRoutines
    use NumericalMesh
    use Tecplot
    use ErrorHandling, only: ERR_FILE_IO, ERR_INVALID_INPUT, ERR_LOGIC, ERR_MATH, HandleError
    implicit none
        
    logical :: NeedMeshName=.false. ! flag to indicate if GridBuilder name is needed


    integer(i4) :: user_nz
    integer(i4) :: user_maxnlayer=50
    real(dp), allocatable  :: x(:)
    real(dp), allocatable  :: y(:)
    real(dp), allocatable  :: z(:)
    integer(i4), allocatable  :: in(:,:)
    integer(i4), allocatable  :: iprp(:)
    integer(i4), allocatable  :: ilyr(:)
    real(dp), allocatable  :: zi(:)
    real(dp), allocatable  :: base_elev(:)
    character(MAX_LBL), allocatable  :: layer_name(:)
    integer(i4), allocatable  :: nsublayer(:)
        
    integer(i4) :: nsheet
    integer(i4) :: nlayers

    real(dp), allocatable  :: top_elev(:)

    integer(i4) :: nn_temp, ne_temp
        
    logical :: layer_defined=.false.
    logical :: zone_by_template=.false.
    

    
    contains
    
    !----------------------------------------------------------------------
    subroutine list_file_elevation(fname,nprop,maxnnp)
        implicit none

        integer(i4) :: i
        integer(i4) :: maxnnp

        character*(*) fname
        character*11 file_type
        real(dp) :: nprop(maxnnp)
	    character(80) :: dtitle

        inquire(file=fname,exist=FileExists,form=file_type)
        if(.not. FileExists) then
            call HandleError(ERR_FILE_IO, 'File not found: '//trim(fname), 'list_file_elevation')
        end if


	    call getunit(itmp)
        open(itmp,file=fname,status='unknown',form='formatted')

	    read(itmp,'(a)') dtitle
	    read(itmp,*) (nprop(i),i=1,maxnnp)

	    call freeunit(itmp)

    end subroutine list_file_elevation
    !----------------------------------------------------------------------
    subroutine ReadGridBuilderMesh(FNumMUT,GB_TRI_2D)
        implicit none
        type(mesh) GB_TRI_2D
        
        integer(i4) :: FNumMUT
        
        character(128) :: GBPathToFile

        integer(i4) :: i,j
        real(dp) :: x(3),y(3)
        real(dp) :: xc,yc,lseg(3,3),aseg(3,3),dseg(3,3)
        
        
        if(NeedMeshName) then
            read(FNumMut,'(a80)') TmpSTR
            GB_TRI_2D%Name=TmpSTR
            call Msg('Name: '//trim(GB_TRI_2D%Name))
        else
            GB_TRI_2D%Name='TMPLT'
        end if
        
        read(FNumMut,'(a80)') GBPathToFile

        inquire(file=trim(GBPathToFile)//'.grd',exist=FileExists)
        if(.not. FileExists) then
            call HandleError(ERR_FILE_IO, 'File not found: '//trim(GBPathToFile)//'.grd', 'read_gridbuilder_file')
        end if
        
        call Msg(FileReadSTR//'GridBuilder file: '//trim(GBPathToFile)//'.grd')


        GB_TRI_2D%nNodesPerElement=3
        GB_TRI_2D%Element(:)%Typ='triangle'
        GB_TRI_2D%TecplotTyp='fetriangle'
        
        !     NODE COORDINATES
	    call getunit(itmp)
        open(itmp,file=trim(GBPathToFile)//'.xyc',form='unformatted')
        read(itmp) GB_TRI_2D%nNodes
    
        
        allocate(GB_TRI_2D%node(GB_TRI_2D%nNodes),stat=ialloc)
        call AllocChk(ialloc,'ReadGridBuilderMesh 2d node array')
        GB_TRI_2D%node%x = 0 ! automatic initialization
        GB_TRI_2D%node%y = 0 ! automatic initialization
        GB_TRI_2D%node%z = 0 ! automatic initialization
        read(itmp) (GB_TRI_2D%node(i)%x, GB_TRI_2D%node(i)%y, i=1,GB_TRI_2D%nNodes)
	    call freeunit(itmp)

        !     ELEMENT INCIDENCES
	    call getunit(itmp)
        open(itmp,file=trim(GBPathToFile)//'.in3',form='unformatted')
        read(itmp) GB_TRI_2D%nElements

        allocate(GB_TRI_2D%Element(GB_TRI_2D%nElements), GB_TRI_2D%idNode(GB_TRI_2D%nNodesPerElement,GB_TRI_2D%nElements), stat=ialloc)
        call AllocChk(ialloc,'ReadGridBuilderMesh 2d element, idNode arrays')
        GB_TRI_2D%Element(:)%idZone = 0 ! automatic initialization
        GB_TRI_2D%idNode(:,:) = 0 ! automatic initialization
        read(itmp) (GB_TRI_2D%idNode(1,i),GB_TRI_2D%idNode(2,i),GB_TRI_2D%idNode(3,i), i=1,GB_TRI_2D%nElements)
	    call freeunit(itmp)

        !     Element zone numbers
	    call getunit(itmp)
        open(itmp,file=trim(GBPathToFile)//'.ean',form='unformatted')  ! ean contains GB element area(aka zone) numbers 
        read(itmp) (GB_TRI_2D%Element(i)%idZone,i=1,GB_TRI_2D%nElements)
	    call freeunit(itmp)
        GB_TRI_2D%nZones=maxval(GB_TRI_2D%Element%idZone)
        allocate(GB_TRI_2D%Zone(GB_TRI_2D%nZones),stat=ialloc)
        call AllocChk(ialloc,'GB_TRI_2D%Zone array')
        
        do i=1,GB_TRI_2D%nElements
            ! xc and yc from circumcircles
            if(GB_TRI_2D%nNodesPerElement /= 3) call Errmsg('Currently only working for 3-node triangles')
            do j=1,GB_TRI_2D%nNodesPerElement
                x(j)=GB_TRI_2D%node(GB_TRI_2D%idNode(j,i))%x
                y(j)=GB_TRI_2D%node(GB_TRI_2D%idNode(j,i))%y
            end do
            call InnerCircle(x,y,GB_TRI_2D%Element(i)%xyArea,xc,yc,GB_TRI_2D%Element(i)%rCircle,lseg,aseg,dseg)
            
            GB_TRI_2D%Element(i)%SideLength(1)=lseg(1,2)
            GB_TRI_2D%Element(i)%SideLength(2)=lseg(2,3)
            GB_TRI_2D%Element(i)%SideLength(3)=lseg(3,1)
           
            GB_TRI_2D%Element(i)%xCircle=xc
            GB_TRI_2D%Element(i)%yCircle=yc
                
                
            ! zc from centroid of the idNode array coordinates
            zc=0.0
            do j=1,3
                zc=zc+GB_TRI_2D%node(GB_TRI_2D%idNode(j,i))%z
            end do
                
            GB_TRI_2D%Element(i)%x=xc
            GB_TRI_2D%Element(i)%y=yc
            GB_TRI_2D%Element(i)%z=zc/3
            GB_TRI_2D%Element(i)%zCircle=zc/3
        end do
        
        GB_TRI_2D%Element%is=0

        if(EnableTecplotOutput) then
            call MeshToTecplot(GB_TRI_2D)
        endif

        return
    end subroutine ReadGridBuilderMesh
    !-------------------------------------------------------------
    subroutine TriangularElementProperties(GB_TRI_2D)
        implicit none
        type(mesh) GB_TRI_2D
        
        integer(i4) :: i,j
        real(dp) :: x(3),y(3)
        real(dp) :: xc,yc,lseg(3,3),aseg(3,3),dseg(3,3), xyTotalArea
        
        xyTotalArea=0.0
            
        do i=1,GB_TRI_2D%nElements
            ! xc and yc from circumcircles
            if(GB_TRI_2D%nNodesPerElement /= 3) call Errmsg('Currently only working for 3-node triangles')
            do j=1,GB_TRI_2D%nNodesPerElement
                x(j)=GB_TRI_2D%node(GB_TRI_2D%idNode(j,i))%x
                y(j)=GB_TRI_2D%node(GB_TRI_2D%idNode(j,i))%y
            end do
            call InnerCircle(x,y,GB_TRI_2D%Element(i)%xyArea,xc,yc,GB_TRI_2D%Element(i)%rCircle,lseg,aseg,dseg)
            xyTotalArea=xyTotalArea+GB_TRI_2D%Element(i)%xyArea
            
            GB_TRI_2D%Element(i)%SideLength(1)=lseg(1,2)
            GB_TRI_2D%Element(i)%SideLength(2)=lseg(2,3)
            GB_TRI_2D%Element(i)%SideLength(3)=lseg(3,1)
           
            GB_TRI_2D%Element(i)%xCircle=xc
            GB_TRI_2D%Element(i)%yCircle=yc
                
                
            ! zc from centroid of the idNode array coordinates
            zc=0.0
            do j=1,3
                zc=zc+GB_TRI_2D%node(GB_TRI_2D%idNode(j,i))%z
            end do
                
            GB_TRI_2D%Element(i)%x=xc
            GB_TRI_2D%Element(i)%y=yc
            GB_TRI_2D%Element(i)%z=zc/3
            GB_TRI_2D%Element(i)%zCircle=zc/3
        end do
        
        write(TMPStr,'(a,'//FMT_R4//')') 'Triangular mesh area:',xyTotalArea
        call Msg(TMPStr)

    end subroutine TriangularElementProperties

    !-------------------------------------------------------------
    subroutine MESHToTecplot(LocalMesh)
        implicit none
        type(mesh) LocalMesh
        
        integer(i4) :: Fnum
        character(MAX_STR) :: FName
        integer(i4) :: i, j

        ! tecplot output file
        FName=trim(LocalMesh%name)//'o.tecplot.dat'

        ! static variables
        VarSTR='variables="X","Y","Z","Zone","xyArea","rCircle"'
        nVar=6

        if(.not. WriteAsciiTecplot) then
            call MeshToTecplotBinary(LocalMesh)
            return
        end if

        call OpenAscii(FNum,FName)
        call Msg('  ')
        call Msg(FileCreateSTR//'Tecplot file: '//trim(FName))
        write(FNum,*) 'Title = "'//trim(LocalMesh%name)//'"'
        write(FNum,'(a)') trim(VarSTR)


        write(ZoneSTR,'(a,i8,a,i8,a)')'ZONE t="'//trim(LocalMesh%name)//'"  ,N=',LocalMesh%nNodes,', E=',LocalMesh%nElements,&
        ', datapacking=block, zonetype='//trim(LocalMesh%TecplotTyp)
        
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
        write(FNum,'(5('//FMT_R8//'))') (LocalMesh%node(i)%x,i=1,LocalMesh%nNodes)
        write(FNum,'(a)') '# y'
        write(FNum,'(5('//FMT_R8//'))') (LocalMesh%node(i)%y,i=1,LocalMesh%nNodes)
        write(FNum,'(a)') '# z'
        write(FNum,'(5('//FMT_R8//'))') (LocalMesh%node(i)%z,i=1,LocalMesh%nNodes)
        
        write(FNum,'(a)') '# zone'
        write(FNum,'(5i8)') (LocalMesh%Element(i)%idZone,i=1,LocalMesh%nElements)
            
        write(FNum,'(a)') '# element area'
        write(FNum,'(5('//FMT_R8//'))') (LocalMesh%Element(i)%xyArea,i=1,LocalMesh%nElements)
                    
        write(FNum,'(a)') '# circle radius'
        write(FNum,'(5('//FMT_R8//'))') (LocalMesh%Element(i)%rCircle,i=1,LocalMesh%nElements)
            
        
        do i=1,LocalMesh%nElements
            if(LocalMesh%nNodesPerElement==2) then ! 2-node segment
                write(FNum,'(8i8)') (LocalMesh%idNode(j,i),j=1,2)
            else if(LocalMesh%nNodesPerElement==3) then ! 3-node triangle
                write(FNum,'(8i8)') (LocalMesh%idNode(j,i),j=1,3)
            else if(LocalMesh%nNodesPerElement==4) then ! 4-node quadrilateral
                if(LocalMesh%idNode(4,i) > 0) then
                    write(FNum,'(8i8)') (LocalMesh%idNode(j,i),j=1,4) 
                else
                    write(FNum,'(8i8)') (LocalMesh%idNode(j,i),j=1,3), LocalMesh%idNode(3,i) 
                end if
            else
                write(TmpSTR,'(i2)')LocalMesh%nNodesPerElement
                call HandleError(ERR_INVALID_INPUT, trim(LocalMesh%name)//': '//trim(TmpSTR)//' Nodes Per Element not supported yet', 'write_mesh_to_tecplot')
            end if

        end do
       
        call FreeUnit(FNum)
        
    end subroutine MeshToTecplot

    subroutine MeshToTecplotBinary(LocalMesh)
        implicit none
        type(mesh), intent(in) :: LocalMesh
        character(MAX_STR) :: FName, tecVars
        integer(i4) :: i, nPer, nEls
        integer(i4), allocatable :: ibuf(:)
        real(dp), allocatable :: buf(:)

        nEls = LocalMesh%nElements
        nPer = LocalMesh%nNodesPerElement
        FName = TecIO_FileName(trim(LocalMesh%name)//'o.tecplot.dat')
        tecVars = TecIO_VarsFromHeader(VarSTR)
        call TecIO_DeleteIfExists(FName)
        call TecIO_DeleteStalePlt(FName)
        call TecIO_Open(trim(LocalMesh%name), tecVars, FName)
        call TecIO_ZoneFE(trim(LocalMesh%name), LocalMesh%TecplotTyp, nPer, LocalMesh%nNodes, nEls, &
                          nVar, 3, 0, 0.0_dp, 0)
        call TecIO_WriteXYZ(LocalMesh%node, LocalMesh%nNodes)
        allocate(ibuf(nEls), buf(nEls))
        do i = 1, nEls
            ibuf(i) = LocalMesh%element(i)%idZone
        end do
        call TecIO_WriteI(nEls, ibuf)
        do i = 1, nEls
            buf(i) = LocalMesh%element(i)%xyArea
        end do
        call TecIO_WriteD(nEls, buf)
        do i = 1, nEls
            buf(i) = LocalMesh%element(i)%rCircle
        end do
        call TecIO_WriteD(nEls, buf)
        deallocate(ibuf, buf)
        call TecIO_WriteNodes(LocalMesh%idNode, nPer, nEls)
        call TecIO_Close()
    end subroutine MeshToTecplotBinary
    !-------------------------------------------------------------
    subroutine MeshToQGIS(LocalMesh)  ! write csv file with xyz coordinates for QGIS
        implicit none
        type(mesh) LocalMesh
        
        integer(i4) :: Fnum
        character(MAX_STR) :: FName
        integer(i4) :: i

        ! csv output file for nodes
        FName=trim(LocalMesh%name)//'o.nodes.csv'
        
        call OpenAscii(FNum,FName)
        call Msg('  ')
        call Msg(FileCreateSTR//'QGIS csv node file: '//trim(FName))

        write(FNum,'(a)') 'x,y,z'
        do i=1,LocalMesh%nNodes
            write(FNum,'('//FMT_R8//',a,'//FMT_R8//',a,'//FMT_R8//')')LocalMesh%node(i)%x,', ',LocalMesh%node(i)%y,', ',LocalMesh%node(i)%z
        end do
       
        call FreeUnit(FNum)
        
        ! csv output file for elements
        FName=trim(LocalMesh%name)//'o.elements.csv'
        
        call OpenAscii(FNum,FName)
        call Msg('  ')
        call Msg(FileCreateSTR//'QGIS csv cell file: '//trim(FName))

        write(FNum,'(a)') 'x,y,z'
        do i=1,LocalMesh%nElements
            write(FNum,'('//FMT_R8//',a,'//FMT_R8//',a,'//FMT_R8//')')LocalMesh%element(i)%x,', ',LocalMesh%element(i)%y,', ',LocalMesh%element(i)%z
        end do
       
        call FreeUnit(FNum)
        
    end subroutine MeshToQGIS
    
    !----------------------------------------------------------------------
    subroutine GenerateSegmentsFromXYZEndpoints(FNumMut,SEG_3D)
        implicit none
        integer(i4) :: FNumMUT
        type(mesh) SEG_3D
        
        type(node), allocatable :: nodeTMP(:)

        integer(i4) :: i
        integer(i4) :: nElements
        integer(i4) :: nSizeInit, nNodesInit, nElementsInit
        !real(dp), allocatable :: xiTMP(:), yiTMP(:), ziTMP(:)  ! temporary xyz arrays
                
        real(dp) :: TotalLength
        real(dp) :: dx, dy, dz
        real(dp) :: cx, cy, cz

	    real(dp) :: xp(2)
	    real(dp) :: yp(2)
	    real(dp) :: zp(2)
	    xp(:) = 0
	    yp(:) = 0
	    zp(:) = 0
        
        ! generate segments from XYZ triples
        if(NeedMeshName) then
            read(FNumMut,'(a80)') TmpSTR
            SEG_3D%Name=TmpSTR
            call Msg('Name: '//trim(SEG_3D%Name))
        else
            SEG_3D%Name='TMPLT'
        end if

        SEG_3D%nNodesPerElement=2
        SEG_3D%Element(:)%Typ='segment'
        SEG_3D%TecplotTyp='felineseg'

        
        
        nNodesInit=SEG_3D%nNodes
        nElementsInit=SEG_3D%nElements
        SEG_3D%nZones=SEG_3D%nZones+1

        nSizeInit=max(2,SEG_3D%nNodes)
	    allocate(nodeTMP(nSizeInit*2),stat=ialloc)
	    call AllocChk(ialloc,'nodeTMP arrays')
	    nodeTMP%x = -999.0d0
	    nodeTMP%y = -999.0d0
	    nodeTMP%z = -999.0d0
        
        if(.not. allocated(SEG_3D%node)) then  
            allocate(SEG_3D%node(nSizeInit),stat=ialloc)
	        call AllocChk(ialloc,'SEG_3D%node array')
	        SEG_3D%node%x = -999.0d0
	        SEG_3D%node%y = -999.0d0
	        SEG_3D%node%z = -999.0d0
        endif

        call Msg('                X                Y                Z')

	    do i=1,2
			read(FNumMUT,*) xp(i),yp(i),zp(i)
            write(TmpSTR,'(i8,2x,5('//FMT_R8//'),a)') i,xp(i),yp(i),zp(i),'     '//TRIM(UnitsOfLength)
            call Msg(trim(TmpSTR))
        end do 
        
 		read(FNumMUT,*) nElements
        write(TmpSTR,'(a, i8)') 'Number of new segment elements: ',nElements 
        call Msg(trim(TmpSTR))
        
        
        TotalLength=sqrt((xp(1) - xp(2))**2 + (yp(1) - yp(2))**2 + (zp(1) - zp(2))**2)
        write(TmpSTR,'(a, '//FMT_R8//')') 'Total Length of new CLN: ',TotalLength 
        call Msg(trim(TmpSTR))
        if(TotalLength < 0.0001) then
            call Msg('NOTE: Total Length of new CLN is less than 0.0001')
        else if(TotalLength < 1e-10) then   
            call HandleError(ERR_MATH, 'Total Length of new CLN is essentially zero', 'create_cln_from_two_points')
        endif
        
        dx=(xp(2) - xp(1))/nElements
        dy=(yp(2) - yp(1))/nElements
        dz=(zp(2) - zp(1))/nElements
        cx=xp(1)
        cy=yp(1)
        cz=zp(1)
        do i=1,nElements+1
            SEG_3D%nNodes=SEG_3D%nNodes+1
            if(SEG_3D%nNodes > nSizeInit) then
                nodeTMP(1:nSizeInit) = SEG_3D%node
                call move_alloc (nodeTMP, SEG_3D%node)
               
                nSizeInit=nSizeInit*2
	            allocate(nodeTMP(nSizeInit*2),stat=ialloc)
	            call AllocChk(ialloc,'nodeTMP arrays')
	            nodeTMP%x = -999.0d0
	            nodeTMP%y = -999.0d0
	            nodeTMP%z = -999.0d0

            endif
            SEG_3D%node(SEG_3D%nNodes)%x=cx
            SEG_3D%node(SEG_3D%nNodes)%y=cy
            SEG_3D%node(SEG_3D%nNodes)%z=cz
            cx=cx+dx
            cy=cy+dy
            cz=cz+dz
        end do
        
        ! Trim CLN xyz to final size
        nSizeInit=SEG_3D%nNodes
        deallocate(nodeTMP)
	    allocate(nodeTMP(nSizeInit*2),stat=ialloc)
	    call AllocChk(ialloc,'nodeTMP arrays')
	    nodeTMP%x = -999.0d0
	    nodeTMP%y = -999.0d0
	    nodeTMP%z = -999.0d0
        
        nodeTMP(1:nSizeInit) = SEG_3D%node
        call move_alloc (nodeTMP, SEG_3D%node)
        
        if(.not. allocated(SEG_3D%element)) then  
            SEG_3D%nElements=SEG_3D%nNodes-1
            allocate(SEG_3D%Element(SEG_3D%nElements), SEG_3D%idNode(SEG_3D%nNodesPerElement,SEG_3D%nElements), stat=ialloc)
            call AllocChk(ialloc,'Read_gbldr_slice 2d element arrays')
            SEG_3D%Element(:)%idZone = 0 ! automatic initialization
            SEG_3D%idNode(:,:) = 0 ! automatic initialization
            SEG_3D%element%iLayer = 0
            SEG_3D%element%x=0.0d0
            SEG_3D%element%y=0.0d0
            SEG_3D%element%z=0.0d0
            SEG_3D%element%Area=0.0d0
            SEG_3D%element%xyArea=0.0d0
            !SEG_3D%cell%Length=-999.0d0
            !SEG_3D%cell%LowestElevation=-999.0d0
            !SEG_3D%cell%SlopeAngle=-999.0d0
        else
            nSizeInit=SEG_3D%nElements
            SEG_3D%nElements=SEG_3D%nNodes-1
            call growInteger2dArray(SEG_3D%idNode,2,nSizeInit,SEG_3D%nElements)
            call growElementArray(SEG_3D%Element,nSizeInit,SEG_3D%nElements)
        end if

        ! generate line element incidences
        do i=nElementsInit+1,SEG_3D%nElements
            SEG_3D%element(i)%idZone=SEG_3D%nZones
            SEG_3D%idNode(1,i)=i
            SEG_3D%idNode(2,i)=i+1
            SEG_3D%element(i)%x=(SEG_3D%node(SEG_3D%idNode(2,i))%x + SEG_3D%node(SEG_3D%idNode(1,i))%x)/2.0d0
            SEG_3D%element(i)%y=(SEG_3D%node(SEG_3D%idNode(2,i))%y + SEG_3D%node(SEG_3D%idNode(1,i))%y)/2.0d0
            SEG_3D%element(i)%z=(SEG_3D%node(SEG_3D%idNode(2,i))%z + SEG_3D%node(SEG_3D%idNode(1,i))%z)/2.0d0
            !SEG_3D%cell(i)%Length=sqrt(       (SEG_3D%node(SEG_3D%idNode(2,i))%x -   SEG_3D%node(SEG_3D%idNode(1,i))%x)**2 + & 
            !                                        (SEG_3D%node(SEG_3D%idNode(2,i))%y -   SEG_3D%node(SEG_3D%idNode(1,i))%y)**2 + & 
            !                                        (SEG_3D%node(SEG_3D%idNode(2,i))%z -   SEG_3D%node(SEG_3D%idNode(1,i))%z)**2) 
            !SEG_3D%cell(i)%LowestElevation=min (SEG_3D%node(SEG_3D%idNode(2,i))%z,    SEG_3D%node(SEG_3D%idNode(1,i))%z)
            !SEG_3D%cell(i)%SlopeAngle=asin(abs (SEG_3D%node(SEG_3D%idNode(2,i))%z-    SEG_3D%node(SEG_3D%idNode(1,i))%z))* 180.0d0 * pi
        end do
                    
        !SEG_3D%IsDefined=.true.
    
        call Msg(' ')
        write(TmpSTR,'(a,i8)')    'Number of nodes         ',SEG_3D%nNodes
        call Msg(TmpSTR)
        write(TmpSTR,'(a,i8)')    'Number of elements      ',SEG_3D%nElements
        call Msg(TmpSTR)
        
        if(EnableTecplotOutput) then
            call MeshToTecplot(SEG_3D)
        endif




        continue 
    end subroutine GenerateSegmentsFromXYZEndpoints
    !----------------------------------------------------------------------
    subroutine GenerateUniformRectangles(FNumMut,U_RECT_2D)
        implicit none
        integer(i4) :: FNumMUT
        type(mesh) U_RECT_2D


        integer(i4) :: i, j, k
	    integer(i4) :: nbx, nby, nn2d, ne2d
        real(dp) :: xl, yl, delx, dely
        real(dp) :: xOffset, yOffset
        
        real(sp), allocatable :: xi(:)
        real(sp), allocatable :: yi(:)
        

        !     generate uniform rectangles
        if(NeedMeshName) then
            read(FNumMut,'(a80)') TmpSTR
            U_RECT_2D%Name=TmpSTR
            call Msg('Name: '//trim(U_RECT_2D%Name))
        else
            U_RECT_2D%Name='TMPLT'
        end if

        U_RECT_2D%nNodesPerElement=4
        U_RECT_2D%Element(:)%Typ='rectangle'
        U_RECT_2D%TecplotTyp='fequadrilateral'


        !     xl, yl are grid lengths in x- and y-directions
        call Msg(FileReadSTR//'MUT file')
        read(FNumMUT,*) xl, nbx, xOffset
        write(TMPStr,'(a,'//FMT_R8//',a)') 'Mesh length in X        ',xl,'     '//TRIM(UnitsOfLength)
        call Msg(TMPStr)
        write(TMPStr,'(a,i9)')      'Number of elements in X ',nbx
        call Msg(TMPStr)
        write(TMPStr,'(a,'//FMT_R8//',a)') 'X Offset                ',xOffset,'     '//TRIM(UnitsOfLength)
        call Msg(TMPStr)

        read(FNumMUT,*) yl, nby, yOffset
        write(TMPStr,'(a,'//FMT_R8//',a)') 'Mesh length in Y        ',yl,'     '//TRIM(UnitsOfLength)
        call Msg(TMPStr)
        write(TMPStr,'(a,i9)')      'Number of elements in Y ',nby
        call Msg(TMPStr)
        write(TMPStr,'(a,'//FMT_R8//',a)') 'Y Offset                ',yOffset,'     '//TRIM(UnitsOfLength)
        call Msg(TMPStr)


        nx=nbx+1
        ny=nby+1

        allocate(xi(nx),yi(ny),stat=ialloc)
        call AllocChk(ialloc,'Gen_u_rects xi,yi arrays')
        xi = 0.0d0 
        yi = 0.0d0 

        delx=xl/float(nx-1)
        dely=yl/float(ny-1)
        do i=1,nx
            xi(i)=float(i-1)*delx+xOffset
        end do
        do i=1,ny
            yi(i)=float(i-1)*dely+yOffset
        end do

        !     generate 2D slice first
        U_RECT_2D%nNodes=nx*ny
        allocate(U_RECT_2D%node(U_RECT_2D%nNodes),stat=ialloc)
        call AllocChk(ialloc,'U_RECT_2D%node array')
        U_RECT_2D%node%x = 0 ! automatic initialization
        U_RECT_2D%node%y = 0 ! automatic initialization
        U_RECT_2D%node%z = 0 ! automatic initialization
        
        U_RECT_2D%nElements=(nx-1)*(ny-1)
        allocate(U_RECT_2D%Element(U_RECT_2D%nElements), U_RECT_2D%idNode(U_RECT_2D%nNodesPerElement,U_RECT_2D%nElements), stat=ialloc)
        call AllocChk(ialloc,'U_RECT_2D%Element array')
        U_RECT_2D%Element%idZone = 0 ! automatic initialization
        U_RECT_2D%idNode = 0 ! automatic initialization
        U_RECT_2D%element%iLayer = 0
        U_RECT_2D%element%x=0.0d0
        U_RECT_2D%element%y=0.0d0
        U_RECT_2D%element%z=0.0d0
        U_RECT_2D%element%Area=0.0d0
        U_RECT_2D%element%xyArea=0.0d0
        
        !     generate 2D node coordinates
        nn2d=0
        do i=1,ny
            do j=1,nx
                nn2d=nn2d+1
                U_RECT_2D%node(nn2d)%x=xi(j)
                U_RECT_2D%node(nn2d)%y=yi(i)
            end do
        end do

        !     generate 2D rectangular element incidences
        ne2d=0
        do i=1,ny-1
            k=1+(i-1)*nx
            do j=1,nx-1
                ne2d=ne2d+1
                U_RECT_2D%idNode(1,ne2d)=k
                U_RECT_2D%idNode(2,ne2d)=k+1
                U_RECT_2D%idNode(3,ne2d)=k+nx+1
                U_RECT_2D%idNode(4,ne2d)=k+nx
                U_RECT_2D%element(ne2d)%idZone = 1
                U_RECT_2D%element(ne2d)%iLayer = 1
                k=k+1
            end do
        end do

        do i=1,U_RECT_2D%nElements
            U_RECT_2D%element(i)%xyArea=  (U_RECT_2D%node(U_RECT_2D%idNode(2,i))%x - U_RECT_2D%node(U_RECT_2D%idNode(1,i))%x) * &
                                      (U_RECT_2D%node(U_RECT_2D%idNode(3,i))%y - U_RECT_2D%node(U_RECT_2D%idNode(1,i))%y)
            U_RECT_2D%element(i)%x=(U_RECT_2D%node(U_RECT_2D%idNode(2,i))%x + U_RECT_2D%node(U_RECT_2D%idNode(1,i))%x)/2.0d0
            U_RECT_2D%element(i)%y=(U_RECT_2D%node(U_RECT_2D%idNode(3,i))%y + U_RECT_2D%node(U_RECT_2D%idNode(1,i))%y)/2.0d0
            
            U_RECT_2D%element(i)%SideLength(1)=abs(U_RECT_2D%node(U_RECT_2D%idNode(2,i))%x - U_RECT_2D%node(U_RECT_2D%idNode(1,i))%x)
            U_RECT_2D%element(i)%SideLength(2)=abs(U_RECT_2D%node(U_RECT_2D%idNode(3,i))%y - U_RECT_2D%node(U_RECT_2D%idNode(2,i))%y)
            U_RECT_2D%element(i)%SideLength(3)=abs(U_RECT_2D%node(U_RECT_2D%idNode(4,i))%x - U_RECT_2D%node(U_RECT_2D%idNode(3,i))%x)
            U_RECT_2D%element(i)%SideLength(4)=abs(U_RECT_2D%node(U_RECT_2D%idNode(1,i))%y - U_RECT_2D%node(U_RECT_2D%idNode(4,i))%y)


        end do
                    
        U_RECT_2D%nZones=1
        U_RECT_2D%Element%idZone = 1 ! automatic initialization
        allocate(U_RECT_2D%Zone(U_RECT_2D%nZones),stat=ialloc)
        call AllocChk(ialloc,'U_RECT_2D%Zone array')

        U_RECT_2D%Element%is=0
        
 
        write(TmpSTR,'(a,i8)')    'Total number of nodes         ',U_RECT_2D%nNodes
        call Msg(TmpSTR)
        write(TmpSTR,'(a,i8)')    'Total number of elements      ',U_RECT_2D%nElements
        call Msg(TmpSTR)
        
        if(EnableTecplotOutput) then
            call MeshToTecplot(U_RECT_2D)
        endif

        return
    end subroutine GenerateUniformRectangles
    !----------------------------------------------------------------------
    subroutine GenerateVariableRectangles(FNum,TMPLT)
        implicit none
        integer(i4) :: FNum
        type(mesh) TMPLT


        integer(i4) :: i
        real(sp), allocatable :: xi(:)
        real(sp), allocatable :: yi(:)
        real(dp), allocatable :: xd(:)
        real(dp), allocatable :: yd(:)

        !     xl, yl are grid lengths in x- and y-directions
        read(FNum,*) nx
        write(TMPStr,'(a,i9)')      'Number of X-coordinates ',nx
        call Msg(TMPStr)
        allocate(xi(nx),stat=ialloc)
        call AllocChk(ialloc,'Gen_v_rects xi array')
        xi = 0.0d0
        read(FNum,*) (xi(i),i=1,nx)

        read(FNum,*) ny
        write(TMPStr,'(a,i9)')      'Number of Y-coordinates ',ny
        call Msg(TMPStr)
        allocate(yi(ny),stat=ialloc)
        call AllocChk(ialloc,'Gen_v_rects yi array')
        yi = 0.0d0
        read(FNum,*) (yi(i),i=1,ny)

        allocate(xd(nx), yd(ny), stat=ialloc)
        call AllocChk(ialloc,'Gen_v_rects xd,yd arrays')
        do i=1,nx
            xd(i)=xi(i)
        end do
        do i=1,ny
            yd(i)=yi(i)
        end do
        call AssembleRectangleMesh(TMPLT, xd, yd, nx, ny)

        return
    end subroutine GenerateVariableRectangles
    !----------------------------------------------------------------------
    subroutine AssembleRectangleMesh(TMPLT, xi, yi, nxi, nyi)
        ! Row-major nodes and zone-1 quads shared by the rectangle generators.
        ! X and Y are used in the order given. A positive element area needs both axes increasing.
        implicit none
        type(mesh), intent(inout) :: TMPLT
        integer(i4), intent(in) :: nxi, nyi
        real(dp), intent(in) :: xi(nxi)
        real(dp), intent(in) :: yi(nyi)

        integer(i4) :: i, j, k, nn2d, ne2d

        TMPLT%name='TMPLT'
        TMPLT%nNodesPerElement=4
        TMPLT%TecplotTyp='fequadrilateral'

        TMPLT%nNodes=nxi*nyi
        allocate(TMPLT%node(TMPLT%nNodes),stat=ialloc)
        call AllocChk(ialloc,'rectangle template node array')
        TMPLT%node(:)%x = 0
        TMPLT%node(:)%y = 0
        TMPLT%node(:)%z = 0

        TMPLT%nElements=(nxi-1)*(nyi-1)
        allocate(TMPLT%Element(TMPLT%nElements), TMPLT%idNode(TMPLT%nNodesPerElement,TMPLT%nElements), stat=ialloc)
        call AllocChk(ialloc,'rectangle template element array')
        TMPLT%Element(:)%idZone = 0
        TMPLT%idNode(:,:) = 0
        TMPLT%element%iLayer = 0
        TMPLT%element%x=0.0d0
        TMPLT%element%y=0.0d0
        TMPLT%element%z=0.0d0
        TMPLT%element%Area=0.0d0
        TMPLT%element%xyArea=0.0d0

        nn2d=0
        do i=1,nyi
            do j=1,nxi
                nn2d=nn2d+1
                TMPLT%node(nn2d)%x=xi(j)
                TMPLT%node(nn2d)%y=yi(i)
            end do
        end do

        ne2d=0
        do i=1,nyi-1
            k=1+(i-1)*nxi
            do j=1,nxi-1
                ne2d=ne2d+1
                TMPLT%idNode(1,ne2d)=k
                TMPLT%idNode(2,ne2d)=k+1
                TMPLT%idNode(3,ne2d)=k+nxi+1
                TMPLT%idNode(4,ne2d)=k+nxi
                TMPLT%element(ne2d)%idZone = 1
                TMPLT%element(ne2d)%iLayer = 1
                k=k+1
            end do
        end do

        do i=1,TMPLT%nElements
            TMPLT%element(i)%xyArea=  (TMPLT%node(TMPLT%idNode(2,i))%x - TMPLT%node(TMPLT%idNode(1,i))%x) * &
                                      (TMPLT%node(TMPLT%idNode(3,i))%y - TMPLT%node(TMPLT%idNode(1,i))%y)
            TMPLT%element(i)%x=(TMPLT%node(TMPLT%idNode(2,i))%x + TMPLT%node(TMPLT%idNode(1,i))%x)/2.0d0
            TMPLT%element(i)%y=(TMPLT%node(TMPLT%idNode(3,i))%y + TMPLT%node(TMPLT%idNode(1,i))%y)/2.0d0

            TMPLT%element(i)%SideLength(1)=abs(TMPLT%node(TMPLT%idNode(2,i))%x - TMPLT%node(TMPLT%idNode(1,i))%x)
            TMPLT%element(i)%SideLength(2)=abs(TMPLT%node(TMPLT%idNode(3,i))%y - TMPLT%node(TMPLT%idNode(2,i))%y)
            TMPLT%element(i)%SideLength(3)=abs(TMPLT%node(TMPLT%idNode(4,i))%x - TMPLT%node(TMPLT%idNode(3,i))%x)
            TMPLT%element(i)%SideLength(4)=abs(TMPLT%node(TMPLT%idNode(1,i))%y - TMPLT%node(TMPLT%idNode(4,i))%y)
        end do

        TMPLT%nZones=1
        TMPLT%Element%idZone = 1
        allocate(TMPLT%Zone(TMPLT%nZones),stat=ialloc)
        call AllocChk(ialloc,'TMPLT%Zone array')
        TMPLT%Element%is=0

        call Msg(' ')
        write(TmpSTR,'(a,i8)')    'Number of nodes         ',TMPLT%nNodes
        call Msg(TmpSTR)
        write(TmpSTR,'(a,i8)')    'Number of elements      ',TMPLT%nElements
        call Msg(TmpSTR)
    end subroutine AssembleRectangleMesh
    !----------------------------------------------------------------------
    subroutine GenerateRectanglesInteractive(FNum,TMPLT)
        ! Graded axis-aligned quads. Extents and each grade contribute stations.
        ! Stations are sorted and merged, then filled like generate variable rectangles.
        implicit none
        integer(i4), intent(in) :: FNum
        type(mesh), intent(inout) :: TMPLT

        character(MAX_STR) :: line
        character(MAX_STR) :: word
        character(MAX_INST) :: extents_cmd = 'extents'
        character(MAX_INST) :: xgrade_cmd = 'xgrade'
        character(MAX_INST) :: ygrade_cmd = 'ygrade'
        integer(i4) :: nxi, nyi, i
        real(dp) :: xmin, xmax, ymin, ymax
        real(dp) :: x1, x2, dxstart, xfac, dxmax
        real(dp), allocatable :: xd(:)
        real(dp), allocatable :: yd(:)
        logical :: saw_extents

        nxi=0
        nyi=0
        saw_extents=.false.

        read_grades: do
            read(FNum,'(a)',iostat=status) line
            if(status /= 0) then
                call HandleError(ERR_INVALID_INPUT, &
                    'generate rectangles interactive ended before an end line', &
                    'GenerateRectanglesInteractive')
            end if
            call LwrCse(line)
            word=FirstToken(line)
            if(len_trim(word) == 0) cycle
            if(word(1:1) == '!') cycle
            if(word == 'end') exit read_grades

            if(word == extents_cmd) then
                read(FNum,*,iostat=status) xmin, xmax
                if(status /= 0) then
                    call HandleError(ERR_INVALID_INPUT, &
                        'extents expects xmin, xmax on the next line', &
                        'GenerateRectanglesInteractive')
                end if
                read(FNum,*,iostat=status) ymin, ymax
                if(status /= 0) then
                    call HandleError(ERR_INVALID_INPUT, &
                        'extents expects ymin, ymax on the second line', &
                        'GenerateRectanglesInteractive')
                end if
                call AppendStation(xd, nxi, xmin)
                call AppendStation(xd, nxi, xmax)
                call AppendStation(yd, nyi, ymin)
                call AppendStation(yd, nyi, ymax)
                saw_extents=.true.
                write(TmpSTR,'(a,'//FMT_R8//',a,'//FMT_R8//')') 'X extents ',xmin,' to ',xmax
                call Msg(TmpSTR)
                write(TmpSTR,'(a,'//FMT_R8//',a,'//FMT_R8//')') 'Y extents ',ymin,' to ',ymax
                call Msg(TmpSTR)
            else if(word == xgrade_cmd) then
                read(FNum,*,iostat=status) x1, x2, dxstart, xfac, dxmax
                if(status /= 0) then
                    call HandleError(ERR_INVALID_INPUT, &
                        'xgrade expects from, to, start size, stretch, max size', &
                        'GenerateRectanglesInteractive')
                end if
                call GradeStations(xd, nxi, x1, x2, dxstart, xfac, dxmax, 'X')
            else if(word == ygrade_cmd) then
                read(FNum,*,iostat=status) x1, x2, dxstart, xfac, dxmax
                if(status /= 0) then
                    call HandleError(ERR_INVALID_INPUT, &
                        'ygrade expects from, to, start size, stretch, max size', &
                        'GenerateRectanglesInteractive')
                end if
                call GradeStations(yd, nyi, x1, x2, dxstart, xfac, dxmax, 'Y')
            else
                call HandleError(ERR_INVALID_INPUT, &
                    'Unrecognized instruction '//trim(word), &
                    'GenerateRectanglesInteractive')
            end if
        end do read_grades

        if(.not. saw_extents) then
            call HandleError(ERR_INVALID_INPUT, &
                'generate rectangles interactive requires extents', &
                'GenerateRectanglesInteractive')
        end if

        call SortAscending(xd, nxi)
        call CompactStations(xd, nxi)
        call SortAscending(yd, nyi)
        call CompactStations(yd, nyi)

        if(nxi < 2) then
            call HandleError(ERR_INVALID_INPUT, &
                'X needs at least two coordinates more than 0.0001 apart', &
                'GenerateRectanglesInteractive')
        end if
        if(nyi < 2) then
            call HandleError(ERR_INVALID_INPUT, &
                'Y needs at least two coordinates more than 0.0001 apart', &
                'GenerateRectanglesInteractive')
        end if
        do i=2,nxi
            if(xd(i) <= xd(i-1)) then
                call HandleError(ERR_INVALID_INPUT, &
                    'X coordinates must be strictly increasing', &
                    'GenerateRectanglesInteractive')
            end if
        end do
        do i=2,nyi
            if(yd(i) <= yd(i-1)) then
                call HandleError(ERR_INVALID_INPUT, &
                    'Y coordinates must be strictly increasing', &
                    'GenerateRectanglesInteractive')
            end if
        end do

        write(TmpSTR,'(a,i9)') 'Number of X-coordinates ',nxi
        call Msg(TmpSTR)
        write(TmpSTR,'(a,i9)') 'Number of Y-coordinates ',nyi
        call Msg(TmpSTR)
        call AssembleRectangleMesh(TMPLT, xd, yd, nxi, nyi)

    contains

        function FirstToken(text) result(token)
            implicit none
            character(*), intent(in) :: text
            character(MAX_STR) :: token
            integer(i4) :: n, cut, first
            token=adjustl(text)
            n=len_trim(token)
            if(n == 0) return
            first=1
            do while (first <= n)
                if(token(first:first) /= ' ' .and. token(first:first) /= achar(9)) exit
                first=first+1
            end do
            if(first > n) then
                token=''
                return
            end if
            cut=n+1
            do n=first,len_trim(token)
                if(token(n:n) == ' ' .or. token(n:n) == achar(9)) then
                    cut=n
                    exit
                end if
            end do
            token=token(first:cut-1)
        end function FirstToken

        subroutine AppendStation(axis, n, value)
            implicit none
            real(dp), allocatable, intent(inout) :: axis(:)
            integer(i4), intent(inout) :: n
            real(dp), intent(in) :: value
            integer(i4) :: ncap
            if(.not. allocated(axis)) then
                allocate(axis(16),stat=ialloc)
                call AllocChk(ialloc,'grade coordinate array')
            end if
            if(n >= size(axis)) then
                ncap=size(axis)
                call GrowDRealArray(axis, ncap, ncap*2)
            end if
            n=n+1
            axis(n)=value
        end subroutine AppendStation

        subroutine GradeStations(axis, n, x1, x2, dxstart, xfac, dxmax, axis_name)
            ! Walk from x1 toward x2. The first step is the start size.
            ! Later steps multiply by the stretch factor and are capped at the max size.
            ! A station is kept only while it has not reached or passed x2.
            implicit none
            real(dp), allocatable, intent(inout) :: axis(:)
            integer(i4), intent(inout) :: n
            real(dp), intent(in) :: x1, x2, dxstart, xfac, dxmax
            character(*), intent(in) :: axis_name
            real(dp) :: dx, dxcap, xcur
            integer(i4) :: nstep
            logical :: reverse, reached

            if(dxstart == 0.0_dp) then
                call HandleError(ERR_INVALID_INPUT, &
                    trim(axis_name)//' grade start size must not be zero', &
                    'GenerateRectanglesInteractive')
            end if
            if(xfac <= 0.0_dp) then
                call HandleError(ERR_INVALID_INPUT, &
                    trim(axis_name)//' grade stretch factor must be positive', &
                    'GenerateRectanglesInteractive')
            end if
            if(dxmax <= 0.0_dp) then
                call HandleError(ERR_INVALID_INPUT, &
                    trim(axis_name)//' grade max size must be positive', &
                    'GenerateRectanglesInteractive')
            end if

            call AppendStation(axis, n, x1)
            call AppendStation(axis, n, x2)
            if(x1 == x2) return

            reverse = x1 > x2
            if(reverse) then
                dx=-abs(dxstart)
                dxcap=-abs(dxmax)
            else
                dx=abs(dxstart)
                dxcap=abs(dxmax)
            end if

            write(TmpSTR,'(a,a,'//FMT_R8//',a,'//FMT_R8//')') trim(axis_name),' grade ',x1,' to ',x2
            call Msg(TmpSTR)

            xcur=x1
            reached=.false.
            do nstep=1,10000000
                xcur=xcur+dx
                if(reverse) then
                    if(.not. (xcur > x2)) then
                        reached=.true.
                        exit
                    end if
                else
                    if(.not. (xcur < x2)) then
                        reached=.true.
                        exit
                    end if
                end if
                call AppendStation(axis, n, xcur)
                if(reverse) then
                    dx=max(dx*xfac, dxcap)
                else
                    dx=min(dx*xfac, dxcap)
                end if
                if(dx == 0.0_dp) then
                    call HandleError(ERR_INVALID_INPUT, &
                        trim(axis_name)//' grade step became zero', &
                        'GenerateRectanglesInteractive')
                end if
            end do
            if(.not. reached) then
                call HandleError(ERR_INVALID_INPUT, &
                    trim(axis_name)//' grade did not reach the end station', &
                    'GenerateRectanglesInteractive')
            end if
        end subroutine GradeStations

        subroutine SortAscending(axis, n)
            implicit none
            real(dp), intent(inout) :: axis(:)
            integer(i4), intent(in) :: n
            integer(i4) :: i, j
            real(dp) :: key
            do i=2,n
                key=axis(i)
                j=i-1
                do while (j >= 1)
                    if(axis(j) <= key) exit
                    axis(j+1)=axis(j)
                    j=j-1
                end do
                axis(j+1)=key
            end do
        end subroutine SortAscending

        subroutine CompactStations(axis, n)
            ! Drop a station closer than MinSeparationDistance to the one already kept.
            implicit none
            real(dp), intent(inout) :: axis(:)
            integer(i4), intent(inout) :: n
            integer(i4) :: i, nkeep
            real(dp) :: tol
            tol=real(MinSeparationDistance, dp)
            if(n < 1) return
            nkeep=1
            do i=2,n
                if(axis(i) - axis(nkeep) < tol) cycle
                nkeep=nkeep+1
                axis(nkeep)=axis(i)
            end do
            n=nkeep
        end subroutine CompactStations

    end subroutine GenerateRectanglesInteractive


    !----------------------------------------------------------------------
    subroutine new_layer(FNumMUT,TMPLT,zone_by_template)
        implicit none

        character(MAX_INST) :: instruction
        character(MAX_INST) :: layer_name_cmd				    =   'layer name'
        character(MAX_INST) :: minimum_layer_thickness_cmd    =   'minimum layer thickness'
        character(MAX_INST) :: offset_base_cmd			    =   'offset base'
        character(MAX_INST) :: uniform_sublayers_cmd		    =   'uniform sublayering'
        character(MAX_INST) :: proportional_sublayers_cmd	    =   'proportional sublayering'
        character(MAX_INST) :: constant_elevation_cmd		    =   'elevation constant'
        character(MAX_INST) :: gb_file_elevation_cmd		    =   'elevation from gb file'
        character(MAX_INST) :: list_file_elevation_cmd		=   'elevation from list file'
        character(MAX_INST) :: xz_pairs_elevation_cmd			=   'elevation from xz pairs'
        !character(MAX_INST) :: gms_file_elevation_cmd		    =   'elevation from gms file'
        !character(MAX_INST) :: raster_file_elevation_cmd		=   'elevation from raster file'
        character(MAX_INST) :: bilinear_function_elevation_cmd=   'elevation from bilinear function in xy'
        !character(MAX_INST) :: sine_function_elevation_cmd	=   'elevation from sine function in xy'
        !character(MAX_INST) :: cosine_function_elevation_cmd	=   'elevation from cosine function in xy'
        
        integer(i4) :: FNumMUT
        type (mesh)  TMPLT
        

        integer(i4) :: j,k
        logical :: zone_by_template
        character(120) :: basefile

        real(dp), allocatable :: sub_thick(:)
        !real(dp) :: zelev
        real(dp) :: z_added
        !real(dp) :: zelev_proportional
        real(dp) :: sub_thick_frac
	    real(dp) :: tot_thick
        real(dp) :: base_offset

	    integer(i4) :: node_fixed
	    integer(i4) :: node3d
	    integer(i4) :: nel3d

        logical :: minimum_layer_thickness
        logical :: offset_base
	    logical :: proportional_sublayering

	    integer(i4) :: nz_temp=0	

        nlayers=nlayers+1

	    proportional_sublayering=.false.
	    minimum_layer_thickness = .false.
	    offset_base = .false.
	    base_offset=0.0
	    nsublayer(nlayers)=1  ! default - no sublayering

        write(layer_name(nlayers),'(a,i5)') 'Layer ',nlayers ! default name


        read_layer_instructions: do
            read(FNumMUT,'(a)',iostat=status) instruction
            if(status /= 0) exit

            call LwrCse(instruction)
            
            if(index(instruction,'end') /=0) then
                call Msg('end new layer')
                exit read_layer_instructions
            else
                call Msg(instruction)
            end if

            if(index(instruction,layer_name_cmd) /=0) then
                read(FNumMUT,'(a)') layer_name(nlayers)
                call Msg(layer_name(nlayers))

            elseif(index(instruction,minimum_layer_thickness_cmd) /=0) then
			    minimum_layer_thickness = .true.
			    read(FNumMUT,*) z_added
			    write(TmpSTR,'('//FMT_R8//',a)') z_added,'     '//TRIM(UnitsOfLength)
			    call Msg('Enforce minimum layer thickness of '//trim(TmpSTR))

            elseif(index(instruction,offset_base_cmd) /=0) then
			    offset_base = .true.
			    read(FNumMUT,*) base_offset
			    write(TmpSTR,'('//FMT_R8//',a)') base_offset,'     '//TRIM(UnitsOfLength)
			    call Msg('Offset layer base by '//trim(TmpSTR))

            elseif(index(instruction,uniform_sublayers_cmd) /=0) then
			    read(FNumMUT,*) nsublayer(nlayers)
			    nz_temp = nz_temp + nsublayer(nlayers) 		
			    !call user_size_check(nz_temp,user_nz,user_nz_str)
			    write(TmpSTR,'(i4)') nsublayer(nlayers)
			    call Msg('Number of uniform sublayers '//trim(TmpSTR))

            elseif(index(instruction,proportional_sublayers_cmd) /=0) then
			    proportional_sublayering=.true.
			    read(FNumMUT,*) nsublayer(nlayers)
			    nz_temp = nz_temp + nsublayer(nlayers) 		
			    !call user_size_check(nz_temp,user_nz,user_nz_str)
			    write(TmpSTR,'(i4)') nsublayer(nlayers)
			    call Msg('Number of proportional sublayers '//trim(TmpSTR))

                allocate(sub_thick(nsublayer(nlayers)),stat=ialloc)
                call AllocChk(ialloc,'new_layer proportional sublayering array')
                sub_thick(: )= 0.0d0
                tot_thick=0.0
                do j=1,nsublayer(nlayers)
                    read(FNumMUT,*) sub_thick(j)
                    tot_thick=tot_thick+sub_thick(j)
                end do
                call Msg(' Sub#   Thickness       Fraction')

                do j=1,nsublayer(nlayers)
                    sub_thick(j)=sub_thick(j)/tot_thick
			        write(TmpSTR,'(i4,2('//FMT_R8//'))') j,sub_thick(j)*tot_thick,sub_thick(j)
                    call Msg(trim(TmpSTR))
                end do

            elseif(index(instruction,constant_elevation_cmd) /=0) then
			    read(FNumMUT,*) base_elev(1)
			    write(TmpSTR,'('//FMT_R8//',a)') base_elev(1),'     '//TRIM(UnitsOfLength)
                call Msg('Layer base elevation '//TRIM(TmpSTR))
			    do j=2,TMPLT%nNodes
				    base_elev(j)=base_elev(1)
			    end do


            elseif(index(instruction,gb_file_elevation_cmd) /=0) then
			    read(FNumMUT,'(a)') basefile
			    call Msg('Base elevation from '//trim(basefile))
                call Msg('Assumed units of length are '//TRIM(UnitsOfLength))
                call read_gb_nprop(basefile,base_elev,TMPLT%nNodes)

            elseif(index(instruction,list_file_elevation_cmd) /=0) then
			    read(FNumMUT,'(a)') basefile
			    call Msg('Base elevation from '//trim(basefile))
                call Msg('Assumed units of length are '//TRIM(UnitsOfLength))
                call list_file_elevation(basefile,base_elev,TMPLT%nNodes)
                
                

            elseif(index(instruction,xz_pairs_elevation_cmd) /=0) then
                call xz_pairs_elevation(FNumMUT,base_elev,TMPLT)
            
       !     elseif(index(instruction,raster_file_elevation_cmd) /=0) then
			    !read(FNumMUT,'(a)') topfile
			    !write(ieco,*) 'Layer top elevation from gb file  ',topfile
       !         call read_raster_to_mesh_elev(topfile,top_elev)
       !     
            elseif(index(instruction,bilinear_function_elevation_cmd) /=0) then
                call bilinear_function_in_xy(FNumMUT,base_elev,TMPLT)
       !     
       !     elseif(index(instruction,sine_function_elevation_cmd) /=0) then
       !         call sine_function_in_xy(x2d,y2d,top_elev,nn2d,FNumMUT,ieco)
       !     
       !     elseif(index(instruction,cosine_function_elevation_cmd) /=0) then
       !         call cosine_function_in_xy(x2d,y2d,top_elev,nn2d,FNumMUT,ieco)
       !     

            else
			    call HandleError(ERR_INVALID_INPUT, 'Unrecognized instruction: new layer', 'read_layer_instructions')
            end if

        end do read_layer_instructions

	    if(offset_base) then
            do j=1,TMPLT%nNodes
                base_elev(j)=base_elev(j)+base_offset
		    end do

	    end if

	    sub_thick_frac=0.0
        do k=1,nsublayer(nlayers)
            if(proportional_sublayering) sub_thick_frac=sub_thick_frac+sub_thick(k)

           !         new nodes
            node_fixed=0
            do j=1,TMPLT%nNodes
                if(base_elev(j) >= top_elev(j)) then
                    !rt-jun01
                    if(.not. minimum_layer_thickness) then
                        write(ieco,*) ' Error: Base of layer ',nlayers,' >= top'
                        write(ieco,*) ' At x: ',TMPLT%node(j)%x,' y: ',TMPLT%node(j)%y
                        write(ieco,*) ' Base elev= ', base_elev(j),' top elev= ',top_elev(j)

                        write(*,*) ' Error: Base of layer ',nlayers,' >= top'
                        write(*,*) ' At x: ',TMPLT%node(j)%x,' y: ',TMPLT%node(j)%y
                        write(*,*) ' Base elev= ', base_elev(j),' top elev= ',top_elev(j)
                        call HandleError(ERR_LOGIC, 'Base elevation > top. See above.', 'read_layer_instructions')
                    else
                        base_elev(j) = top_elev(j) - z_added
                        node_fixed = node_fixed + 1
                    end if
                else if(minimum_layer_thickness .and. ((top_elev(j) - base_elev(j)) < z_added)) then
                    base_elev(j) = top_elev(j) - z_added
                    node_fixed = node_fixed + 1
                end if
                node3d=nsheet*TMPLT%nNodes+j
                x(node3d)=TMPLT%node(j)%x
                y(node3d)=TMPLT%node(j)%y
                if(proportional_sublayering) then
                    z(node3d)=zelev_proportional(top_elev(j),base_elev(j),sub_thick_frac,1.0d0)
                else
                    z(node3d)=zelev(top_elev(j),base_elev(j),k,nsublayer(nlayers))
                end if
            end do

            !         new elements
            do j=1,TMPLT%nElements
                nel3d=(nsheet-1)*TMPLT%nElements+j
                ilyr(nel3d)=nsheet
                if(nln==6) then ! prisms from triangles
                    in(1,nel3d)=TMPLT%idNode(1,j)+nsheet*TMPLT%nNodes
                    in(2,nel3d)=TMPLT%idNode(2,j)+nsheet*TMPLT%nNodes
                    in(3,nel3d)=TMPLT%idNode(3,j)+nsheet*TMPLT%nNodes
                    in(4,nel3d)=TMPLT%idNode(1,j)+(nsheet-1)*TMPLT%nNodes
                    in(5,nel3d)=TMPLT%idNode(2,j)+(nsheet-1)*TMPLT%nNodes
                    in(6,nel3d)=TMPLT%idNode(3,j)+(nsheet-1)*TMPLT%nNodes
                    if(zone_by_template) then
                        iprp(nel3d)=TMPLT%element(j)%idZone
                    else
                        iprp(nel3d)=nlayers
                    end if
                else ! blocks from rectangles, not currently supported
                    in(1,nel3d)=TMPLT%idNode(1,j)+nsheet*TMPLT%nNodes
                    in(2,nel3d)=TMPLT%idNode(2,j)+nsheet*TMPLT%nNodes
                    in(3,nel3d)=TMPLT%idNode(3,j)+nsheet*TMPLT%nNodes
                    in(4,nel3d)=TMPLT%idNode(4,j)+nsheet*TMPLT%nNodes
				    in(5,nel3d)=TMPLT%idNode(1,j)+(nsheet-1)*TMPLT%nNodes
                    in(6,nel3d)=TMPLT%idNode(2,j)+(nsheet-1)*TMPLT%nNodes
                    in(7,nel3d)=TMPLT%idNode(3,j)+(nsheet-1)*TMPLT%nNodes
                    in(8,nel3d)=TMPLT%idNode(4,j)+(nsheet-1)*TMPLT%nNodes
        
                    if(zone_by_template) then
                        iprp(nel3d)=TMPLT%element(j)%idZone
                    else
                        iprp(nel3d)=nlayers
                    end if
    
                end if
            end do


            zi(nsheet)=z((nsheet-1)*TMPLT%nNodes+1)
            nsheet=nsheet+1
            !call user_size_check(nsheet+1,user_nz,user_nz_str)
        end do

        if(minimum_layer_thickness) then
            write(ieco,*) ' Number of nodes for layer ',nlayers
            write(ieco,*) '  that have had their base elevation modified'
            write(ieco,*) ' by subtracting ',z_added,' is equal to',node_fixed
        end if

	    ! initialize base elevation for (potential) next layer
        do j=1,TMPLT%nNodes
            top_elev(j)=base_elev(j)
        end do

        if(allocated(sub_thick)) deallocate(sub_thick)
        

    end subroutine new_layer

    
    !----------------------------------------------------------------------
    subroutine read_gb_nprop(fname,nprop,maxnnp)
        implicit none

        integer(i4) :: i
        integer(i4) :: maxnnp

        character*(*) fname
        character*11 file_type
        real(dp) :: nprop(maxnnp)
        real*4 :: nprop_gb(maxnnp)
	    character(80) :: dtitle

        inquire(file=fname,exist=FileExists,form=file_type)
        if(.not. FileExists) then
            call HandleError(ERR_FILE_IO, 'File not found: '//trim(fname), 'list_file_elevation')
        end if


	    call getunit(itmp)
        open(itmp,file=fname,status='unknown',form='unformatted')

	    read(itmp) dtitle
	    read(itmp) (nprop_gb(i),i=1,maxnnp)
	    nprop(:) =nprop_gb(:)

	    call freeunit(itmp)

    end subroutine read_gb_nprop
    !----------------------------------------------------------------------
    subroutine top_elevation(FNumMUT,TMPLT)
        implicit none
        character(MAX_INST) :: instruction

        character(MAX_INST) :: offset_top_cmd				    =   'offset top'
        character(MAX_INST) :: constant_elevation_cmd		    =   'elevation constant'
        character(MAX_INST) :: gb_file_elevation_cmd		    =   'elevation from gb file'
        character(MAX_INST) :: list_file_elevation_cmd		    =   'elevation from list file'
        character(MAX_INST) :: xz_pairs_elevation_cmd			=   'elevation from xz pairs'
       
        !character(MAX_INST) :: gms_file_elevation_cmd		=   'elevation from gms file'
        !character(MAX_INST) :: raster_file_elevation_cmd		=   'elevation from raster file'
        character(MAX_INST) :: bilinear_function_elevation_cmd=   'elevation from bilinear function in xy'
        !character(MAX_INST) :: sine_function_elevation_cmd	=   'elevation from sine function in xy'
        !character(MAX_INST) :: cosine_function_elevation_cmd	=   'elevation from cosine function in xy'
        
        integer(i4) :: FNumMUT
        type (mesh) TMPLT
        
  !      integer(i4) :: FnumTop
		!character(MAX_STR) :: FNameTop


        integer(i4) :: j
        character(120) :: topfile
        real(dp) :: top_offset
        logical :: offset_top

	    offset_top = .false.
	    top_offset=0.0

	    ! Change default behaviours and top elevation
        read_top: do
            read(FNumMUT,'(a)',iostat=status) instruction
            if(status /= 0) exit

            call LwrCse(instruction)
            if(index(instruction, 'end') /=0) then
                call Msg('end top elevation')
                exit read_top
            else
                call LwrCse(instruction)
                call Msg(instruction)
            end if    

            if(index(instruction,constant_elevation_cmd) /=0) then
                read(FNumMUT,*) top_elev(1)
                write(TmpSTR,'(2('//FMT_R8//'),a)') top_elev(1),'     '//UnitsOfLength
                call Msg(trim(TmpSTR))
                do j=2,TMPLT%nNodes
	                top_elev(j)=top_elev(1)
                end do

            elseif(index(instruction, offset_top_cmd) /=0) then
                offset_top = .true.
                read(FNumMUT,*) top_offset
			    write(TmpSTR,'(2('//FMT_R8//'))') top_offset
                call Msg(trim(TmpSTR))

            elseif(index(instruction, gb_file_elevation_cmd) /=0) then
			    read(FNumMUT,'(a)') topfile
			    call Msg('Top elevation from '//trim(topfile))
                call Msg('Assumed units of length are '//TRIM(UnitsOfLength))
                call read_gb_nprop(topfile,top_elev,TMPLT%nNodes)

            elseif(index(instruction,list_file_elevation_cmd) /=0) then
			    read(FNumMUT,'(a)') topfile
			    call Msg('Top elevation from '//trim(topfile))
                call Msg('Assumed units of length are '//TRIM(UnitsOfLength))
                call list_file_elevation(topfile,top_elev,TMPLT%nNodes)
                
            elseif(index(instruction, xz_pairs_elevation_cmd) /=0) then
                call xz_pairs_elevation(FNumMUT,top_elev,TMPLT)
            
       !     elseif(instruction .eq. raster_file_elevation_cmd) /=0) then
			    !read(FNumMUT,'(a)') topfile
			    !write(ieco,*) 'System top from file ',topfile
       !         call read_raster_to_mesh_elev(topfile,top_elev)

            elseif(index(instruction, bilinear_function_elevation_cmd) /=0) then
                call bilinear_function_in_xy(FNumMUT,top_elev,TMPLT)
       !
       !     elseif(index(instruction, sine_function_elevation_cmd) /=0) then
       !         call sine_function_in_xy(x2d,y2d,top_elev,nn2d,FNumMUT,ieco)
       !
       !     elseif(index(instruction, cosine_function_elevation_cmd) /=0) then
       !         call cosine_function_in_xy(x2d,y2d,top_elev,nn2d,FNumMUT,ieco)


            else
			    call HandleError(ERR_INVALID_INPUT, 'Unrecognized instruction: top elevation', 'read_top')
            end if

        end do read_top
    
	    if(offset_top) then
            do j=1,TMPLT%nNodes
                top_elev(j)=top_elev(j)+top_offset
		    end do

	    end if
    end subroutine top_elevation
    
    !----------------------------------------------------------------------
    subroutine xyzFromList(FNum,xi,yi,zi,nPoints)
        implicit none
        integer(i4) :: FNum
        
        integer(i4) :: nSizeInit=2
        real(sp), allocatable :: xi(:), yi(:), zi(:)  ! xyz coordinate list defining CLN to be read
        real(sp), allocatable :: xiTMP(:), yiTMP(:), ziTMP(:)  ! temporary xyz arrays
        integer(i4) :: nPoints  ! number of points in list

        character(256) :: instruction

	    allocate(xi(nSizeInit),yi(nSizeInit),zi(nSizeInit),stat=ialloc)
	    call AllocChk(ialloc,'xyz points arrays')
	    xi(:) = -999.0d0
	    yi(:) = -999.0d0
	    zi(:) = -999.0d0
	    allocate(xiTMP(nSizeInit*2),yiTMP(nSizeInit*2),ziTMP(nSizeInit*2),stat=ialloc)
	    call AllocChk(ialloc,'xyzTMP points arrays')
	    xiTMP(:) = -999.0d0
	    yiTMP(:) = -999.0d0
	    ziTMP(:) = -999.0d0


        call Msg('                X         Y        Z')

	    nPoints=0
	    do
		    read(FNum,'(a)',iostat=status) instruction
		    if(status /= 0) exit

		    call LwrCse(instruction)

		    if(index(instruction,'end') > 0) then
                call Msg('end xyz list of points')
			    exit
		    else
			    nPoints=nPoints+1
                if(nPoints>nSizeInit) then
                    xiTMP (1:nSizeInit) = xi 
                    call move_alloc (xiTMP, xi)
                    yiTMP (1:nSizeInit) = yi 
                    call move_alloc (yiTMP, yi)
                    ziTMP (1:nSizeInit) = zi 
                    call move_alloc (ziTMP, zi)
                    
                    nSizeInit=nSizeInit*2
                    allocate(xiTMP(nSizeInit*2),yiTMP(nSizeInit*2),ziTMP(nSizeInit*2),stat=ialloc)
	                call AllocChk(ialloc,'xyzTMP points arrays')
	                xiTMP(:) = -999.0d0
	                yiTMP(:) = -999.0d0
	                ziTMP(:) = -999.0d0

                endif
                
			    read(instruction,*,iostat=status) xi(nPoints),yi(nPoints),zi(nPoints)

			    if(status /= 0) then
				    call HandleError(ERR_INVALID_INPUT, 'Bad xyz triple', 'read_top')
                endif
                
                write(TmpSTR,'(i8,2x,3('//FMT_R8//'),a)') nPoints,xi(nPoints),yi(nPoints),zi(nPoints),'     '//TRIM(UnitsOfLength)
                call Msg(trim(TmpSTR))

		    endif
        end do
        
       
        continue

    end subroutine xyzFromList

    !----------------------------------------------------------------------
    subroutine bilinear_function_in_xy(FNumMUT,nprop,TMPLT)
        implicit none
        
        integer(i4) :: FNumMUT
        type (mesh) TMPLT

        integer(i4) :: i
	    real(dp) :: xf2d, xt2d, yf2d, yt2d, a1, a2, a3, a4, a5

        real(dp) :: nprop(TMPLT%nNodes)

	    read(FNumMUT,*) xf2d, xt2d, yf2d, yt2d
	    call Msg('Bilinear function for the following range:')
	    write(TMPSTR,'(a,'//FMT_R8//',a,'//FMT_R8//',a)') 'X from ',xf2d,' to ',xt2d,'     '//TRIM(UnitsOfLength)
        call Msg(trim(TmpSTR))
	    write(TMPSTR,'(a,'//FMT_R8//',a,'//FMT_R8//',a)') 'Y from ',yf2d,' to ',yt2d,'     '//TRIM(UnitsOfLength)
        call Msg(trim(TmpSTR))
	    call Msg('z = z1 + slope_x*(x-xfrom) + curve_x*(x-xfrom)**2 + slope_y*(y-yfrom) + curve_y*(y-yfrom)**2 ')
	    read(FNumMUT,*) a1,a2,a3,a4,a5
	    write(TMPSTR,'(a,'//FMT_R8//',a)') 'Where:     z1 = ',a1,'     '//TRIM(UnitsOfLength)
        call Msg(trim(TmpSTR))
	    write(TMPSTR,'(a,'//FMT_R8//',a)') '      slope_x = ',a2,'     '//TRIM(UnitsOfLength)
        call Msg(trim(TmpSTR))
	    write(TMPSTR,'(a,'//FMT_R8//',a)') '      curve_x = ',a3,'     '//TRIM(UnitsOfLength)
        call Msg(trim(TmpSTR))
	    write(TMPSTR,'(a,'//FMT_R8//',a)') '      slope_y = ',a4,'     '//TRIM(UnitsOfLength)
        call Msg(trim(TmpSTR))
	    write(TMPSTR,'(a,'//FMT_R8//',a)') '      curve_y = ',a5,'     '//TRIM(UnitsOfLength)
        call Msg(trim(TmpSTR))
        do i=1,TMPLT%nNodes
		    if( TMPLT%node(i)%x.ge.xf2d .and. TMPLT%node(i)%x.le.xt2d .and. TMPLT%node(i)%y.ge.yf2d .and. TMPLT%node(i)%y.le.yt2d) then
			    nprop(i)=a1 + a2*(TMPLT%node(i)%x-xf2d) + a3*(TMPLT%node(i)%x-xf2d)**2 + a4*(TMPLT%node(i)%y-yf2d) + a5*(TMPLT%node(i)%y-yf2d)**2
		    end if
	    end do

    end subroutine bilinear_function_in_xy

    !----------------------------------------------------------------------
    subroutine xz_pairs_elevation(FNum,nprop,TMPLT)
        implicit none
        integer(i4) :: FNum
        type(mesh) TMPLT

        integer(i4) :: i, j
	    integer(i4) :: npairs
        real(dp) :: nprop(TMPLT%nNodes)
	    real(dp) :: t
                
        character(256) :: instruction

	    real(dp) :: xp(1000)
	    real(dp) :: zp(1000)
	    xp(:) = 0
	    zp(:) = 0


        call Msg('                X                Z')

	    npairs=0
	    read_xz_pairs:do
		    read(FNum,'(a)',iostat=status) instruction
		    if(status /= 0) exit

		    len=len_trim(instruction)
            call LwrCse(instruction)

            if(index(instruction,'end') /= 0) then
                call Msg('end elevation from xz pairs')
                exit read_xz_pairs
		    else
			    npairs=npairs+1
			    read(instruction,*,iostat=status) xp(npairs),zp(npairs)

			    if(npairs > 1) then
			        if(xp(npairs) <= xp(npairs-1)) then
				        call HandleError(ERR_INVALID_INPUT, 'X values must be entered in ascending order', 'read_top')
				    endif
			    endif

			    if(status /= 0) then
				    call HandleError(ERR_INVALID_INPUT, 'Bad xz pair', 'read_top')
                endif
                
                write(TmpSTR,'(i8,2x,2('//FMT_R8//'),a)') npairs,xp(npairs),zp(npairs),'     '//TRIM(UnitsOfLength)
                call Msg(trim(TmpSTR))

		    endif
	    end do read_xz_pairs


        do i=1,TMPLT%nNodes
		    do j=1,npairs-1
			    if(TMPLT%node(i)%x >= xp(j) .and. TMPLT%node(i)%x <= xp(j+1)) then  ! interpolate
	                t=(TMPLT%node(i)%x-xp(j))/(xp(j+1)-xp(j))
				    nprop(i)=(1.0-t)*zp(j)+t*zp(j+1)
			    end if
		    end do
        end do



    end subroutine xz_pairs_elevation
    !----------------------------------------------------------------------
    function zelev(top,base,k,nk)
        implicit none

        real(dp) :: zelev
	    integer(i4) :: k, nk
	    real(dp) :: base, top

        zelev=top-(top-base)*k/(nk)

    end function zelev

    !----------------------------------------------------------------------
    function zelev_proportional(top,base,rsub,rsubtot)
        implicit none

	    real(dp) :: zelev_proportional
	
	    real(dp) :: base, top, rsub, rsubtot

        zelev_proportional=top-(top-base)*rsub/(rsubtot)

        return
    end function zelev_proportional

end Module MeshGen
    
