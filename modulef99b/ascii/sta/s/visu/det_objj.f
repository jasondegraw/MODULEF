      subroutine det_objj(chaine1)
      character*(*) chaine1
c     detruit un objet 
c     il retire toutes ses occurences dans toutes les fenetres
      include 'td2d.ins'
      include 'bds.ins'
      external find_obj,longg,retirer_obj
      integer find_obj,longg
      logical retirer_obj
c ======================================================================
      integer i,l1,pto,ptoc,ptf,ptoc1,pto1
      integer dim,typag
      character*256 buf  
      logical boole
        
      l1=longg(chaine1)
      if(l1.le.0)then
        call instxt(outfil,'DET_OBJ:Mauvais nom de fichier')            #FR
c       call instxt(outfil,'DET_OBJ:Wrong name file')                   #GB
        call afftxt(outfil)
        print*,'DET_OBJ:Mauvais nom de fichier'                         #FR
c       print*,'DET_OBJ:Wrong name file'                                #GB
        call dring
        return
      endif
      if(debug)then
        print*,'DET_OBJJ "',chaine1,'"'
      endif
      if(chaine1.ne.'all')then
        read(chaine1(1:1),'(i1)')dim
        if(chaine1(3:6).eq.'topo')then
          typag=topologie
        elseif(chaine1(3:6).eq.'ssom')then
          typag=solu_som
        elseif(chaine1(3:6).eq.'selm')then
          typag=solu_elm
        endif
        pto=find_obj(chaine1(13:l1),chaine1(8:11),typag,dim)
        if(pto.ne.0)then
          buf=chaine1
          call instxt(outfil,buf(1:l1)//'" est bien present')           #FR
c         call instxt(outfil,buf(1:l1)//'" is present')                 #GB
          call afftxt(outfil)
          goto 100
        endif
        buf=chaine1
        call instxt(outfil,'DET_OBJJ:"'//buf(1:l1)//'" n''existe pas')  #FR
c       call instxt(outfil,'DET_OBJJ:"'//buf(1:l1)//'" does not existe')#GB
        call afftxt(outfil)
cx        call lister_obj(outfil)
        call dring
        return
      else      ! detruit tout
        do pto=1,nbobj
          pto1=pto
          do i=1,level
            ptf=stkfen(i)
            ptoc=ptocc(ptf)   ! destruction des occurences de l'objet dans chaque fenetre 
            if(ptoc.ne.0)then  ! pour chaque occurence on essaie de detruire
              ptoc1=nxtocc(ptoc)
              boole=retirer_obj(chaine1,ptf,ptoc,.false.)
            endif
          enddo
c         detruire l'objet des memoires
          pto1=pto
          lnamobj(pto1)=0
          call de_alloc(pto1)
        enddo
cx        call aldyimc(m)
        return
      endif

100   continue
      pto1=pto
      do i=1,level
        ptf=stkfen(i)
        ptoc=ptocc(ptf)   ! destruction des occurences de l'objet dans chaque fenetre 
2       continue
        if(ptoc.ne.0)then  ! pour chaque occurence on essaie de detruire
          ptoc1=nxtocc(ptoc)
          boole=retirer_obj(chaine1,ptf,ptoc,.false.)
c          ptoc=ptoc1
c          goto 2
        endif
      enddo
c     detruire l'objet des memoires
      pto=pto1
      lnamobj(pto)=0
      call de_alloc(pto)
      end

