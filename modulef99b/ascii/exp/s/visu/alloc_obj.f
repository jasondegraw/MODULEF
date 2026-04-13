      subroutine alloc_obj(pto,status)
      integer pto,status
c     effectue les allocations pour l'objet pto
c   in:
c     pto = adresse de l'objet
c   out:
c     status =0 si lecture OK

      include 'td2d.ins'
      include 'bds.ins'
      integer dim

      dim=dimobj(pto)
      adtyp(pto)=0
      adsom(pto)=0
      advoi(pto)=0
      adflg(pto)=0
      adorig(pto)=0
      adnume(pto)=0
      adrefe(pto)=0
      adreff(pto)=0
      adcoor(pto)=0
      adrefs(pto)=0
      adnum(pto)=0
      call aldyalc(m,nbeobj(pto),adtyp(pto),'alloc_obj adtyp')          ! types des elements (triangles)
        if(adtyp(pto).le.0)goto 20000  ! types des elements (triangles.le.0)goto 20000
      call aldyalc(m,4*nbeobj(pto),adsom(pto),'alloc_obj adsom')        ! sommets des elements 
        if(adsom(pto).le.0)goto 20000  ! sommets des elements 
      call aldyalc(m,4*nbeobj(pto),advoi(pto),'alloc_obj advoi')        ! voisins 
        if(advoi(pto).le.0)goto 20000  ! voisins 
      call aldyalc(m,nbeobj(pto),adflg(pto),'alloc_obj adflg')          ! flag de visibilite des aretes et faces
        if(adflg(pto).le.0)goto 20000  ! flag de visibilite des aretes et faces
      call aldyalc(m,nbeobj(pto),adorig(pto),'alloc_obj adorig')         ! elements originaux
        if(adorig(pto).le.0)goto 20000 ! elements originaux
      call aldyalc(m,nbeobj(pto),adnume(pto),'alloc_obj adnume')         ! numeros original des elements
        if(adnume(pto).le.0)goto 20000 ! numeros original des elements
      call aldyalc(m,nbeobj(pto),adrefe(pto),'alloc_obj adrefe')         ! ref elements 
        if(adrefe(pto).le.0)goto 20000 ! ref faces 
      call aldyalc(m,2*nbeobj(pto),adreff(pto),'alloc_obj adreff') ! ref aretes et faces codees
        if(adreff(pto).le.0)goto 20000 ! ref aretes et faces 

      call aldyalc(m,dim*nbsobj(pto),adcoor(pto),'alloc_obj adcoor')      ! coor des points 
        if(adcoor(pto).le.0)goto 20000 ! coor des points 
      call aldyalc(m,nbsobj(pto),adrefs(pto),'alloc_obj adrefs')         ! refs points 
        if(adrefs(pto).le.0)goto 20000 ! refs points 
      call aldyalc(m,nbsobj(pto),adnum(pto),'alloc_obj adnum')          ! numeros originaux points
        if(adnum(pto).le.0)goto 20000  ! numeros originaux points
      status=0
      return

20000 continue ! erreurs d'allocation 
      call instxt(outfil,'ALLOC_OBJ A DETECTE UNE ERREUR D''ALLOCATION')#FR
      call instxt(outfil,'ON DESALOUE')                                 #FR
c     call instxt(outfil,'ALLOC_OBJ ERROR IN ALLOCATOR')                #GB
c     call instxt(outfil,'WE DEALLOCATE')                               #GB
      call afftxt(outfil)
      call dring
      lnamobj(pto)=0
      call de_alloc(pto)
      call aldyimc(m)    ! etat du super tableau 
      status=1
      end
