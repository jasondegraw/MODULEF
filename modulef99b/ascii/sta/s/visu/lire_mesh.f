      subroutine lire_mesh(pto,nomfic,status)
      integer pto,status
      character*(*) nomfic
c     lit un objet de type MESH
c   in:
c     pto = adresse de l'objet
c   out:
c     doit mettre a jour:
c       lnamobj(pto)  = nombre de caractere du nom de l'objet
c       namobj(pto)   = nom de l'objet
c       dimobj(pto)    = dimension de l'objet ( 2|3 ) 
c       typobj(pto)         = type des donnees ( SCAL, VECT, TENS )
c       typage(pto)         = type des donnees: solu_som | solu_elm 
c                              car la solution peut se mettre en parallele 
c                              soit sur les NBEOBJ elements soit sur les NBSOBJ sommets
c       nbcobj(maxobj)      = nombre de champs de la solution 
c       nbsobj(maxobj)      = nombre de points de l'objet 
c       nbeobj(pto)         = nombre d'elements de l'objet 
c       adsol(pto)          = adresse dans M du tableau de la solution
c       extrem(1,1,pto),extrem(2,1,pto) extremas de la solution si elle est scalaire
       include 'td2d.ins'
      include 'bds.ins'
      external find_obj, longg
      integer find_obj, longg
c ======================================================================
      integer i,k,nfic,is,ie,nuv,long,nbtg
      character*255 buf
      integer na,nf,ns
      integer hcod,nhcod,arets
      logical exst
      integer nb_echanti
      parameter(nb_echanti=16)

      long=len(nomfic)
      typage(pto)=topologie
      lnamobj(pto)=0
      namobj(pto)=nomfic
      nbcobj(pto)=0
      nbsobj(pto)=0
      nbeobj(pto)=0
      adsol(pto)=0
      status=0
      hcod=0
      arets=0
      do i=1,3
        extrem(1,i,pto)=0.
        extrem(2,i,pto)=1.
      enddo
      ns=3   ! nombre de sommets par element
      nf=0   ! nombre de faces par element
      na=3   ! nombre d'aretes par element

      call instxt(outfil,'Nom du fichier de la topo 2|3D :"'            #FR
c     call instxt(outfil,'Name of the topo 2|3D file :"'                #GB
     +         //namobj(pto)(1:long) // '.mesh"')

      inquire(file=namobj(pto)(1:long)//'.mesh',exist=exst)
      if(.not. exst)then
        buf=
     +   'LIRE MESH: Fichier inexistant:'//namobj(pto)(1:long)//'.mesh' #FR
c    +   'LIRE MESH: Inexistant file:'//namobj(pto)(1:long)//'.mesh'    #GB
        goto 10000
      endif
      call trunit(nfic) 
      call ouvrir(nfic,namobj(pto)(1:long)//'.mesh'
     +    ,'FORMATTED,OLD',0,status)
      if(status.ne.0)then
        buf=
     +      'LIRE MESH:ERREUR a l''ouverture du fichier'                #FR
c    +      'LIRE MESH:ERROR while opening file '                       #GB
        goto 10000
      endif

c     lecture version
      read(nfic,'(a)',err=995,end=994) buf
      k=longg(buf)
c      print*,' LIRE_MESH buf="',buf(1:k),'"'
      if(buf(1:20).eq.'MeshVersionFormatted')then
        read(buf(22:),'(i1)',err=995) nuv
      elseif(buf(1:11).eq.'MeshVersion')then
        read(buf(13:),'(i1)',err=995) nuv
      else
        buf='LIRE_MESH:Mauvaise premiere carte  "'//buf(1:11)//'"'      #FR
c       buf='LIRE_MESH:Bad first card  "'//buf(1:11)//'"'               #GB
        print*,'On attendait: MeshVersionFormatted'
        print*,'On a trouve: "',buf(1:k),'"'
        close(nfic)
        goto 10000
      endif
      if(nuv.ne.0 .and. nuv.ne.1)then  ! on est en version 0 | 1
        print*,' numero de version=',nuv
        buf='LIRE_MESH: Mauvais numero de version, on attendait 0 | 1'  #FR
c       buf='LIRE_MESH: Bad version number, we wait for 0 | 1'          #GB
        call instxt(outfil,'LIRE MESH A DETECTE UNE ERREUR:')           #FR
c       call instxt(outfil,'LIRE MESH DETECT A ERROR:')                 #GB
        call instxt(outfil,buf)
        call afftxt(outfil)
        call dring
      endif
c     premiere lecture  pour evaluer combien on cree de points et de faces
      is=0
      ie=0
      nbtg=0
1     continue
      read(nfic,'(a)',err=10,end=10)buf
      k=longg(buf)
c      print*,' LIRE_MESH buf="',buf(1:k),'"'
      if(buf.eq.'Dimension')then
        read(nfic,*,err=995,end=994)dimobj(pto)
      elseif(buf.eq.'Vertices')then
        read(nfic,*,err=995,end=994)is
        nbsobj(pto)=nbsobj(pto)+is
      elseif(buf.eq.'Triangles'
     + .or.  buf.eq.'Edges')then
        read(nfic,*,err=995,end=994)ie
        nbeobj(pto)=nbeobj(pto)+ie
c      elseif(buf.eq.'EdgesTangence')then
c        read(nfic,*,err=995,end=994)nbtg
      elseif(buf.eq.'Quadrangles' .or. buf.eq.'Quadrilaterals')then
        read(nfic,*,err=995,end=994)ie
        nbeobj(pto)=nbeobj(pto)+ 2*ie
      elseif(buf.eq.'Tetrahedra')then
        read(nfic,*,err=995,end=994)ie
        nbeobj(pto)=nbeobj(pto)+ ie
        ns=4   ! nombre de sommets par element
        nf=4   ! nombre de faces par element
        na=6   ! nombre d'aretes par element
      elseif(buf.eq.'Pentahedra')then
        buf='PENTAHEDRES DANS CET OBJET!??'                              #FR
c       buf='PENTAEHDRA IN THAT OBJECT!??'                               #GB
        close(nfic)
        goto 10000
      elseif(buf.eq.'Hexahedra')then
        buf='HEXAHEDRES DANS CET OBJET!??'                               #FR
c       buf='HEXAHEDRA IN THAT OBJECT!??'                                #GB
        close(nfic)
        goto 10000
      elseif(buf.eq.'End')then
        goto 10
      endif
      goto 1

10    continue
      rewind(nfic)
      nbeobj(pto)=nbeobj(pto)+nbtg*(nb_echanti+1)
      nbsobj(pto)=nbsobj(pto)+nbtg*(nb_echanti)
      if(nbeobj(pto).eq.0 .or. nbsobj(pto).eq.0)then
        buf='Pas d''elements dans cet objet??'                          #FR
c       buf='No elements in that object??'                              #GB
        close(nfic)
        print*,'Pas d''elements dans cet objet?? nbe',nbeobj(pto)
     +        ,'  nbs',nbsobj(pto)
        goto 10000
      endif
      k=find_obj(nomfic(1:long),typobj(pto),typage(pto),dimobj(pto))
      if(k.gt.0)then
        buf= namobj(pto)(1:long)//'" est deja present. Avec le type: "' #FR
c       buf= namobj(pto)(1:long)//'" is still present. With type: "'    #GB
     +     //typobj(pto)//'"'
        close(nfic)
        goto 10000
      endif
      lnamobj(pto)=long

c     deuxieme lecture 
      call alloc_obj(pto,status)
        if(status.ne.0)goto 20000
c     allocations
      call lec_mesh(nfic,dimobj(pto),nbsobj(pto),nbeobj(pto)
     + ,m(adtyp(pto)),m(adsom(pto)),m(advoi(pto)),m(adflg(pto))
     + ,m(adorig(pto)),m(adnume(pto)),m(adrefe(pto))
     + ,m(adreff(pto)),xm(adcoor(pto)),m(adrefs(pto)),m(adnum(pto))
     + ,status)
      if(status.ne.0)then
        goto 20000
      endif
      call extr_msh3(pto,m(adcoor(pto)),m(adsom(pto)),nbsobj(pto)
     +                  ,nbeobj(pto),dimobj(pto),ns)
c     creation des voisinages
      nhcod=nbeobj(pto)
      call aldyalc(m,nhcod,hcod,'lire mesh hcod')       ! hcode 
        if(hcod.le.0)goto 20000
      call aldyalc(m,ns*nbeobj(pto),arets,'lire mesh arets')
        if(arets.le.0)goto 20000
      call qnu_voisins(ns,nbeobj(pto),m(adtyp(pto)),m(adsom(pto))
     +      ,m(advoi(pto)),m(adrefe(pto)),nhcod,m(hcod),m(arets)
     +      ,xm(adcoor(pto)),nbsobj(pto),dimobj(pto))
      call aldydl(m,hcod)
      call aldydl(m,arets)
      hcod=0
      arets=0
      call instxt(outfil,'Fin de la lecture')                           #FR
c     call instxt(outfil,'End of read')                                 #GB
cx      call aldyimc(m)
      return

995   continue
      buf='               ERREUR dans lecture '                         #FR
c     buf='               ERROR while reading                    '      #GB
      close(nfic)
      goto 10000
994   continue
      buf='               END OF FILE dans lecture                   '  #FR
c     buf='               END OF FILE while reading                    '#GB
      close(nfic)
      goto 10000

10000 continue
      call instxt(outfil,'LIRE MESH A DETECTE UNE ERREUR:')             #FR
c     call instxt(outfil,'LIRE MESH DETECT A ERROR:')                   #GB
      call instxt(outfil,buf)
      call afftxt(outfil)
      call dring
      status=1
      return  

20000 continue ! erreurs d'allocation 
      call instxt(outfil,'LIRE MESH A DETECTE UNE ERREUR D''ALLOCATION')#FR
c     call instxt(outfil,'LIRE MESH DETECT A ALLOCATOR ERROR')          #GB
      call instxt(outfil,'ON DESALOUE')                                 #FR
c     call instxt(outfil,'WE DEALLOCATE')                               #GB
      call afftxt(outfil)
      call dring
      status=1
      lnamobj(pto)=0
      call de_alloc(pto)
      if(hcod.gt.0)call aldydl(m,hcod)
      if(arets.gt.0)call aldydl(m,arets)
      call aldyimc(m)    ! etat du super tableau 
      end

