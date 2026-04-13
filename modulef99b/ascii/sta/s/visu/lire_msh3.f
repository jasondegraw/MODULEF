      subroutine lire_msh3(pto,nomfic,status)
      integer pto,status
      character*(*) nomfic
c     lit un objet de type MSH3   ( xxx.noboite  +  xxx.points   xxx.faces )
c   in:
c     pto = adresse de l'objet
c   out:
c     status =0 si lecture OK
c     doit mettre a jour:
c       lnamobj(pto)  = nombre de caractere du nom de l'objet
c       namobj(pto)   = nom de l'objet
c       dimobj(pto)   = dimension de l'objet ( 3 ) 
c       typage(pto)   = type des donnees: topologie
c       nbeobj(pto)   = nombre d'elements de l'objet 
c       adtyp(pto)    = adresse dans M du tableau des types des elements de l'objet
c       adsom(pto)    = adresse dans M du tableau des sommets des elements de l'objet
c       advoi(pto)    = adresse dans M du tableau des voisins des elements de l'objet
c       adflg(pto)    = adresse dans M du tableau des flags des (aretes,faces) tracables de l'objet
c       adorig(pto)   = adresse dans M du tableau des elements originaux de l'objet
c       adnume(pto)   = adresse dans M du tableau des numeros originaux des elements
c       adrefe(pto)   = adresse dans M du tableau des numeros de reference des elements de l'objet
c       adreff(pto)   = adresse dans M du tableau des numeros de reference des faces et aretes des elements de l'objet
c       nbsobj(maxobj)= nombre de points de l'objet 
c       adcoor(pto)   = adresse dans M du tableau des coordonnees des points
c       adrefs(pto)   = adresse dans M du tableau des references des points
c       adnum(pto)    = adresse dans M du tableau des numeros originaux des points
c       extrem(*,*,pto) = extremas de l'objet
       include 'td2d.ins'
       include 'bds.ins'
      external get_obj,find_obj,creer_obj
      integer  get_obj,find_obj,creer_obj
c ======================================================================
      integer k,nfic1,nfic2,nfic3,nfic4,long,adr1
      integer pto3,pto4  ! solution vectorielle
      integer pto5,pto6  ! solution matricielle
      integer nbs_init,nbf_init
      character*256 buf
      integer na,nf,ns 
      integer hcod,nhcod,arets,typel
      logical lirvoi,creer_sol
      logical boolp,boolf,booln,boola,boolb,boolbt,boolm

      pto3=0
      pto4=0
      pto5=0
      pto6=0
      adr1=0
      hcod=0
      arets=0
      nbf_init=0
      dimobj(pto)=3                 ! dimension de l'objet 
      typage(pto)=topologie
      long=len(nomfic)
      k=find_obj(nomfic(1:long)
     +           ,typobj(pto),typage(pto),dimobj(pto))
      namobj(pto)=nomfic
      status=0
      if(k.gt.0)then
        call instxt(outfil,
     +'L''objet "'//namobj(pto)(1:long)//'" est deja present.')         #FR
c    +'Object "'//namobj(pto)(1:long)//'" is still present.')           #GB
        call instxt(outfil,'Avec comme type: "'//typobj(pto)//'"')      #FR
c       call instxt(outfil,'With type: "'//typobj(pto)//'"')            #GB
        call afftxt(outfil)
        call dring
        status=1
        return  ! l'objet existe deja 
      endif
            
      inquire(file=namobj(pto)(1:long)//'.points',exist=boolp)
      inquire(file=namobj(pto)(1:long)//'.faces',exist=boolf)
      inquire(file=namobj(pto)(1:long)//'.mesh',exist=boolm)
      inquire(file=namobj(pto)(1:long)//'.noboite',exist=booln)
      inquire(file=namobj(pto)(1:long)//'.noboiteb',exist=boolb)
      inquire(file=namobj(pto)(1:long)//'.amdba3',exist=boola)
      inquire(file=namobj(pto)(1:long)//'.boite',exist=boolbt)
      nfic1=0
      nfic2=0
      nfic3=0
      nfic4=0
      if(booln .or. boolb .or. boolbt)then ! noboite | noboiteb | boite
        call trunit(nfic3)     ! pour les noboite et boite
        if(booln)then   ! noboite
          typel=1 ! lecture msh3
          call instxt(outfil,'Nom du fichier de la topo 3D :"'          #FR
c         call instxt(outfil,'Name of the topo 3D file :"'              #GB
     +         //namobj(pto)(1:long) // '.noboite"')
          call ouvrir(nfic3,namobj(pto)(1:long)//'.noboite'
     +        ,'FORMATTED,OLD',0,status)
        elseif(boolb)then    ! noboiteb
          typel=3 ! lecture msh3  .noboiteb  (binaire)
          call instxt(outfil,'Nom du fichier de la topo 3D :"'          #FR
c         call instxt(outfil,'Name of the topo 3D file :"'              #GB
     +         //namobj(pto)(1:long) // '.noboiteb"')
          call ouvrir(nfic3,namobj(pto)(1:long)//'.noboiteb'
     +        ,'UNFORMATTED,OLD',0,status)
        elseif(boolbt)then    ! boite
          typel=4 ! lecture msh3  .boite  (ASCII)
          call instxt(outfil,'Nom du fichier de la topo 3D :"'          #FR
c         call instxt(outfil,'Name of the topo 3D file :"'              #GB
     +         //namobj(pto)(1:long) // '.boite"')
          call ouvrir(nfic3,namobj(pto)(1:long)//'.boite'
     +        ,'FORMATTED,OLD',0,status)
        endif
        if(status.ne.0)then
          nfic3=0
          if(booln)then ! noboite
            call instxt(outfil,
     +     'LIRE MSH3:ERREUR a l''ouverture des noboite')               #FR
c    +     'LIRE MSH3:ERROR while opening noboite file')                #GB
          elseif(boolb)then ! noboiteb
            call instxt(outfil,
     +     'LIRE MSH3:ERREUR a l''ouverture des noboiteb')              #FR
c    +     'LIRE MSH3:ERROR while opening noboiteb file')               #GB
          elseif(boolbt)then  ! boite
            call instxt(outfil,
     +     'LIRE MSH3:ERREUR a l''ouverture des boite')                 #FR
c    +     'LIRE MSH3:ERROR while opening boite file')                  #GB
          endif
          call afftxt(outfil)
          call dring
          return
        endif

        if(boolp)then ! points
          call instxt(outfil
     +        ,'Nom du fichier des points :"'                           #FR
c    +        ,'Name of the points file :"'                             #GB
     +       //namobj(pto)(1:long)//'.points"')
          call trunit(nfic1)     ! pour les points 
          call ouvrir(nfic1,namobj(pto)(1:long)//'.points'
     +        ,'FORMATTED,OLD',0,status)
          if(status.ne.0)then
            nfic1=0
            call instxt(outfil,
     +         'LIRE MSH3:ERREUR a l''ouverture des points')            #FR
c    +         'LIRE MSH3:ERROR while opening points file')             #GB
          endif
        endif

        if(boolf)then ! faces
          call instxt(outfil
     +       ,'Nom du fichier des faces :"'                             #FR
c    +       ,'Name of the faces file :"'                               #GB
     +       //namobj(pto)(1:long)//'.faces"')
          call trunit(nfic2)     ! pour les faces 
          call ouvrir(nfic2,namobj(pto)(1:long)//'.faces'
     +         ,'FORMATTED,OLD',0,status)
          if(status.ne.0)then
            nfic2=0
            call instxt(outfil,
     +       'LIRE MSH3:ERREUR a l''ouverture des faces')
          endif
        endif

        if(boolm .and. (nfic1.eq.0 .or. nfic2.eq.0))then ! mesh
          call instxt(outfil
     +       ,'Nom du fichier mesh :"'                                  #FR
c    +       ,'Name of the mesh file :"'                                #GB
     +       //namobj(pto)(1:long)//'.mesh"')
          call trunit(nfic4)     ! pour mesh 
          call ouvrir(nfic4,namobj(pto)(1:long)//'.mesh'
     +         ,'FORMATTED,OLD',0,status)
          if(status.ne.0)then
            nfic4=0
            call instxt(outfil,
     +       'LIRE MSH3:ERREUR a l''ouverture de mesh')
          endif
        endif
        call afftxt(outfil)
        
      elseif(boola)then ! amdba3
        typel=2 ! lecture amdba3
        call instxt(outfil,'Nom du fichier de la topo 3D :"'            #FR
c       call instxt(outfil,'Name of the topo 3D file :"'                #GB
     +         //namobj(pto)(1:long) // '.amdba3"')
        call afftxt(outfil)
        call trunit(nfic1)     ! pour les noboite 
        call ouvrir(nfic1,namobj(pto)(1:long)//'.amdba3','FORMATTED,OLD'
     +    ,0,status)
        if(status.ne.0)then
          call instxt(outfil,
     +     'LIRE MSH3:ERREUR a l''ouverture des amdba3')                #FR
c    +     'LIRE MSH3:ERROR while opening amdba3 file')                 #GB
          call afftxt(outfil)
          call dring
          return
        endif
      else
        call instxt(outfil,
     +   'LIRE MSH3:ERREUR Fichier inexistant')                         #FR
c    +   'LIRE MSH3:ERROR Inexistant file')                             #GB
        call afftxt(outfil)
        call dring
        return
      endif

c     lecture  du nombre de tetra, de points, de points initiaux
      if(typel.eq.1 .or. typel.eq.3 .or. typel.eq.4)then
        if(booln)then      ! NOBOITE
          read(nfic3,*,err=989,end=990)nbeobj(pto),nbsobj(pto),nbs_init  
        elseif(boolb)then  ! NOBOITEB
          read(nfic3,err=989,end=990)nbeobj(pto),nbsobj(pto),nbs_init  
        elseif(boolbt)then      ! BOITE
          read(nfic3,*,err=989,end=990)nbeobj(pto),nbsobj(pto),nbs_init  
        endif
      elseif(typel.eq.2)then   ! AMDBA3
        read(nfic1,*,err=988,end=987)nbsobj(pto),nbeobj(pto),nbf_init  
      else
        call tilt
      endif
      write(buf,'(a,i9)')'Nombre de tetraedres a lire : ',nbeobj(pto)   #FR
c     write(buf,'(a,i9)')'Number of tetraedron to read : ',nbeobj(pto)  #GB
      call instxt(outfil,buf)
      write(buf,'(a,i9)')'Nombre de points a lire : ',nbsobj(pto)       #FR
c     write(buf,'(a,i9)')'Number of points to read : ',nbsobj(pto)      #GB
      call instxt(outfil,buf)
      call afftxt(outfil)
      if(nbsobj(pto).le.0 .or. nbeobj(pto).le.0)then
        call instxt(outfil,
     +   'LIRE MSH3:ERREUR fichier vide')                               #FR
c    +   'LIRE MSH3:ERROR empty file')                                  #GB
        call afftxt(outfil)
        call dring
        close(nfic1)
        return
      endif

c           allocation 
      ns=4   ! nombre de sommets par element
      nf=4   ! nombre de faces par element
      na=6   ! nombre d'aretes par element
      lnamobj(pto)=long   ! si tout bon on affecte la longueure du nom 
      call alloc_obj(pto,status)
       if(status.ne.0)goto 20000

      creer_sol=.false.
      if(infile.eq.non)then
        creer_sol=.true.
      endif

      CREER_SOL=.FALSE.
CCC      CREER_SOL=.TRUE.

      if(creer_sol)then
        print*,'LIRE_MSH3:CREATION DE SOLUTIONS POUR TESTER' 
c       creation de la solution "MS3V"; solution vectorielle associees a chaque elements 
        pto3=creer_obj(namobj(pto)(1:long)//'.solv','vect',solu_elm,3)
        if(pto3.le.0)then
         call instxt(outfil,'LIRE_MSH3:MS3V:ERREUR: Abandon')           #FR
c        call instxt(outfil,'LIRE_MSH3:MS3V:ERROR: We leave')           #GB
          call afftxt(outfil)
          call dring
          return  ! si plus de place 
        endif
        nbcobj(pto3)=3  ! nombre de champs de la solution
        nbeobj(pto3)=nbeobj(pto)  ! solution aux elements 
        call aldyalc(m,3*nbeobj(pto),adsol(pto3),'lire_msh3 adsol MS3V')      ! solution 
          if(adsol(pto3).le.0)goto 20000 ! solution 

c       creation de la solution "MS3W"; solution vectorielle associees a chaque sommets 
        pto4=creer_obj(namobj(pto)(1:long)//'.solw','vect',solu_som,3)
        if(pto4.le.0)then
         call instxt(outfil,'LIRE_MSH3:MS3W:ERREUR: Abandon')           #FR
c        call instxt(outfil,'LIRE_MSH3:MS3W:ERROR: We leave')           #GB
          call afftxt(outfil)
          call dring
          return  ! si plus de place 
        endif
        nbcobj(pto4)=3  ! nombre de champs de la solution
        nbsobj(pto4)=nbsobj(pto)  ! solution aux sommets 
        call aldyalc(m,3*nbsobj(pto),adsol(pto4),'lire_msh3 adsol MS3W')      ! solution 
          if(adsol(pto4).le.0)goto 20000 ! solution 
              

c       creation de la solution "MS3T"; solution matricielle associees a chaque elements 
        pto5=creer_obj(namobj(pto)(1:long)//'.solt','tens',solu_elm,3)
        if(pto5.le.0)then
         call instxt(outfil,'LIRE_MSH3:MS3T:ERREUR: Abandon')           #FR
c        call instxt(outfil,'LIRE_MSH3:MS3T:ERROR: We leave')           #GB
          call afftxt(outfil)
          call dring
          return  ! si plus de place 
        endif
        nbcobj(pto5)=9  ! nombre de champs de la solution
        nbeobj(pto5)=nbeobj(pto)  ! solution aux elements 
        call aldyalc(m,9*nbeobj(pto),adsol(pto5),'lire_msh3 adsol MS3T')      ! solution 
          if(adsol(pto5).le.0)goto 20000 ! solution 

c      creation de la solution "MS3M"; solution martricielle associees a chaque sommets 
        pto6=creer_obj(namobj(pto)(1:long)//'.solw','tens',solu_som,3)
        if(pto6.le.0)then
         call instxt(outfil,'LIRE_MSH3:MS3M:ERREUR: Abandon')           #FR
c        call instxt(outfil,'LIRE_MSH3:MS3M:ERROR: We leave')           #GB
          call afftxt(outfil)
          call dring
          return  ! si plus de place 
        endif
        nbcobj(pto6)=9  ! nombre de champs de la solution
        nbsobj(pto6)=nbsobj(pto)  ! solution aux sommets 
        call aldyalc(m,9*nbsobj(pto),adsol(pto6),'lire_msh3 MS3M')      ! solution 
          if(adsol(pto6).le.0)goto 20000 ! solution 
      endif


      call aldyalc(m,nbsobj(pto),adr1,'lire_msh3 adr1')      ! tableau de travail 1 
        if(adr1.le.0)goto 20000 ! solution 

      call lec_msh3(typel,nfic1,nfic2,nfic3,nfic4
     +  ,nbsobj(pto),nbeobj(pto)
     +  ,nbf_init,na,nf,ns
     + ,m(adtyp(pto)),m(adsom(pto)),m(advoi(pto)),m(adflg(pto))
     + ,m(adorig(pto)),m(adnume(pto)),m(adrefe(pto))
     + ,m(adreff(pto)),xm(adcoor(pto)),m(adrefs(pto)),m(adnum(pto))
     + ,m(adr1),m(adsol(pto3)),m(adsol(pto4))
     +         ,m(adsol(pto5)),m(adsol(pto6)),status,lirvoi)
      call aldydl(m,adr1)
      if(status.ne.0)then
        goto 20000
      endif
      call extr_msh3(pto,xm(adcoor(pto)),m(adsom(pto)),nbsobj(pto)
     +                  ,nbeobj(pto),dimobj(pto),ns)
c     creation des voisinages
      nhcod=nbeobj(pto)
      call aldyalc(m,nhcod,hcod,'lire_msh3 hcod')       ! hcode 
        if(hcod.le.0)goto 20000
      call aldyalc(m,ns*nbeobj(pto),arets,'lire_msh3 arets')
        if(arets.le.0)goto 20000
      call qnu_voisins(ns,nbeobj(pto),m(adtyp(pto)),m(adsom(pto))
     +      ,m(advoi(pto)),m(adrefe(pto)),nhcod,m(hcod),m(arets)
     +      ,xm(adcoor(pto)),nbsobj(pto),dimobj(pto))
      call aldydl(m,hcod)
      call aldydl(m,arets)
     

      call instxt(outfil,'Fin de la lecture')                           #FR
c     call instxt(outfil,'End of read')                                 #GB
cx      call aldyimc(m)
      return

990   continue
      if(booln)then      ! NOBOITE
        buf='               END OF FILE dans lecture des noboite'       #FR
c       buf='               END OF FILE while reading noboite file'     #GB
      else
        buf='               END OF FILE dans lecture des noboiteb'      #FR
c       buf='               END OF FILE while reading noboite bfile'    #GB
      endif
      goto 10000
989   continue
      if(booln)then      ! NOBOITE
        buf='               ERREUR Dans lecture des noboite'            #FR
c       buf='               ERROR while reading  noboite file'          #GB
      else
        buf='               ERREUR Dans lecture des noboiteb'           #FR
c       buf='               ERROR while reading  noboiteb file'         #GB
      endif
      goto 10000
987   continue
      buf='               END OF FILE dans lecture des amdba3'          #FR
c     buf='               END OF FILE while reading  amdba3 file'       #GB
      goto 10000
988   continue
      buf='               ERREUR Dans lecture des amdba3'               #FR
c     buf='               ERROR while reading  amdba3 file'             #GB
      goto 10000

10000 continue
      if(nfic1.gt.0)close(nfic1)
      if(nfic2.gt.0)close(nfic2)
      if(nfic3.gt.0)close(nfic3)
      if(nfic4.gt.0)close(nfic4)
      call instxt(outfil,'LIRE MSH3 A DETECTE UNE ERREUR:')             #FR
c     call instxt(outfil,'LIRE MSH3 DETECT A ERROR:')                   #GB
      call instxt(outfil,buf)
      call afftxt(outfil)
      call dring
      status=1
      return
20000 continue ! erreurs d'allocation 
      call instxt(outfil,'LIRE MSH3 A DETECTE UNE ERREUR D''ALLOCATION')#FR
c     call instxt(outfil,'LIRE MSH3 DETECT A ALLOCATOR ERROR')          #GB
      call instxt(outfil,'ON DESALOUE')                                 #FR
c     call instxt(outfil,'WE DEALLOCATE')                               #GB
      call afftxt(outfil)
      call dring
      status=1
      lnamobj(pto)=0
      call de_alloc(pto)
      if(hcod.gt.0)call aldydl(m,hcod)
      if(arets.gt.0)call aldydl(m,arets)
      if(pto3.gt.0)lnamobj(pto3)=0
      if(pto4.gt.0)lnamobj(pto4)=0
      if(pto5.gt.0)lnamobj(pto5)=0
      if(pto6.gt.0)lnamobj(pto6)=0
      if(pto3.gt.0)then
        if(adsol(pto3).gt.0)call aldydl(m,adsol(pto3)) ! solution 
      endif
      if(pto4.gt.0)then
        if(adsol(pto4).gt.0)call aldydl(m,adsol(pto4)) ! solution 
      endif
      if(pto5.gt.0)then
        if(adsol(pto5).gt.0)call aldydl(m,adsol(pto5)) ! solution 
      endif
      if(pto6.gt.0)then
        if(adsol(pto6).gt.0)call aldydl(m,adsol(pto6)) ! solution 
      endif
      if(adr1.gt.0)call aldydl(m,adr1)
      call aldyimc(m)    ! etat du super tableau 
      end

