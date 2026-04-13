      subroutine lire_emc2(pto,nomfic,status)
      integer pto,status
      character*(*) nomfic
c     lit un objet de type EMC2   ( xxx.am_fmt )
c   in:
c     pto = adresse de l'objet
c   out:
c     status =0 si lecture OK
c     doit mettre a jour:
c       lnamobj(pto)  = nombre de caractere du nom de l'objet
c       namobj(pto)   = nom de l'objet
c       dimobj(pto)     = dimension de l'objet ( 2|3 ) 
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
      integer i,j,k,nfic2,long,adr1,pto3,pto4,pto5,pto6,ff(4),rff,if
      character*256 buf
      integer na,nf,ns,hcod,nhcod,arets,typel,nbq,nbt
      logical exfmt,exdba,exam,exgfmt,exftq
      
      pto3=0
      pto4=0
      pto5=0
      pto6=0
      adr1=0
      hcod=0
      arets=0
      dimobj(pto)=2                 ! dimension de l'objet 
      typage(pto)=topologie
      long=len(nomfic)
      k=find_obj(nomfic(1:long)
     +           ,typobj(pto),typage(pto),dimobj(pto))
      namobj(pto)=nomfic(1:long)
      status=0
      if(k.gt.0)then
        call instxt(outfil,
     +'L''objet "'//namobj(pto)(1:long)//'" est deja present.')         #FR
c    +'Object "'//namobj(pto)(1:long)//'" is still present.')           #GB
        call instxt(outfil,'Avec comme type: "'//typobj(pto)//'"')      #FR
c       call instxt(outfil,'With type: "'//typobj(pto)//'"')            #GB
        call afftxt(outfil)
        call dring
        lnamobj(pto)=0
        status=1
        return  ! l'objet existe deja 
      endif


      inquire(file=namobj(pto)(1:long)//'.am_fmt',exist=exfmt)
      inquire(file=namobj(pto)(1:long)//'.amdba',exist=exdba)
      inquire(file=namobj(pto)(1:long)//'.am',exist=exam)
      inquire(file=namobj(pto)(1:long)//'.fmt',exist=exgfmt)
      inquire(file=namobj(pto)(1:long)//'.ftq',exist=exftq)
      print*,'   exftq=',exftq

      typel=0
      if=0
      if(exfmt)then
        call instxt(outfil,'Nom du fichier de la topo 2D :"'            #FR
c       call instxt(outfil,'Name of the topo 2D file :"'                #GB
     +         //namobj(pto)(1:long) // '.am_fmt"')
        call trunit(nfic2)     ! pour les faces 
        call ouvrir(nfic2,namobj(pto)(1:long)//'.am_fmt'
     +      ,'FORMATTED,OLD',0,status)
        if(status.ne.0)then
          call instxt(outfil,
     +     'LIRE EMC2:ERREUR a l''ouverture du fichier  xxx.am_fmt')    #FR
c    +     'LIRE EMC2:ERROR while opening file  xxx.am_fmt')            #GB
          call afftxt(outfil)
          lnamobj(pto)=0
          call dring
          close(nfic2)
          return
        endif
c       lecture du nombre de points et de faces
        read(nfic2,*,err=998,end=999)nbsobj(pto),nbeobj(pto) ! nombre de POINTS et de FACES 
        write(buf,'(a,i9)')'Nombre de points a lire : ',nbsobj(pto)     #FR
c       write(buf,'(a,i9)')'Number of points to read : ',nbsobj(pto)    #GB
        call instxt(outfil,buf)
        write(buf,'(a,i9)')'nombre de faces a lire : ',nbeobj(pto)      #FR
c       write(buf,'(a,i9)')'number of faces to read : ',nbeobj(pto)     #GB
        call instxt(outfil,buf)
        call afftxt(outfil)
        typel=1
      elseif(exdba)then
        call instxt(outfil,'Nom du fichier de la topo 2D :"'            #FR
c       call instxt(outfil,'Name of the topo 2D file :"'                #GB
     +         //namobj(pto)(1:long) // '.amdba"')
        call trunit(nfic2)     ! pour les faces 
        call ouvrir(nfic2,namobj(pto)(1:long)//'.amdba'
     +      ,'FORMATTED,OLD',0,status)
        if(status.ne.0)then
          call instxt(outfil,
     +     'LIRE EMC2:ERREUR a l''ouverture du fichier xxx.amdba')      #FR
c    +     'LIRE EMC2:ERROR while opening file xxx.amdba')              #GB
          call afftxt(outfil)
          lnamobj(pto)=0
          call dring
          close(nfic2)
          return
        endif
c       lecture du nombre de points et de faces
        read(nfic2,*,err=998,end=999)nbsobj(pto),nbeobj(pto) ! nombre de POINTS et de FACES 
        write(buf,'(a,i9)')'Nombre de points a lire : ',nbsobj(pto)     #FR
c       write(buf,'(a,i9)')'Number of points to read : ',nbsobj(pto)    #GB
        call instxt(outfil,buf)
        write(buf,'(a,i9)')'nombre de faces a lire : ',nbeobj(pto)      #FR
c       write(buf,'(a,i9)')'number of faces to read : ',nbeobj(pto)     #GB
        call instxt(outfil,buf)
        call afftxt(outfil)
        typel=2
      elseif(exam)then
        call instxt(outfil,'Nom du fichier de la topo 2D :"'            #FR
c       call instxt(outfil,'Name of the topo 2D file :"'                #GB
     +         //namobj(pto)(1:long) // '.am"')
        call trunit(nfic2)
        call ouvrir(nfic2,namobj(pto)(1:long)//'.am'
     +      ,'UNFORMATTED,OLD',0,status)
        if(status.ne.0)then
          call instxt(outfil,
     +     'LIRE EMC2:ERREUR a l''ouverture du fichier xxx.am')         #FR
c    +     'LIRE EMC2:ERROR while opening file xxx.am')                 #GB
          call afftxt(outfil)
          lnamobj(pto)=0
          call dring
          close(nfic2)
          return
        endif
c       lecture du nombre de points et de faces
        read(nfic2,err=998,end=999)nbsobj(pto),nbeobj(pto) ! nombre de POINTS et de FACES 
        write(buf,'(a,i9)')'Nombre de points a lire : ',nbsobj(pto)     #FR
c       write(buf,'(a,i9)')'Number of points to read : ',nbsobj(pto)    #GB
        call instxt(outfil,buf)
        write(buf,'(a,i9)')'nombre de faces a lire : ',nbeobj(pto)      #FR
c       write(buf,'(a,i9)')'number of faces to read : ',nbeobj(pto)     #GB
        call instxt(outfil,buf)
        call afftxt(outfil)
        typel=3
      elseif(exgfmt)then
        call instxt(outfil,'Nom du fichier de la topo 2D :"'            #FR
c       call instxt(outfil,'Name of the topo 2D file :"'                #GB
     +         //namobj(pto)(1:long) // '.fmt"')
        call trunit(nfic2)     ! pour les faces 
        call ouvrir(nfic2,namobj(pto)(1:long)//'.fmt'
     +      ,'FORMATTED,OLD',0,status)
        if(status.ne.0)then
          call instxt(outfil,
     +     'LIRE EMC2:ERREUR a l''ouverture du fichier  xxx.fmt')       #FR
c    +     'LIRE EMC2:ERROR while opening file  xxx.fmt')               #GB
          call afftxt(outfil)
          lnamobj(pto)=0
          call dring
          close(nfic2)
          return
        endif
c       lecture du nombre de points et de faces
        read(nfic2,*,err=998,end=999)nbsobj(pto),nbeobj(pto) ! nombre de POINTS et de FACES 
        if=0
        do i=1,nbeobj(pto)
          read(nfic2,*,err=998,end=999) j,(ff(k),k=1,j),rff
          if(j.eq.4)then
            if=if+1    ! coupe la face en 2 triangles
          endif
        enddo
        rewind(nfic2)
        read(nfic2,*,err=998,end=999)nbsobj(pto),nbeobj(pto) ! nombre de POINTS et de FACES 
        write(buf,'(a,i9)')'Nombre de points a lire : ',nbsobj(pto)     #FR
c       write(buf,'(a,i9)')'Number of points to read : ',nbsobj(pto)    #GB
        call instxt(outfil,buf)
        write(buf,'(a,i9)')'nombre de faces a lire : ',nbeobj(pto)      #FR
c       write(buf,'(a,i9)')'number of faces to read : ',nbeobj(pto)     #GB
        call instxt(outfil,buf)
        write(buf,'(a,i6,a)')'On cree ',if,' faces de plus'             #FR
c       write(buf,'(a,i6,a)')'We create ',if,' more faces'              #GB
        call instxt(outfil,buf)
        call afftxt(outfil)
        nbeobj(pto)=nbeobj(pto)+if    ! nombre d'elements 
        typel=4
      elseif(exftq)then
        call instxt(outfil,'Nom du fichier de la topo 2D :"'            #FR
c       call instxt(outfil,'Name of the topo 2D file :"'                #GB
     +         //namobj(pto)(1:long) // '.ftq"')
        call trunit(nfic2)
        call ouvrir(nfic2,namobj(pto)(1:long)//'.ftq'
     +      ,'FORMATTED,OLD',0,status)
        if(status.ne.0)then
          call instxt(outfil,
     +     'LIRE EMC2:ERREUR a l''ouverture du fichier xxx.ftq')        #FR
c    +     'LIRE EMC2:ERROR while opening file xxx.ftq')                #GB
          call afftxt(outfil)
          lnamobj(pto)=0
          call dring
          close(nfic2)
          return
        endif
c       lecture du nombre de points et de faces
        read(nfic2,*,err=998,end=999) 
     +          nbsobj(pto), nbeobj(pto), nbt, nbq 
        nbeobj(pto)=nbt+2*nbq  ! car il y a des quadrangles
        write(buf,'(a,i9)')'Nombre de points a lire : ',nbsobj(pto)     #FR
c       write(buf,'(a,i9)')'Number of points to read : ',nbsobj(pto)    #GB
        call instxt(outfil,buf)
        write(buf,'(a,i9)')'nombre de faces a lire : ',nbeobj(pto)      #FR
c       write(buf,'(a,i9)')'number of faces to read : ',nbeobj(pto)     #GB
        call instxt(outfil,buf)
        call afftxt(outfil)
        typel=5
      else
        call instxt(outfil,'LIRE EMC2: Fichier inexistant:'             #FR
c       call instxt(outfil,'LIRE EMC2: Inexistant file:'                #GB
     +        //namobj(pto)(1:long))
        call afftxt(outfil)
        lnamobj(pto)=0
        call dring
        status=1
        return
      endif

c           allocation 
      ns=3   ! nombre de sommets par element
      nf=0   ! nombre de faces par element
      na=3   ! nombre d'aretes par element
      lnamobj(pto)=long
      call alloc_obj(pto,status)
        if(status.ne.0)goto 20000
      
      if(infile.eq.non)then
c       creation de la solution "EM2V"; solution vectorielle associee a chaque elements 
       pto3=creer_obj(namobj(pto)(1:long)//'.solv','vect',solu_elm,2)
        if(pto3.le.0)then
          call instxt(outfil,'LIRE_MSH3:ERREUR: Abandon')               #FR
c         call instxt(outfil,'LIRE_MSH3:ERROR: We leave')               #GB
          call afftxt(outfil)
          call dring
          return  ! si plus de place 
        endif
        nbcobj(pto3)=2  ! nombre de champs de la solution
        nbeobj(pto3)=nbeobj(pto)  ! solution aux elements 
        call aldyalc(m,2*nbeobj(pto),adsol(pto3),'lire_emc2 adsol EM2V')      ! solution 
          if(adsol(pto3).le.0)goto 20000 ! solution 

c       creation de la solution "EM2T"; solution tensorielle associee a chaque elements 
        pto5=creer_obj(namobj(pto)(1:long)//'.solt','tens',solu_elm,2)
        if(pto5.le.0)then
         call instxt(outfil,'LIRE_MSH3:ERREUR: Abandon')                #FR
c        call instxt(outfil,'LIRE_MSH3:ERROR: We leave')                #GB
          call afftxt(outfil)
          call dring
          return  ! si plus de place 
        endif
        nbcobj(pto5)=4  ! nombre de champs de la solution
        nbeobj(pto5)=nbeobj(pto)  ! solution aux elements 
        call aldyalc(m,4*nbeobj(pto),adsol(pto5),'lire_emc2 adsol EM2T')      ! solution 
          if(adsol(pto5).le.0)goto 20000 ! solution 

c       creation de la solution "EM2W"; solution vectorielle associee a chaque sommets 
        pto4=creer_obj(namobj(pto)(1:lnamobj(pto))//'.solw','vect'
     +               ,solu_som,2)
        if(pto4.le.0)then
         call instxt(outfil,'LIRE_MSH3:ERREUR: Abandon')                #FR
c        call instxt(outfil,'LIRE_MSH3:ERROR: We leave')                #GB
          call afftxt(outfil)
          call dring
          return  ! si plus de place 
        endif
        nbcobj(pto4)=2  ! nombre de champs de la solution
        nbsobj(pto4)=nbsobj(pto)  ! solution aux sommets 
        call aldyalc(m,2*nbsobj(pto),adsol(pto4),'lire_emc2 adsol EM2W')      ! solution 
          if(adsol(pto4).le.0)goto 20000 ! solution 
     
c       creation de la solution "EM2U"; solution tensorielle associee a chaque sommets 
        pto6=creer_obj(namobj(pto)(1:lnamobj(pto))//'.solu','tens'
     +             ,solu_som,2)
        if(pto6.le.0)then
          call instxt(outfil,'LIRE_MSH3:ERREUR: Abandon')               #FR
c        call instxt(outfil,'LIRE_MSH3:ERROR: We leave')                #GB
          call afftxt(outfil)
          call dring
          return  ! si plus de place 
        endif
        nbcobj(pto6)=4  ! nombre de champs de la solution
        nbsobj(pto6)=nbsobj(pto)  ! solution aux sommets 
        call aldyalc(m,4*nbsobj(pto),adsol(pto6),'lire_emc2 adsol EM2U')      ! solution 
        if(adsol(pto6).le.0)goto 20000 ! solution 
      endif 

      call aldyalc(m,nbsobj(pto),adr1,'lire_emc2 adr1')      ! tableau de travail 1 
        if(adr1.le.0)goto 20000 ! solution 

      call lec_emc2(typel,nfic2,nbsobj(pto),nbeobj(pto),na,nf,ns,if
     + ,m(adtyp(pto)),m(adsom(pto)),m(advoi(pto)),m(adflg(pto))
     + ,m(adorig(pto)),m(adnume(pto)),m(adrefe(pto))
     + ,m(adreff(pto)),xm(adcoor(pto)),m(adrefs(pto)),m(adnum(pto))
     + ,m(adr1)
     + ,m(adsol(pto3)),m(adsol(pto4)),m(adsol(pto5)),m(adsol(pto6))
     + ,status)
      call aldydl(m,adr1)
      if(status.ne.0)then
        goto 20000
      endif
      call extr_msh3(pto,xm(adcoor(pto)),m(adsom(pto)),nbsobj(pto)
     +                  ,nbeobj(pto),dimobj(pto),ns)
c      reation des voisinages
      nhcod=nbeobj(pto)
      call aldyalc(m,nhcod,hcod,'lire_emc2 hcod')       ! hcode 
        if(hcod.le.0)goto 20000
      call aldyalc(m,ns*nbeobj(pto),arets,'lire_emc2 arets')
        if(arets.le.0)goto 20000
      call qnu_voisins(ns,nbeobj(pto),m(adtyp(pto)),m(adsom(pto))
     +      ,m(advoi(pto)),m(adrefe(pto)),nhcod,m(hcod),m(arets)
     +      ,xm(adcoor(pto)),nbsobj(pto),dimobj(pto))
      call aldydl(m,hcod)
      call aldydl(m,arets)

      call instxt(outfil,'Fin de la lecture')
cx      call aldyimc(m)
      return

999   continue
      buf='               END OF FILE dans lecture du nombre de points' #FR
c     buf='               END OF FILE while reading the points number'  #GB
      goto 10000
998   continue
      buf='               ERREUR dans lecture du nombre de points'      #FR
c     buf='               ERROR while reading the number of points'     #GB
     +                                       // ' ou de faces'          #FR
c    +                                       // ' or faces'             #GB
      goto 10000
994   continue
      buf='               END OF FILE dans lecture du nombre de faces'  #FR
c     buf='               END OF FILE while reading the number od faces'#GB
      goto 10000
993   continue
      buf='               ERREUR dans lecture des faces'                #FR
c     buf='               ERROR while reading faces'                    #GB
      goto 10000
992   continue
      buf='               END OF FILE dans lecture des faces'           #FR
c     buf='               END OF FILE while reading faces'              #GB
      goto 10000
991   continue
      buf='               ERREUR Dans allocateur dynamique'             #FR
c     buf='               ERROR In dynamic allocator'                   #GB
      call aldyimc(m)
      goto 10000

10000 continue
      close(nfic2)
      call instxt(outfil,'LIRE EMC2 A DETECTE UNE ERREUR:')             #FR
c     call instxt(outfil,'LIRE EMC2 DETECT A ERROR:')                   #GB
      call instxt(outfil,buf)
      call afftxt(outfil)
      call dring
      status=1
      return
20000 continue ! erreurs d'allocation 
      call instxt(outfil,'LIRE EMC2 A DETECTE UNE ERREUR D''ALLOCATION')#FR
c     call instxt(outfil,'LIRE EMC2 DETECT A ALLOCATOR ERROR')          #GB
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

