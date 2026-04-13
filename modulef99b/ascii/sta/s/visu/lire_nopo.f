      subroutine lire_nopo(pto,nomfic,status)
      integer pto,status
      character*(*) nomfic
c     lit un objet de type NOPO
c   in:
c     pto = adresse de l'objet
c   out:
c     doit mettre a jour:
c       lnamobj(pto)  = nombre de caractere du nom de l'objet
c       namobj(pto)   = nom de l'objet
c       dimobj(pto)    = dimension de l'objet ( 2|3 ) 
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
c       extrem(1:2,1:3,pto) = extremas de l'objet
       include 'td2d.ins'
       include 'bds.ins'
      external find_obj
      integer find_obj
c ======================================================================
      integer nfic,ns
      integer i,j,k,nop5,lnop5,ntacm,niveau,netat,hcod,nhcod,arets
      integer nop2(27)
      character*4 ch4

      lnamobj(pto)=0
      dimobj(pto)=3
      typage(pto)=topologie
      nbeobj(pto)=0
      adtyp(pto) = 0
      adsom(pto) = 0
      advoi(pto) = 0
      adflg(pto) = 0
      adorig(pto)= 0
      adnume(pto)= 0
      adrefe(pto)= 0
      adreff(pto)= 0
      nbsobj(pto)=0
      adcoor(pto)=0
      adrefs(pto)=0
      adnum(pto)=0
      nop5=0
      hcod=0
      arets=0

      k=find_obj(nomfic(1:len(nomfic))
     +           ,typobj(pto),typage(pto),dimobj(pto))
      lnamobj(pto)=len(nomfic)
      namobj(pto)=nomfic
      status=0
      if(k.gt.0)then
        call instxt(outfil,
     +'L''objet "'//namobj(pto)(1:lnamobj(pto))//'" est deja present.') #FR
c    +'Object "'//namobj(pto)(1:lnamobj(pto))//'" is still here.')      #GB
        call instxt(outfil,'Avec comme type: "'//typobj(pto)//'"')      #FR
c       call instxt(outfil,'With type: "'//typobj(pto)//'"')            #GB
        call afftxt(outfil)
        call dring
        lnamobj(pto)=0
        status=2
        return  ! l'objet existe deja 
      endif

      call instxt(outfil
     +,'Nom du fichier NOPO:"'//namobj(pto)(1:lnamobj(pto))//'"')       #FR
c    +,'Name of the file NOPO:"'//namobj(pto)(1:lnamobj(pto))//'"')     #GB
      call trunit (nfic)
      call ouvrir(nfic,namobj(pto)(1:lnamobj(pto))//'.nopo'
     +          ,'OLD,UNFORMATTED',0,status)
      if(status.ne.0)then
        call instxt(outfil,'LIRE NOPO:ERREUR a l''ouverture du fichier')#FR
c       call instxt(outfil,'LIRE NOPO:ERROR while opening file')        #GB
        call instxt(outfil,namobj(pto)(1:lnamobj(pto))//'.nopo')
        print*,'LIRE NOPO:ERREUR a l''ouverture du fichier '            #FR
c       print*,'LIRE NOPO:ERROR while opening file '                    #GB
     +        //namobj(pto)(1:lnamobj(pto))//'.nopo'
        call dring
        status=1
        goto 1000
      endif
      rewind (nfic)
      read (nfic,err=1001,end=1000)
      read (nfic,err=1002,end=1000) j,(ch4,i=1,29),niveau,netat,ntacm
      if(ch4.ne.'NOPO') then
        call instxt(outfil
     +     ,'On n"a pas lu une SD. NOPO mais "'//ch4//'"')              #FR
c    +     ,'We have not read a DS. NOPO but a "'//ch4//'"')            #GB
        status=-1
        goto 1000
      endif
      print *,' nombre de tableaux associes :',ntacm,niveau             #FR
c     print *,' number of associated arrays :',ntacm,niveau             #GB
      if(ntacm.gt.0) then
        do 5 i=0,ntacm
          read (nfic,end=1000)
5       continue
      endif
      read (nfic,err=1003,end=1000) j,(nop2(i),i=1,27)
      do i=1,27
         print*,i,' nop2(',i,')=',nop2(i)
      enddo
      
      if(nop2(4).ne.1)then
        print*,'NCOPNP=',nop2(4),' .ne. 1'
        call instxt(outfil,'On ne sait lire que du P1 ou du Q1')        #FR
c       call instxt(outfil,'We only know how to read P1 or Q1')         #GB
        status=-1
        goto 1000
      endif
      dimobj(pto)=nop2(1)
      nbeobj(pto)=nop2(5)
      nbsobj(pto)=nop2(22)
      print*,' dimobj=',dimobj(pto)
      if(dimobj(pto).eq.2)then
        ns=3
        if(nop2(9).ne.0)then
          print*,' quadrangles 2D:',nop2(9)
          nbeobj(pto)=nbeobj(pto)+nop2(9) ! car chaque quadrangle donne 2 triangles 
        endif
      else
        ns=4
        if(nop2(11).ne.0.or.nop2(12).ne.0)then
          print*,'pentaedres:',nop2(11),' hexaedres:',nop2(12)
          call instxt(outfil,'On ne sait lire que des tetraedres')      #FR
c         call instxt(outfil,'We only know how to read tetraedrons')    #GB
          status=-2
          goto 1000
        endif
        if(nop2(9).ne.0)then ! il y a des quadrangles
          print*,' quadrangles 3D:',nop2(9)
          nbeobj(pto)=nbeobj(pto)+nop2(9) ! car chaque quadrangle donne 2 triangles
        endif 
      endif
c           allocation 
      call alloc_obj(pto,status)
       if(status.ne.0)goto 20000
      call aldyalc(m,nop2(26),nop5,'lire_nopo nop5')      ! tableau de travail 1 
        if(nop5.le.0)goto 20000 ! solution 


      if(nop2(25).gt.0) read (nfic,end=1000)
      read (nfic) j,(xm(adcoor(pto)+i-1),i=1,dimobj(pto)*nbsobj(pto))
      call qextrm(xm(adcoor(pto)),nbsobj(pto),dimobj(pto),pto)
      print *,'fin lecture nopo4 (coor)'
      read (nfic,err=1000,end=1000) lnop5,(m(nop5+i-1),i=1,lnop5)
c      print*,'lnop5=',lnop5,' nop5=',nop5
      call mk_nopo(m(nop5),lnop5,nop2
     + ,nbsobj(pto),nbeobj(pto),dimobj(pto),ns
     + ,m(adtyp(pto)),m(adsom(pto)),m(advoi(pto)),m(adflg(pto))
     + ,m(adorig(pto)),m(adnume(pto)),m(adrefe(pto))
     + ,m(adreff(pto)),m(adrefs(pto)),m(adnum(pto)) )
      close(nfic)
      call aldydl(m,nop5)
c     creation des voisinages
      nhcod=nbeobj(pto)
      call aldyalc(m,nhcod,hcod,'lire_nopo hcod')       ! hcode 
        if(hcod.le.0)goto 20000
      call aldyalc(m,ns*nbeobj(pto),arets,'lire_nopo arets')
        if(arets.le.0)goto 20000
      call qnu_voisins(ns,nbeobj(pto),m(adtyp(pto)),m(adsom(pto))
     +           ,m(advoi(pto)),m(adrefe(pto)),nhcod,m(hcod),m(arets)
     +           ,xm(adcoor(pto)),nbsobj(pto),dimobj(pto))
      call instxt(outfil,'Fin de la lecture')
      call aldydl(m,hcod)
      call aldydl(m,arets)
cx      call aldyimc(m)
      return

1001  continue
      call instxt(outfil,
     +    'ERREUR: LECTURE NOPO 1er enregistrement bidon')              #FR
c    +    'ERROR: READING NOPO in 1rst record')                         #GB
      print*,
     +    'ERREUR: LECTURE NOPO 1er enregistrement bidon'               #FR
c    +    'ERROR: READING NOPO in 1rst record'                          #GB
      goto 1000
1002  continue
      call instxt(outfil,
     +  'ERREUR: LECTURE NOPO 2  ch4')                                  #FR
c    +  'ERROR: READING NOPO 2  ch4')                                   #GB
      print*,
     +  'ERREUR: LECTURE NOPO 2  ch4'                                   #FR
c    +  'ERROR: READING NOPO 2  ch4'                                    #GB
      goto 1000
1003  continue
      call instxt(outfil,
     +     'ERREUR: LECTURE NOPO 3  nop2')                              #FR
c    +     'ERROR: READING NOPO 3  nop2')                               #GB
      print*,
     +     'ERREUR: LECTURE NOPO 3  nop2'                               #FR
c    +     'ERROR: READING NOPO 3  nop2'                                #GB
      goto 1000
1000  continue
      call instxt(outfil,
     +    'WARNING: LECTURE NOPO TYPES /= TETRAEDRES '                  #FR
c    +    'WARNING: READING NOPO TYPES /= TETRAEDRONS '                 #GB
     +    // namobj(pto)(1:lnamobj(pto))//'.nopo')
      print*,
     +    'WARNING: LECTURE NOPO TYPES /= TETRAEDRES '                  #FR
c    +    'WARNING: READING NOPO TYPES /= TETRAEDRONS '                 #GB
     +    // namobj(pto)(1:lnamobj(pto))//'.nopo'
      close(nfic)
      call afftxt(outfil)
      return

20000 continue ! erreurs d'allocation 
      call instxt(outfil,
     +         'LIRE NOPO A DETECTE UNE ERREUR D''ALLOCATION')          #FR
c    +         'LIRE NOPO  DETECT A ALLOCATOR ERROR')                   #GB
      call instxt(outfil,'ON DESALOUE')                                 #FR
c     call instxt(outfil,'WE DEALLOCATE')                               #GB
      call afftxt(outfil)
      call dring
      status=3
      lnamobj(pto)=0
      call de_alloc(pto)
      if(nop5.gt.0)call aldydl(m,nop5)
      if(hcod.gt.0)call aldydl(m,hcod)
      if(arets.gt.0)call aldydl(m,arets)
      call aldyimc(m)    ! etat du super tableau 
      call afftxt(outfil)
      close(nfic)
      end
