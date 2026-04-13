      subroutine lire_msh2(pto,nomfic,status)
      integer pto,status
      character*(*) nomfic
c     lit un objet de type MSH2   ( xxx.point xxx.faces )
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
      external get_obj
      integer get_obj
      external find_obj
      integer find_obj
c ======================================================================
      integer k,nfic1,nfic2,long,indx,if,is
      character*256 buf
      integer ff(128),nbss,na,nf,ns
      integer hcod,nhcod,arets
      logical exst

      dimobj(pto)=3                 ! dimension de l'objet 
      typage(pto)=topologie
      long=len(nomfic)
      k=find_obj(nomfic(1:long)
     +           ,typobj(pto),typage(pto),dimobj(pto))
      namobj(pto)=nomfic(1:long)
      status=0
      if(k.gt.0)then
        call instxt(outfil,
     +'L''objet "'//namobj(pto)(1:long)//'" est deja present.')
        call instxt(outfil,'Avec comme type: "'//typobj(pto)//'"')
        call afftxt(outfil)
        call dring
        status=1
        return  ! l'objet existe deja 
      endif

      call instxt(outfil,'Nom du fichier de la topo 3D :"'              #FR
c     call instxt(outfil,'Name of the topo 3D file :"'                  #GB
     +         //namobj(pto)(1:long) // '.faces"')
      call instxt(outfil
     +                ,'Nom du fichier des points :"'                   #FR
c    +                ,'Name of the points file :"'                     #GB
     +               //namobj(pto)(1:long)//'.points"')

      inquire(file=namobj(pto)(1:long)//'.points',exist=exst)
      if(.not. exst)then
        call instxt(outfil,'LIRE MSH2: Fichier inexistant:'             #FR
c       call instxt(outfil,'LIRE MSH2: Inexistant file:'                #GB
     +        //namobj(pto)(1:long)//'.points')
        call afftxt(outfil)
        call dring
        status=1
        return
      endif
      call trunit(nfic1)     ! pour les points 
      call ouvrir(nfic1,namobj(pto)(1:long)//'.points','FORMATTED,OLD',0
     +    ,status)
      if(status.ne.0)then
        call instxt(outfil,
     +   'LIRE MSH2:ERREUR a l''ouverture des points')                  #FR
c    +   'LIRE MSH2:ERROR while opening points file')                   #GB
        call afftxt(outfil)
        call dring
        return
      endif

      inquire(file=namobj(pto)(1:long)//'.faces',exist=exst)
      if(.not. exst)then
        call instxt(outfil,'LIRE MSH2: Fichier inexistant:'             #FR
c       call instxt(outfil,'LIRE MSH2: Inexistant file:'                #GB
     +        //namobj(pto)(1:long)//'.faces')
        call afftxt(outfil)
        call dring
        status=1
        return
      endif
      call trunit(nfic2)     ! pour les faces 
      call ouvrir(nfic2,namobj(pto)(1:long)//'.faces','FORMATTED,OLD',0
     +      ,status)
      if(status.ne.0)then
        call instxt(outfil,
     +   'LIRE MSH2:ERREUR a l''ouverture des faces')                   #FR
c    +   'LIRE MSH2:ERROR while opening faces file')                    #GB
        call afftxt(outfil)
        call dring
        close(nfic1)
        return
      endif

      hcod=0
      arets=0
c     lecture du nombre de points
      read(nfic1,*,err=998,end=999)nbsobj(pto)         ! nombre de POINTS 
      write(buf,'(a,i9)')'Nombre de points a lire : ',nbsobj(pto)       #FR
c     write(buf,'(a,i9)')'Number of points to read : ',nbsobj(pto)      #GB
      call instxt(outfil,buf)
c     lecture du nombre de faces
      read(nfic2,*,err=995,end=994)nbeobj(pto)        ! nombre de FACES 
      write(buf,'(a,i9)')'nombre de faces a lire : ',nbeobj(pto)        #FR
c     write(buf,'(a,i9)')'number of faces to read : ',nbeobj(pto)       #GB
      call instxt(outfil,buf)
      call afftxt(outfil)
      if(nbsobj(pto).le.0 .or. nbeobj(pto).le.0)then
        call instxt(outfil,
     +   'LIRE MSH2:ERREUR fichier vide')                               #FR
c    +   'LIRE MSH2:ERROR empty file')                                  #GB
        call afftxt(outfil)
        call dring
        close(nfic1)
        return
      endif

c     premiere lecture des faces pour evaluer combien on cree de points et de faces
      if=0    ! nombre de faces crees en plus 
      is=0    ! nombre de sommets crees en plus
      do indx=1,nbeobj(pto)
        read(nfic2,*,err=993,end=992)nbss,(ff(k),k=1,nbss)
        if(nbss.le.1)then 
          print*,'ERREUR  FACE',indx,' NOMBRE DE SOMMETS=',NBSS,ff(1)   #FR
c         print*,'ERROR  FACE',indx,' NUMBER OF VERTEX=',NBSS,ff(1)     #GB
          return
        elseif(nbss.eq.4)then ! on cree 2 faces triangulaires
          if=if+1
        elseif(nbss.gt.4)then  ! on etoile a partir du barycentre 
         is=is+1
         if=if+nbss-1
        endif
      enddo
      rewind(nfic2)
      read(nfic2,*,err=995,end=994)nbeobj(pto)        ! nombre de FACES 
      write(buf,'(a,i6,a)')'On cree ',is,' sommets de plus'             #FR
c     write(buf,'(a,i6,a)')'We create ',is,' more vertex'               #GB
      call instxt(outfil,buf)
      write(buf,'(a,i6,a)')'On cree ',if,' faces de plus'               #FR
c     write(buf,'(a,i6,a)')'We create ',if,' more faces'                #GB
      call instxt(outfil,buf)
      call afftxt(outfil)
      nbsobj(pto)=nbsobj(pto)+is    ! nombre de points 
      nbeobj(pto)=nbeobj(pto)+if    ! nombre d'elements 
c           allocation 
      ns=3   ! nombre de sommets par element
      nf=0   ! nombre de faces par element
      na=3   ! nombre d'aretes par element
      lnamobj(pto)=long
      call alloc_obj(pto,status)
        if(status.ne.0)goto 20000
      call lec_msh2(nfic1,nfic2,is,if,nbsobj(pto),nbeobj(pto),na,nf,ns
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
      call aldyalc(m,nhcod,hcod,'lire msh2 hcod')       ! hcode 
        if(hcod.le.0)goto 20000
      call aldyalc(m,ns*nbeobj(pto),arets,'lire msh2 arets')
        if(arets.le.0)goto 20000
      call qnu_voisins(ns,nbeobj(pto),m(adtyp(pto)),m(adsom(pto))
     +      ,m(advoi(pto)),m(adrefe(pto)),nhcod,m(hcod),m(arets)
     +      ,xm(adcoor(pto)),nbsobj(pto),dimobj(pto))
      call aldydl(m,hcod)
      hcod=0
      call aldydl(m,arets)
      arets=0
      call instxt(outfil,'Fin de la lecture')
cx      call aldyimc(m)
      return

999   continue
      buf='               END OF FILE dans lecture du nombre de points' #FR
c     buf='              END OF FILE while reading the number of points'#GB
      goto 10000
998   continue
      buf='               ERREUR dans lecture du nombre de points'      #FR
c     buf='               ERROR while reading the number of points'     #GB
      goto 10000
995   continue
      buf='               ERREUR dans lecture du nombre de faces'       #FR
c     buf='               ERROR while reading the number of faces'      #GB
      goto 10000
994   continue
      buf='               END OF FILE dans lecture du nombre de faces'  #FR
c     buf='               END OF FILE while reading the number of faces'#GB
      goto 10000
993   continue
      buf='               ERREUR dans lecture des faces'                #FR
c     buf='               ERREUR while reading faces'                   #GB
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
      close(nfic1)
      close(nfic2)
      call instxt(outfil,'LIRE MSH2 A DETECTE UNE ERREUR:')             #FR
c     call instxt(outfil,'LIRE MSH2 DETECT A ERROR:')                   #GB
      call instxt(outfil,buf)
      call afftxt(outfil)
      call dring
      status=1
      return
20000 continue ! erreurs d'allocation 
      call instxt(outfil,'LIRE MSH2 A DETECTE UNE ERREUR D''ALLOCATION')#FR
c     call instxt(outfil,'LIRE MSH2 DETECT A ALLOCATOR ERROR')          #GB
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
c=====================================================================
      subroutine ecrire_msh2(namobj
     +                       ,nbs,nbe,som,vois,coor)
      character*(*) namobj
      integer nbs,nbe
      integer som(4,nbe),vois(4,nbe)
      real coor(3,nbs)

      integer i,j,k,nfic,lnom,status
      character *256 nom

      lnom=len(namobj)
      k=0
      do i=1,lnom  
        if(namobj(i:i).ne.'/')then
          k=k+1
          nom(k:k)=namobj(i:i)
        else
          k=0
        endif
      enddo
      lnom=k
      call trunit(nfic)
      call ouvrir(nfic,nom(1:lnom)//'.simp','FORMATTED',0
     +      ,status)
      if(status.ne.0)then
        print*,'ECRIRE MSH2:ERREUR a l''ouverture des simplexes'
     +    ,' sur "',nom(1:lnom)//'.simp','"'
        call dring
        close(nfic)
        return
      endif
      print*,'ECRIRE MSH2 "',nom(1:lnom)//'.simp','"'
      write(nfic,*)nbe,nbs
      do i=1,nbe   ! vois en norme simplexe
        write(nfic,*)(som(j,i),j=1,3)
     +              ,abs(vois(2,i)),abs(vois(3,i)),abs(vois(1,i))
      enddo
      do i=1,nbs
        write(nfic,*)(coor(j,i),j=1,3)
      enddo
      close(nfic)
      end
