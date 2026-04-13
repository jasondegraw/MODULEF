      subroutine lire_c(pto,nomfic,status)
      integer pto,status
      character*(*) nomfic
c     lit un objet de type Curve (fonc)   ( xxx )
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
      integer k,nfic2,long,nbl,nbc,nbp,dimm,refe
      logical exst
      character*256 buf
      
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

      call instxt(outfil,'Nom du fichier de la topo 2D :"'              #FR
c     call instxt(outfil,'Name of the topo 2D file :"'                  #GB
     +         //namobj(pto)(1:long)//'.fonc"')

      inquire(file=namobj(pto)(1:long)//'.fonc',exist=exst)
      if(.not. exst)then
        call instxt(outfil,'LIRE Curve: Fichier inexistant:'            #FR
c       call instxt(outfil,'LIRE Curve: inexistant file:'               #GB
     +        //namobj(pto)(1:long)//'.fonc')
        call afftxt(outfil)
        call dring
        lnamobj(pto)=0
        status=1
        return
      endif
      call trunit(nfic2)     ! pour les faces 
      call ouvrir(nfic2,namobj(pto)(1:long)//'.fonc','FORMATTED,OLD',0
     +      ,status)
      if(status.ne.0)then
        call instxt(outfil,
     +   'LIRE Curve:ERREUR a l''ouverture du fichier')                 #FR
c    +   'LIRE Curve:ERROR while opening file')                         #GB
        call afftxt(outfil)
        lnamobj(pto)=0
        call dring
        close(nfic2)
        return
      endif

c     lecture de la dimension du nombre de colonnes et de lignes et la refe
      read(nfic2,*,err=998,end=999)dimm,nbc,nbl,nbp,refe ! nombre de POINTS
      nbsobj(pto)=nbc*nbl*nbp
      write(buf,'(a,i9)')'Reference de l''objet : ',refe                #FR
c     write(buf,'(a,i9)')'Object reference : ',refe                     #GB
      call instxt(outfil,buf)
      write(buf,'(a,i9)')'Nombre de points a lire : ',nbsobj(pto)       #FR
c     write(buf,'(a,i9)')'Number of points to read : ',nbsobj(pto)      #GB
      call instxt(outfil,buf)
      write(buf,'(a,i6)')'Dimension de la fonction : ',dimm             #FR
c     write(buf,'(a,i6)')'Dimension of the function : ',dimm            #GB
      call instxt(outfil,buf)
      if(nbl.gt.1.and.nbp.eq.1)then
        write(buf,'(a,i6)')'Nombre de colonnes de la surface : ',nbc    #FR
c       write(buf,'(a,i6)')'Number of columns of the surface : ',nbc    #GB
        call instxt(outfil,buf)
        write(buf,'(a,i6)')'Nombre de lignes de la surface : ',nbl      #FR
c       write(buf,'(a,i6)')'Number of lines of the surface : ',nbl      #GB
        call instxt(outfil,buf)
      elseif(nbl.gt.1.and.nbp.gt.1)then
        write(buf,'(a,i6)')'Nombre de colonnes du volume : ',nbc        #FR
c       write(buf,'(a,i6)')'Number of columns of the volume : ',nbc     #GB
        call instxt(outfil,buf)
        write(buf,'(a,i6)')'Nombre de lignes du volume : ',nbl          #FR
c       write(buf,'(a,i6)')'Number of lines of the volume : ',nbl       #GB
        call instxt(outfil,buf)
        write(buf,'(a,i6)')'Nombre de plans du volume : ',nbp           #FR
c       write(buf,'(a,i6)')'Number of plans of the volume : ',nbp       #GB
        call instxt(outfil,buf)
      endif
      call afftxt(outfil)
      dimobj(pto)=max(2,dimm)
      if(nbl.eq.1.and.nbp.eq.1)then
        nbeobj(pto)=nbc-1
      elseif(nbl.gt.1.and.nbp.eq.1)then
        nbeobj(pto)=2*(nbc-1)*(nbl-1)
      elseif(nbl.gt.1.and.nbp.gt.1)then
        nbeobj(pto)=6*(nbc-1)*(nbl-1)*(nbp-1)
      endif
      write(buf,'(a,i9)')'Nombre d''elements crees : ',nbeobj(pto)      #FR
c     write(buf,'(a,i9)')'Number of elements created : ',nbeobj(pto)    #GB
      call instxt(outfil,buf)

c           allocation 
      lnamobj(pto)=long
      call alloc_obj(pto,status)
        if(status.ne.0)goto 20000
      do k=1,nbeobj(pto)
        m(adrefe(pto)+k-1)=refe   ! affecte reference aux elements
      enddo
      call lec_c(pto,nfic2,nbsobj(pto),nbeobj(pto),dimobj(pto)
     +          ,dimm,nbc,nbl,nbp
     + ,m(adtyp(pto)),m(adsom(pto)),m(advoi(pto)),m(adflg(pto))
     + ,m(adorig(pto)),m(adnume(pto)),m(adrefe(pto))
     + ,m(adreff(pto)),m(adcoor(pto)),m(adrefs(pto)),m(adnum(pto))
     + ,status)
      if(status.ne.0)then
        goto 20000
      endif

      call instxt(outfil,'Fin de la lecture')                           #FR
c     call instxt(outfil,'Fin de la lecture')                           #GB
cx      call aldyimc(m)
      return

999   continue
      buf='               END OF FILE dans lecture du nombre de points' #FR
c     buf='              END OF FILE while reading the number of points'#GB
      goto 10000
998   continue
      buf='               ERREUR dans lecture du nombre de points'      #FR
c     buf='               ERROR while reading the number of points'     #GB
     +                                       // ' ou de faces'          #FR
c    +                                       // ' or faces'             #GB
      goto 10000

10000 continue
      close(nfic2)
      call instxt(outfil,'LIRE Curve A DETECTE UNE ERREUR:')            #FR
c     call instxt(outfil,'LIRE Curve DETECT A ERROR:')                  #GB
      call instxt(outfil,buf)
      call afftxt(outfil)
      call dring
      status=1
      return
20000 continue ! erreurs d'allocation 
      call instxt(outfil,
     +    'LIRE Curve A DETECTE UNE ERREUR D''ALLOCATION')              #FR
c    +    'LIRE Curve DETECT A ALLOCATOR ERROR')                        #GB
      call instxt(outfil,'ON DESALOUE')                                 #FR
c     call instxt(outfil,'WE DEALLOCATE')                               #GB
      call afftxt(outfil)
      call dring
      status=1
      lnamobj(pto)=0
      call de_alloc(pto)
      call aldyimc(m)    ! etat du super tableau 
      end
