      subroutine lire_geom(pto,nomfic,status)
      integer pto,status
      character*(*) nomfic
c     lit un objet de type GEOM
c   in:
c     pto = adresse de l'objet
c   out:
c     doit mettre a jour:
c       lnamobj(pto)  = nombre de caractere du nom de l'objet
c       namobj(pto)   = nom de l'objet
c       dimobj(pto)   = dimension de l'objet ( 2|3 ) 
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
      integer i,k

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
      do i=1,3
        extrem(1,i,pto)=0.
        extrem(2,i,pto)=1.
      enddo
      k=find_obj(nomfic(1:len(nomfic))
     +           ,typobj(pto),typage(pto),dimobj(pto))
      lnamobj(pto)=len(nomfic)
      namobj(pto)=nomfic
      status=0
      if(k.gt.0)then
        call instxt(outfil,
     +'L''objet "'//namobj(pto)(1:lnamobj(pto))//'" est deja present.')
        call instxt(outfil,'Avec comme type: "'//typobj(pto)//'"')
        call afftxt(outfil)
        call dring
        lnamobj(pto)=0
        status=1
        return  ! l'objet existe deja 
      endif

      end
