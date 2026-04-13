      subroutine lire_tae(pto,nomfic,status)
      integer pto,status
      character*(*) nomfic
c     lit un objet de type TAE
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
      external find_obj
      integer find_obj
c ======================================================================
      integer i,k,nb

      lnamobj(pto)=0
      dimobj(pto)=3
      typage(pto)=solu_elm
      nbcobj(pto)=1
      nbsobj(pto)=0
      nbeobj(pto)=0
      adsol(pto)=0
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

c      lecture des nb valeurs
       nb=0

      if(nbcobj(pto).eq.1)then
        typobj(pto)='scal'
      elseif(nbcobj(pto).eq.dimobj(pto))then
        typobj(pto)='vect'
      elseif(nbcobj(pto).eq.dimobj(pto)**2)then
        typobj(pto)='tens'
      else
        typobj(pto)='xxx'
        call instxt(outfil,'Type de la solution = indefini')
        call afftxt(outfil)
        call dring
      endif
      if(typage(pto).eq.solu_elm)then
        nbeobj(pto)=nb
        nbsobj(pto)=0
      else
        nbsobj(pto)=nb
        nbeobj(pto)=0
      endif

      end
