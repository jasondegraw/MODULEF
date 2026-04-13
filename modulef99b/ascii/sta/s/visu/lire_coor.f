      subroutine lire_coor(pto,nomfic,status)
      integer pto,status
      character*(*) nomfic
c     lit un objet de type COOR
c   in:
c     pto = adresse de l'objet
c   out:
c     doit mettre a jour:
c       lnamobj(pto)  = nombre de caractere du nom de l'objet
c       namobj(pto)   = nom de l'objet
c       dimobj(pto)   = dimension de l'objet ( 2|3 ) 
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
      integer i

      lnamobj(pto)=0
      dimobj(pto)=3
      nbsobj(pto)=0
      adcoor(pto)=0
      adrefs(pto)=0
      adnum(pto)=0
      do i=1,3
        extrem(1,i,pto)=0.
        extrem(2,i,pto)=1.
      enddo
      end
