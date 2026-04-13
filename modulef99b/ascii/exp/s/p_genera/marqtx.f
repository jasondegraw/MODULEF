      subroutine marqtx(x,y,bas,haut,chfr)
      real x,y,bas,haut,chfr
c     trace le curseur d'entree en x,y de hauteur descendant de hbas et montant de haut
c ======================================================================
       
      call linsrn(x,y-bas,x,y+haut)
      call linsrn(x,y+haut,x+chfr,y+haut+chfr)
      call linsrn(x,y+haut,x-chfr,y+haut+chfr)
      call linsrn(x,y-bas,x+chfr,y-bas-chfr)
      call linsrn(x,y-bas,x-chfr,y-bas-chfr)
      end
