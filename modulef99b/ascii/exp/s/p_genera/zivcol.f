      subroutine zivcol(colin,colout)
      integer colin,colout
c     calcule la couleur inverse de colin et la sort dans colout
c     c'est a dire la couleur ayant le plus grand constraste avec colin
 
      integer coul
      real r,v,b,r1,v1,b1
 
      call inqnco(coul)
      call ligh3(-1,-1,colin)
      call inqcol(r,v,b)
      call zivrvb(r,v,b,r1,v1,b1)
      call setcol(r1,v1,b1)
      call inqnco(colout)
      call ligh3(-1,-1,coul)
      end
