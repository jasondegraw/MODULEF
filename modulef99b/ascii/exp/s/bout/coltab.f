      subroutine coltab(i,bonoff,colfnd,coltxt)
      integer i,colfnd,coltxt
      logical bonoff
c    en in:
c       i    = index dans tcbut
c     bonoff = flag pour prendre on ou off
c    en out:
c       colfnd = numero de couleur du fond
c       coltxt = numero de couleur du text
       include 'boutons.ins'
C ======================================================================
      integer nbcol

      call inbcol(nbcol)
      if(nbcol.eq.2)then  ! cas du noir et blanc 
        colfnd=0   ! fond off
        coltxt=1   ! text off 
      else  ! cas de la couleur.... 
        if(bonoff)then 
          colfnd=tcbut(3,i)   ! fond on
          coltxt=tcbut(4,i)   ! text on 
        else
          colfnd=tcbut(1,i)   ! fond off
          coltxt=tcbut(2,i)   ! text off 
        endif
      endif
      end  
