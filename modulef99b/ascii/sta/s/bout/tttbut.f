      subroutine tttbut(txt,n,x,y)
c       trace un texte en evitant que les caracteres ne soient interpretes
c       comme des centres
      character*(*) txt
      integer n
      real x,y
c ======================================================================
            
      character*3 text

      if(n.eq.1.and.(
     +                txt(1:1).eq.'0'.or.
     +                txt(1:1).eq.'o'.or.
     +                txt(1:1).eq.'O'.or.
     +                txt(1:1).eq.'.'.or.
     +                txt(1:1).eq.'*'.or.
     +                txt(1:1).eq.'X'.or.
     +                txt(1:1).eq.'x'.or.
     +                txt(1:1).eq.'+' )
     +)then
        text=' '
        text(2:2)=txt(1:1)
        call txtsrn(text,3,x,y)
      else
        call txtsrn(txt,n,x,y)
      endif
      end
