c---------------------------------------------------------------
      subroutine rdcart (buf)
      character*80 buf
      read 100,(buf(i:i),i=1,80)
100   format(80a1)
      return
      end
