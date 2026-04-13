      subroutine outext(ich)
      character*(*) ich
c     elle imprime le text ich sur lo    (32 bits)
c     les delimiteurs de fin sont: !  |
      i=index(ich,' ')
      if(i.eq.0) i=len(ich)
      call wrcart(ich,i)
      end
