c     f_lisp
      subroutine freel(pt)
      integer pt
c
c     libere la liste pt ( met pt a nil )
c
      include 'cmmlistes.ins'
      integer last
      external last
c
      if(pt.ne.nil)then
        cdr(last(pt))=free
        free=pt
        pt=nil
      endif
      end
