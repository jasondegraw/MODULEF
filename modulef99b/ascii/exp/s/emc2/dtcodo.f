      subroutine dtcodo(ptdomn,ptcomp)
      integer ptdomn,ptcomp
c
c     elle retire la composante ptcomp au domaine ptdomn
c
      include 'emc2_commons.ins'
      include 'ext_flisp.ins'
c
      if(ptdomn.ne.nil)then
        cdr(car(ptdomn))=removx(ptcomp,cdr(car(ptdomn)))
      endif
      end
