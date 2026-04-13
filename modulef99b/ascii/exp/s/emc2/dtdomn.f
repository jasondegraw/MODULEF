      subroutine dtdomn(ptdomn)
      integer ptdomn
c
c     detruit le domaine ptdomn
c
      include 'emc2_commons.ins'
      include 'ext_flisp.ins'
c
      sdomn=removx(car(ptdomn),sdomn)
      if(ptdomn.ne.nil)then
        call freel(car(car(car(ptdomn))))
        call freel(car(car(ptdomn)))
        call freel(car(ptdomn))
      endif
      end
