      subroutine freed(ptdomn)
      integer ptdomn
c
c     libere le domaine ptdomn
c
      include 'emc2_commons.ins'
      include 'ext_flisp.ins'
c
      integer pt1
 
c     recherche du precedant de ptdomn
      pt1=sdomn
1     continue
      if(pt1.ne.nil)then
        if(cdr(pt1).eq.ptdomn)then
          cdr(pt1)=cdr(ptdomn)
          call freel(car(car(car(ptdomn))))
          call freel(car(car(ptdomn)))
          call freel(car(ptdomn))
          call back(ptdomn)
          ptdomn=nil
          return
        endif
        pt1=cdr(pt1)
        goto 1
      endif
      call scrtch('Domaine introuvable?...')
      ptdomn=nil
      return
      end
