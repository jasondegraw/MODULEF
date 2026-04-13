      subroutine lookdo
c     visualise touts les domaines
c
      include 'emc2_commons.ins'
      include 'ext_flisp.ins'
c
      integer ptdomn
 
      ptdomn=sdomn
1     continue
      if(ptdomn.ne.nil)then
        call voirdo(ptdomn)
        ptdomn=cdr(ptdomn)
        goto 1
      endif
      return
      end
