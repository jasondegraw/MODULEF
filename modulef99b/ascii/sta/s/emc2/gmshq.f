      subroutine gmshq(topwork,ptdomn,nssd,err)
      integer topwork, ptdomn,nssd,err
      include 'emc2_commons.ins'
      integer k
      k = topwork+1
      call gmshq0(ptdomn,nssd,err,
     +               xwork(k          ),xwork(k+mxnode*1 ),
     +               xwork(k+mxnode*2 ),xwork(k+mxnode*3 ),
     +               xwork(k+mxnode*4 ),xwork(k+mxnode*5 ),
     +               xwork(k+mxnode*6 ),xwork(k+mxnode*7 ),
     +               xwork(k+mxnode*8 ),xwork(k+mxnode*9 ),
     +               xwork(k+mxnode*10),xwork(k+mxnode*11),
     +               xwork(k+mxnode*12),xwork(k+mxnode*13),
     +               work(k+mxnode*14        ),
     +               work(k+mxnode*14+1*nbpmx)
     +               )
      end
