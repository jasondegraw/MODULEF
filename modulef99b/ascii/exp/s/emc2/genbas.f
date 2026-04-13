      subroutine  genbas(label,ax,ptcomp)
      integer label,ptcomp
      real ax(0:5)
c     on prend la composante ptcomp
c     et on considere que l'axe de rotation est l'axe ax (droite)
c
      include 'emc2_commons.ins'
      include 'ext_flisp.ins'
      call  genba1(label,ax,ptcomp
     +            ,xwork(1)
     +            ,xwork(mxbd+1)
     +            ,xwork(2*mxbd+1)
     +            ,xwork(3*mxbd+1)
     +            ,work(4*mxbd+1)
     +            )
      end
