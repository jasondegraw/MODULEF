      real function surfsp(iadr)
      integer iadr
c
c     renvoie la valeur de la surface en dessous la spline
c
      include 'emc2_commons.ins'
      include 'ext_flisp.ins'
 
      external surfs
      real surfs
 
      integer pt,i
      real xx(mxnode),yy(mxnode),xx1,yy1,xx2,yy2
 
      surfsp=0.
      call gnin(bd(0,iadr),xx,yy,nbnode(iadr),raison(iadr))
      pt=bd(2,iadr)
      xx1=bd(1,car(pt))
      yy1=bd(2,car(pt))
      pt=last(pt)
      xx2=bd(1,car(pt))
      yy2=bd(2,car(pt))
      do 1 i=1,nbnode(iadr)-2
        surfsp=surfsp+surfs(xx1,yy1,xx(i),yy(i))
        xx1=xx(i)
        yy1=yy(i)
1     continue
      surfsp=surfsp+surfs(xx1,yy1,xx2,yy2)
c      print*,'surfsp=',surfsp
      return
      end
