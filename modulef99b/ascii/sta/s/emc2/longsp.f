      real function longsp(iadr)
      integer iadr
c
c     retourne la longueur de la spline iadr
c
      include 'emc2_commons.ins'
      include 'ext_flisp.ins'
c
      real densit,xsp(0:mxpdef),ysp(0:mxpdef),xgen(maxgen),ygen(maxgen)
      integer tgen(1:mxpdef)
      integer ptt,n,nbgen,i
 
      ptt=bd(2,iadr)
      n=0
3     continue
      if(ptt.ne.nil)then
        n=n+1
        if(n.le.mxpdef)then
          xsp(n)=bd(1,car(ptt))
          ysp(n)=bd(2,car(ptt))
          ptt=cdr(ptt)
          goto 3
        endif
      endif
      densit=1.
      call genspl(xsp,ysp,n,eps,densit,xgen,ygen,maxgen
     +                                   ,nbgen,tgen)
      longsp=0.
      do 4 i=1,nbgen-1
       longsp=longsp+sqrt((xgen(i)-xgen(i+1))**2+(ygen(i)-ygen(i+1))**2)
4     continue
      end
