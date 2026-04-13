      logical function drawsp(sp)
      real sp(0:4)
c
c     trace la spline sp: sp(1)=nombre de sommets, sp(2)=tete liste somm
c
      include 'emc2_commons.ins'
      include 'ext_flisp.ins'
c
       external traspl
       logical  traspl
 
      integer pt,n,preced,pt1
      real xsp(0:mxpdef),ysp(0:mxpdef),densit
      real tg1(2),tg2(2),pp(2)
 
      pt=sp(2)
      n=0
      preced=nil
1     continue
      if(pt.ne.nil)then
         n=n+1
         if(n.le.mxpdef)then
           xsp(n)=bd(1,car(pt))
           ysp(n)=bd(2,car(pt))
c          teste si 2 points identiques en sequence
           if(n.gt.1)then
             if(sqrt((xsp(n)-xsp(n-1))**2+(ysp(n)-ysp(n-1))**2).le.eps)
     +       then
c              degenerescence
               if(preced.ne.nil)then
                 cdr(preced)=cdr(pt)
               else
                 sp(2)=cdr(pt)
               endif
               pt1=pt
               pt=cdr(pt)
               call back(pt1)
               sp(1)=length(int(sp(2)))
               n=n-1
               goto 1
             endif
           endif
           preced=pt
           pt=cdr(pt)
           goto 1
         endif
      endif
      sp(1)=length(int(sp(2)))
      densit=1.
      drawsp= traspl ( xsp,ysp,n,eps,densit,tg1,tg2)
      if(appli.eq.apli3) return
      if(.not.drawsp.or.n.lt.2)return
c      pour le trace de la fleche en fin de spline et la marque en debut
       pp(1)=xsp(1)
       pp(2)=ysp(1)
       call drawmk(pp,tg1)
       pp(1)=xsp(n)
       pp(2)=ysp(n)
       call drawfl(pp,tg2)
      return
      end
