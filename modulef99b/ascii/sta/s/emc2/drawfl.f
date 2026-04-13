       subroutine drawfl(pp,dd)
       real pp(2),dd(2)
c
c      trace une fleche en pp dans la direction dd(normalisee)
c
      integer xx,yy
      parameter(xx=1,yy=2)
c
      include 'emc2_commons.ins'
c
       real fleche(2,3),f(2,3)
c      taille de la fleche
       real fldx,fldy,ll
       parameter(fldx=-0.3,fldy=0.1)
       integer i
 
         ll=(masque(2)-masque(1))/20.
         f(xx,1)=fldx*ll
         f(yy,1)=fldy*ll
         f(xx,2)=0.
         f(yy,2)=0.
         f(xx,3)=fldx*ll
         f(yy,3)=-fldy*ll
c        on tourne la fleche
         do 1 i=1,3
           fleche(xx,i)=f(xx,i)*dd(xx)-f(yy,i)*dd(yy)
           fleche(yy,i)=f(xx,i)*dd(yy)+f(yy,i)*dd(xx)
1        continue
c        on la positionne en p
         do 2 i=1,3
           fleche(xx,i)=fleche(xx,i)+pp(xx)
           fleche(yy,i)=fleche(yy,i)+pp(yy)
2        continue
c        on la trace
         call mov2to(fleche(xx,1),fleche(yy,1))
         call lin2to(fleche(xx,2),fleche(yy,2))
         call lin2to(fleche(xx,3),fleche(yy,3))
       return
       end
