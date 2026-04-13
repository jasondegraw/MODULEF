       subroutine drawmk(pp,dd)
       real pp(2),dd(2)
c
c      trace une marque en pp dans la direction dd(normalisee)
c
      integer xx,yy
      parameter(xx=1,yy=2)
c
      include 'emc2_commons.ins'
c
       real mark(2,2),f(2,3)
c      taille de la marque
       real fldy,ll
       parameter(fldy=0.1)
       integer i
 
         ll=(masque(2)-masque(1))/20.
         f(xx,1)=0.
         f(yy,1)=fldy*ll
         f(xx,2)=0.
         f(yy,2)=-fldy*ll
c        on tourne la mark
         do 1 i=1,2
           mark(xx,i)=f(xx,i)*dd(xx)-f(yy,i)*dd(yy)
           mark(yy,i)=f(xx,i)*dd(yy)+f(yy,i)*dd(xx)
1        continue
c        on la positionne en pp
         do 2 i=1,2
           mark(xx,i)=mark(xx,i)+pp(xx)
           mark(yy,i)=mark(yy,i)+pp(yy)
2        continue
c        on la trace
         call mov2to(mark(xx,1),mark(yy,1))
         call lin2to(mark(xx,2),mark(yy,2))
         return
       end
