      subroutine rtbd(i,stack)
      integer i
      real stack(0:5,6)
c        si i=0 rotation de centre stack(*,1) + angle     de bd(*,adr)
c        si i=1 translation de stack(*,1) a stack(*,2)    de bd(*,adr)
c        si i=2 homothetie de centre stack(*,1) + raport  de bd(*,adr)
c        si i=3 symetrie par rapport a stack(*,1)         de bd(*,adr)
c
      include 'emc2_commons.ins'
      include 'ext_flisp.ins'
c
       real cx,cy,a11,a12,a22,a21,dx,dy,ddx,ddy,aa,bb,cc
       external  alloc
       integer j,pt,pt1,alloc
c
       if(adr.eq.nil)then
         return
       endif
       dx=0.
       dy=0.
       a11=1.
       a12=0.
       a21=0.
       a22=1.
       cx=0.
       cy=0.
       if(i.eq.0)then
c        rotation
         cx=stack(1,1)
         cy=stack(2,1)
         a11=cos(angle)
         a22=a11
         a12=-sin(angle)
         a21=-a12
       elseif(i.eq.1)then
c        translation
         dx=stack(1,2)-stack(1,1)
         dy=stack(2,2)-stack(2,1)
       elseif(i.eq.2)then
c        homothetie
         cx=stack(1,1)
         cy=stack(2,1)
         a11=raport
         a22=raport
       elseif(i.eq.3)then
c        symetrie
         if(stack(0,1).ge.point)then
           cx=stack(1,1)
           cy=stack(2,1)
           a11=-1.
           a22=-1.
         elseif(stack(0,1).eq.droite)then
           dx=-2.*stack(1,1)*stack(3,1)
           dy=-2.*stack(2,1)*stack(3,1)
           a11=1.-2.*(stack(1,1)**2)
           a12=-2.*stack(1,1)*stack(2,1)
           a21=a12
           a22=1.-2.*(stack(2,1)**2)
         endif
       endif
       if(bd(0,adr)    .ge.point)  then
         ddx=bd(1,adr)-cx
         ddy=bd(2,adr)-cy
         if(i.eq.2)then
           bd(0,adr)=bd(0,adr)*raport
         endif
         bd(1,adr)=dx+cx+ddx*a11 + ddy*a12
         bd(2,adr)=dy+cy+ddx*a21 + ddy*a22
       elseif(bd(0,adr).eq.droite) then
         aa=bd(1,adr)
         bb=bd(2,adr)
         cc=bd(3,adr)+aa*cx+bb*cy
         bd(1,adr)=aa*a11 + bb*a12
         bd(2,adr)=aa*a21 + bb*a22
         bd(3,adr)=cc-bd(1,adr)*(cx+dx)-bd(2,adr)*(cy+dy)
         if(i.eq.3.and.stack(0,1).eq.droite)then
c          symetrie /droite
           bd(1,adr)=-bd(1,adr)
           bd(2,adr)=-bd(2,adr)
           bd(3,adr)=-bd(3,adr)
         endif
       elseif(bd(0,adr).eq.segmen)then
         ddx=bd(1,adr)-cx
         ddy=bd(2,adr)-cy
         bd(1,adr)=dx+cx+ddx*a11 + ddy*a12
         bd(2,adr)=dy+cy+ddx*a21 + ddy*a22
         ddx=bd(3,adr)-cx
         ddy=bd(4,adr)-cy
         bd(3,adr)=dx+cx+ddx*a11 + ddy*a12
         bd(4,adr)=dy+cy+ddx*a21 + ddy*a22
       elseif(bd(0,adr).eq.arc)    then
         ddx=bd(1,adr)-cx
         ddy=bd(2,adr)-cy
         bd(1,adr)=dx+cx+ddx*a11 + ddy*a12
         bd(2,adr)=dy+cy+ddx*a21 + ddy*a22
         ddx=bd(3,adr)-cx
         ddy=bd(4,adr)-cy
         bd(3,adr)=dx+cx+ddx*a11 + ddy*a12
         bd(4,adr)=dy+cy+ddx*a21 + ddy*a22
         if(i.eq.3.and.stack(0,1).eq.droite)then
c          symetrie /droite
           bd(5,adr)=-bd(5,adr)
         endif
       elseif(bd(0,adr).eq.spline)then
         pt=bd(2,adr)
         if(pt.ne.nil)then
           pt1=car(pt)
         else
           pt1=nil
         endif
         if(nombre.ge.2)then
           bd(2,adr)=nil
         endif
1        continue
         if(pt.ne.nil)then
             ddx=bd(1,car(pt))-cx
             ddy=bd(2,car(pt))-cy
             if(nombre.ge.2)then
c              on cree une copie transformee
               j=alloc()
               if(j.eq.nil)return
               bd(2,adr)=cons(j,int(bd(2,adr)))
               bd(0,j)=point
               bd(1,j)=dx+cx+ddx*a11 + ddy*a12
               bd(2,j)=dy+cy+ddx*a21 + ddy*a22
             else
c              on transforme sur place
c              teste si spline fermee: avec la meme ref au point
c              on ne transforme pas 2 fois ce point
               if(cdr(pt).ne.nil.or.car(pt).ne.pt1)then
                 bd(1,car(pt))=dx+cx+ddx*a11 + ddy*a12
                 bd(2,car(pt))=dy+cy+ddx*a21 + ddy*a22
               endif
             endif
           pt=cdr(pt)
           goto 1
         endif
         if(nombre.ge.2)then
           bd(2,adr)=revers(int(bd(2,adr)))
         endif
       endif
       end
