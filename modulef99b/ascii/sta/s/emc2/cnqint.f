      subroutine cnqint(cc1,cc2,int)
      double precision cc1(6),cc2(6),int(0:3,4)
      include 'emc2_cr8.ins'
      integer i,k,nb
      double precision c1(6),c2(6),c2mx,c1mx,asy1(0:3),asy2(0:3)
      double precision cd(6),ca(6),cnqp,c1p,c2p
      double precision p3(0:3),rr(3),w1,w2,q1,q2,pmax
      do 10 i=1,4
       int(0,i)=vide
10     continue
      c1mx=0.d0
      c2mx=0.d0
      do 20 i=1,6
       c1mx=max(abs(cc1(i)),c1mx)
       c2mx=max(abs(cc2(i)),c2mx)
20     continue
      if(min(c1mx,c2mx).le.eps**3) return
      do 30 i=1,6
       c1(i)=cc1(i)/c1mx
       c2(i)=cc2(i)/c2mx
30    continue
      p3(0)=0.
      p3(1)=0.
      p3(2)=0.
      p3(3)=0.
      call cnqadd (p3,    c1(1),    c2(1),   c1(2),   c2(2),   c1(3)
     +            ,   c2(3))
      call cnqadd (p3, .5*c1(4), .5*c2(4),.5*c1(5),.5*c2(5),.5*c1(6)
     +            ,.5*c2(6))
      call cnqadd (p3, .5*c1(6), .5*c2(6),.5*c1(4),.5*c2(4),.5*c1(5)
     +            ,.5*c2(5))
      call cnqadd (p3,-.5*c1(5),-.5*c2(5),   c1(2),   c2(2),.5*c1(5)
     +            ,.5*c2(5))
      call cnqadd (p3,-.5*c1(6),-.5*c2(6),.5*c1(6),.5*c2(6),   c1(1)
     +            ,   c2(1))
      call cnqadd (p3,-   c1(3),-   c2(3),.5*c1(4),.5*c2(4),.5*c1(4)
     +            ,.5*c2(4))
      nb = 0
      pmax = max(abs(p3(0)),abs(p3(1)),abs(p3(2)),abs(p3(3)))
       if(abs(p3(3)).gt.(eps**2)*pmax.and.pmax.gt.(eps**3)) then
          call pa03ad(p3,rr,nb)
      endif
c      print *,' p3 = ',p3,' nb zero =',nb,(rr(i),i=1,nb)
      if(nb.gt.0) then
        q1=rr(min(nb,2))
        q2=1
        w1=1
        w2=0
      else
        q1=1
        q2=0
        w1=0
        w2=1
      endif
c     la conique degenere cd a pour equation :  q1*c1 + q2*c2 = 0.
      do 50 i=1,6
       cd(i)=q1*c1(i) + q2*c2(i)
       ca(i)=w1*c1(i) + w2*c2(i)
50    continue
c     ca est une conique du faiseau genere par c1,c2 differente de cd
      call cnqasy(cd,asy1,asy2)
c      call drawcq (cd)
c      call drawcq (ca)
c      if(asy1(0).eq.vide.or.asy2(0).eq.vide) then
c        print *,' une des deux asymptote est vide '
c        print *, asy1(0),asy2(0)
c        call drawcq(cd)
c        print *,' conique =',cd
c      endif
c      print *, asy1(0),asy2(0)
c      call draw8(asy1)
c      call draw8(asy2)
      call cnqdrt (ca,asy1,int(0,1))
      call cnqdrt (ca,asy2,int(0,3))
      do 100 i=1,4
       if(int(0,i).eq.0.) then
        c1p=cnqp(c1,int(0,i))
        c2p=cnqp(c2,int(0,i))
        if(max(abs(c1p),abs(c2p)).ge.eps) then
          print *,' cnqint :',i,' ecart = ',c1p,c2p
c          call drawcq(cd)
          print *,' cd = ',cd
          print *,' c1 = ',cc1
          print *,' c2 = ',cc2
          print *, asy1
          print *, asy2
          print *,' p3 = ',p3,' nb zero =',nb,(rr(k),k=1,nb)
        endif
       endif
100   continue
      end
