      integer function sens(refbd)
      integer refbd
c
c     sens=gauche si x,y du cote >0 (gauche) de bd(*,refbd) -1
c               sinon droit
c
      include 'emc2_commons.ins'
      include 'ext_flisp.ins'
c
      external atang2,dtp1xx
      real atang2,dtp1xx
 
      real p1(0:5),c2(0:5),pp1(0:5),pp2(0:5),p1p2(0:5),r,ss(0:5)
      integer i,pt,pt1
      real dd,dist
      integer nbg
      real res,xc(0:maxgen),yc(0:maxgen)
 
      p1(0)=point
      p1(1)=xdesig
      p1(2)=ydesig
      do 1 i=0,5
1     c2(i)=bd(i,refbd)
 
      if(c2(0).eq.segmen)then
        pp1(0)=0.
        pp1(1)=c2(1)
        pp1(2)=c2(2)
        pp2(0)=0.
        pp2(1)=c2(3)
        pp2(2)=c2(4)
        call drp1p2(p1p2,pp1,pp2)
        sens=sign(1.,p1p2(1)*p1(1)+p1p2(2)*p1(2)+p1p2(3))
      elseif(c2(0).eq.arc)then
        r=(c2(1)-c2(3))**2+(c2(2)-c2(4))**2
        sens=sign(1.,r-((p1(1)- c2(1))**2 + (p1(2)- c2(2))**2))
        if(c2(5).lt.0.)sens=-sens
      elseif(bd(0,refbd).eq.spline)then
        dist=infini
        ss(0)=segmen
        pp1(0)=point
        pp1(1)=0.
        pp1(2)=0.
        pp2(0)=point
        pp2(1)=1.
        pp2(2)=1.
        pt=bd(2,refbd)
        pt1=car(pt)
c       1er point 
        ss(1)=bd(1,pt1)
        ss(2)=bd(2,pt1)
3       continue
        if(pt.ne.nil)then
          pt1=car(pt)
c         dernier point
          ss(3)=bd(1,pt1)
          ss(4)=bd(2,pt1)
          pt=cdr(pt)
          goto 3
        endif
c       on cree 8 fois plus de points intermediaires que de points de co
        nbg=min(127,8*int(bd(1,refbd)) )
        res=1.
c        print*,'nbg=',nbg
        call gnin(bd(0,refbd),xc(1),yc(1),nbg,res)
        xc(0)=ss(1)
        yc(0)=ss(2)
        xc(nbg-1)=ss(3)
        yc(nbg-1)=ss(4)
c        print*,'1er=',ss(1),ss(2)
c        print*,'der=',ss(3),ss(4)
c        do i=0,nbg-1
c          print*,i,' xc=',xc(i),' yc=',yc(i)
c        enddo
        do 2 i=1,nbg-1
c          print*,'i=',i
          ss(3)=xc(i)
          ss(4)=yc(i)
          dd=dtp1xx(p1,ss)
          if(dd.lt.dist)then
            dist=dd
            pp1(1)=ss(1)
            pp1(2)=ss(2)
            pp2(1)=ss(3)
            pp2(2)=ss(4)
          endif
          ss(1)=ss(3)
          ss(2)=ss(4)
2         continue
cx        pt=bd(2,refbd)
cx        if(pt.ne.nil)then
cx          pt1=car(pt)
cx          ss(1)=bd(1,pt1)
cx          ss(2)=bd(2,pt1)
cx          pt=cdr(pt)
cx2         continue
cx          if(pt.ne.nil)then
cx            pt1=car(pt)
cx            ss(3)=bd(1,pt1)
cx            ss(4)=bd(2,pt1)
cx            dd=dtp1xx(p1,ss)
cx            if(dd.lt.dist)then
cx              dist=dd
cx              pp1(1)=ss(1)
cx              pp1(2)=ss(2)
cx              pp2(1)=ss(3)
cx              pp2(2)=ss(4)
cx            endif
cx            ss(1)=ss(3)
cx            ss(2)=ss(4)
cx            pt=cdr(pt)
cx            goto 2
cx          endif
cx        endif
        call drp1p2(p1p2,pp1,pp2)
cc        if(sign(1.,p1p2(1)*p1(1)+p1p2(2)*p1(2)+p1p2(3)).eq.1.)then
cc          sens=gauche
cc        else
cc          sens=droit
cc        endif
        sens=sign(1.,p1p2(1)*p1(1)+p1p2(2)*p1(2)+p1p2(3))
      else
        print*,'SENS:ERREUR: MAUVAIS TYPE',c2(0)
        sens=gauche
      endif
      if(sens.ne.gauche)sens=droit
      return
      end
