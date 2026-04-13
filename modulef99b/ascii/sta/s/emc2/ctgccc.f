      subroutine ctgccc (c,c1,c2,c3,ptg,type,nb)
      real c(0:5,8),c1(0:3),c2(0:3),c3(0:3),ptg(0:5,3,8)
      integer type(8),nb
      include 'emc2_cr8.ins'
c      real ctr(0:3)
      double precision  ra12,rb12,ra13,rb13,ra23,rb23,pint(0:3,16)
      double precision ca12(6),ca13(6),ca23(6)
      double precision cb12(6),cb13(6),cb23(6)
      integer i,j
 
c      print *,' entrer dans ctgccc c1=',c1,'c2=',c2,'c3=',c3
c     teste du cas particulier ou c1 c2 c3 sont des points et que
c       deux d'entre eux sont egaux
      nb=1
      ptg(0,1,1)=point
      ptg(1,1,1)=c1(1)
      ptg(2,1,1)=c1(2)
      ptg(0,2,1)=point
      ptg(1,2,1)=c2(1)
      ptg(2,2,1)=c2(2)
      ptg(0,3,1)=point
      ptg(1,3,1)=c3(1)
      ptg(2,3,1)=c3(2)
      type(1)=1
      c(0,1)=0.
c      print*,'ctgccc: c1(0)=',c1(0),' c2(0)=',c2(0),' c3(0)=',c3(0)
      if(c1(0).eq.point.and.c2(0).eq.point.and.c3(0).eq.point)then
c        print*,'ctgccc: 3 points en contrainte'
        if(c1(1).eq.c2(1).and.c1(2).eq.c2(2))then
c          print*,'ctgccc: c1 = c2'
          c(0,1)=0.5*sqrt((c1(1)-c3(1))**2+(c1(2)-c3(2))**2)
          c(1,1)=(c1(1)+c3(1))*0.5
          c(2,1)=(c1(2)+c3(2))*0.5
        elseif(c1(1).eq.c3(1).and.c1(2).eq.c3(2))then
c          print*,'ctgccc: c1 = c3'
          c(0,1)=0.5*sqrt((c1(1)-c2(1))**2+(c1(2)-c2(2))**2)
          c(1,1)=(c1(1)+c2(1))*0.5
          c(2,1)=(c1(2)+c2(2))*0.5
        elseif(c3(1).eq.c2(1).and.c3(2).eq.c2(2))then
c          print*,'ctgccc: c3 = c2'
          c(0,1)=0.5*sqrt((c1(1)-c3(1))**2+(c1(2)-c3(2))**2)
          c(1,1)=(c1(1)+c3(1))*0.5
          c(2,1)=(c1(2)+c3(2))*0.5
        endif
        if(c(0,1).ne.0.)then
c          print*,'ctgccc: cas particuliers 2 points confondus'
c          print*,'centre=',c(1,1),c(2,1),' rayon=',c(0,1)
          return
        endif
      endif
      nb = 0
      do 1 i=1,8
       pint(0,i)   = vide
       pint(1,i)   = 0.d0
       pint(2,i)   = 0.d0
       pint(3,i)   = 0.d0
       c   (0,i)   = vide
       ptg (0,1,i) = vide
       ptg (0,2,i) = vide
       ptg (0,3,i) = vide
       do 1 j=1,5
        c   (j,i)   = 0.
        ptg (j,1,i) = 0.
        ptg (j,2,i) = 0.
        ptg (j,3,i) = 0.
1     continue
      ra12=max(c1(0),0.)+max(c2(0),.0)
      rb12=max(c1(0),0.)-max(c2(0),.0)
      if(rb12.ge.0.) rb12 = -rb12
      ra13=max(c1(0),0.)+max(c3(0),.0)
      rb13=max(c1(0),0.)-max(c3(0),.0)
      if(rb13.ge.0.) rb13 = -rb13
      ra23=max(c2(0),0.)+max(c3(0),.0)
      rb23=max(c2(0),0.)-max(c3(0),.0)
      if(rb23.ge.0.) rb23 = -rb23
      call cnqcc2 (c1,c2,ra12,ca12)
      call cnqcc2 (c1,c2,rb12,cb12)
      call cnqcc2 (c1,c3,ra13,ca13)
      call cnqcc2 (c1,c3,rb13,cb13)
      call cnqcc2 (c2,c3,ra23,ca23)
      call cnqcc2 (c2,c3,rb23,cb23)
c      print *,' ca12 ',ca12
c      print *,' cb12 ',cb12
c      print *,' ca13 ',ca13
c      print *,' cb13 ',cb13
c      print *,' ca23 ',ca23
c      print *,' cb23 ',cb23
c      call draw3(4)
c      call ligh3 (-1,-1,2*(1+6+36))
      call cnqint (ca12,ca13,pint(0,1 ))
      call cnqint (ca12,cb13,pint(0,5 ))
      call cnqint (cb12,ca13,pint(0,9 ))
      call cnqint (cb12,cb13,pint(0,13))
c      call draw3(2)
c      call ligh3 (-1,-1,2)
c      call drawcq (ca12)
c      call ligh3 (-1,-1,4)
c      call drawcq (cb12)
c      call ligh3 (-1,-1,6*2)
c      call drawcq (ca13)
c      call ligh3 (-1,-1,6*4)
c      call drawcq (cb13)
c      call ligh3 (-1,-1,36*2)
c      call drawcq (ca23)
c      call ligh3 (-1,-1,36*4)
c      call drawcq (cb23)
c      call draw3(0)
c      call ligh3 (-1,-1,5+30)
      do 20 i=1,16
c       ctr(0)=pint(0,i)
c       if(ctr(0).eq.0) then
c         ctr(1)=pint(1,i)
c         ctr(2)=pint(2,i)
c         write(ch,'(i2)') i
c         call txt2d (ch,2,ctr(1),ctr(2))
c         call draw(ctr)
c       endif
       call ccctg3 (c1,c2,c3,pint(0,i),c,ptg,type,nb)
20    continue
c      call ligh3 (-1,-1,210)
c      do 30 i=1,8
c       if(c(0,i).ge.0.) then
c         write(ch,'(i2)') i
c         call txt2d (ch(2:2),1,c(1,i),c(2,i))
c       endif
c       call draw(c(0,i))
c30    continue
c      call ligh3(-1,-1,215)
      end
