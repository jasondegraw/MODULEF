      subroutine mshopt (c,nu,t,a,nbs,iop,err)
      integer nbs,c(2,nbs),nu(6,nbs+nbs-2),t,a,iop,err
      integer vide
      parameter (vide=-2**30)
      integer mxpile
      parameter (mxpile=1024)
      integer pile(2,mxpile)
      integer t1,t2,i,s1,s2,s3,s4,sin1,cos1,sin2,cos2,sgn
      integer tt1,tt,i11,i12,i13,i21,i22,i23,a1,a2,aa,mod3(1:3)
      real reel1,reel2
      double precision reel8
      data mod3/2,3,1/
      i=1
      pile(1,i) = t
      pile(2,i) = a
10    continue
      if(i.gt.0) then
        t1=pile(1,i)
        a1=pile(2,i)
        i=i-1
        if(t1.le.0) goto 10
        tt1 = nu(a1,t1)
        if(tt1.le.0) goto 10
        t2 = tt1/(2**3)
        a2 = tt1-t2*(2**3)
c        print *,' mshopt :t1,a1,t2,a2 =',t,a,nu(a,t)/8,mod(nu(a,t),8)
c     &         ,' niveau = ',i
        i11 =   a1 -3
        i12 =   mod3(i11)
        i13 =   mod3(i12)
        i21 =   a2 -3
        i22 =   mod3(i21)
        i23 =   mod3(i22)
        s1 = nu(i13,t1)
        s2 = nu(i11,t1)
        s3 = nu(i12,t1)
        s4 = nu(i23,t2)
c        print *,i11,i12,i13,nu(i11,t1),nu(i12,t1),nu(i13,t1)
c        print *,i21,i22,i23,nu(i21,t2),nu(i22,t2),nu(i23,t2)
c        print *,s1,s2,s3,s4
c              critere d optimisation du quadrilatere
c----------------------------------------------------
        sin1 =   (c(2,s3)-c(2,s1)) * (c(1,s2)-c(1,s1))
     +         - (c(1,s3)-c(1,s1)) * (c(2,s2)-c(2,s1))
        cos1 =   (c(1,s3)-c(1,s1)) * (c(1,s3)-c(1,s2))
     +         + (c(2,s3)-c(2,s1)) * (c(2,s3)-c(2,s2))
        if(sin1.eq.0.and.cos1.eq.0) then
          print *,'fatal ERROR mshopt:'
     +           ,'3 points confondus ',s1,s2,s3
          err = 20
          return
        end if
c       b est la cotangente de angle (s1,s3,s2)
        sin2  =   (c(1,s4)-c(1,s1)) * (c(2,s2)-c(2,s1))
     +          - (c(2,s4)-c(2,s1)) * (c(1,s2)-c(1,s1))
        cos2  =   (c(1,s4)-c(1,s2)) * (c(1,s4)-c(1,s1))
     +          + (c(2,s4)-c(2,s2)) * (c(2,s4)-c(2,s1))
        reel1=float(cos2)*float(sin1)
        reel2=float(cos1)*float(sin2)
        if(abs(reel1)+abs(reel2).ge.2**30) then
c          print *,'on a un overflow en entier on calcule en reel*8'
          reel8  =    dble(cos2)*dble(sin1)
     +             +  dble(cos1)*dble(sin2)
          reel8=min(max(reel8,-1.d0),1.d0)
          sgn=reel8
        else
          sgn = cos2*sin1 + cos1*sin2
        endif
        if(min(max(sgn,-1),+1)*sin1.ge.0) goto 10
c       on inverse le quadrilatere
c       update des sommets
c-------------------------
        nu(i12,t1) = s4
        nu(i22,t2) = s1
c       update des aretes a1,a2
c-------------------------------
        tt1 = nu(i22+3,t2)
        nu(a1 ,t1) = tt1
        if(tt1.gt.0) then
         tt=tt1/(2**3)
         aa = tt1-(2**3)*tt
         nu(aa,tt)=  a1 +  (2**3) * t1
        elseif(tt1.ne.vide) then
         nu(2,-tt1)= a1 +  (2**3) * t1
        endif
        tt1 = nu(i12+3,t1)
        nu(a2 ,t2) = tt1
        if(tt1.gt.0) then
         tt=tt1/(2**3)
         aa=tt1-(2**3)*tt
         nu(aa,tt)= a2 +  (2**3) * t2
        elseif(tt1.ne.vide) then
         nu(2,-tt1)= a2 +  (2**3) * t2
        endif
        nu(i12+3,t1) =   i22+3 + (2**3)*t2
        nu(i22+3,t2) =   i12+3 + (2**3)*t1
        if(i+4.gt.mxpile) then
          print *,' fatal ERROR mshopt la pile est trop petite ',mxpile
          err =21
          return
        endif
        if(iop.ge.50) call mshdrw (c,nu,6,t1,iop)
        if(iop.ge.50) call mshdrw (c,nu,6,t2,iop)
        i=i+1
        pile(1,i)=t1
        pile(2,i)=a1
        i=i+1
        pile(1,i)=t2
        pile(2,i)=a2
        i=i+1
        pile(1,i)=t1
        pile(2,i)=i13+3
        i=i+1
        pile(1,i)=t2
        pile(2,i)=i23+3
        goto 10
      endif
      end
