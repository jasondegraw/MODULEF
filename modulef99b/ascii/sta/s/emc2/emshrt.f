      subroutine emshrt(c,nu,apavue,areadj,t,a,nbs,iop,err)
      integer nbs,nu(6,nbs+nbs-2),t,a,iop,err,apavue(nbs+nbs-2)
     +       ,areadj(2,*)
      integer vide
      parameter (vide=-2**30)
      integer t1,t2,s1,s2,s3,s4
      integer tt1,tt,i11,i12,i13,i21,i22,i23,a1,a2,aa,mod3(1:3)
      real c(2,nbs)
      real det1,det2,test
      data mod3/2,3,1/

      if(apavue(t).ne.0) return
      err = 1
      t1=t
      a1=a
      tt1 = nu(a1,t1)
      if(tt1.le.0) return
      t2 = tt1/(2**3)
      if(apavue(t2).ne.0) return
      a2 = tt1-t2*(2**3)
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
c                   (s1)  i13
c                       /\
c                      /  \
c                     /    \            ( ) numero global des sommets
c                    /  t1  \
c                   /        \
c              i11 /    a1    \ i12
c              (s2)------------(s3)
c              i22 \    a2    /  i21
c                   \        /
c                    \  t2  /
c                     \    /
c                      \  /
c                       \/
c                    (s4) i23
c ......................................................................
c                     (s1)
c                       /\
c                      /: \
c                     / :  \            ( ) numero global des sommets
c                    /  :   \
c                   /   :    \
c                  /    :     \
c              (s2) t1  :   t2 (s3)
c                  \    :     /
c                   \   :    /
c                    \  :   /
c                     \ :  /
c                      \: /
c                       \/
c                    (s4)
c
c       on inverse le quadrilatere si on ne genere pas de triangle aire
c       update des sommets
c-------------------------
        det1 = (c(1,s2)-c(1,s1))* (c(2,s4)-c(2,s1))
     +       -(c(2,s2)-c(2,s1))* (c(1,s4)-c(1,s1))
        det2 = (c(1,s4)-c(1,s1))* (c(2,s3)-c(2,s1))
     +       -(c(2,s4)-c(2,s1))* (c(1,s3)-c(1,s1))
        test = abs(det1 + det2 )*.1
        if(det1.le.test) return
        if(det2.le.test) return
        err = 0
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
        elseif(tt1.lt.0) then
          if(areadj(1,-tt1)/8.eq.t2) then
            areadj(1,-tt1) = a1 +  (2**3) * t1
          else
            areadj(2,-tt1) = a1 +  (2**3) * t1
          endif
        endif
        tt1 = nu(i12+3,t1)
        nu(a2 ,t2) = tt1
        if(tt1.gt.0) then
          tt=tt1/(2**3)
          aa=tt1-(2**3)*tt
          nu(aa,tt)= a2 +  (2**3) * t2
        elseif(tt1.lt.0) then
          if(areadj(1,-tt1)/8.eq.t1) then
            areadj(1,-tt1) = a2 +  (2**3) * t2
          else
            areadj(2,-tt1) = a2 +  (2**3) * t2
          endif
        endif
        nu(i12+3,t1) =   i22+3 + (2**3)*t2
        nu(i22+3,t2) =   i12+3 + (2**3)*t1
        if(iop.ge.50) call emshdw (c,nu,apavue,6,t1,iop)
        if(iop.ge.50) call emshdw (c,nu,apavue,6,t2,iop)
        end
