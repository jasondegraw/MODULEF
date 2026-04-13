      subroutine emshap (t,s,c,nu,reft,apavue,areadj,tete
     +                  ,nbt,nbs,cosmin,cosmax,iop,err)
      integer t,s,nbt,nbs,tete,iop,err,areadj(2,*)
      integer nu(6,2*(nbs-1)),reft(2*(nbs-1)),apavue(2*(nbs-1))
      integer t1,t2,t3,ta2,ta3,ia2,ia3,tta,i
      real c(2,nbs),cosmin,cosmax
      logical emshcv
      external emshcv

      err = -1
      if(apavue(t).ne.0) then
        if(apavue(t).ne.4) then
          return
        else
          do 10 i=4,6
            if(.not.emshcv(c,nu,i,t,cosmin,cosmax)) then
              err = -2
              return
            endif
            if(apavue(nu(i,t)/8).ne.0) return
10        continue
        endif
      endif
      err =0
      t1 = t
      if(mod(iop,10).ge.9) then
        print *,' t old',t,(nu(i,t1),i=1,6)
      endif
      if(tete.eq.0) then
       nbt= nbt+1
       t2=nbt
      else
       t2=tete
       tete=reft(tete)
      endif
      if(tete.eq.0) then
       nbt= nbt+1
       t3=nbt
      else
       t3=tete
       tete=reft(tete)
      endif
c     decoupe du triangle t (s1 s2 s3 ) en trois triangle
c
c                               s3
c                            /\
c                          / |  \
c                        /   |    \
c                      /     |      \
c                    /       |        \
c                  /   t3    |      t2  \
c                /          .x..          \
c              /        .... s  ....        \
c            /      ....            ....      \
c          /    ....        t1          ....    \
c        /  ....                            ....  \
c       --------------------------------------------
c   s1                                              s2
c
      if(apavue(t1).eq.4) then
        apavue(t1) = 1
        apavue(t2) = 2
        apavue(t3) = 3
        apavue(nu(4,t)/8) = mod(nu(4,t),8)-3
        apavue(nu(5,t)/8) = mod(nu(5,t),8)-3
        apavue(nu(6,t)/8) = mod(nu(6,t),8)-3
      else
        apavue(t1) = 0
        apavue(t2) = 0
        apavue(t3) = 0
      endif
c     chanaige du sous domaine
      reft(t3) = reft(t1)
      reft(t1) = t2
      reft(t2) = t3
 
      nu(1,t2) = s
      nu(2,t2) = nu(2,t)
      nu(3,t2) = nu(3,t)
      nu(4,t2) = 5 + (2**3)*t1
      nu(5,t2) = nu(5,t)
      nu(6,t2) = 5 + (2**3)*t3
 
      nu(1,t3) = nu(1,t)
      nu(2,t3) = s
      nu(3,t3) = nu(3,t)
      nu(4,t3) = 6 + (2**3)*t1
      nu(5,t3) = 6 + (2**3)*t2
      nu(6,t3) = nu(6,t)
 
      tta = nu(5,t)
      if(tta.gt.0) then
       ta2 = tta/(2**3)
       ia2 = tta - (2**3)*ta2
       nu(ia2,ta2) = 5 + (2**3)*t2
       if(mod(iop,10).ge.9) print *,' ta2 ',ta2,ia2,(nu(i,ta2),i=1,6)
      elseif(tta.lt.0) then
       if(areadj(1,-tta)/8.eq.t2) then
        areadj(1,-tta) = 5 + (2**3)*t2
       else
        areadj(2,-tta) = 5 + (2**3)*t2
       endif
      endif
      tta = nu(6,t)
      if(tta.gt.0) then
        ta3 = tta/(2**3)
       ia3 = tta - (2**3)*ta3
       nu(ia3,ta3) = 6 + (2**3)*t3
       if(mod(iop,10).ge.9)print *,' ta3 ',ta3,ia3,(nu(i,ta3),i=1,6)
      elseif(tta.lt.0) then
       if(areadj(1,-tta)/8.eq.t3) then
        areadj(1,-tta) = 5 + (2**3)*t3
       else
        areadj(2,-tta) = 5 + (2**3)*t3
       endif
      endif
 
      nu(3,t1) = s
      nu(5,t1) = 4 + (2**3)*t2
      nu(6,t1) = 4 + (2**3)*t3
 
      if(iop.ge.50) call mshdwe (t1)
      if(iop.ge.50) call mshdwe (t2)
      if(iop.ge.50) call mshdwe (t3)
      if(mod(iop,10).ge.9) then
        print *,' t1 ',t1,(nu(i,t1),i=1,6)
        print *,' t2 ',t2,(nu(i,t2),i=1,6)
        print *,' t3 ',t3,(nu(i,t3),i=1,6)
      endif
      call emshot (c,nu,apavue,areadj,t1,4,nbs,iop,err)
      if(err.ne.0) return
      call emshot (c,nu,apavue,areadj,t2,5,nbs,iop,err)
      if(err.ne.0) return
      call emshot (c,nu,apavue,areadj,t3,6,nbs,iop,err)
      if(err.ne.0) return
      end
