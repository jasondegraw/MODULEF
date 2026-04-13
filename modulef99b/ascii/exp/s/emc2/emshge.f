      logical function emshge (t1)
      include 'emc2_commons.ins'
c-----------------------------------------------------------------------
c     but dit si l'element t1 est correct 
c-----------------------------------------------------------------------
      integer a1,t1
      real cosinu,long,long1,long2,det1,det2,test,cosmin,cosmax
      integer mod3(3),ss(1:4),s1,s0,s2,tt1,i11,i12,i13,i21,i22,i23,t2,a2
     +        ,i,nse
      data mod3 /2,3,1/
      emshge =.false.
      if(apavue(t1).eq.0) then
        ss(1) = nsea(1,t1)
        ss(2) = nsea(2,t1)
        ss(3) = nsea(3,t1)
        det1 =   (cr(1,ss(2))-cr(1,ss(1)))* (cr(2,ss(3))-cr(2,ss(1)))
     +        -  (cr(2,ss(2))-cr(2,ss(1)))* (cr(1,ss(3))-cr(1,ss(1)))
        if(det1.le.0.) return
        nse = 3
        cosmin = cosmnt
        cosmax = cosmxt
      else
        a1 = apavue(t1) + 3
        tt1 = nsea(a1,t1)
        if(tt1.le.0) return
        t2 = tt1/(2**3)
        a2 = tt1-t2*(2**3)
        i11 =   a1 -3
        i12 =   mod3(i11)
        i13 =   mod3(i12)
        i21 =   a2 -3
        i22 =   mod3(i21)
        i23 =   mod3(i22)
        ss(1) = nsea(i13,t1)
        ss(2) = nsea(i11,t1)
        ss(3) = nsea(i23,t2)
        ss(4) = nsea(i12,t1)
        det1 =   (cr(1,ss(2))-cr(1,ss(1)))* (cr(2,ss(3))-cr(2,ss(1)))
     +        -  (cr(2,ss(2))-cr(2,ss(1)))* (cr(1,ss(3))-cr(1,ss(1)))
        det2 =   (cr(1,ss(3))-cr(1,ss(1)))* (cr(2,ss(4))-cr(2,ss(1)))
     +        -  (cr(2,ss(3))-cr(2,ss(1)))* (cr(1,ss(4))-cr(1,ss(1)))
        test = ( abs(det1) + abs(det2) ) * 0.05
        if(det1.le.test) return
        if(det2.le.test) return
        det1 =   (cr(1,ss(2))-cr(1,ss(1)))* (cr(2,ss(4))-cr(2,ss(1)))
     +        -  (cr(2,ss(2))-cr(2,ss(1)))* (cr(1,ss(4))-cr(1,ss(1)))
        if(det1.le.test) return
        det2 =   (cr(1,ss(3))-cr(1,ss(2)))* (cr(2,ss(4))-cr(2,ss(2)))
     +        -  (cr(2,ss(3))-cr(2,ss(2)))* (cr(1,ss(4))-cr(1,ss(2)))
        if(det2.le.test) return
        nse = 4
        cosmin = cosmnq
        cosmax = cosmxq
      endif
      s1 = ss(nse-1)
      s0 = ss(nse)
      long1  =   (cr(1,s1)-cr(1,s0)) ** 2
     +         + (cr(2,s1)-cr(2,s0)) ** 2
      do 10 i=1,nse
       s2 = ss(i)
       cosinu =   (cr(1,s1)-cr(1,s0)) * (cr(1,s2)-cr(1,s0))
     +          + (cr(2,s1)-cr(2,s0)) * (cr(2,s2)-cr(2,s0))
       long2  =   (cr(1,s2)-cr(1,s0)) ** 2
     +          + (cr(2,s2)-cr(2,s0)) ** 2
       s1 = s0
       s0 = s2
c      attention le cos est une fonction decroissante
       long = sqrt(long1*long2)
       if( cosinu .gt. cosmin*long) return
       if( cosinu .lt. cosmax*long) return
       long1 = long2
10    continue
      emshge =.true.
      end
