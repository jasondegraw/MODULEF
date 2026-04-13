      integer function nbrfs (m,lm)
      integer lm,m(lm)
      include 'emc2_commons.ins'
      integer i,j,l,r,mn,mx
      integer rfsomm,rfaret
      external rfsomm,rfaret

c     ref sommets
cw      k = 0
cw      do 20 i=1,nbsrft
cw       r = rfsomm(i)
cw       if(r.ne.0) then
cw         do 10 j=1,k
cw          if(r.eq.m(j)) goto 20
cw10       continue
cw         if(k.lt.lm) then
cw           k = k + 1
cw           m(k)=r
cw         endif
cw       endif
cw20    continue
cw      do 50 i=1,nbt
cw       do 40 j=4,6
cw        l=nsea(j,i)
cw        if(l.lt.0) then
cw          r = rfaret(i,j)
cw          if(r.ne.0) then
cw            do 30 l=1,k
cw             if(r.eq.m(l)) goto 40
cw30          continue
cw            if(k.lt.lm) then
cw              k = k + 1
cw              m(k)=r
cw            endif
cw          endif
cw        endif
cw40     continue
cw50    continue
cw      nbrfs = k
      mn = rfsomm(1)
      mx = mn
      do 20 i=2,nbsrft
       r = rfsomm(i)
       mn = min(r,mn)
       mx = max(r,mx)
20    continue
      do 50 i=1,nbt
       do 40 j=4,6
        l=nsea(j,i)
        if(l.lt.0) then
          r = rfaret(i,j)
          mn = min(r,mn)
          mx = max(r,mx)
        endif
40     continue
50    continue
      nbrfs = mx
      if (mn.lt.0)  call scrtch
     +     ('ATTENTION il y a des ref d''aretes ou de sommets < 0')
      end
