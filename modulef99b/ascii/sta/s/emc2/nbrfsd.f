      integer function nbrfsd (m,lm)
      integer lm,m(lm)
      include 'emc2_commons.ins'
 
      integer i,mn,mx
      
cw      k = 0
cw      do 20 i=1,nbt
cw       r = refsd(reft(i))
cw       do 10 j=1,k
cw        if(r.eq.m(j)) goto 20
cw10     continue
cw       if(k.lt.lm) then
cw         k = k + 1
cw         m(k)=r
cw       endif
cw20    continue
cw      nbrfsd = k
      mn =  refsd(reft(1))
      mx =  refsd(reft(1))
      do 10 i=2,nbt
       mn=min(mn,refsd(reft(i)))
       mx=max(mx,refsd(reft(i)))
10    continue 
      nbrfsd = mx
      if (mn.le.0) call scrtch(' ATTENTION il a des ref SD < 1')
      end
