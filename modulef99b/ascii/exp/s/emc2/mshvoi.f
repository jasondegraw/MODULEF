      subroutine mshvoi (nu,w1,w,nbt,nbs)
c
c recherche du voisinage
c-----------------------
      integer nbt,nbs,nu(3*nbt),w1(0:nbs),w(3*nbt),i,is
      do 10 i=1,nbs
       w1(i)=0
10    continue
      do 30 i=1,3*nbt
        w1(nu(i)) = w1(nu(i)) + 1
30    continue
      w1(0) = 0
      do 40 i=1,nbs
        w1(i)= w1(i-1) + w1(i)
40    continue
      do 60 i=1,nbt*3
         is = nu(i) -1
         w1(is)    = w1(is) + 1
         w(w1(is)) = i
60    continue
      do 70 i = nbs,1,-1
        w1(i)=w1(i-1)
70    continue
      w1(0) = 0
      end
