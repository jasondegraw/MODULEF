      subroutine cmp2d(trf,trf0)
      double precision trf(3,3),trf0(3,3),trf1(3,3)
      integer i,j,k
      do 30 j=1,3
       do 20 i=1,3
        trf1(i,j) =0.
        do 10 k=1,3
         trf1(i,j) = trf1(i,j) + trf0(i,k)*trf(k,j)
10      continue
20     continue
30    continue
      do 50 j=1,3
       do 40 i=1,3
        trf(i,j)=trf1(i,j)
40     continue
50    continue
      end
