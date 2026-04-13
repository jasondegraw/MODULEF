      subroutine gibbsc(nz,nv,niveau,n,mxz)
c+++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
      integer nz(n),nv(0:n+n),niveau,n,mxz
      integer i,j
      do 10 i=1,n
       nz(i)= -1
10    continue
      mxz = 0
      do 20 i=0,niveau
       mxz = max (mxz,nv(i+1)-nv(i))
       do 20 j=nv(i)+1,nv(i+1)
        nz(nv(j))=i
20    continue
      end
