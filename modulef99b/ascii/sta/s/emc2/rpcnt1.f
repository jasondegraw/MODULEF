       integer function rpcnt1 (n,x,c,i,coef)
c-----------------------------------------------------------------------
c      subroutine de rpcnts
c-----------------------------------------------------------------------
c    programmeur f.hecht mai 1986
c+++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
       integer n,i
       real x(2,n),c(n,*),coef
       integer j,k
       k = 1
       do 10 j=1,n
        k = k * (int((c(j,i)-x(1,j))*coef)+1)
10     continue
       rpcnt1 = k
       end
