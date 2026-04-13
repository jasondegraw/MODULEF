       subroutine rpcnt2 (n,x,c,i,cas,nbcas,coef)
c-----------------------------------------------------------------------
c      subroutine de rpcnts
c-----------------------------------------------------------------------
c    programmeur f.hecht mai 1986
c+++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
       integer n,i,cas(n**2),nbcas
       real x(2,n),c(n,*),coef
       integer j,k,i1,i2
       nbcas = 1
       cas(1)=1
       do 30 j=1,n
        i1 = int((c(j,i)-x(1,j))*coef-.25) + 1
        i2 = int((c(j,i)-x(1,j))*coef+.25) + 1
        if(i1.ne.i2) then
         do 10 k=1,nbcas
          cas(k+nbcas) = cas(k)*i2
          cas(k      ) = cas(k)*i1
10       continue
          nbcas = nbcas + nbcas
        else
         do 20 k=1,nbcas
          cas(k)=cas(k)*i1
20       continue
        endif
30     continue
       end
