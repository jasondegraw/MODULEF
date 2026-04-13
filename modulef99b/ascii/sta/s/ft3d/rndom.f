      real function rndom(seed)
      integer seed
c     si seed <0 init sinon renvoie un nombre [0 ...1.[
c     fonctionement garanti que pour les machines ayant des entiers
c       de 32 bits

      integer l,k
      parameter(l=55)
      parameter(k=24)

      integer a,r,q
      parameter(a=16807, r=2836, q=127773)
      integer mask32,mask31
      parameter (mask32=-1)     !   z'FFFFFFFF'
      parameter (mask31=2**31)  !   z'7FFFFFFF'

      integer i,iseed,hi,lo,itemp,irndlk

      integer ifibreg(l),lptr,kptr
      save ifibreg,lptr,kptr

      integer ishft
      external ishft

      if(seed.lt.0)then
c       initialisation
        iseed=abs(seed)
        do i=1,l-1
          hi=iseed/q
          lo=mod(iseed,q)
          iseed=a*lo-r*hi
          if(iseed.lt.0)iseed=iseed+mask31
          ifibreg(i) = ishft(iseed,1)
        enddo
        ifibreg(11)=ifibreg(11)+1
        lptr=l
        kptr=k
      endif
c     x(n)= x(n-24) * x(n-55)   [mod 2**32]
      itemp=ifibreg(lptr)+ifibreg(kptr)
      ifibreg(lptr)=iand(itemp,mask32)
      lptr=lptr-1
      kptr=kptr-1
      if(lptr.le.0)lptr=l
      if(kptr.le.0)kptr=l
      irndlk=iand(ishft(itemp,-1),mask31)
      
      rndom=dble(irndlk)/mask31
      if(rndom .ge. 1.)then
        rndom=0.9999999
        return
      endif
      if(rndom .lt. 0.)then
        rndom=0.
        return
      endif
      end
