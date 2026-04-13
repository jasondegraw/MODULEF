      subroutine tens3(p1,tens,ptf,cfac,cfnd)
      real p1(3),tens(3,3)
      integer ptf,cfnd,cfac
c     trace un tenseur tens en p1
      include 'td2d.ins'
c ======================================================================
      double precision t(6),valp(3),vctp(3,3),maxvp
      real p2(3),coft
      integer i,j,k,l,s,ires,typ
       
c     valeurs et vecteurs propres du tenseur tens
c      l=7
c      do j=3,1,-1
c        do i=j,1,-1
c          l=l-1
c          t(l)=tens(i,j)
c        enddo
c      enddo
       t(1)=tens(1,1)
       t(2)=tens(1,2)
       t(3)=tens(2,2)
       t(4)=tens(1,3)
       t(5)=tens(2,3)
       t(6)=tens(3,3)

      if(typtsr(ptf).eq.normale)then
        typ=1
      elseif(typtsr(ptf).eq.conique)then
        typ=2
      elseif(typtsr(ptf).eq.prismatique)then
        typ=3
      else
        typ=1
      endif
      call vam3dd(t,valp,ires)
      if(ires.ne.0)return
      call vpm3dd(t,valp,vctp,ires)
      if(ires.ne.0)return
      coft=coftsr(ptf)*(10.**echtsr(ptf))
c      print*,'  valp=',valp
c      print*,'  vctp=',vctp
      maxvp=max(abs(valp(1)),abs(valp(2)),abs(valp(3)))
      do l=1,3
       if(abs(valp(l)).gt.maxvp/10.)then  ! si valeur propre sufisemment grande
        do s=-1,1,2
          do k=1,3
            p2(k)=s*valp(l)*vctp(k,l)*coft
          enddo
          call flec3(p1(1),p1(2),p1(3) ,p2(1),p2(2),p2(3)
     +     ,int(sign(1.d0,valp(l))*typ),cfac,cfnd)
        enddo
       endif
      enddo
      end
