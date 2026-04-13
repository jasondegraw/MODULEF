      subroutine ptgcc (ptg,c1,c2,v)
      real ptg(0:3),c1(0:3),c2(0:3),v
c
c     rend ptg le point de tangence entre c1 et c2
c
      include 'emc2_cr8.ins'
c
      real r1,r2,r1r2,dc1c2,pp(0:3)
 
      ptg(0)=vide
      if(c1(0).ge.point) then
        if(c2(0).eq.droite) then
          call pjp1d (ptg,c1,c2,-v)
        elseif(c2(0).ge.point) then
          dc1c2=sqrt((c2(1)-c1(1))**2+(c2(2)-c1(2))**2)
          r1=c1(0)
          r2=c2(0)
          if(dc1c2.le.r1.or.dc1c2.le.r2)  then
            if(r1.gt.r2) then
              r2=-r2
             else
              r1=-r1
            endif
          endif
          r1r2=r1+r2
          if(dc1c2.gt.eps.and.r1r2.gt.eps) then
            ptg(0)=point
            ptg(1)=(c1(1)*r2+c2(1)*r1)/r1r2
            ptg(2)=(c1(2)*r2+c2(2)*r1)/r1r2
          else
            ptg(0)=point
            ptg(1)=(c1(1)+c2(1))*.5
            ptg(2)=(c1(2)+c2(2))*.5
          endif
        endif
      elseif(c1(0).eq.droite) then
        if(c2(0).ge.point) then
          call pjp1d (ptg,c2,c1,-v)
        elseif(c2(0).eq.droite)then
c        c2 est une droite
         call itd1d(pp,c1,c2)
         call pjp1d(ptg,pp,c2,-v)
        endif
      endif
      end
