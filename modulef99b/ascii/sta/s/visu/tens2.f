       subroutine tens2(p1,tens,ptf)
       real p1(2),tens(2,2)
       integer ptf
c      trace un tenseur tens en p1
       include 'td2d.ins'
c ======================================================================
      integer ix,iy,ires
      parameter(ix=1,iy=2)
      real t(4)
c
       real fleche(2,4),fl(2,4),dd(2),fldx,fldy,ll,p2(2)
       real vp1,vp2,xv1,yv1,dist
       real xout1,yout1,xout2,yout2
       integer i,k
        
c      type de la fleche
       if(typtsr(ptf).eq.normale)then
         fldx=-0.3
         fldy=0.1
       elseif(typtsr(ptf).eq.conique)then
         fldx=-0.3
         fldy=0.1
       elseif(typtsr(ptf).eq.prismatique)then
         fldx=-0.2
         fldy=0.1
       endif

c      valeurs et vecteurs propres du tenseur tens
       t(1)=tens(1,1)
       t(2)=tens(2,1)
       t(3)=tens(2,2)
       t(4)=tens(2,1)
       call vpm2dr(t,vp1,vp2,xv1,yv1,ires)
       if(ires.ne.0)return
c       print*,'tens2:  tens=',tens,' vp1=',vp1,' vp2=',vp2
c       d4 = max( vp1,vp2,0. ) - min( vp1,vp2,0. )
c       d5 = vp1*vp1 + vp2*vp2 - vp1*vp2
       
       do k=1,4
        goto(1,2,3,4),k
1       continue
          dist=vp1
          p2(ix)=dist*xv1*coftsr(ptf)*(10.**echtsr(ptf))
          p2(iy)=dist*yv1*coftsr(ptf)*(10.**echtsr(ptf))
          goto 10
2       continue
          dist=vp1
          p2(ix)=-dist*xv1*coftsr(ptf)*(10.**echtsr(ptf))
          p2(iy)=-dist*yv1*coftsr(ptf)*(10.**echtsr(ptf))
          goto 10
3       continue
          dist=vp2
          p2(ix)=-dist*yv1*coftsr(ptf)*(10.**echtsr(ptf))
          p2(iy)= dist*xv1*coftsr(ptf)*(10.**echtsr(ptf))
          goto 10
4       continue
          dist=vp2
          p2(ix)= dist*yv1*coftsr(ptf)*(10.**echtsr(ptf))
          p2(iy)=-dist*xv1*coftsr(ptf)*(10.**echtsr(ptf))
10      continue

       call posit(p1(1),p1(2),xout1,yout1,0) ! homologue en cm.
       call posit(p1(1)+p2(1),p1(2)+p2(2),xout2,yout2,0) ! homologue en cm.
       ll=sqrt((xout1-xout2)**2+(yout1-yout2)**2)
       if(ll.lt.0.05)return ! si < 0.5 mm. return

         call mov2to(p1(ix),p1(iy))
         call lin2of(p2(ix),p2(iy))
         ll=sqrt(p2(ix)**2+p2(iy)**2)
         do i=1,2
           if(ll.gt.0.)then
             dd(i)=p2(i)/ll
           endif
         enddo
         ll=max(masque(2,ptf)-masque(1,ptf),masque(4,ptf)-masque(3,ptf))
         ll=ll/25.
         fl(ix,1)=fldx*ll
         fl(iy,1)=fldy*ll
         fl(ix,2)=0.
         fl(iy,2)=0.
         fl(ix,3)=fldx*ll
         fl(iy,3)=-fldy*ll
         fl(ix,4)=2.*fldx*ll
         fl(iy,4)=0.
c        on tourne la fleche
         do i=1,4
           fleche(ix,i)=fl(ix,i)*dd(ix)-fl(iy,i)*dd(iy)
           fleche(iy,i)=fl(ix,i)*dd(iy)+fl(iy,i)*dd(ix)
         enddo
         if(dist.lt.0.)then  ! fleche dans l'autre sens ( compression)
         do i=1,4
           fleche(ix,i)=-fleche(ix,i)
           fleche(iy,i)=-fleche(iy,i)
         enddo
         endif
c        on la positionne en p2
         do i=1,4
           fleche(ix,i)=fleche(ix,i)+p1(ix)+p2(ix)
           fleche(iy,i)=fleche(iy,i)+p1(iy)+p2(iy)
         enddo
c        on la trace
         call mov2to(fleche(ix,1),fleche(iy,1))
         call lin2to(fleche(ix,2),fleche(iy,2))
         call lin2to(fleche(ix,3),fleche(iy,3))
         if(typtsr(ptf).eq.conique)then
           call lin2to(fleche(ix,1),fleche(iy,1))
         elseif(typtsr(ptf).eq.prismatique)then
           call lin2to(fleche(ix,4),fleche(iy,4))
           call lin2to(fleche(ix,1),fleche(iy,1))
         endif
       enddo
       end
