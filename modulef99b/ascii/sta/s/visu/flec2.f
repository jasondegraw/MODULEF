       subroutine flec2(p1,p2,ptf,opt)
       real p1(2),p2(2)
       integer ptf,opt
c      trace une pointe de fleche en p2 dans la direction p2-p1
c      opt=0   rien que la pointe
c      opt=1   pointe + corps
       include 'td2d.ins'
c ======================================================================
      integer ix,iy
      parameter(ix=1,iy=2)
c
       real fleche(2,4),fl(2,4),dd(2),fldx,fldy,ll
       real xout1,yout1,xout2,yout2
       real rho,theta,phi,rr,gg,bb
       real atang
       external atang
       integer i
         
       call posit(p1(1),p1(2),xout1,yout1,0) ! homologue en cm.
       call posit(p2(1),p2(2),xout2,yout2,0) ! homologue en cm.
       ll=sqrt((xout1-xout2)**2+(yout1-yout2)**2)
       if(ll.lt.0.05)return ! si < 0.5 mm. return
         
       if(nbcolo.gt.8)then
         rho=min(ll,1.)
         phi=0.
         dd(1)=(xout2-xout1)/ll
         dd(2)=(yout2-yout1)/ll
         theta=atang(dd(2),dd(1))
         call RTP2RGB(rho,theta,phi,rR,gG,bB)
         call setcol(rr,gg,bb)
       endif

       if(opt.eq.1)then
         call mov2to(p1(1),p1(2))
         call lin2to(p2(1),p2(2))
       endif
       call thick(0.01)  
c      taille de la fleche
       fldx=-0.3
       fldy=0.1
       if(typvct(ptf).eq.normale)then
         fldx=-0.3
         fldy=0.1
       elseif(typvct(ptf).eq.conique)then
         fldx=-0.3
         fldy=0.1
       elseif(typvct(ptf).eq.prismatique)then
         fldx=-0.2
         fldy=0.1
       endif

c       call mov2to(p1(1),p1(2))
c       call lin2to(p2(1),p2(2))
       ll=sqrt((p2(1)-p1(1))**2+(p2(2)-p1(2))**2)
       do i=1,2
         if(ll.gt.0.)then
           dd(i)=(p2(i)-p1(i))/ll
         else
           dd(i)=p2(i)-p1(i)
         endif
       enddo
c       ll=max(masque(2,ptf)-masque(1,ptf),masque(4,ptf)-masque(3,ptf))
c       ll=ll/22.
       fl(ix,1)=fldx*ll
       fl(iy,1)=fldy*ll
       fl(ix,2)=0.
       fl(iy,2)=0.
       fl(ix,3)=fldx*ll
       fl(iy,3)=-fldy*ll
       fl(ix,4)=2.*fldx*ll
       fl(iy,4)=0.
c      on tourne la fleche
       do i=1,4
         fleche(ix,i)=fl(ix,i)*dd(ix)-fl(iy,i)*dd(iy)
         fleche(iy,i)=fl(ix,i)*dd(iy)+fl(iy,i)*dd(ix)
       enddo
c      on la positionne en p2
       do i=1,4
         fleche(ix,i)=fleche(ix,i)+p2(ix)
         fleche(iy,i)=fleche(iy,i)+p2(iy)
       enddo
c      on la trace
       call mov2to(fleche(ix,1),fleche(iy,1))
       call lin2to(fleche(ix,2),fleche(iy,2))
       call lin2to(fleche(ix,3),fleche(iy,3))
       if(typvct(ptf).eq.conique)then
         call lin2to(fleche(ix,1),fleche(iy,1))
       elseif(typvct(ptf).eq.prismatique)then
         call lin2to(fleche(ix,4),fleche(iy,4))
         call lin2to(fleche(ix,1),fleche(iy,1))
       endif
       end

      SUBROUTINE RTP2RGB(rho,theta,phi,R,G,B)
      REAL rho,theta,phi,R,G,B
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++F3UT+
C  BUT :  CONVERTI UNE COULEUR DECRITE EN rho,theta,phi EN RVB
c         theta=0      --> rouge
c         theta=2*pi/3 --> vert
c         theta=4*pi/3 --> bleu
c         phi=pi/2     --> noir
c         phi=-pi/2    --> blanc
C         H=0   --> ROUGE
C         H=1/3 --> VERT
C         H=2/3 --> BLEU
C  ---
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
      REAL H,S,V
      REAL PI
      PARAMETER(PI=3.141592653)
      

    
      H=THETA/(2.*PI)
      if(phi.le.0.)then                     
        s=RHO*(1.-SIN(-PHI))
        v=0.5+RHO/2.
      else
        s=RHO*(1.-SIN(PHI))
        v=(1.+SIN(PHI))*(0.5+RHO/2.)/2.
      endif
      h=min(h,1.)
      s=min(s,1.)
      v=min(v,1.)
      CALL HSVRGB(H,S,V,R,G,B)
      END

