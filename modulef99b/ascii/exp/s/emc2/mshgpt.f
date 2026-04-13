      subroutine mshgpt (c,cr,nu,h,reft,nbs,nbsmx,nbt,coef,puis,trfri
     +                  ,iop,err)
      integer nbs,nbsmx,nbt,iop,err
      integer c(2,nbsmx),nu(6,2*(nbsmx-1)),reft(2*(nbsmx-1))
      real cr(2,nbsmx),h(nbsmx),coef,puis,trfri(4)
      integer tete,t,s1,s2,s3,itera,nbsold,ix,iy
      real x,y,aire,hs,det,h1,h2,h3,pui,hmoy
      logical impre,impr1,impr2
      impre = mod(iop,10).gt.1
      impr1 = mod(iop,10).gt.2
      impr2 = mod(iop,10).ge.8
      pui = puis
      if(impre) print*,'mshgpt:  nbs = ',nbs,' nbsmx = ',nbsmx
      nbt = 2*nbs-2
      if(nbs.ge.nbsmx) return
      if(iop.ge.50) call clnfnt
      tete = 0
c     initialisation de la liste des triangles libre
      do 10 t=1,nbt
       if(nu(6,t).eq.0) then
        nu(1,t)=tete
        tete = t
       endif
10    continue
      itera = 0
20    continue
      itera = itera + 1
      nbsold = nbs
      do 100 t=1,nbt
       if(nu(6,t).ne.0) then
         s1=nu(1,t)
         s2=nu(2,t)
         s3=nu(3,t)
c        calcul de 2 fois l'aire du triangle
         det =   ( cr(1,s2) - cr(1,s1) ) * ( cr(2,s3) - cr(2,s1) )
     +         - ( cr(2,s2) - cr(2,s1) ) * ( cr(1,s3) - cr(1,s1) )
         aire = det*coef
c        pour des problemes overflow on adimensionne
c        ---------------------------------------------
         hmoy = (h(s1)+h(s2)+h(s3))/3.
         h1 = h(s1)/hmoy
         h2 = h(s2)/hmoy
         h3 = h(s3)/hmoy
         if(puis.gt.1.e-3) then
           hs = ((h1**pui + h2**pui + h3**pui )/3.)**(1./pui )
         elseif(puis.gt.-.5)then
           hs = (h1*h2*h3) ** (1./3.)
         elseif(puis.gt.-1.5) then
           hs = 3.* h1*h2*h3 / ( h1*h2 + h1*h3 + h2*h3 )
         elseif(puis.gt.-2.5)then
           hs = h1*h2*h3 / sqrt(((h1*h2)**2+(h1*h3)**2+(h2*h3)**2)/3.)
         elseif(puis.gt.-3.5)then
           hs = min(h1,h2,h3)
         else
           hs = max(h1,h2,h3)
         endif
         hs = hs * hmoy
         if(aire.gt.hs*hs) then
           h1 = 1.
           h2 = 1.
           h3 = 1.
           x = (cr(1,s1)*h1 + cr(1,s2)*h2 + cr(1,s3)*h3 )/(h1+h2+h3)
           y = (cr(2,s1)*h1 + cr(2,s2)*h2 + cr(2,s3)*h3 )/(h1+h2+h3)
 
           ix = nint( trfri(1) * ( x -trfri(2) )            )
           iy = nint( trfri(1) * ( y -trfri(3) ) - trfri(4) )
 
           if(     (c(1,s2)-     ix)*(c(2,s3)-iy     )
     +            -(c(2,s2)-     iy)*(c(1,s3)-ix     ).le.0
     +        .or. (ix     -c(1,s1))*(c(2,s3)-c(2,s1))
     +            -(iy     -c(2,s1))*(c(1,s3)-c(1,s1)).le.0
     +        .or. (c(1,s2)-c(1,s1))*(iy     -c(2,s1))
     +            -(c(2,s2)-c(2,s1))*(ix     -c(1,s1)).le.0  ) then
             if(impr1) then
               print *,'WARNING mshgpt: le point genere n''est pas dans'
     +                ,' le triangle',nbs,' h =',h1,h2,h3,' h(s) =',hs
               print *,' s1  ',c(1,s1),c(2,s1),' s2  ',c(1,s2),c(2,s2)
     +                ,' s3  ',c(1,s3),c(2,s3),' nbs ',ix,iy
             endif
           else
            if(nbs.ge.nbsmx) then
             print *,' WARNING mshgpt :on ne peut plus cree de points '
             print *,' nb de point = ',nbs,' nb de point maximal=',nbsmx
             return
            endif
            nbs = nbs +1
            c(1,nbs) = ix
            c(2,nbs) = iy
            cr(1,nbs) =  ix            /trfri(1) + trfri(2)
            cr(2,nbs) = (iy + trfri(4))/trfri(1) + trfri(3)
            h(nbs)    = hs
            if(impr2) print *,'mhsgpt: triangle ',t
     +               ,' generation du point',nbs,cr(1,nbs),cr(2,nbs)
             call msha1p (t,nbs,c,nu,reft,tete,nbt,nbs,iop,err)
             if(err.ne.0) return
           endif
         endif
       endif
100   continue
      if(impr1) then
        print *,' iterations de generation des point',itera
     +         ,' nb de points ',nbs
      endif
      if(nbsold.ne.nbs) goto 20
      if(impre) then
        print *,'mshptg : nb d''iteration:',itera,'et nb de points',nbs
        print *,'------------------------------------------------------'
      endif
      end
