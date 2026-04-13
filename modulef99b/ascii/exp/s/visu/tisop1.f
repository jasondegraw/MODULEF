      subroutine tisop1 (c,f,n,ns,v,attv,nv1,nv2,tiso)
c-----------------------------------------------------------------------
c     but : tracer des iso au trait d'une fonction affine definie aux sommets
c           d'un polygone
c-----------------------------------------------------------------------
c   in : c(n,ns) coordonnees des ns sommets du polygone
c        f(ns)   valeur de la fonction P1 aux sommets du polygone
c        n       dimension de l'espace (2 ou 3)
c        ns      nombre de sommets du polygone
c        v(nv2)  valeurs des iso a tacer
c        nv1,nv2 numeros entre les quels sont definis les isos
c   external :
c        tiso(x,y,attv)  subroutine tracant le trait de x(i) a y(i) ! i=1...n 
c         attv(1) = numero de la couleur   (entier)
c         attv(2) = epaisseur en 1/100 mm  (entier)
c         attv(3) = type du trait          (entier)
c         attv(4) = compteur pour affichage des numeros d'isovaleurs
c-----------------------------------------------------------------------
      integer n,ns,nv1,nv2,attv(4,nv2)
      real  c(n,ns),v(nv2),f(ns)
      external tiso
c======================================================================================
      real xx(3,4),fmax,fmin,vi,fi,fj,di,dj
      integer i,j,in,iso,isc,isign,jsign

      if(n.lt.1.or.n.gt.3) then
        print *,' fatal error tisop1 : la dimension (',n
     &         ,')est superieur a 3'
      endif
c      print*,'tisop1: f=',f,' ns=',ns,' v=',v,' nv1 nv2=',nv1,nv2
      fmax=f(1)
      fmin=f(1)
      do i=2,ns
       fmax=max(fmax,f(i))
       fmin=min(fmin,f(i))
      enddo
cx      if(fmax.eq.fmin)then ! couleur constante  , on trace le pourtour
cx        do i=1,ns
cx          j=mod(i,ns)+1
cx          call tiso(c(1,i),c(1,j),attv(1,nv1),nv1)
cx        enddo
cx        return
cx      endif
      do 50 iso=nv1,nv2
       vi = v(iso)
       isc = 0
       if(vi.ge.fmin.and.vi.le.fmax) then
         j   = ns
         if(f(j).lt.vi) then
           jsign=-1
         else if(f(j).gt.vi) then
           jsign= 1
         else
           jsign=0
         end if
         do 40 i=1,ns
          if(f(i).lt.vi) then
           isign =-1
          else if(f(i).gt.vi) then
           isign = 1
          else
           isign = 0
          endif
          if(jsign*isign.eq.-1) then
c           1 intersections
            fi=f(i)
            fj=f(j)
            di=(fi-vi)/(fi-fj)
            dj=(vi-fj)/(fi-fj)
            isc=isc+1
            if(isc.gt.2) goto 50
            do  in=1,n
              xx(in,isc)=dj*c(in,i)+di*c(in,j)
            enddo
          elseif(isign.eq.0) then
            isc=isc+1
            if(isc.gt.2) goto 50
            do in=1,n
              xx(in,isc)=c(in,i)
            enddo
          endif
          jsign=isign
          j    = i
40       continue
       endif
       if(isc.eq.2) then
         call tiso(xx(1,1),xx(1,2),attv(1,iso),iso)
       endif
c           ++++    tracer de la ligne de x(1:n,1) a x(1:n,2) .
50    continue
      end
