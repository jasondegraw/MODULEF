      subroutine pois3d (c,f,n,ns,v,nv1,nv2,color)
c-----------------------------------------------------------------------
c     but : tracer des iso en remplissage d'une fonction affine definie aux sommets
c           d'un polygon
c-----------------------------------------------------------------------
c   in : c(n,ns)        coordonnees des ns sommets du polygone
c        f(ns)          valeur de la fonction P1 aux sommets du polygon
c        n              dimension de l'espace (2 ou 3)
c        ns             nombre de sommets du polygon
c        nv1,nv2        numeros entre les quels sont definis les isos
c        v(nv2)         valeurs des iso a tacer
c        color(nv2)     tableau des numero de couleur des isovaleurs
c-----------------------------------------------------------------------
      integer n,ns,nv1,nv2,color(nv2)
      real c(n,ns)
      real v(nv2),f(ns)
c======================================================================================
      integer i,j,k,isc,izone,isign,jsign
      real coor(100,3),d,d11,d12,d21,d22,vi,va,fmin,fmax,f1,f2

      if(ns.lt.3) return
      fmax=f(1)
      fmin=f(1)
      do  i=2,ns
        fmax=max(fmax,f(i))
        fmin=min(fmin,f(i))
      enddo
      if(fmax.eq.fmin)then ! couleur constante
        do i=1,ns
          do k=1,n
            coor(i,k)=c(k,i)
          enddo
        enddo
        if(n.eq.2)then
          call poly2f(coor(1,1),coor(1,2),ns,color(nv1),0,0)
        else
          call poly3f(coor(1,1),coor(1,2),coor(1,3)
     +              ,ns,color(nv1),0,0)
        endif
        return
      endif

      do izone=nv1,nv2-1
       isc=0
       vi=v(izone)
       va=v(izone+1)
       if(vi.gt.fmax.or.va.lt.fmin) goto 20
       if(va.lt.vi) then
         print *,' erreur dans pois3d : le tableau v n',
     &          '''est pas croissant',vi,va,izone,' stop '
         call tilt
         stop 'coult1'
       end if
       if(f(1).le.vi) then
         isign=-1
       else if(f(1).gt.va) then
         isign= 1
       else
         isign=0
       end if
       do 10 i=1,ns
        j =mod(i,ns)+1
        if(isign.eq.0) then
          isc=isc+1
          do 6 k = 1,n
           coor(isc,k)= c(k,i)
6         continue
        end if
        if(f(j).le.vi) then
          jsign =-1
        else if(f(j).gt.va) then
          jsign = 1
        else
          jsign = 0
        end if
        f1=f(i)
        f2=f(j)
        d=f1-f2
        if(jsign*isign.eq.-1) then
c------------------------------------ 2 intersections
          if(isign.eq.-1) then
            d11=f1-vi
            d12=vi-f2
            d21=f1-va
            d22=va-f2
          else
            d21=f1-vi
            d22=vi-f2
            d11=f1-va
            d12=va-f2           
          end if
          do 7 k = 1,n
           coor(isc+1,k)=  (d12*c(k,i)+d11*c(k,j))/d
           coor(isc+2,k)=  (d22*c(k,i)+d21*c(k,j))/d
7         continue
          isc=isc+2
        else if(isign.ne.jsign) then
c------------------------------------ 1 intersection         
          if(isign+jsign.eq.-1) then
            d11=f1-vi
            d12=vi-f2                 
          else
            d11=f1-va
            d12=va-f2
          end if
          isc=isc+1
          do 8 k = 1,n
           coor(isc,k)= (d12*c(k,i)+d11*c(k,j))/d
8         continue
        end if
        isign=jsign
10     continue
       if(isc.gt.2) then
         if(n.eq.2)then
           call poly2f(coor(1,1),coor(1,2),isc,color(izone),0,0)
         else
           call poly3f(coor(1,1),coor(1,2),coor(1,3)
     +              ,isc,color(izone),0,0)
         endif
       endif
20     continue
      enddo
      end

