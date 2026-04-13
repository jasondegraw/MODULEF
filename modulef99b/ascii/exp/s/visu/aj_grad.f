      subroutine aj_grad(iopt)
c----------------------
c Ajustement des parametres pour tracer des graduations de meme
c taille sur les differents axes (cas graduation automatique par
c appel a conax3)
c si iopt =< 0  le bord le plus petit est pris comme reference 
c si iopt >0 0  le bord le plus GRAND est pris comme reference 
c 
c A.Marrocco juillet 96
c----------------------
      integer nbax,ip1,ip2,iec,iref,modg,ngrad, nsub,nf,kl,ipla
      real val1,val2,xint,xhx,xhy,xtir,xep,direc
      common/zaxyz/nbax,ip1(10),ip2(10),val1(10),val2(10),iec(10),
     1iref(10),modg(10),ngrad(10),nsub(10),xint(10),nf(10),xhx(10),
     2xhy(10),xtir(10),xep(10),kl(10),ipla(10),direc(10,3)
c
      integer iis,iiz,isig,ipos,iaxe
      common/zzdefa/iis(2,6),iiz(6),isig(6),ipos(6),iaxe(6)
c
      real x1,x2,y1,y2,z1,z2
      common/boitet/x1,x2,y1,y2,z1,z2
c
      real dx,dy,dz,dmin,dmax,dd,fac
      integer nbax1,ityp

      if(nbax.le.0) return
      dx= abs(x2-x1)
      dy= abs(y2-y1)
      dz= abs(z2-z1)
      dmin = min(dx,dy,dz)
      dmax = max(dx,dy,dz)
      if(iopt .le. 0) then
         dd = dmin
       else
         dd = dmax
       endif
      nbax1 = min(nbax,6)
      do  i=1,nbax1
        ityp = iaxe(i)
        if(ityp.eq.1) then
          fac = dd/dx
        elseif(ityp.eq.2) then
          fac = dd/dy
        elseif(ityp.eq.3) then
          fac = dd/dz
        endif
        xhx(i)  = xhx(i) * fac
        xhy(i)  = xhy(i) * fac
        xtir(i) = xtir(i)* fac
      enddo
      end
