      subroutine edstr4(string,nbcmax,nbcin,x,y,taille,bs,del,cr)
      character*(*) string
      integer nbcmax,nbcin
      character*1 bs,del,cr
      real x,y,taille
      character*2 c
      real xx,yy,xc,yc
      c(1:2)='  '
      xc=x
      yc=y
      call effac4(x,y,taille*nbcmax,taille)
      nbcin=0
1     continue
      call gxytk4(xx,yy,c(1:1),c,1)
      if(c(1:1).eq.bs)then
        xc=max(xc-taille,x)
        call effac4(xc,yc,taille,taille)
        nbcin=max(nbcin-1,0)
        goto 1
      elseif(c(1:1).eq.del)then
        call effac4(x,y,taille*nbcin,taille)
        xc=x
        nbcin=0
        goto 1
      elseif(c(1:1).ne.cr)then
        nbcin=nbcin+1
        string(nbcin:nbcin)=c(1:1)
        call txtsrn(c,2,xc,yc)
        xc=xc+taille
        if(nbcin.lt.nbcmax)then
          goto 1
        endif
      endif
      string(nbcin+1:)=' '
      end
