      subroutine drintx(ptbut,xycmb,txto)
      integer ptbut
      real xycmb(4)
      character*(*) txto
      include 'boutons.ins'
c ===============================================================================
      integer i,ltxto,shf
      real  dx,dy,xcm,ycm,sz,posx(0:255)
      integer nbcmax
      character*2 buf
       
      ltxto=len(txto)
      if(ltxto.le.0)return
      shf=shift(ptbut)
      dx=xycmb(2)-xycmb(1)
      dy=xycmb(4)-xycmb(3)
      xcm=xycmb(1)
      ycm=xycmb(3)+(intrlg-1.)*siztxt(ptbut)
      sz=siztxt(ptbut)*intrlg ! interligne 
      nbcmax=254
      do i=0,255   ! positions absolue des caracteres editables 
        posx(i)=xcm + i*sz
        if(posx(i).ge.xycmb(2))then    ! limitation du nombre de caracteres
          nbcmax= min(nbcmax, i-1)     ! a cause de la taille de la zone editable 
        endif
      enddo
      do i=1,ltxto                     ! affiche txto
        buf=txto(i:i)//' '
        if(i.gt.shf.and.i-shf.lt.nbcmax)then
          call txtsrn(buf, 2, posx(i-shf), ycm)
        endif
      enddo
      end
