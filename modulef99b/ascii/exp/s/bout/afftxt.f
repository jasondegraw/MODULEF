      subroutine afftxt(ptbut)
      integer ptbut
c     affiche le outxt pointe par ptbut
c     en in:
c       ptbut = pointeur sur bouton
       include 'boutons.ins'
C ======================================================================
      real dx,dy,ddy,posx,posy,ddx,hh,rap
      integer i,j,colfnd,coltxt,l
      character*12 num
      integer lnum

c     affichage
      if(ptbut.le.0)then
        return
      endif
      if(.not.affic(ptbut))return
      call afoutx(ptbut)  ! affiche  le fond ( on efface tout )
      call colbut(ptbut,colfnd,coltxt)
      call thick(mince) 
      call ligh3(-1,-1,coltxt)
      call drw3tx(siztxt(ptbut),0.,0)
      call ctrtxt(0.,0.)
      dx=xycm(2,ptbut)-xycm(1,ptbut)
      dy=xycm(4,ptbut)-xycm(3,ptbut)
      ddy=dy/nbline(ptbut)  ! hauteur d'une ligne 
      ddx= min(dx*rlift,szlift)   ! largeur ascenteur: le 1/10ieme de la touche ou 1cm.)
      j=bastxt(ptbut)       ! ligne du bas 
      do i=1,nbline(ptbut)
        posx=xycm(1,ptbut)+ddx+decalx
        posy=xycm(3,ptbut)+(i-1)*ddy+(intrlg-1.)*siztxt(ptbut)
        if(llnum(j).ne.0)then
          if(appear(ptbut).eq.0)then ! avec le numero de ligne 
            call encod(dble(llnum(j)),0.1D0,num,lnum) !numero de la ligne
            l=litem(ptbut)+lnum+1+lligtx(j)      ! nombre total de caracteres
            l=min( float(l) , dx/siztxt(ptbut) ) ! nombre de caracteres affichables 
            call txtsrn(num(1:lnum)//' '//item(ptbut)(1:litem(ptbut)) 
     +           // ligtxt(j)(1+shift(ptbut):) ,l,posx,posy)
          else ! sans le numero de ligne 
            l=litem(ptbut)+lligtx(j)      ! nombre total de caracteres
            l=min( float(l) , dx/siztxt(ptbut) ) ! nombre de caracteres affichables 
            call txtsrn(item(ptbut)(1:litem(ptbut)) 
     +           // ligtxt(j)(1+shift(ptbut):) ,l,posx,posy)
          endif
c          print*,'AFFTXT:',item(ptbut)(1:litem(ptbut)) 
c     +           // ligtxt(j)(1+shift(ptbut):)
          if(j+1.gt.pttxt(ptbut)+memtxt(ptbut)-1)then
            j=pttxt(ptbut)
          else
            j=j+1
          endif
        else
          goto 999
        endif
      enddo
999   continue

c     on fait suivre l'ascenceur      
      rap= float(nbline(ptbut))/float(memtxt(ptbut))
      hh=dy*rap ! hauteur de l'ascenceur 
c     recherche la position de l'ascenceur
      j=pretxt(ptbut)
      i=0
1     continue
      if(j.ne.bastxt(ptbut))then
        if(j+1.gt.pttxt(ptbut)+memtxt(ptbut)-1)then
          j=pttxt(ptbut)
        else
          j=j+1
        endif
        i=i+1  ! numero de la ligne / a celle du bas 
        goto 1
      endif
      posx=xycm(1,ptbut)+dxlift*ddx
      posy=min(xycm(3,ptbut)+( float(i)/float(memtxt(ptbut)) )*dy 
     +         ,xycm(4,ptbut)-hh)
      call ligh3(-1,-1,coltxt)
      call drect(posx,posy,ddx*(1.-dxlift),hh)
      end
