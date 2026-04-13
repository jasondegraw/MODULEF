      subroutine inintx(ptbut,txto)
      integer ptbut
      character*(*) txto
c     initialise la ligne d'edition pour un intxt seulement
c     en in:
c       ptbut = pointeur sur bouton
c       txto  = texte d'initialisation de ltxto caracteres
       include 'boutons.ins'
c ======================================================================
      integer i,nucari,nbcmax,colfnd,coltxt,ltxto,nu
      real bas,haut,chfr,dx,dy,xcm,ycm,sz
      real  posx(0:255)
       
      if(ptbut.le.0)return
      if(typbut(ptbut).ne.intxt)return
      nu=len(txto)  
      do ltxto=nu,1,-1
         if(txto(ltxto:ltxto).ne.' ')then
           ligtxt(peditl(ptbut))=txto(1:ltxto)
           goto 1
         endif
      enddo
      ltxto=1
      ligtxt(peditl(ptbut))=' '
1     continue
      lligtx(peditl(ptbut))=ltxto
      nucari=1
      nucari=ltxto+1
      call colbut(ptbut,colfnd,coltxt)
c     efface la zone editable
      call ligh3(-1,-1,colfnd)
      call debfac(0)
      call rect(xycm(1,ptbut),xycm(3,ptbut),xycm(2,ptbut),xycm(4,ptbut))
      call finfac
c     trace le pourtour de la zone editable
      call ligh3(-1,-1,coltxt)
      call rect(xycm(1,ptbut),xycm(3,ptbut),xycm(2,ptbut),xycm(4,ptbut))

      call drw3tx(siztxt(ptbut),0.,0)
      bas=siztxt(ptbut)*basmk    ! bas du curseur d'edition de texte
      haut=siztxt(ptbut)*hautmk  ! haut du curseur d'edition de texte
      chfr=siztxt(ptbut)*chfrmk  ! chanfrein du curseur d'edition de texte
      call ctrtxt(0.,0.)
      call ligh3(-1,-1,coltxt)
      dx=xycm(2,ptbut)-xycm(1,ptbut)
      dy=xycm(4,ptbut)-xycm(3,ptbut)
      xcm=xycm(1,ptbut)
c      ycm=xycm(3,ptbut)+(intrlg-1.)*dy
      ycm=xycm(3,ptbut)+(intrlg-1.)*siztxt(ptbut)
      sz=siztxt(ptbut)*intrlg ! interligne 
      nbcmax=254
      do i=0,255   ! positions absolue des caracteres editables 
        posx(i)=xcm+litem(ptbut)*sz +i*sz
        if(posx(i).ge.xycm(2,ptbut))then    ! limitation du nombre de caracteres
          nbcmax=min(nbcmax,i-1)         ! a cause de la taille de la zone editable 
        endif
      enddo
      if(litem(ptbut).gt.0)then   ! affichage du pre-texte 
        do i=1,litem(ptbut)
          call txtsrn(item(ptbut)(i:i)//' ',2,xcm+i*sz,ycm)
        enddo
      endif
      call wrtxxx(posx,ycm,bas,haut,chfr,nucari,txto,1,ltxto,nbcmax,0)
      end
