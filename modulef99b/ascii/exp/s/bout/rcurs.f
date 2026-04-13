      subroutine rcurs(ptbut,txto,ltxto,ptout,xcm,ycm)
      character*(*) txto
      integer ptbut,ltxto,ptout
      real xcm,ycm
c     lecture du bouton de type "curseur" 
c     en in:
c       ptbut = pointeur sur bouton
c       txto  = texte initial de ltxto caracters
c       ptout = pointeur sur un outxt disponible pour les messages
c      xcm, ycm = position du clique en cm.
c     en out:
c       txto  = texte edite de ltxto caracters
      include 'boutons.ins'
      external lgqnu
      real lgqnu
c ======================================================================
      real x,y,xycmb(4),larg,haut,hs,val,eps
      integer nmax,i
      character*1 buf
      character*32 tval
      integer lval
         
      haut=xycm(4,ptbut)-xycm(3,ptbut) ! hauteur du bouton
      larg=xycm(2,ptbut)-xycm(1,ptbut) ! largeur du bouton 
c         ! apparence =0 1 2 3 4 
c     definition de la zone editable
      do i=1,4
        xycmb(i)=xycm(i,ptbut)
      enddo
      if(appear(ptbut).eq.5)then  ! curseur a valeur digital
        hs=0.5*haut ! hauteur zone texte ou valeur
      else   ! autres curseurs 
        hs=proptx*haut ! hauteur zone texte ou valeur
      endif
      xycmb(4)=xycmb(3)+hs
      x=xycmb(1)
cx      y=xycmb(3)+(intrlg-1.)*hs
      y=xycmb(3)+(intrlg-1.)*siztxt(ptbut)
      nmax=len(txto)
      call thick(mince)
      buf=txto(1:1)
      eps=2.e-3/(abs(minmax(1,ptbut))+abs(minmax(2,ptbut)))
      call encod(dble(valgra(ptbut)),dble(eps),tval,lval)
      ltxto=lval
      if(ltxto.gt.0)then
        txto=tval(1:ltxto) // buf
      else
        txto=buf
      endif
      ltxto=ltxto+1
      call editxt(ptbut,x,y,nmax,' ',0
     +      ,xycmb ,txto,ltxto,ptout,xcm,ycm)
      if(ltxto.gt.0)then  ! affecte la nouvelle valeur 
        val= lgqnu(txto(1:ltxto),lgstat,ptout)
        if(lgstat.eq.ok)then
          call valcur(ptbut,val)
        endif
      else
        call valcur(ptbut,valgra(ptbut)) ! on garde l'ancienne valeur 
      endif
      end

