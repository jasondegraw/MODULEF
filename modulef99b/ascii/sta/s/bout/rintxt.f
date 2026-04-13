      subroutine rintxt(ptbut,txto,ltxto,ptout,xcm,ycm)
      character*(*) txto
      integer ptbut,ltxto,ptout
      real xcm,ycm
c     lecture du bouton de type "intxt" 
c     en in:
c       ptbut = pointeur sur bouton
c       txto  = texte initial de ltxto caracters
c      ptout  = pointeur sur un outxt disponible pour les messages
c      xcm, ycm = position du clique en cm.
c     en out:
c       txto  = texte edite de ltxto caracters
       include 'boutons.ins'
      external lgqnu
      real lgqnu
c ======================================================================
      real x,y
      integer i,nbc,nbcmax
      real dx,dy,val
      character*1 buf

      dx=xycm(2,ptbut)-xycm(1,ptbut)
      dy=xycm(4,ptbut)-xycm(3,ptbut)
      x=xycm(1,ptbut)
cx      y=xycm(3,ptbut)+(intrlg-1.)*dy
      y=xycm(3,ptbut)+(intrlg-1.)*siztxt(ptbut)
      nbc=min(litem(ptbut),int(dx/siztxt(ptbut)))
      nbcmax= dx/siztxt(ptbut) -nbc
      if(lligtx(peditl(ptbut)).le.0)then
cx        call editxt(ptbut,x,y,nbcmax,item(ptbut)(1:litem(ptbut))
        call editxt(ptbut,x,y,len(txto),item(ptbut)(1:litem(ptbut))
     +  ,litem(ptbut),xycm(1,ptbut),txto,ltxto,ptout,xcm,ycm)
      else
        buf=txto(1:1)
        ltxto=lligtx(peditl(ptbut))
        txto=ligtxt(peditl(ptbut))(1:ltxto) // buf
        ltxto=ltxto+1
cx        call editxt(ptbut,x,y,nbcmax,item(ptbut)(1:litem(ptbut))
        call editxt(ptbut,x,y,len(txto),item(ptbut)(1:litem(ptbut))
     +  ,litem(ptbut),xycm(1,ptbut),txto,ltxto,ptout,xcm,ycm)
      endif
c     on met cette ligne dans le bas 
      i=bastxt(ptbut)
      if(i-1.lt.pttxt(ptbut))then
        i=pttxt(ptbut)+memtxt(ptbut)-1
      else
        i=i-1
      endif
      bastxt(ptbut)=i
      lligtx(i)     = ltxto
      if(ltxto.gt.0)then
        ligtxt(i) = txto(1:ltxto)
      endif
c     efface la ligne
      call afintx(ptbut)   ! efface intext 
      if(ltxto.gt.0.and.typbut(ptbut).eq.intxt.and.appear(ptbut).eq.1)
     +then
c       c'est un intxt et il entre des numeriques
        val= lgqnu(txto(1:ltxto),lgstat,ptout)
        if(lgstat.eq.ok)then
c          valgra(ptbut)=val
          call valcur(ptbut,val)
        endif
      endif
      lligtx(peditl(ptbut))=0 ! annule la ligne courante editable 
      end
