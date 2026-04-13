      subroutine menumk(nuumn,l,mark)
      integer nuumn,l,mark
c
c     elle met le marquage mark dans la case l du menu nuumn
c       mark peut valoir:
c           vmark marque en v
c           cmark marque en carre plein
c           qmark marque en q
c          unmark demarque la case
c      si nuumn est <0 cela signifie pas d'optimisation pour le trace
c
      include 'emc2_commons.ins'
c
      integer i,j,numn,coltxt
      real xcase(4),ycase(4)
      real xcas1(4),ycas1(4)
      character*1 marque
      data xcase/0.,1.,1.,0./
      data ycase/0.,0.,1.,1./                  
      data xcas1/0.02,.98,.98,0.02/
      data ycas1/0.02,0.02,.98,.98/                  

      numn=abs(nuumn)
      if(.not.acmenu(numn)) return
      if(l.le.0.or.l.gt.cmenu(1,numn)*cmenu(2,numn)) return
c     numero de colonne
      i=mod(l-1,cmenu(2,numn))
c     numero de ligne
      j = cmenu(1,numn) - (l-1)/(cmenu(2,numn)) - 1
c     si la case est marque pareille a ce que l'on veut lui mettre
c      et que l'on accepte l'optimisation
      if(mkcase(l,numn).eq.mark.and.nuumn.gt.0) return
c       fenetre sur la case
c          (pour empecher le debordement du texte (si clipping hard))
        call fentr2(fmenu(1,numn)+(fmenu(2,numn)-fmenu(1,numn))
     +                             /cmenu(2,numn)*i,
     +              fmenu(1,numn)+(fmenu(2,numn)-fmenu(1,numn))
     +                             /cmenu(2,numn)*(i+1),
     +              fmenu(3,numn)+(fmenu(4,numn)-fmenu(3,numn))
     +                             /cmenu(1,numn)*j,
     +              fmenu(3,numn)+(fmenu(4,numn)-fmenu(3,numn))
     +                             /cmenu(1,numn)*(j+1))
      call masqu2(0.,1.,0.,1.)
c     sinon: effacer la case et tracer du contour
      call clip(.false.)
      if(mark.ne.unmark.and.flcase(l,numn)) then
        call poly2f (xcase,ycase,4,fond,pafond,2)
        call poly2f (xcas1,ycas1,4,colomn(numn),fond,2)
        coltxt = fond
      else
        call poly2f (xcase,ycase,4,fond,pafond,2)
        coltxt = colomn(numn)
      endif

      call clip(.true.)
      call cliphd(.true.) 
      if(flcase(l,numn))then
        mkcase(l,numn)=mark
        if(mkcase(l,numn).ne.unmark)then
          call thick(epafac)
        else
          call thick(mince)
        endif
c       marquage de la case  l
        if(mark.eq.vmark)then
          marque=vmarc
        elseif(mark.eq.cmark)then
          marque=cmarc
        elseif(mark.eq.qmark)then
          marque=qmarc
        else
c         ici: (mark.eq.unmark)
          marque=unmarc
          mkcase(l,numn)=unmark
        endif
        call ligh3(-1,-1,coltxt)
        call drw3tx(max(szchmn(numn),0.2),0.,0)
        call txt2d(marque//txcase(l,numn),17,.05,.2)
        call thick(mince)
        call ligh3(-1,-1,pafond)
      endif
      call fentr2(fentre(1),fentre(2),fentre(3),fentre(4))
      call masqu2(masque(1),masque(2),masque(3),masque(4))
      end
