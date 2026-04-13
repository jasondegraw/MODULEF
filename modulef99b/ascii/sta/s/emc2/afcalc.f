      subroutine afcalc
c
c     elle affiche la valeur de la calculette dans la fenetre reservee
c          (mxmenu-2)
c
      include 'emc2_commons.ins'
c
      character buf*12
 
      call noirci(fmenu(1,mxmenu-2))
      call ligh3(-1,-1,colomn(mxmenu-2))
      call fentr2(fmenu(1,mxmenu-2),fmenu(2,mxmenu-2)
     +           ,fmenu(3,mxmenu-2),fmenu(4,mxmenu-2))
      call masqu2(fmenu(1,mxmenu-2),fmenu(2,mxmenu-2)
     +           ,fmenu(3,mxmenu-2),fmenu(4,mxmenu-2))
      call thick(mince)
c     materialisation du cadre reserve
      call limits(0)
c     ecriture de la valeur de la calculette
      write(buf,1)numer
1     format(g12.6)
      call drw3tx(szchmn(mxmenu-2),0.,0)
      call txt2d(buf,12,fmenu(1,mxmenu-2)+0.1,fmenu(3,mxmenu-2)+0.1)
      call fentr2(fentre(1),fentre(2),fentre(3),fentre(4))
      call masqu2(masque(1),masque(2),masque(3),masque(4))
      return
      end
