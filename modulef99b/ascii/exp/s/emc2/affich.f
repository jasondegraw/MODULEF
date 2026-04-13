      subroutine affich
c
c     elle affiche toute la bd selon l'application
c
      include 'emc2_commons.ins'
c
      integer indx
 
c     materialisation de la fenetre de travail
      call fentr2(fentre(1),fentre(2),fentre(3),fentre(4))
      call thick(epais)
      call ligh3(-1,-1,colofe)
      call limits(0)
c     materialisation de l'ecran
      call fentr2(ecran(1),ecran(2),ecran(3),ecran(4))
      call thick(mince)
      call ligh3(-1,-1,coloec)
      call limits(0)
      call fentr2(fentre(1),fentre(2),fentre(3),fentre(4))
      if(appli.eq.apli3) then
        call drwmsh (0,0)
        return
      endif
      do 2 indx=1,ptbd
        call drawad(indx,0)
2     continue
      end
