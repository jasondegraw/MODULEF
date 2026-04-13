      subroutine afmenu(n)
      integer n
c
c      save
 
c    si n >=0  affiche le n iem menu
c             n'affiche pas le marquage des cases
c    si n  =0  affiche touts les menus actifs et les differents cadres
c             n'affiche pas le marquage des cases
c    si n  <0  affiche touts les menus actifs et les differents cadres
c              affiche aussi le marquage des cases
c
      include 'emc2_commons.ins'
c
      integer i,numn,numin,numax
c
      if(n.eq.0)then
        numin=1
        numax=mxmenu
      elseif(n.lt.0)then
        numin=1
        numax=mxmenu
      else
        numin=n
        numax=n
      endif
      call draw3(0)
      do 99 numn=numin,numax
       do 99 i = 1,tmxm
c        on inverse le numn pour signifier que l'on veut tracer a tout
c           prix
        call menumk(-numn,i,mkcase(i,numn))
99    continue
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
      call masqu2(masque(1),masque(2),masque(3),masque(4))
      end
