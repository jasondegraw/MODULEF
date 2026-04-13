      subroutine softcp
      include 'emc2_commons.ins'
      integer i,idev
      character buf*256
      real savfnt(4),savmsq(4),savecr(4),savech,dx,dy,cx,cy
      real mmx,mmy,fx,fy,mx,my,hx,hy
      integer echi,paramo(10),parami(10)
      logical ffac,drwmenu
      character*80 string
      external init2
      logical init2,tmplgq
      idev=0
C      call intext( '<rc> => constant scale, v => change scale,'        #GB
C    +           // '(+ => menu, other => cancel soft copy)',           #GB
C    +              100,buf,echi)                                       #GB
       call intext( '<rc> => echelle constante, v => echelle variable,' #FR
     +           // '(+ => menu, autre => annuler le soft copy)',       #FR
     +              100,buf,echi)                                       #FR
      if (echi.eq.0) buf(1:1)='v'
      drwmenu = buf(1:1).eq.'+'
      if (buf(1:1).ne.'v'.and.buf(1:1).ne.'V'.and.buf(1:1).ne.'+') then
        print *,'''',(buf(i:i),i=1,echi),''''
        call scrtch('on abandonne le soft copy'
     +       //' ( le caractere n''est pas dans ''vV+<cr>'')')
        return
      endif
      if(appli.eq.apli3) then
          call intext(' trace des reference (cr=> oui, autre => non):'  #FR
C         call intext(' draw the reference (cr=> yes, other => no):'    #GB
     +       ,100,buf,i)
         if(i.ne.0) optdrw = 1
      endif
      savech=echel
      do 1300 i=1,4
        savecr(i)=ecran(i)
        savfnt(i)=fentre(i)
        savmsq(i)=masque(i)
1300  continue
      call enddev(-devic)
      call defdev(idev,paramo,parami,string)
      call clip(.true.)
c       init des indices des couleurs
      call inicol
c       init position des menus et des fenetres et de leurs couleurs
      tmplgq = init2(0)
c     demande de la taille de l'ecran
c     restauration des menus actifs
      if(appli.eq.const)then
        acmenu(1)=.true.
        acmenu(4)=.true.
      elseif(appli.eq.apli2)then
        acmenu(1)=.false.
        acmenu(4)=.false.
        acmenu(6)=.true.
        acmenu(mxmenu-4)=.true.
      elseif(appli.eq.apli3)then
        acmenu(1)=.false.
        acmenu(4)=.false.
        acmenu(7)=.true.
        acmenu(mxmenu-3)=.true.
      endif
      if (drwmenu ) then
        call clip(.true.)
        call ligh3(-1,-1,coloec)
        call draw3(0)
        call thick(mince)
        call limits(0)
        call afmenu(-1)
c       demarquage de la case softcopy
        call menumk(3,8,unmark)
        if(appli.eq.const)then
c          marquage de la case constuction
           call menumk(3,12,vmark)
        elseif(appli.eq.apli2)then
c          marquage de la case maillage
           call menumk(3,13,vmark)
        elseif(appli.eq.apli3)then
c          marquage de la case ed_mesh
           call menumk(3,14,vmark)
        endif
        call masqu2(masque(1),masque(2),masque(3),masque(4))
        call afetat
        call afcalc
c       fenetre et masque d'entree du curseur
        call fentri(ecran(1),ecran(2),ecran(3),ecran(4))
        call masqui(ecran(1),ecran(2),ecran(3),ecran(4))
      else
        call szscrn(fentre(1),fentre(2),fentre(3),fentre(4))
        fentre(1)=fentre(1)+0.2
        fentre(2)=fentre(2)-0.2
        fentre(3)=fentre(3)+0.2
        fentre(4)=fentre(4)-0.2
        ecran(1)=fentre(1)
        ecran(2)=fentre(2)
        ecran(3)=fentre(3)
        ecran(4)=fentre(4)
      endif
      echel=savech
      masque(1)=savmsq(1)
      masque(2)=savmsq(2)
      masque(3)=savmsq(3)
      masque(4)=savmsq(4)
      if(echi.eq.0)then
c       echelle constante
        dx=(fentre(2)-fentre(1))/echel
        dy=(fentre(4)-fentre(3))/echel
        cx=(masque(1)+masque(2))/2.
        cy=(masque(3)+masque(4))/2.
        masque(1)=cx-dx/2.
        masque(2)=cx+dx/2.
        masque(3)=cy-dy/2.
        masque(4)=cy+dy/2.
      else
c       echelle variable
c       rendre le masque de memes proportions que la fenetre
        mmx=(masque(1)+masque(2))/2.
        mmy=(masque(3)+masque(4))/2.
        fx =(fentre(2)-fentre(1))/2.
        fy =(fentre(4)-fentre(3))/2.
        mx =(masque(2)-masque(1))/2.
        my =(masque(4)-masque(3))/2.
        if(mx.ne.0.)then
           hx=fx/mx
        else
           hx=fx
        endif
        hy=hx
        if(fy.lt.my*hy)then
         if(my.ne.0.)then
            hy=fy/my
         else
            hy=1.
         endif
         hx=hy
         endif
         if(hx.eq.0..or.hy.eq.0.)then
           hx=1.
           hy=1.
         endif
         masque(1)=mmx-fx/hx
         masque(2)=mmx+fx/hx
         masque(3)=mmy-fy/hy
         masque(4)=mmy+fy/hy
         echel=hx
       endif
       call ligh3(-1,-1,coloec)
       call thick(epais)
       call draw3(0)
       call limits(0)
       call thick(mince)
       call masqu2(masque(1),masque(2),masque(3),masque(4))
       call affich
       optdrw = 0
       call enddev(-idev)
       call device(devic,parout,parstr)
       call devici(devic,parin)
c      init des indices des couleurs
       call inicol
c      init position des menus et des fenetres et de leurs couleurs
       tmplgq = init2(0)
c      restauration des menus actifs
       if(appli.eq.const)then
         acmenu(1)=.true.
         acmenu(4)=.true.
       elseif(appli.eq.apli2)then
         acmenu(1)=.false.
         acmenu(4)=.false.
         acmenu(6)=.true.
         acmenu(mxmenu-4)=.true.
       elseif(appli.eq.apli3)then
         acmenu(1)=.false.
         acmenu(4)=.false.
         acmenu(7)=.true.
         acmenu(mxmenu-3)=.true.
       endif
cx       do 1301 i=1,4
cx         ecran(i)=savecr(i)
cx         fentre(i)=savfnt(i)
cx         masque(i)=savmsq(i)
cx1301   continue
       echel=savech
       call inqfac(ffac)
       if(.not.ffac)then
c          tektro ou device sans effacement selectif
         call clean
       endif
       call clip(.true.)
       call ligh3(-1,-1,coloec)
       call draw3(0)
       call thick(mince)
       call limits(0)
       call afmenu(-1)
c        demarquage de la case softcopy
       call menumk(3,8,unmark)
       if(appli.eq.const)then
c         marquage de la case constuction
          call menumk(3,12,vmark)
       elseif(appli.eq.apli2)then
c        marquage de la case maillage
         call menumk(3,13,vmark)
       elseif(appli.eq.apli3)then
c         marquage de la case ed_mesh
          call menumk(3,14,vmark)
       endif
       call masqu2(masque(1),masque(2),masque(3),masque(4))
       call affich
       call afetat
       call afcalc
c      fenetre et masque d'entree du curseur
       call fentri(ecran(1),ecran(2),ecran(3),ecran(4))
       call masqui(ecran(1),ecran(2),ecran(3),ecran(4))
       return
       end
