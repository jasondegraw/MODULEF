       subroutine mkdesi (typele,typpar,typnew)
c----------------------------------------------------------------------
c      but : marquer les case de la designation courant
c      de retourne les types a designer
c      et de changer le menu de designation en cas de changement
c      d'application
c--------------------------------------------------------------------
c     in :
c     typele type de l'element designe (cercle,droite ....) precedent
c     typpar contraint (+proche,centre,milieu,extremite) precedent
c     typnew = nouveau type  si typnew = 0 => init
c
c     out:
c      typele type de l'element designe (cercle,droite ....)
c      typpar contraint (+proche,centre,milieu,extremite)
c---------------------------------------------------------------------
      include 'emc2_commons.ins'
       integer typele,typpar,typnew
c      correspondance entre nu terminal et nucase
       integer casele(p:ptxy),caspar(plupro:milieu)
       logical flagep(p:ptxy,plupro:milieu),ffac
       integer aplold,numnde
       save aplold,numnde,caspar,casele
       integer i,j
c              d_point        =301;
c              d_droite       =302;
c              d_cercle       =303;
c              d_arc          =304;
c              d_segment      =305;
c              nu              306;
c              qlconq         =307;
c              sommet         =308;
c              triangle       =309;
c              arete          =310;
c              sous_dom       =311;
c              d_spline       =312;
c
c              pt_tablette    =313;
c              filexy         =314;
c              pt_xy          =315;
c
       data aplold,numnde/-1,0/
       data flagep/
c--------------   le_plus_proche =351 --------------
     +       15*.true.,
c--------------   extremite      =352 --------------
     +       3*.false.,4*.true.,4*.false.,.true.,3*.false.,
c-------------    centre         =353 --------------
     +       2*.false.,2*.true.,11*.false.,
c------------     milieu         =354 --------------
     +       3*.false.,4*.true.,8*.false. /
       if(aplold.ne.appli.or.typnew.eq.-1) then
        call inqfac(ffac)
c       inite de casele et caspar si changement de numenu
        if(numnde.gt.0) then
           acmenu(numnde)=.false.
           if(ffac) call noirci(fmenu(1,numnde))
        endif
        aplold = appli
        if(appli.eq.const) then
         numnde = 1
        elseif(appli.eq.apli2) then
         numnde = mxmenu - 4
        elseif(appli.eq.apli3) then
         numnde = mxmenu -3
        else
         print *,'MKDESI:  PB SOFT DANS LES MENU DESIGNATION '
     +               ,'DE L''APPLICATION =',appli
         call enddev(devic)
         stop 'FATAL ERREUR'
        endif
        acmenu(numnde)=.true.
        if(ffac) then
         call noirci(fmenu(1,numnde))
         call afmenu(numnde)
         call noirci(fentre)
        else
c        tektro ou device sans effacement selectif
         call clean
c        affichage des menus et des differents cadres
         call afmenu(0)
c        affichage de la zone reservee
         call afcalc
        endif
        call affich
        call afetat
        do 10 i=p,ptxy
          casele(i) = 0
10      continue
        do 20 i=plupro,milieu
          caspar(i) = 0
20      continue
        do 30 i=1,tmxm
          if(flcase(i,numnde)) then
            j = vcase(i,numnde)
            if(j.ge.p.and.j.le.ptxy) then
              casele(j)=i
            elseif(j.ge.plupro.and.j.le.milieu) then
              caspar(j)=i
            endif
          endif
30      continue
c       on unmark toute les cases et on mark quelconque et +_proche
        goto 100
       endif
       if(typnew.le.0) return
       if(typnew.ge.p.and.typnew.le.ptxy) then
         if(casele(typnew).ne.0) then
           if(typnew.ne.typele) then
             call menumk(numnde,casele(typele),unmark)
             typele = typnew
             call menumk(numnde,casele(typele),vmark)
           endif
           if(.not.flagep(typele,typpar)) then
             call menumk(numnde,caspar(typpar),unmark)
             typpar = plupro
             call menumk(numnde,caspar(typpar),vmark)
           endif
           return
         endif
       elseif(typnew.ge.plupro.and.typnew.le.milieu) then
         if(caspar(typnew).ne.0) then
           if(typnew.ne.typpar) then
             call menumk(numnde,caspar(typpar),unmark)
             typpar = typnew
             call menumk(numnde,caspar(typpar),vmark)
           endif
           if(.not.flagep(typele,typpar)) then
             call menumk(numnde,casele(typele),unmark)
             typele = qlconq
             call menumk(numnde,casele(typele),vmark)
           endif
           return
         endif
       endif
       print *,' MKDESI : BIZARRE CASE INCONNUE ',typnew
     +        ,' ON MET EN + PROCHE QUELCONQUE',numnde
100    continue
       do 40 i=1,tmxm
          if(flcase(i,numnde)) then
           call menumk(numnde,i,unmark)
          endif
40     continue
       typele = qlconq
       typpar = plupro
       call menumk(numnde,caspar(typpar),vmark)
       call menumk(numnde,casele(typele),vmark)
       end
