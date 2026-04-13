      subroutine itrct6(instru, t1, t2, t3, it1, it2, it3, chaine)
c***********************************************************************
c****    but:        driver suncore en entree
c****    ----
c***********************************************************************
c        a.golgolab  inria fevrier 1989
c***********************************************************************
      include 'key_board.ins'
      include '/usr/include/f77/usercore77.h'
      save
      integer arraysize
      parameter (arraysize=100)
      integer vsurf
      common /sunsurf/ vsurf(vwsurfsize), xysun(16)
      character*(*) chaine
      character*1 car
      integer       instru, it1(*), it2(*), it3(*)
      real          t1(*), t2(*), t3(*)
c     character*80 str,str2*2
c
c     character buffer*80
c     integer   time, butnumber, i, length
c     real      x, y
c                                   { defini les 3 caracteres rendus  pa
      character*1 mouse(3)
      external core_getxyc
c
c      data time / 1000000000 /
c
      go to (1, 2, 3, 4, 5, 6, 7, 8, 9), instru
c                                {interrogation du device}
      if(instru.lt.0)then
c                                       { impression dans i1= numero d'o
        if(    instru.eq.-1)then
          call wchari(i1,'SUNCORE         (entrees possibles)')
          return
c                                                       { definition des
        elseif(instru.eq.-2.or.instru.eq.-3)then
          mouse(1)=char(251)
          mouse(2)=char(252)
          mouse(3)=char(253)
          it2(1)=ichar(mouse(1))
          it2(2)=ichar(mouse(2))
          it2(3)=ichar(mouse(3))
c                                      { definition des parametre d'appe
          if(instru.eq.-2)then
          call rchars('  caractere rendu par le  boutons 1 de la souris'
     +           ,mouse(1),l)
            it2(1)=ichar(mouse(1))
          call rchars('  caractere rendu par le  boutons 2 de la souris'
     +           ,mouse(2),l)
            it2(2)=ichar(mouse(2))
          call rchars('  caractere rendu par le  boutons 3 de la souris'
     +           ,mouse(3),l)
            it2(3)=ichar(mouse(3))
            return
          elseif(instru.eq.-3)then
            return
          endif
        endif
      endif
      write(6,*)'**  erreur itrct6: code inconnu  **',instru
      return
c
1     continue
c
c     initialisation du logiciel suncore
c     ----------------------------------
c     === deja initialise dans perif6 ===
      messagestroke = 0
      mouse(1)=char(it2(1))
      mouse(2)=char(it2(2))
      mouse(3)=char(it2(3))
c     valeurs des touches pour sun    ????
      bs=char(8)
      back_space=char(8)
      char_del=char(8)
      lf=char(10)
      cr=char(13)
      return=char(10)
      del=char(21)
      line_del=char(127)
      mark=char(129)
      marg_left=char(132)
      cmd=char(133)
      marg_right=char(134)
      pad_left=char(135)
      curs_down=char(136)
      pad_right=char(137)
      curs_left=char(138)
      next_window=char(139)
      curs_right=char(140)
      pad_up=char(141)
      curs_up=char(142)
      pad_down=char(143)
      pop=char(144)
      again=char(145)
      exit=char(148)
      funct1=char(192)
      funct2=char(193)
      funct3=char(194)
      funct4=char(195)
      funct5=char(196)
      funct6=char(197)
      funct7=char(198)
      funct8=char(199)
      funct9=char(200)
      shell=char(205)
      copy=char(232)
      tpast=char(233)
      grow=char(234)
      hold=char(235)
      cut=char(236)
      undo=char(237)
      move=char(238)
      help=char(239)
      redraw=char(254)
      resize=char(255)
      return
c
2     continue
c
c     entree d'une position (getxy)
c     -----------------------------
      call core_getxyc(t1(1),t2(1),car,mouse,3)
      return
c
3     continue
c
c     entree d'une position et saisie d'un caractere (getxyc)
c     -------------------------------------------------------
      call core_getxyc(t1(1),t2(1),chaine(1:1),mouse,3)
      return
c
4     continue
c
c     entree d'une ligne brisee (stroke)
c     ----------------------------------
      call zstrok(t1,t2,t3,it1,it2,core_getxyc,mouse,3)
      return
c
5     continue
c
c     entree d'un texte (getext)
c     --------------------------
c     en entree
c       t1(1)=x de debut du texte a imprimer en c.m.
c       t2(1)=y de debut du texte a imprimer en c.m.
c       chaine(1:it1(1)) = texte non editable a imprimer
c       it1(1)=nombre de caracteres du texte non editable a imprimer
c       it2(1)=nombre de caracteres maxi a entrer
c       it3(1)=nombre de caracteres du texte editable initial
c       chaine(it1(1)+1:it1(1)+it3(1))=texte editable initial
c     en sortie
c       t3(1),t3(2)=x,y de la fin du texte entre
c       it3(1)=nombre de caracteres entres
c       chaine(it1(1)+1:it1(1)+it3(1))=texte entre
 
       call zgtext(t1,t2,t3,it1,it2,it3,chaine,core_getxyc,mouse,3)
      return
c
6     continue
c
c     entree d'un nombre (getnum)
c     ---------------------------
c     en entree
c       t1(1)=x de debut du texte a imprimer en c.m.
c       t2(1)=y de debut du texte a imprimer en c.m.
c       chaine(1:it1(1)) = texte a imprimer
c       it1(1)=nombre de caracteres du texte a imprimer
c       it2(1)=type du nombre a entrer ( 0 entier, 1 reel, 2 booleen)
c       it2(2)= contrainte
c                 0=pas de contrainte
c                 1 contraintes min et max sur les nombres
c                    les contraintes se trouvent dans:
c                   it3(1)=min, it3(2)=max pour entiers
c                   t3(1) =min, t3(2) =max pour les reels
c
c     en sortie
c       suivant le type:
c       it3(3)= nombre entier ou booleen (0=true, 1=false)
c        t3(3)= nombre reel
c       si l'utilisateur tape (rc) on ne modifie pas les variables en
c       out
 
      call zgnum(t1,t2,t3,it1,it2,it3,chaine,core_getxyc,mouse,3)
      return
 
 
7     continue
c
c     entree d'une identification (pick-id)
c     -------------------------------------
c      call setecho(pick, 1, true)
c      call awaitpick(time, 1, segname, pickid)
c      if(segname .ne. 0) then
c         it1(1) = segname
c         it1(2) = pickid
c      else
c         it1(1) = -1
c         it2(2) = -1
c      end if
c      call setecho(pick, 1, false)
      return
c
8     continue
c
c     dimension de la surface d'entree
c     --------------------------------
      t1(1) = 0.
      t1(2) = xysun(9)
      t1(3) = 0.
      t1(4) = xysun(10)
      return
c
9     continue
c     renvoie dans it1(1) le nombre touches de la souris
c             dans it2(*) les codes entiers de ces touches ou 0 si code
      it1(1)=3
      do 99 i=1,it1(1)
        it2(i)=ichar(mouse(i))
99    continue
      end
