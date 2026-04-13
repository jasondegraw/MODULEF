      SUBROUTINE ITRCTQ(INSTRU,T1,T2,T3,IT1,IT2,IT3,STRING)
C *********************************************************
C BUT : DEFINIR LE PERIPHERIQUE GKS-GRAL EN ENTREE
C ---
C +++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C PROGRAMMEUR F.TOUZE LAL AVRIL 1989
C *********************************************************
C TOUTES LES COORDONNES RENDUES PAR CETTE SUBROUTINE SONT
C EN CENTIMETRES.
      SAVE
      include  'key_board.ins'
 
      REAL T1( *),T2( *),T3( *)
      INTEGER IT1( *),IT2( *),IT3( *)
      CHARACTER*(*) STRING,STRNG4*4,CAR*1,mouse*1
      INTEGER A,F,I,R,T,C
      INTEGER E,PMAX
      INTEGER COUNT
      REAL V1(2),V2(2),ZERO(2),EPAIS(2)
      INTEGER IZERO(2),IUN(2),ITYPE(2)
      external sgral
      DATA COUNT/0/,ZERO/0.,0./,IZERO/0,0/,IUN/1,1/
C
      GOTO(1,2,3,4,5,6,7,8,9),INSTRU
c                                {interrogation du device}
      if(instru.lt.0)then
c                                       { impression dans i1= numero d'o
        if(    instru.eq.-1)then
          call wchari(i1,'GKSGRAL')
          return
c                                                       { definition des
        elseif(instru.eq.-2.or.instru.eq.-3)then
          return
        endif
      endif
      IMPRIM=IINFO('I')
      LECT=IINFO('L')
      WRITE(IMPRIM,*) 'ITRCTQ: INSTRUCTION ',INSTRU,' INCONNUE'
      RETURN
C
    1 CONTINUE
C   ---------- INITIALISATION DU PERIFERIQUE D'ENTREE ----------------
C              IT1= NUMERO DU PERIPHERIQUE
C              IT2=0 MODE NON BUFFERISE
C              IT2=1 MODE BUFFERISE
C
      IMPRIM=IINFO('I')
      LECT=IINFO('L')
c     valeurs des touches pour gks_gral
      bs=char(8)
      cr=char(13)
      del=char(127)
      mark=char(0)
      line_del=char(0)
      char_del=char(0)
      marg_left=char(0)
      cmd=char(0)
      marg_right=char(0)
      pad_left=char(0)
      curs_down=char(0)
      pad_right=char(0)
      curs_left=char(0)
      next_window=char(0)
      curs_right=char(0)
      pad_up=char(0)
      curs_up=char(0)
      pad_down=char(0)
      pop=char(0)
      again=char(0)
      exit=char(0)
      back_space=char(8)
      return=char(13)
      shell=char(0)
      copy=char(0)
      tpast=char(0)
      grow=char(0)
      move=char(0)
      hold=char(0)
      cut=char(0)
      undo=char(0)
      help=char(0)
      redraw=char(254)
      resize=char(255)
      RETURN
C
    2 CONTINUE
C   ---------- ENTREE D'UNE POSITION ---------------------------------
C              RENVOIE  T1(1)=X EN CM.
C                       T2(1)=Y EN CM.
C
      CALL SGRAL(t1(1),t2(1),carac,mouse,1)
      return
C
    3 CONTINUE
C   ---------- ENTREE D'UNE POSITION ET SAISIE D'UN CARACTERE --------
C              RENVOIE  T1(1)=X
C                       T2(1)=Y
C                       STRING(1:1)=LE CARACTERE SAISI
C
      CALL SGRAL(t1(1),t2(1),string(1:1),mouse,1)
      RETURN
C
    4 CONTINUE
C   ---------- EDITION D'UNE LIGNE BRISEE ----------------------------
C
c     en entree
c        it1(1)= nombre maximum de points a rentrer
c        it1(2)= contrainte
c           it1(2)=0  pas de contraintes
c           it1(2)=1 deux points successifs de la courbe entree sont
c                    separes au min par t3(1) c.m. et au max par t3(2)
c       c.m.
c     en sortie
c     it2(1)= nombre de points effectivement rentres
c        t1 = tableau des x en c.m.
c        t2 = tableau des y en c.m.
c
      call zstrok(t1,t2,t3,it1,it2,sgral,mouse,1)
      RETURN
C
    5 CONTINUE
c      print*,'itrct5:getext'
c     en entree
c       t1(1)=x de debut du texte a imprimer en c.m.
c       t2(1)=y de debut du texte a imprimer en c.m.
c       string(1:it1(1)) = texte non editable a imprimer
c       it1(1)=nombre de caracteres du texte non editable a imprimer
c       it2(1)=nombre de caracteres maxi a entrer
c       it3(1)=nombre de caracteres du texte editable initial
c       string(it1(1)+1:it1(1)+it3(1))=texte editable initial
c     en sortie
c       t3(1),t3(2)=x,y de la fin du texte entre
c       it3(1)=nombre de caracteres entres
c       string(it1(1)+1:it1(1)+it3(1))=texte entre
 
       call zgtext(t1,t2,t3,it1,it2,it3,string,sgral,mouse,1)
 
      RETURN
C
    6 CONTINUE
c      print*,'itrct5:getnum'
c     en entree
c       t1(1)=x de debut du texte a imprimer en c.m.
c       t2(1)=y de debut du texte a imprimer en c.m.
c       string(1:it1(1)) = texte a imprimer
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
 
       call zgnum(t1,t2,t3,it1,it2,it3,string,sgral,mouse,1)
      RETURN
C
    7 CONTINUE
C   ---------- ENTREE D'UNE IDENTIFICATION ---------------------------
C              EN SORTIE :
C                IT1(1)= NUMERO DU SEGMENT DESIGNE
C                IT1(2)= VALEUR ASSOCIEE AUX COMPOSANTES ELEMENTAIRES
C                DESIGNEES ( VALEUR DONNEE PAR DEBAS(*)  SINON -1 )
C
      WRITE(IMPRIM,*) 'ITRCTL:INSTRU=7'
      RETURN
C
    8 CONTINUE
C   ---------- TAILLE DE L'ECRAN EN CM. ------------------------------
C
      CALL GQWKC(1,IERR,KCONID,KTYP)
      CALL GQDSP(KTYP,KERR,KUNIT,RX,RY,LX,LY)
      T1(1)=0.
      T1(2)=RX*100.
      T1(3)=0.
      T1(4)=RY*100.
      RETURN
 
9     continue
c     renvoie dans it1(1) le nombre touches de la souris
c             dans it2(*) les codes entiers de ces touches ou 0 si code
      it1(1)=1
      it2(1)=0
      return
      END
