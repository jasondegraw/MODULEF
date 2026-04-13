      SUBROUTINE ITRCTK(INSTRU,T1,T2,T3,IT1,IT2,IT3,STRING)
C  ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++F3GE+
C  BUT : DEFINIR LE PERIPHERIQUE GKS-TEKTRO-PLOT10 EN ENTREE
C  ---
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C       G. LE MEUR     LAL     1987
C**********************************************************************
      SAVE
      include  'key_board.ins'
 
      REAL T1( *),T2( *),T3( *)
      INTEGER IT1( *),IT2( *),IT3( *)
      CHARACTER*(*) STRING,STRNG4*4,CAR*1
      character*1 mouse
      INTEGER A,F,I,R,T,C
      INTEGER E,PMAX
      INTEGER COUNT
      REAL V1(2),V2(2),ZERO(2),EPAIS(2)
      INTEGER IZERO(2),IUN(2),ITYPE(2)
      external cursgk
      DATA COUNT/0/,ZERO/0.,0./,IZERO/0,0/,IUN/1,1/
C
C     TOUTES LES COORDONNES RENDUES PAR CETTE SUBROUTINE SONT
C     EN CENTIMETRES
C
      GOTO(1,2,3,4,5,6,7,8,9),INSTRU
c     {interrogation du device}
      if(instru.lt.0)then
c        { impression dans i1= numero d'o
        if(    instru.eq.-1)then
          call wchari(i1,'PLOT 10 GKS V3')
          return
c       { definition des
        elseif(instru.eq.-2.or.instru.eq.-3)then
          return
        endif
      endif
        PRINT*,'ITRCTA: CODOP INCONNU',INSTRU
      RETURN
    1 CONTINUE
C        ------   INITIALISATION DU PERIFERIQUE D'ENTREE   ----------
C        IT1= NUMERO DU PERIPHERIQUE
C        IT2=0 MODE NON BUFFERISE
C        IT2=1 MODE BUFFERISE
      IMPRIM=IINFO('I')
      LECT=IINFO('L')
      IF(IT2(1).GE.0)CALL PERIFK(1,ZERO,ZERO,ZERO,IUN,IZERO,IZERO,
     &    IT2,' ')
c     valeurs des touches pour gks plot10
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
      copy=char(0)
      shell=char(0)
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
    2 CONTINUE
C        ------   GETXY   -------------------------------------------
C        RENVOIE  T1(1)=X,T2(1)=Y
      CALL CURSGK(t1(1),t2(1),carac,mouse,1)
      return
 
    3 CONTINUE
C        ------   GETXYC   ------------------------------------------
C        RENVOIE  T1(1)=X,T2(1)=Y,IT1(1)=IC
      CALL CURSGK(t1(1),t2(1),string(1:1),mouse,1)
      RETURN
 
    4 CONTINUE
C        ------   STROKE (EDITION D'UNE LIGNE BRISEE)   -------------
C        EN ENTREE :
C           IT1(1)= NOMBRE MAXIMUM DE POINTS A RENTRER
C        EN SORTIE :
C           IT2(1)= NOMBRE DE POINTS EFFECTIVEMENT RENTRES
C            T1 = TABLEAU DES X
C            T2 = TABLEAU DES Y
C
C       UTILISATION DE STROKE
C     POUR ENTRER UN POINT:TAPEZ  I
C     POUR ENTRER LE DERNIER POINT QUE VOUS DESIREZ ENTRER:TAPER F
C     POUR ANNULER TOUS LES POINTS ENTRES:TAPEZ R
C     POUR ANNULER LE DERNIER POINT ENTRE:TAPEZ A
C     POUR ENTRER UN POINT ET SAVOIR COMBIEN SONT ENTRE:TAPEZ T
C     POUR ENTRER UN POINT ET CHANGER LE TYPE DE LIGNES TRACES TAPEZ C
C     POUR CHANGER L'EPAISSEUR DES TRAITS TAPEZ  E
C     REMARQUE:AU FUR ET A MESURE QUE LES POINTS SONT ENTRES,ILS SONT JO
C
      call zstrok(t1,t2,t3,it1,it2,cursgk,mouse,1)
      return
 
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
 
       call zgtext(t1,t2,t3,it1,it2,it3,string,cursgk,mouse,1)
      RETURN
 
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
 
       call zgnum(t1,t2,t3,it1,it2,it3,string,cursgk,mouse,1)
      RETURN
 
    7 CONTINUE
C        ------   GETHIT  -------------------------------------------
C      OUT:
C         IT1(1)= NUMERO DU SEGMENT DESIGNE
C         IT1(2)= VALEUR ASSOCIEE AUX COMPOSANTES ELEMENTAIRES DESIGNES
C                     ( VALEUR DONNEE PAR DEBAS(*)  SINON -1 )
      RETURN
 
    8 CONTINUE
C     TAILLE DE LA TABLETTE EN C.M. DANS T1
      T1(1)=0.
      T1(2)=35.75
      T1(3)=0.
      T1(4)=27.238
      return
 
9     continue
c     renvoie dans it1(1) le nombre touches de la souris
c             dans it2(*) les codes entiers de ces touches ou 0 si code
      it1(1)=1
      it2(1)=0
      return
      END
