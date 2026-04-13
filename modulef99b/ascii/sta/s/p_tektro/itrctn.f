      SUBROUTINE ITRCTN(INSTRU,T1,T2,T3,IT1,IT2,IT3,STRING)
C      TEKTRONIX 4105 EN ENTREE
C
      SAVE
      include  'key_board.ins'
 
      CHARACTER*(*)STRING
      REAL T1(*),T2(*),T3(*)
      INTEGER IT1(*),IT2(*),IT3(*)
C
      INTEGER TYPE(2),NBRES,IX1,IY1,COUNT,PMAX,INSTRU,IX,IY,IZERO(2)
      INTEGER IUN(2)
      CHARACTER*1 IC,mouse
      REAL V1(2),V2(2),COEF,EPAIS(2),X,Y,X1,Y1
      REAL POS(2),ZERO(2)
      CHARACTER*256 BUF
      REAL PIXEL,CM,CMH
C       PIXEL = TAILLE DE L'ECRAN EN PIXELS   (LARGEURE)
      PARAMETER(PIXEL=4096.)
C       CM = TAILLE DE L'ECRAN EN CENTIMETRES   (LARGEURE)
      PARAMETER(CM=35.)
C       CMH = TAILLE DE L'ECRAN EN CENTIMETRES   (HAUTEURE)
      PARAMETER(CM=24.)
      DATA ZERO/0.,0./,IZERO/0,0/,IUN/1,1/
C
C  TOUTES LES COORDONNES RENDUES PAR CETTE SUBROUTINE SONT
C  EN CENTIMETRES
C
      GOTO(1,2,3,4,5,6,7,8,9),INSTRU
c                                {interrogation du device}
      if(instru.lt.0)then
c                                       { impression dans i1= numero d'o
        if(    instru.eq.-1)then
          call wchari(i1,'TEKTRONIX 4105')
          return
c                                                       { definition des
        elseif(instru.eq.-2.or.instru.eq.-3)then
          return
        endif
      endif
      PRINT*,'ITRCTE: CODOP INCONNU',INSTRU
      RETURN
    1 CONTINUE
C     INIT DU PERIF D'ENTREE
C     IT1= NUMERO DU PERIPHERIQUE
      PRINT*,'INITIALISATION DE ITRCTE TEKTRONIX 4105'
      CALL PERIFN(1,ZERO,ZERO,ZERO,IUN,IZERO,IZERO,IT2,' ')
      COEF=CMH/PIXEL
c     valeurs des touches pour tektronix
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
C     GETXY
C     RENVOIE  T1(1)=X C.M. , T2(1)=Y C.M.
      call gxytk4(t1(1),t2(1),ic,mouse,1)
      return
C
    3 CONTINUE
C     GETXYC
C     RENVOIE  T1(1)=X C.M. , T2(1)=Y C.M. , STRING = LE CARACTERE ENTRE
C     AVEC X,Y
      call gxytk4(t1(1),t2(1),string(1:1),mouse,1)
      RETURN
C
    4 CONTINUE
C     STROKE (EDITION D'UNE LIGNE BRISEE)
C     EN ENTREE
C        IT1(1)= NOMBRE MAXIMUM DE POINTS A RENTRER
C        IT1(2)= CONTRAINTE
C           IT1(2)=0  PAS DE CONTRAINTES
C           IT1(2)=1 DEUX POINTS SUCCESSIFS DE LA COURBE ENTREE SONT
C                    SEPARES AU MIN PAR T3(1) C.M. ET AU MAX PAR T3(2) C
C     EN SORTIE
C     IT2(1)= NOMBRE DE POINTS EFFECTIVEMENT RENTRES
C        T1 = TABLEAU DES X EN C.M.
C        T2 = TABLEAU DES Y EN C.M.
C
C     UTILISATION DE STROKE
C     POUR ENTRER UN POINT:TAPEZ  I
C     POUR ENTRER LE DERNIER POINT QUE VOUS DESIREZ ENTRER:TAPER F
C     POUR ANNULER TOUS LES POINTS ENTRES:TAPEZ R
C     POUR ANNULER LE DERNIER POINT ENTRE:TAPEZ A
C     POUR ENTRER UN POINT ET SAVOIR COMBIEN SONT ENTRE:TAPEZ T
C     POUR ENTRER UN POINT ET CHANGER LE TYPE DE LIGNES TRACES TAPEZ C
C     POUR CHANGER L'EPAISSEUR DES TRAITS TAPEZ  E
C     REMARQUE:AU FUR ET A MESURE QUE LES POINTS SONT ENTRES,ILS SONT JO
C
C
      call zstrok(t1,t2,t3,it1,it2,gxytk4,mouse,1)
      return
 
    5 CONTINUE
C      PRINT*,'ITRCTE:GETEXT'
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
 
       call zgtext(t1,t2,t3,it1,it2,it3,string,gxytk4,mouse,1)
      RETURN
 
    6 CONTINUE
C      PRINT*,'ITRCTE:GETNUM'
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
 
       call zgtext(t1,t2,t3,it1,it2,it3,string,gxytk4,mouse,1)
      RETURN
 
    7 CONTINUE
C     GETHIT
C      OUT:
C         IT1(1)= NUMERO DU SEGMENT DESIGNE
C         IT1(2)= VALEUR ASSOCIEE AUX COMPOSANTES ELEMENTAIRES DESIGNES
C                     ( VALEUR DONNEE PAR DEBAS(*)  SINON -1 )
        PRINT*,'GETNUM DE ITRCTE (TEKTRONIX 4105) NON IMPLEMENTE!'
        IT1(1)=-1
        IT1(2)=-1
      RETURN
C
    8 CONTINUE
C     OUT : TAILLE DE LA TABLETTE  EN C.M. DANS T1
      T1(1)=0.
      T1(2)=CM
      T1(3)=0.
      T1(4)=CMH
      return
 
9     continue
c     renvoie dans it1(1) le nombre touches de la souris
c             dans it2(*) les codes entiers de ces touches ou 0 si code
      it1(1)=1
      it2(1)=0
      return
      END
