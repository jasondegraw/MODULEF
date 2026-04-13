C            PLOT 10 EN ENTREE
      SUBROUTINE ITRCTA(INSTRU,T1,T2,T3,IT1,IT2,IT3,STRING)
C  ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++F3GE+
C  BUT : DEFINIR LE PERIFERIQUE TEKTRONIX PLOT10 EN ENTREE
C  ---
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
      SAVE
      include  'key_board.ins'
 
      REAL T1( *),T2( *),T3( *)
      INTEGER IT1( *),IT2( *),IT3( *),instru
      CHARACTER*(*) STRING,STRNG4*4,CAR*1,icur*1
      CHARACTER*250 BUF
      INTEGER nbres,ix1,iy1,ix,iy
      INTEGER E,MAXI
      INTEGER COUNT,i
      REAL V1(2),V2(2),ZERO(2),EPAIS(2),POS(2),coefs,x,y
      real rr,vv,bb,x1,y1
      INTEGER IZERO(2),IUN(2),ITYPE
      integer imprim
      real pixel,cm,pixelh
c       pixel = taille de l'ecran en pixels  (hauteur)
      parameter(pixelh=3119.)
c       pixel = taille de l'ecran en pixels  (largeure)
      parameter(pixel=4096.)
c       cm = taille de l'ecran en centimetres  (largeure)
      parameter(cm=35.75)
      DATA COUNT/0/,ZERO/0.,0./,IZERO/0,0/,IUN/1,1/
C
C     TOUTES LES COORDONNES RENDUES PAR CETTE SUBROUTINE SONT
C     EN CENTIMETRES
C
      GOTO(1,2,3,4,5,6,7,8,9),INSTRU
c                                {interrogation du device}
      if(instru.lt.0)then
c                                       { impression dans i1= numero d'o
        if(    instru.eq.-1)then
          call wchari(i1,'TEKTRONIX PLOT 10')
          return
c                                                       { definition des
        elseif(instru.eq.-2.or.instru.eq.-3)then
          return
        endif
      endif
      call wchari(INSTRU,'ITRCTA: CODOP INCONNU')
      RETURN
    1 CONTINUE
C     INIT DU PERIF D'ENTREE
C     IT1= NUMERO DU PERIPHERIQUE
      IMPRIM=IINFO('I')
      LECT=IINFO('L')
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
      WRITE(IMPRIM,*)'INITIALISATION DE ITRCTA TEKTRONIX AVEC PLOT10'
      CALL PERIFA(1,ZERO,ZERO,ZERO,IUN,IZERO,IZERO,IT2,' ')
      COEF=CM/PIXEL
      RETURN
    2 CONTINUE
C     GETXY
C     RENVOIE  T1(1)=X,T2(1)=Y
      CALL DCURSR(ICUR,IX,IY)
      GOTO 301
    3 CONTINUE
C     GETXYC
C     RENVOIE  T1(1)=X,T2(1)=Y,STRING(1:1) CARACTERE ENTRE
      CALL DCURSR(ICUR,IX,IY)
      WRITE (STRNG4,'(A4)') ICUR
      STRING(1:1)=STRNG4(4:4)
  301 CONTINUE
      X=IX
      Y=IY
      X=X*COEFS
      Y=Y*COEFS
      T1(1)=X
      T2(1)=Y
      RETURN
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
C     POUR FINIR:TAPER F
C     POUR ANNULER TOUS LES POINTS ENTRES:TAPEZ R
C     POUR ANNULER LE DERNIER POINT ENTRE:TAPEZ A
C     POUR SAVOIR COMBIEN DE POINTS SONT ENTRES:TAPEZ T
C     POUR CHANGER LE TYPE DES LIGNES TRACEES TAPEZ C
C     POUR CHANGER L'EPAISSEUR DES TRAITS TAPEZ  E
C     REMARQUE:AU FUR ET A MESURE QUE LES POINTS SONT ENTRES,ILS SONT JO
C
C
      EPAIS(1)=0.2
      MAXI=IT1(1)
      IF(COUNT.EQ.0)THEN
      WRITE (IMPRIM,*)'POUR SAVOIR COMBIEN DE POINTS SONT ENTRE TAPEZ T'
      WRITE (IMPRIM,*)'POUR CHANGER LE TYPE DES LIGNES TAPEZ C'
      WRITE (IMPRIM,*)'POUR CHANGER L''EPAISSEUR DU TRAIT TAPEZ E'
      WRITE (IMPRIM,*)'POUR ANNULER LE DERNIER POINT ENTRE TAPEZ A'
      WRITE (IMPRIM,*)'POUR FINIR TAPEZ F'
      WRITE (IMPRIM,*)'POUR ANNULER TOUS LES POINTS ENTRES TAPEZ R'
      WRITE (IMPRIM,*)'TOUT AUTRE CHOSE ENTRERA UN POINT'
      COUNT=COUNT+1
      ENDIF
      WRITE (IMPRIM,*)'LE NOMBRE DE POINTS MAXIMUM A ENTRER EST :'
     +      ,MAXI
      IF(IT1(2).NE.0)THEN
        WRITE(IMPRIM,*)'CONTRAINTE: DEUX POINTS SUCCESSIFS'
     $                ,' DE LA COURBE ENTREE'
        WRITE(IMPRIM,*)' DOIVENT ETRE SEPARES AU MIN PAR',T3(1)
     $        ,' C.M. ET AU MAX PAR',T3(2),' C.M.'
      ENDIF
      ITYPE=0
      NBRES=0
      IT2(1)=0
1001  CONTINUE
      CALL DCURSR(ICUR,IX1,IY1)
      WRITE (STRNG4,'(A4)') ICUR
      CAR=STRNG4(4:4)
      X1=IX1
      Y1=IY1
      X1=X1*COEFS
      Y1=Y1*COEFS
      IF(CAR.EQ.'a'.OR.CAR.EQ.'A')THEN
        WRITE(IMPRIM,*)'ON ANNULE LE DERNIER POINT'
        IF(NBRES.EQ.0)GOTO 1001
        CALL INQCOL(RR,VV,BB)
        CALL LIGH3(-1,-1,0)
        IF(NBRES.GE.2)THEN
          CALL LINSRN(T1(NBRES-1),T2(NBRES-1),T1(NBRES),T2(NBRES))
        ELSE
          CALL TXTSRN('+',1,T1(NBRES),T2(NBRES))
        ENDIF
        CALL SETCOL(RR,VV,BB)
        NBRES=MAX(NBRES-1,0)
        GOTO 1001
      ELSEIF(CAR.EQ.'r'.OR.CAR.EQ.'R')THEN
        WRITE(IMPRIM,*)'ON RECOMMENCE TOUT'
        CALL INQCOL(RR,VV,BB)
        CALL LIGH3(-1,-1,0)
        DO 41 I=1,NBRES
          IF(I.GE.2)THEN
            CALL LINSRN(T1(I-1),T2(I-1),T1(I),T2(I))
          ELSE
            CALL TXTSRN('+',1,T1(I),T2(I))
          ENDIF
41      CONTINUE
        CALL SETCOL(RR,VV,BB)
        NBRES=0
        GOTO 1001
      ELSEIF(CAR.EQ.'f'.OR.CAR.EQ.'F')THEN
        IT2(1)=NBRES
        RETURN
      ELSEIF(CAR.EQ.'t'.OR.CAR.EQ.'T')THEN
        WRITE(IMPRIM,*)'NOMBRE DE POINTS ENTRER ',NBRES
        GOTO 1001
      ELSEIF(CAR.EQ.'c'.OR.CAR.EQ.'C')THEN
C       CHANGEMENT DE TYPE DE TRACE
49      CONTINUE
        WRITE(IMPRIM,*)'ENTREZ LE NOUVEAU TYPE DE TRACE'
        READ(*,*,ERR=49)ITYPE
        CALL DRAW3(ITYPE)
        GOTO 1001
      ELSEIF(CAR.EQ.'e'.OR.CAR.EQ.'E')THEN
48      CONTINUE
        WRITE(IMPRIM,*)'ENTREZ LA NOUVELLE EPAISSEUR EN  MM.'
        READ(*,*,ERR=48)EPAIS
        CALL THICK(EPAIS)
        GOTO 1001
      ELSE
C       ENTREE D'UN POINT
        IF(IT1(2).NE.0)THEN
C         CONTRAINTES
          IF(NBRES.GE.1)THEN
            IF(    (T1(NBRES)-X1)**2+(T2(NBRES)-Y1)**2 .LT. T3(1)**2
     $         .OR.(T1(NBRES)-X1)**2+(T2(NBRES)-Y1)**2 .GT. T3(2)**2
     $        )THEN
C             REJET
              GOTO 1001
            ENDIF
          ENDIF
        ENDIF
        NBRES=NBRES+1
        T1(NBRES)=X1
        T2(NBRES)=Y1
        IF(NBRES.GE.2)THEN
          CALL LINSRN(T1(NBRES-1),T2(NBRES-1),T1(NBRES),T2(NBRES))
        ELSE
          CALL TXTSRN('+',1,T1(NBRES),T2(NBRES))
        ENDIF
        IF(NBRES.GE.MAXI)THEN
          IT2(1)=NBRES
          RETURN
        ELSE
          GOTO 1001
        ENDIF
      ENDIF
 
5     CONTINUE
C      WRITE(IMPRIM,*)'ITRCT1:GETEXT'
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
 
      POS(1)=T1(1)
      POS(2)=T2(1)
      CALL PERIFA(5,POS,T3,ZERO,IT1(1),IZERO,IZERO,IT3,STRING(1:IT1(1)))
      STRING(IT1(1)+1:IT1(1)+1)=CR
      READ(*,'(A)')STRING(IT1(1)+1:IT1(1)+IT2(1))
      IT3(1)=0
      I=IT1(1)+IT2(1)
555   CONTINUE
      IF(STRING(I:I).EQ.cr.AND.I.GT.IT1(1))THEN
        I=I-1
        GOTO 555
      ENDIF
      IT3(1)=I-IT1(1)
      T3(1)=T1(1)+IT3(1)*(35.75/132.)
      T3(2)=T1(1)+IT3(1)*(35.75/132.)
      RETURN
 
6     CONTINUE
C      WRITE(IMPRIM,*)'ITRCT1:GETNUM'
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
      POS(1)=T1(1)
      POS(2)=T2(1)
      CALL PERIFA(5,POS,T3,ZERO,IT1(1),IZERO,IZERO,IT3,STRING(1:IT1(1)))
      BUF(1:)=cr
      READ(*,'(A)')BUF
      I=LEN(BUF)
666   CONTINUE
      IF(BUF(I:I).EQ.cr)THEN
        I=I-1
        GOTO 666
      ENDIF
      IF(IT2(1).EQ.0)THEN
C       ENTIER
        READ(BUF,'(I6)',ERR=66)IT3(3)
        IF(IT2(2).EQ.0)THEN
C         PAS DE CONTRAINTES
        ELSE
C         CONTRAINTES
          IF(IT3(3).LT.IT3(1).OR.IT3(3).GT.IT3(2))THEN
            WRITE(IMPRIM,*)'GETNUM NOMBRE HORS DES LIMITES'
     +            ,' (MIN=',IT3(1),' MAX=',IT3(2),'), RECOMMENCEZ!'
            GOTO 6
          ENDIF
        ENDIF
      ELSEIF(IT2(1).EQ.1)THEN
C       REAL
        READ(BUF,'(G13.6)',ERR=66)T3(3)
        IF(IT2(2).EQ.0)THEN
C         PAS DE CONTRAINTES
        ELSE
C         CONTRAINTES
          IF(T3(3).LT.T3(1).OR.T3(3).GT.T3(2))THEN
            WRITE(IMPRIM,*)'GETNUM NOMBRE HORS DES LIMITES'
     +            ,' (MIN=',T3(1),' MAX=',T3(2),'), RECOMMENCEZ!'
            GOTO 6
          ENDIF
        ENDIF
      ELSEIF(IT2(1).EQ.2)THEN
C       BOOL
        IF(    BUF(1:1).EQ.'Y'
     +     .OR.BUF(1:1).EQ.'y'
     +     .OR.BUF(1:1).EQ.'O'
     +     .OR.BUF(1:1).EQ.'o'
     +     .OR.BUF(1:1).EQ.'0'
     +     .OR.BUF(1:1).EQ.'T'
     +     .OR.BUF(1:1).EQ.'t'
     +     .OR.BUF(1:2).EQ.'.T'
     +     .OR.BUF(1:2).EQ.'.t'
     +     .OR.BUF(1:3).EQ.'.T.'
     +     .OR.BUF(1:3).EQ.'.t.'
     +  )THEN
          IT3(3)=0
        ELSE
          IT3(3)=1
        ENDIF
      ENDIF
      RETURN
66    CONTINUE
      WRITE(IMPRIM,*)'ERREUR DE LECTURE INTERNE: RECOMMENCEZ!'
      GOTO 6
 
7     CONTINUE
C     GETHIT
C      OUT:
C         IT1(1)= NUMERO DU SEGMENT DESIGNE
C         IT1(2)= VALEUR ASSOCIEE AUX COMPOSANTES ELEMENTAIRES DESIGNES
C                     ( VALEUR DONNEE PAR DEBAS(*)  SINON -1 )
        WRITE(IMPRIM,*)'GETHIT DE ITRCTA (TEKTRONIX) NON IMPLEMENTE!'
        IT1(1)=-1
        IT1(2)=-1
      RETURN
 
    8 CONTINUE
C     TAILLE DE LA TABLETTE EN C.M. DANS T1
      T1(1)=0.
      T1(2)=cm
      T1(3)=0.
      T1(4)=T1(2)*pixelh/pixel
      RETURN
 
9     continue
c     renvoie dans it1(1) le nombre touches de la souris
c             dans it2(*) les codes entiers de ces touches ou 0 si code
      it1(1)=0
      it2(1)=0
      return
      END
