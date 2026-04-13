      SUBROUTINE PERPHG(ICODOP,V1,V2,V3,I1,I2,I3,ICH,STRING)
      INTEGER     ICH(*),ICODOP,I1,I2,I3
      REAL        V1(*),V2(*),V3(*)
      CHARACTER*(*) STRING
C       PHIGS EN SORTIE
C       LABORATOIR DE PRODUCTIQUE ET DE ROBOTIQUE
C          M. RIO   CENTRE DE GENIE INDUSTRIEL
C                       GUIDEL-PLAGES
C                       TEL. 97059411
C
c      include '/sys/ins/base.ins.ftn'
c      include '/sys/ins/pad.ins.ftn'
 
c     pour APOLLO
      include '/sys/ins/phigs.ins.ftn'
cy      include '/usr/include/phigs/phigs77.h'
c     pour IBM6000
c      include '/usr/include/phigs.fortran'
 
      save
C
      INTEGER     MAXX
      PARAMETER  (MAXX=500)
      REAL        VT1(10),VT2(10)
      REAL        X(MAXX),Y(MAXX)
      INTEGER     WKID, CONID,WTYPE,ERRFIL,TNR1,ERRIND
      REAL        X_SIZE, Y_SIZE
      INTEGER     IXS, IYS
      REAL        PJVPLM(4), VWWNLM(4),IDENT(3,3),VWMPMT(3,3)
      INTEGER     TYPE,COLOR,NPLANES,NBCOLO,ICOLA,NPCI
      REAL        EPAIS ,HEIGHT, ICC(6)
      REAL        IR, IV, IB
      INTEGER     I, J, INDEX, ICOLOR, NCOL, ERRFILL, STARTELEM, FIN
      INTEGER     MPLBTE,MPMBTE,MTXBTE,MINBTE,MEDBTE,MPA, VWTBI,STAT
      INTEGER     K
      REAL        XX, YY, COEF ,CB,CG,CR,AX,AY
      LOGICAL     FAC
      PARAMETER  (ERRFILL = 5)
C
      DATA IDENT(1,1) , IDENT(1,2) , IDENT(1,3) /1. , 0. , 0./
      DATA IDENT(2,1) , IDENT(2,2) , IDENT(2,3) /0. , 1. , 0./
      DATA IDENT(3,1) , IDENT(3,2) , IDENT(3,3) /0. , 0. , 1./
      DATA WKID/1/, WTYPE/4/
 
      GOTO(1,2,3,4,5,6,7,8,9,10,11,12,13,14,15,16,17,18,19,20,21,22,
     +     23,24,25,26,27,28,29,30,31,32,33,34,35,36),ICODOP
      if(icodop.lt.0)then
        if(    icodop.eq.-1)then
          call wchari(i1,'PHIGS          (entrees possibles)')
          return
        elseif(icodop.eq.-2)then
c         definition des parametre d'appel avec dialogue
          ich(1)=0
          return
        elseif(icodop.eq.-3)then
c         parametres par defauts ( sans dialogue)
          ich(1)=0
          return
        endif
      endif
      PRINT*,'ERREUR PERPHG APOLLO. CODOP INCONNU',ICODOP
      RETURN
 
    1 CONTINUE
C     INITIALISATION
C     ICH(1)=NUMERO DE FICHIER
      PRINT*,'INITIALISATION PERPHG APOLLO'
      TNR1=1
      CONID = 6
      WTYPE=104
      WKID=1
      CALL POPPH(ERRFIL,0)
c      CALL CREATE_PAD_GRAPHIQUE(wtype)
      wtype=poidsx
      print*,'wtype=',wtype
      call pue005('/dev/screen/a-window',conid)
      CALL POPWK(WKID, CONID, WTYPE)
      CALL PSDUS(WKID, PWAITD, PNIVE)
c      CALL PHIGSWSTGET(WTYPE, PHIGSTOOLWIDTH , IXS)
c      CALL PHIGSWSTGET(WTYPE, PHIGSTOOLHEIGHT, IYS)
      X_SIZE = IXS
      Y_SIZE = IYS
      CALL PSWKV(WKID, 0.0, X_SIZE, 0.0, Y_SIZE)
      IF (X_SIZE .GT. Y_SIZE) THEN
          PJVPLM(1) = 0.
          PJVPLM(2) = 1.
          PJVPLM(3) = 0.
          PJVPLM(4) = Y_SIZE / X_SIZE
      ELSE
          PJVPLM(1) = 0.
          PJVPLM(2) = X_SIZE / Y_SIZE
          PJVPLM(3) = 0.
          PJVPLM(4) = 1.
      END IF
      CALL PSWKW(WKID, PJVPLM(1), PJVPLM(2), PJVPLM(3), PJVPLM(4))
      CALL PUWK(WKID, PPERFO)
      VWWNLM(1) = 0.
      VWWNLM(2) = X_SIZE/30.
      VWWNLM(3) = 0.
      VWWNLM(4) = Y_SIZE/30.
      CALL PEVMM(VWWNLM, PJVPLM, ERRIND, VWMPMT)
      CALL PSVWR(WKID, TNR1, IDENT, VWMPMT, PJVPLM, PCLIP)
      CALL POPST(1)
      CALL PADS(1, 1)
      CALL PSVWI(TNR1)
      CALL PPOST(WKID, 1, 1.0)
      CALL PSEDM(PINSRT)
      COEF=40./30.
      TYPE=1
      HEIGHT=.3
      EPAIS=1.
      CALL PSIS(PSOLID)
      CALL PSTXFN(1)
      CALL PSTXPR(0)
      CALL PSCHH(HEIGHT)
      CALL PSCHXP(1.)
      CALL PSCHUP(0.,1.)
      CALL PSLN(TYPE)
      CALL PQCF(WTYPE,ERRIND,NBCOLO,ICOLA,NPCI,ICC)
      CALL PQWKSL(WTYPE, ERRIND, MPLBTE, MPMBTE, MTXBTE, MINBTE,
     .             MEDBTE, MPA, NBCOLO, VWTBI)
CBER INIT DES COULEURS PROVISOIRE
      CALL PSCR(WKID, 0, 0., 0., 0.)
      CALL PSCR(WKID, 1, 1., 1., 1.)
      IF (ICOLA .EQ. PMONOC) THEN
         NBCOLO = 2
         GOTO 1001
      END IF
      CALL PSCR(WKID, 2, 1., 0., 0.)
      CALL PSCR(WKID, 3, 0., 1., 0.)
      CALL PSCR(WKID, 4, 0., 0., 1.)
      CALL PSCR(WKID, 5, 0., 1., 1.)
      CALL PSCR(WKID, 6, 1., 0., 1.)
      CALL PSCR(WKID, 7, 1., 1., 0.)
      CALL PSCR(WKID, 8, 0., 1., 1.)
      CALL PSCR(WKID, 9, 1., 1., 0.)
      CALL PSCR(WKID,10, 0., 1., 1.)
      CALL PSCR(WKID,11, 1., 1., 0.)
      CALL PSCR(WKID,12, 0., 1., 1.)
      CALL PSCR(WKID,13, 1., 1., 0.)
      CALL PSCR(WKID,14, 0., 1., 1.)
      CALL PSCR(WKID,15, 1., 1., 0.)
      I = 16
      DO IB = 0, 1.1, 0.2
          DO IV = 0, 1.1, 0.2
              DO IR = 0, 1.1, 0.2
                  CALL PSCR(WKID, I, IR, IV, IB)
                  I = I+1
              ENDDO
          ENDDO
      ENDDO
1001  CONTINUE
      FAC=.FALSE.
      COLOR = 1
      CALL PSTXCI(COLOR)
      CALL PSPMCI(COLOR)
      CALL PSICI(COLOR)
      CALL PSPLCI(COLOR)
      CALL PQEP(ERRIND, STARTELEM)
      RETURN
C
    2 CONTINUE
C     CARACTERISTIQUES GRAPHIQUES
C     POSITIONNEMENT DE LA COULEUR SEULEMENT
C     I1=INTENSITE
C     I2=CLIGNOTEMENT
C     I3=COULEUR
      IF(I3.LT.0)RETURN
      IF (I3 .EQ. COLOR) RETURN
      COLOR=MOD(I3,NBCOLO)
      CALL PSTXCI(COLOR)
      CALL PSPLCI(COLOR)
      CALL PSPMCI(COLOR)
      CALL PSICI(COLOR)
      RETURN
C
    3 CONTINUE
C     TYPE TRACE DES LIGNES
C     I1=TYPE TRACE
C     V1(1) = EPAISSEUR DU TRAIT EN MILLIMETRES
      IF (I1.NE.TYPE)THEN
        TYPE=I1
        IF(TYPE.GE.0) THEN
          CALL PSLN(MOD(I1,4)+1)
        ENDIF
      ENDIF
C     V1(1) = EPAISSEUR DU TRAIT EN MILLIMETRES
      IF(V1(1).GE.0.) EPAIS=MAX(1,INT(V1(1)*COEF/40.))
      RETURN
C
    4 CONTINUE
C    LIGNE
C     V1,V2  EXTREMITES DE LA LIGNE (REAL)
      IF(TYPE.LT.0)RETURN
      IF (.NOT.FAC) THEN
          VT1(1)=V1(1)
          VT1(2)=V2(1)
          VT2(1)=V1(2)
          VT2(2)=V2(2)
C         DEBUT DU TRAIT
          CALL PPL(2,VT1,VT2)
      ELSE
          IF(INDEX.EQ.0) THEN
              INDEX=INDEX+1
              X(INDEX)=V1(1)
              Y(INDEX)=V1(2)
          ENDIF
          INDEX=INDEX+1
          X(INDEX)=V2(1)
          Y(INDEX)=V2(2)
      END IF
C     FIN DU TRAIT
      RETURN
C
    5 CONTINUE
C      PRINT*,I1,V1(1),V1(2),STRING
C     TEXTE
C     I1=NOMBRE DE CARACS
C     V1=POSITION DU TEXTE
C     STRING=TEXT
      IF(TYPE.LT.0)RETURN
      XX=V1(1)*COEF
      YY=V1(2)*COEF
C
      IF(I1.EQ.1)THEN
C        AFFICHAGE DE POLYMARQUE
      IF (I1.EQ.1.AND.STRING(1:1).EQ.'.')THEN
      CALL PSMK(1)
      CALL PPM(1,V1(1),V1( 2))
      ENDIF
      IF (I1.EQ.1.AND.STRING(1:1).EQ.'+')THEN
      CALL PSMK(2)
      CALL PPM(1,V1(1),V1( 2))
      ENDIF
      IF (I1.EQ.1.AND.STRING(1:1).EQ.'*')THEN
      CALL PSMK(3)
      CALL PPM(1,V1(1),V1( 2))
      ENDIF
      IF (I1.EQ.1.AND.STRING(1:1).EQ.'O')THEN
      CALL PSMK(4)
      CALL PPM(1,V1(1),V1( 2))
      ENDIF
C       AFFICHAGE DU TEXTE
      CALL PTX(V1(1),V1(2),STRING(:I1))
      ELSE
C       AFFICHAGE DU TEXTE
      CALL PTX(V1(1),V1(2),STRING(:I1))
      ENDIF
      RETURN
    6 CONTINUE
C     DEBUT AS
C     I1=NOM
      RETURN
    7 CONTINUE
C     FIN AS
      RETURN
    8 CONTINUE
C     CARACTERISTIQUE DE TRACE DU TEXTE
C     V1(1)=TAILLE DU TEXTE EN CENTIMETRES
C     V2(1)=SENS TRACE DU TEXTE  EN FRACTION DE PI/2.
C     I1=JEUX
C     ON CHERCHE LA POLICE QUI A LA TAILLE LA PLUS
C           PROCHE DE CELLE DEMANDEE
      IF(V1(1).LT.0)RETURN
      CALL PSCHXP(1.0)
      CALL PSCHH(V1(1))
C      PRINT*,V1(1)
      AX=COS(V2(1))
      AY=SIN(V2(1))
      RETURN
C
    9 CONTINUE
C     DEBUT DE FACETTE
      FAC=.TRUE.
      INDEX=0
      RETURN
C
   10 CONTINUE
C     FIN DE FACETTE
      FAC=.FALSE.
      IF(INDEX.LE.2)RETURN
      CALL PFA(INDEX,X,Y)
      RETURN
C
   11 CONTINUE
C     CLEAN DE L'ECRAN
      CALL PQEP(ERRIND, FIN)
      CALL PDELRA(STARTELEM+1, FIN)
      RETURN
   12 CONTINUE
C     DISPLAY DU SEGMENT
C     ICH=NOM DU SEGMENT ICH(1)
      RETURN
   13 CONTINUE
C     OPEN DU SEGMENT
C     ICH=NOM DU SEGMENT ICH(1)
      RETURN
   14 CONTINUE
C     CLOSE  DU SEGMENT
      RETURN
   15 CONTINUE
C     KILL DU SEGMENT
C     ICH=NOM DU SEGMENT ICH(1)
      RETURN
   16 CONTINUE
C     REMOVE DU SEGMENT
C     ICH=NOM DU SEGMENT ICH(1)
      RETURN
   17 CONTINUE
C     RENVOIE LES VALEURS DU ONTO DANS V1
C     ONTO= TAILLE DE L'ECRAN EN CENTIMETRES (XMIN,XMAX,YMIN,YMAX)
      V1(1)=VWWNLM(1)
      V1(2)=VWWNLM(2)
      V1(3)=VWWNLM(3)
      V1(4)=VWWNLM(4)
      RETURN
C
   18 CONTINUE
C     TESTE SI LE SEGMENT EXISTE
C     ICH=NOM DU SEGMENT ICH(1),ICH(2),ICH(3)
C     RENVOIE DANS I2 :
C            0 SI NOM EXISTE
C0 SI NOM N'EXISTE PAS
      RETURN
C
   19 CONTINUE
C     RENVOIE LE NOM DU SEGMENT SUIVANT
C     EN ENTREE:
C       I1=1 INITIALISATION DE LA RECHERCHE DES NOMS
C       I1=0 NOM SUIVANT
C     EN SORTIE:
C       I2=0 SI LA CLE SUIVANTE EXISTE
C       I2=1 S'IL N|Y A PLUS DE CLE
C       ICH(1)..(3) =NOM DE LA CLE
   20 CONTINUE
C     UPDATE DES MODIFICATIONS
      CALL PRST(WKID, 1)
      RETURN
C
   21 CONTINUE
C     FIN   ( ON NETTOIE L'ECRAN)
      CALL PRST(WKID, PALWAY)
      CALL PCLST
      CALL PCLWK(WKID)
      CALL PCLPH
      CALL CLOSE_PAD_GRAPHICS
      RETURN
C
   22 CONTINUE
C     STEREO  I1=1 (OUI) I1=0 (NON)
      RETURN
   23 CONTINUE
C      INQCOL: RENVOIE DANS V1(1),V2(1),V3(1) [0...1] LE R,V,B COURANT
         CALL PQCR (1,COLOR,1,ERRIND,V1(1),V2(1),V3(1))
       RETURN
   24 CONTINUE
C     SETCOL: FORCE V1(1),V2(1),V3(1) [0...1] COMME COULEUR COURANTE
 
       CALL PQECI (1,1,ERRIND,NCOL,ICOLOR)
C
       IF (ERRIND.GT.0.OR.NCOL.LT.1) THEN
              PRINT *,'IL YA UNE ERREUR EN INSTRU = 24'
       ELSE
       I=1
240            IF (I.LE.NCOL) THEN
            CALL PQECI (1,I,ERRIND,NCOL,J)
            CALL PQCR (1,J,1,ERRIND,CR,CG,CB)
                  IF (CR.EQ.V1(1).AND.CG.EQ.V2(1).AND.CB.EQ.V3(1)) THEN
                  COLOR=J
                  ELSE
                  I=I+1
                  GO TO 240
                  ENDIF
            ENDIF
       ENDIF
C
      RETURN
 
   25 CONTINUE
C     INBCOL: RENVOIE DANS I1 LE NOMBRE DE COULEURS POSSIBLES
       I1=NBCOLO
      RETURN
 
   26 CONTINUE
C     SETTBC: IN:
C              V1(1:),V2(1:),V3(1:),I1,I2
C             OUT:
C              I3
C             FORCE V1(1:),V2(1:),V3(1:) [0..1] DANS LA TABLE DE COULEUR
C                   ENTRE LES INDICES I1 ET I2 INCLUS
C             LES INDICES I1 ET I2 VARIENT ENTRE 0 ET NBCOLO-1
C             RENVOIE I3=0 SI TABLE MODIFIABLE SINON I3#0
        PRINT*,'PERPHG TABLE DE COULEUR MODIFIABLE'
         I3=0
        K=0
        DO 2600 I=I1,I2
           K=K+1
          CALL PSCR(WKID,I,V1(K),V2(K),V3(K))
2600    CONTINUE
      RETURN
 
   27 CONTINUE
C     INQTBC: IN:
C               I1,I2
C             OUT
C               V1(1:),V2(1:),V3(1:)
C             RENVOIE DANS V1(1:),V2(1:),V3(1:) [0...1]
C             LA TABLE DE COULEUR COURANTE ENTRE LES INDICES I1 ET I2
C             INCLUS
C             LES INDICES I1 ET I2 VARIENT ENTRE 0 ET NBCOLO-1
C             ON RENVOIE I2-I1+1 VALEURS
C             REMARQUE: POUR I1=0 ON A LA COULEUR DU FOND
       K=0
       DO I=I1,I2
          K=K+1
           CALL PQCR(WKID,I,PREALI,ERRIND,V1(K),V2(K),V3(K))
       ENDDO
      RETURN
 
   28 CONTINUE
C--------  CLIP HARD ------------
C     V1(1:4)
      RETURN
   29 CONTINUE
C     INQFAC: I1=0 SI EFFACEMENT SELECTIF
      I1=0
      RETURN
   30 CONTINUE
C     INQCUR: I1=0 SI EXISTE DES ENTREES
      I1=0
      RETURN
   31 CONTINUE
C     INQMQT: I1=0 SI QUALITEE MAX DU TEXT EST HARD_WARE
C             I1=1 SI QUALITEE MAX DU TEXT EST SOFT_WARE
      I1=1
      RETURN
   32 CONTINUE
C     CTRTXT CENTRAGE DES TXTC V1(1) => DELTAX,  V(2)=DELTAY
C      DELTAX = V1(1)
C      DELTAY = V1(2)
      RETURN
33    CONTINUE
C      INQUIRE DU NOMBRE MAXI DE SEGMENTS GERES---------- ( S.P. INQSGM)
C         OUT: I1=NOMBRE MAXI DE SEGMENTS GERES ( 0= AUCUN )
C     SI I1 >0 CELA SIGNIFIE QUE L'ON GERE CORRECTEMENT TOUTES
C     LES INSTRUCTIONS:                                 ======
C                   12   DSPLAY HIGHLT
C                   13   OPENG
C                   14   CLOSEG
C                   15   KILL
C                   16   REMOVG
C                   18   INQEXS
C                   19   INQNXS
 
       I1=0
      RETURN
34    CONTINUE
C     INQNCO : RENVOIE DANS I1 LE NUMERO DE LA COULEUR COURANTE
      I1=COLOR
      RETURN
 
35    CONTINUE
C     HARDCOPY ( I1 =CHOIX  1 | 2 )
      PRINT*,'PAS DE HARD-COPY POUR PERPHG!'
      RETURN
 
36    CONTINUE
C     COMMENTAIRE
      RETURN
      END
