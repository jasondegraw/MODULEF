      SUBROUTINE PERIFN(ICODOP,V1,V2,V3,I1,I2,I3,ICH,STRING)
C ----------    TEKTRONIX 4105 EN SORTIE
      SAVE
C -------  ENTREES
      REAL V1(*),V2(*),V3(*)
      INTEGER ICH(*),ICODOP,I1,I2,I3
      CHARACTER *(*)STRING
C -------  PARAMETRES INTERNES
      INTEGER TYPE,EPAIS,TAILLE,HAUT(3),INDEX
      INTEGER IDIF,XX,YY,COUNT,I,J,IX(2),IY(2)
      REAL COEF
      CHARACTER*80 MOT
      CHARACTER*64 BUF
      INTEGER HIY,EXTRA,LOY,HIX,LOX,EXTRAX,EXTRAY
      INTEGER MASQ2,MASQ4,MASQ5,MASQ6
      PARAMETER (MASQ2=3,MASQ4=15,MASQ5=31,MASQ6=63)
      CHARACTER*1 ESC,FF,GS,US,CTYPE(0:7)
      CHARACTER*3 CTAILL(1:3)
      CHARACTER*3 CODCOL(0:7)
      INTEGER BIT5,BIT6,BIT7,RSHFT
C-------  TABLE DE COULEUR
      REAL R(0:7),V(0:7),B(0:7)
      REAL DELTAX,DELTAY
      INTEGER NBCOLO,COLOR,K
C-------  CARACTERES SPECIAUX
      PARAMETER(BIT5=2**4,BIT6=2**5,BIT7=2**6)
C
      DATA CTYPE/'0','1','2','3','4','5','6','7'/
      DATA CTAILL/'@C=','@G:','@K7'/
      DATA CODCOL/'@@0','@@1','@@2','@@3','@@4','@@5','@@6','@@7'/
      DATA COUNT/1/
      DATA NBCOLO/8/
      DATA R/0.0,1.0,1.0,0.0,0.0,0.0,0.5,0.5/
      DATA V/0.0,1.0,0.0,1.0,0.0,0.5,0.0,0.5/
      DATA B/0.0,1.0,0.0,0.0,1.0,0.5,0.5,0.0/
C-------------------------------------------------------------------
      ESC=CHAR(27)
      FF=CHAR(12)
      GS=CHAR(29)
      US=CHAR(31)
      GOTO(1,2,3,4,5,6,7,8,9,10,11,12,13,14,15,16,17,18,19,20,21,22,
     +     23,24,25,26,27,28,29,30,31,32,33,34,35,36),ICODOP
c                                {interrogation du device}
      if(icodop.lt.0)then
c                                       { impression dans i1= numero d'o
        if(    icodop.eq.-1)then
          call wchari(i1,'TEKTRONIX 4105   (entrees possibles)')
          return
c                                       { definition des parametre d'app
        elseif(icodop.eq.-2)then
          return
c                                       { parametres par defauts ( sans
        elseif(icodop.eq.-3)then
          return
        endif
      endif
C-------  OPERATION INCONNUE
      PRINT*,'ERREUR PERIFE TEKTRONIX 4105. CODOP INCONNU',ICODOP
      RETURN
1     CONTINUE
C-------  INITIALISATION
      PRINT*,'INITIALISATION PERIFE TEKTRONIX 4105'
      COEF=4095./24.
      EPAIS=1
C-------  HAUTEUR EN UNITES ECRAN DES SEPARATIONS DES CARACTERES HARD
      HAUT(1)=69
      HAUT(2)=138
      HAUT(3)=207
      IF(COUNT.GT.1)RETURN
      COUNT=COUNT+1
C-------  CLEAR DE L'ECRAN
      CALL WRITEK(ESC // FF)
C-------  ON ATTEND UNE SECONDE
      CALL WAITNS(1)
C-------  PETITE TAILLE DES CARACTERES
      INDEX=1
      TAILLE=HAUT(INDEX)
      CALL WRITEK(ESC // 'MC' // CTAILL(INDEX) // CTAILL(INDEX)
     &           // CTAILL(INDEX))
C-------  TRACE TRAITS CONTINUS NORMAUX
      TYPE=1
      COLOR=1
C-------  AFFICHAGE COMMANDE SUR QUATRE LIGNES
      CALL WRITEK(ESC // 'LL' // '@@4')
      RETURN
2     CONTINUE
C-------  CARACTERISTIQUES GRAPHIQUES
C         I1=INTENSITE
C         I2=CLIGNOTEMENT
C         I3=COULEUR
      IF(I3.GE.0)    COLOR=MIN(I3,8)
      IF(COLOR.EQ.8) COLOR=1
      RETURN
3     CONTINUE
C-------  TYPE TRACE DES LIGNES
C         I1=TYPE TRACE
C         V1(1) = EPAISSEUR DU TRAIT EN MILLIMETRES
      IF(I1.GE.0)THEN
        TYPE=MAX(MIN(I1,7),0)
      ELSE
        TYPE=I1
      ENDIF
      IF(V1(1).GE.0) EPAIS=MAX(1,INT(V1(1)*COEF/40.))
      RETURN
4     CONTINUE
C-------  LIGNE
C         V1,V2  EXTREMITES DE LA LIGNE (REAL)
      IF(TYPE.LT.0.)RETURN
C-------  DEBUT DU TRAIT
      IX(1)=MAX(MIN(4095.,V1(1)*COEF),0.)
      IY(1)=MAX(MIN(3132.,V1(2)*COEF),0.)
C-------  FIN DU TRAIT
      IX(2)=MAX(MIN(4095.,V2(1)*COEF),0.)
      IY(2)=MAX(MIN(3132.,V2(2)*COEF),0.)
      CALL WRITEK(ESC // 'MV' // CTYPE(TYPE) // GS)
      CALL TKLIGN(IX,IY,EPAIS)
      CALL WRITEK(US)
      RETURN
5     CONTINUE
C-------  TEXTE
C         I1=NOMBRE DE CARACS
C         V1=POSITION DU TEXTE
C         STRING=TEXT
      IF(TYPE.LT.0.OR.COLOR.EQ.0)RETURN
      XX=V1(1)*COEF
      YY=V1(2)*COEF
      IF(I1.EQ.1
     +    .AND.(STRING(1:1).EQ.'.'
     +    .OR.STRING(1:1).EQ.'+'
     +    .OR.STRING(1:1).EQ.'*'
     +    .OR.STRING(1:1).EQ.'O'))THEN
        XX=XX-TAILLE/3
        YY=YY-TAILLE/4
      ENDIF
      XX=MAX(MIN(4095,XX),0)
      YY=MAX(MIN(3132,YY),0)
C     POSITIONNEMENT DU TEXTE
      HIY=RSHFT(YY,7)           +BIT6
      HIX=RSHFT(XX,7)           +BIT6
      EXTRAY=AND(YY,MASQ2)
      EXTRAX=AND(XX,MASQ2)
      EXTRA=EXTRAX+4*EXTRAY     +BIT6+BIT7
      LOY=AND(RSHFT(YY,2),MASQ5)+BIT6+BIT7
      LOX=AND(RSHFT(XX,2),MASQ5)     +BIT7
      BUF= ESC // 'LF' // CHAR(HIY) // CHAR(EXTRA) //CHAR(LOY) //
     &        CHAR(HIX) // CHAR(LOX)
      CALL WRITEK( BUF(:8) )
      MOT=STRING(:I1)
      HIY=RSHFT(I1,10)          +BIT7
      HIX=AND(RSHFT(I1,4),MASQ6)+BIT7
      LOY=AND(I1,MASQ4)         +BIT5+BIT6
      CALL WRITEK(ESC // 'LT' // CHAR(HIY) // CHAR(HIX) // CHAR(LOY) //
     &      MOT(:I1) )
      RETURN
6     CONTINUE
C-------  DEBUT AS
C         I1=NOM
      RETURN
7     CONTINUE
C-------  FIN AS
      RETURN
C-------  CARACTERISTIQUE DE TRACE DU TEXTE
C         V1(1)=TAILLE DU TEXTE EN CENTIMETRES
C         V2(1)=SENS TRACE DU TEXTE  EN FRACTION DE PI/2.
C         I1=JEUX
C         ON CHERCHE LA POLICE QUI A LA TAILLE LA PLUS
C            PROCHE DE CELLE DEMANDEE
8     CONTINUE
      IF(V1(1).LT.0)RETURN
      TAILLE=V1(1)*COEF
      INDEX=3
      IF(TAILLE.LT.HAUT(2))INDEX=2
      IF(TAILLE.LT.HAUT(1))INDEX=1
      TAILLE=HAUT(INDEX)
      CALL WRITEK(ESC // 'MC' // CTAILL(INDEX) // CTAILL(INDEX)
     &           // CTAILL(INDEX))
      RETURN
9     CONTINUE
C-------  DEBUT DE FACETTE
      RETURN
10    CONTINUE
C-------  FIN DE FACETTE
      RETURN
11    CONTINUE
C-------  CLEAN DE L'ECRAN
      CALL WRITEK( ESC // FF)
C-------  ON ATTENT UNE SECONDE
      CALL WAITNS(1)
      CALL WRITEK(ESC // 'MC' // CTAILL(INDEX) // CTAILL(INDEX)
     &           // CTAILL(INDEX))
      RETURN
12    CONTINUE
C-------  DISPLAY DU SEGMENT
C         ICH=NOM DU SEGMENT ICH(1),ICH(2),ICH(3)
      RETURN
13    CONTINUE
C-------  OPEN DU SEGMENT
C     ICH=NOM DU SEGMENT ICH(1),ICH(2),ICH(3)
      RETURN
14    CONTINUE
C-------  CLOSE
      PAUSE 'UTILISER PAUSE DANS VOTRE PROGRAMME AU LIEU DE CALL CLOSE'
      RETURN
15    CONTINUE
C-------  KILL DU SEGMENT
C         ICH=NOM DU SEGMENT ICH(1),ICH(2),ICH(3)
      RETURN
16    CONTINUE
C-------  REMOVE DU SEGMENT
C         ICH=NOM DU SEGMENT ICH(1),ICH(2),ICH(3)
      RETURN
17    CONTINUE
C-------  RENVOIE LES VALEURS DU ONTO DANS V1
C         ONTO= TAILLE DE L'ECRAN EN CENTIMETRES (XMIN,XMAX,YMIN,YMAX)
      V1(1)=0.
      V1(2)=24.
      V1(3)=0.
      V1(4)=V1(2)*3132./4095.
      RETURN
18    CONTINUE
C-------  TESTE SI LE SEGMENT EXISTE
C         ICH=NOM DU SEGMENT ICH(1),ICH(2),ICH(3)
C         RENVOIE DANS I2 :
C               0 SI NOM EXISTE
C              #0 SI NOM N'EXISTE PAS
      RETURN
19    CONTINUE
C-------  RENVOIE LE NOM DU SEGMENT SUIVANT
C         EN ENTREE:
C           I1=1 INITIALISATION DE LA RECHERCHE DES NOMS
C           I1=0 NOM SUIVANT
C         EN SORTIE:
C           I2=0 SI LA CLE SUIVANTE EXISTE
C           I2=1 S'IL N'Y A PLUS DE CLE
C           ICH(1)..(3) =NOM DE LA CLE
      RETURN
20    CONTINUE
C-------  UPDATE DES MODIFICATIONS
      RETURN
21    CONTINUE
C-------  FIN   ( ON NETTOIE L'ECRAN)
      CALL WRITEK( ESC // FF)
      CALL WAITNS(1)
C-------  AFFICHAGE COMMANDE SUR TRENTE LIGNES
      CALL WRITEK(ESC // 'LL' // '@A>')
      RETURN
22    CONTINUE
C-------  STEREO  I1=1 (OUI) I1=0 (NON)
      i2=-1
      RETURN
23    CONTINUE
C-------  INQCOL: RENVOIE DANS V1(1),V2(1),V3(1) @0...1@ LE R,V,B COURAN
       V1(1)=R(COLOR)
       V2(1)=V(COLOR)
       V3(1)=B(COLOR)
       RETURN
24    CONTINUE
C-------  SETCOL: FORCE V1(1),V2(1),V3(1) @0...1@ COMME COULEUR COURANTE
      COLOR=1
        IF(V1(1).EQ.R(0).AND.V2(1).EQ.V(0).AND.V3(1).EQ.B(0)) COLOR=0
        IF(V1(1).EQ.R(2).AND.V2(1).EQ.V(2).AND.V3(1).EQ.B(2)) COLOR=2
        IF(V1(1).EQ.R(3).AND.V2(1).EQ.V(3).AND.V3(1).EQ.B(3)) COLOR=3
        IF(V1(1).EQ.R(4).AND.V2(1).EQ.V(4).AND.V3(1).EQ.B(4)) COLOR=4
        IF(V1(1).EQ.R(5).AND.V2(1).EQ.V(5).AND.V3(1).EQ.B(5)) COLOR=5
        IF(V1(1).EQ.R(6).AND.V2(1).EQ.V(6).AND.V3(1).EQ.B(6)) COLOR=6
        IF(V1(1).EQ.R(7).AND.V2(1).EQ.V(7).AND.V3(1).EQ.B(7)) COLOR=7
      CALL WRITEK(ESC // 'ML' // CODCOL(COLOR))
      RETURN
25    CONTINUE
C-------  INBCOL: RENVOIE DANS I1 LE NOMBRE DE COULEURS POSSIBLES
       I1=NBCOLO
      RETURN
26    CONTINUE
c     SETTBC: IN:
C              V1(1:),V2(1:),V3(1:),I1,I2
C             OUT:
C              I3
C             FORCE V1(1:),V2(1:),V3(1:) [0..1] DANS LA TABLE DE COULEUR
C                   ENTRE LES INDICES I1 ET I2 INCLUS
C             LES INDICES I1 ET I2 VARIENT ENTRE 0 ET NBCOLO-1
C             RENVOIE I3=0 SI TABLE MODIFIABLE SINON I3#0
        PRINT*,'PERIFN TABLE DE COULEUR NON MODIFIABLE'
        I3=-1
      RETURN
27    CONTINUE
C     INQTBC: IN:
C            I1,I2
C         OUT
C           V1(1:),V2(1:),V3(1:)
C          RENVOIE DANS V1(1:),V2(1:),V3(1:) [0...1]
C          LA TABLE DE COULEUR COURANTE ENTRE LES INDICES I1 ET I2
C          INCLUS
C          LES INDICES I1 ET I2 VARIENT ENTRE 0 ET NBCOLO-1
C          ON RENVOIE I2-I1+1 VALEURS
C          REMARQUE: POUR I1=0 ON A LA COULEUR DU FOND
        K=0
        DO 270 I=I1,I2
         K=K+1
         V1(K)=R(I)
         V2(K)=V(I)
         V3(K)=B(I)
270     CONTINUE
      RETURN
28    CONTINUE
C-------  CLIP HARD
C         V1(1:4)
      RETURN
29    CONTINUE
C-------  INQFAC: I1=0 SI EFFACEMENT SELECTIF
      I1=1
      RETURN
30    CONTINUE
C-------  INQCUR: I1=0 SI EXISTE DES ENTREES
      I1=0
      RETURN
31    CONTINUE
C-------  INQMQT: I1=0 SI QUALITEE MAX DU TEXT EST HARD_WARE
C                 I1=1 SI QUALITEE MAX DU TEXT EST SOFT_WARE
      I1=1
      RETURN
32    continue
c     ctrtxt centrage des txtc v1(1) => deltax,  v(2)=deltay
      deltax = v1(1)
      deltay = v1(2)
      return
33    continue
c      inquire du nombre maxi de segments geres---------- ( S.P. INQSGM)
c         out: i1=nombre maxi de segments geres ( 0= aucun )
c     si i1 >0 cela signifie que l'on gere correctement TOUTES les instr
c                                                       ======
c                   12   dsplay
c                   13   openg
c                   14   closeg
c                   15   kill
c                   16   removg
c                   18   inqexs
c                   19   inqnxs
       i1=0
      return
34    continue
c     inqnco : renvoie dans i1 le numero de la couleur courante
      i1=color
      return
 
35    CONTINUE
C     HARDCOPY ( I1 =CHOIX  1 | 2 )
      PRINT*,'PAS DE HARD-COPY POUR PERIFN!'
      RETURN
 
36    CONTINUE
C     COMMENTAIRE
      RETURN
      END
