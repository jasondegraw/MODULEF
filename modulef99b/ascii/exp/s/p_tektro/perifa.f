      SUBROUTINE PERIFA(INSTRU,V1,V2,V3,I1,I2,I3,ICH,STRING)
C     TEKTRONIX EN SORTIE PAR PLOT 10
C===================================
      SAVE
      EXTERNAL IASCII
      INTEGER IASCII
C     TABLE DE COULEUR
      REAL R(0:1),V(0:1),B(0:1)
      INTEGER NBCOLO,COLOR
      CHARACTER*4 CHAR4
      REAL V1(*),V2(*),V3(*)
      INTEGER ICH(  *)
      CHARACTER*(*) STRING
      INTEGER X1,Y1,X2,Y2
      INTEGER EPAIS,PAIRE,OK
      INTEGER IPREC,ITAIL,I,J,IXFHHH,I2,I1,I3,INSTRU,ITYP
      REAL DELTAX,DELTAY,NX,NY,DX,DY,DDX,DDY,TAILLE,DELTA,EPS,COEF
      REAL EPSX,EPSY,UX,UY
      DATA R/0.,1./,V/0.,1./,B/0.,1./
      DATA IPREC/4095/
      DATA ITAIL/1/,ITYP/0/
      DATA OK/0/,EPS/1.8/
 1000 FORMAT(1X,33A4)
C
      GOTO(1,2,3,4,5,6,7,8,9,10,11,12,13,14,15,16,17,18,19,20,21,22,
     +     23,24,25,26,27,28,29,30,31,32,33,34,35,36),INSTRU
c                                {interrogation du device}
      if(instru.lt.0)then
c                                       { impression dans i1= numero d'o
        if(    instru.eq.-1)then
          call wchari(i1,
     +    'TEKTRONIX (logiciel PLOT 10) (entrees possibles)')
          return
c                                       { definition des parametre d'app
        elseif(instru.eq.-2)then
          return
c                                       { parametres par defauts ( sans
        elseif(instru.eq.-3)then
          return
        endif
      endif
      PRINT*,'ERREUR PERIFA TEKTRONIX PLOT 10 CODOP INCONNU',INSTRU
      RETURN
    1 CONTINUE
C     INITIALISATION
C     ICH = NOM DU DISQUE
      EPAIS=1
      COEF=IPREC/35.75
      DELTAX = 0
      DELTAX = 0
      CALL INITT(960)
      CALL TERM(3,4096)
      NBCOLO=2
      COLOR=1
      TAILLE=0.4
      CALL ANMODE
      CALL CHRSIZ(5-ITAIL)
      RETURN
    2 CONTINUE
C     CARACTERISTIQUES GRAPHIQUES
C     I1=INTENSITEE
C     I2=CLIGNOTEMENT
C     I3=COULEUR
      IF(I3.GE.0)COLOR=MIN(I3,1)
      RETURN
    3 CONTINUE
C     TYPE TRACE DES LIGNES
C     I1=TYPE TRACE
C     V1(1) = EPAISSEUR DU TRAIT EN MILLIMETRES
      IF(V1(1).EQ.-1.)GOTO 3001
      EPAIS=IFIX((V1(1)*IPREC)/(715.*EPS)+0.5)
 3001 CONTINUE
      ITYP=MIN(I1,4)
      RETURN
    4 CONTINUE
C    LIGNE
C     V1,V2  EXTREMITEES DE LA LIGNE (REAL)
      IF(ITYP.LT.0)RETURN
      X1=V1(1)*COEF
      Y1=V1(2)*COEF
      X2=V2(1)*COEF
      Y2=V2(2)*COEF
      CALL MOVABS(X2,Y2)
      CALL DSHABS(X1,Y1,ITYP)
      IF(EPAIS.LE.1)GOTO 44
      DELTA=SQRT((V1(2)-V2(2))**2+(V1(1)-V2(1))**2)
      IF(DELTA.LE.0.) GO TO 44
C     NORMALE A LA DROITE
      UX=(V1(2)-V2(2))/DELTA
      UY=(V2(1)-V1(1))/DELTA
      EPSX=EPS*UX
      EPSY=EPS*UY
      PAIRE=MOD(EPAIS,2)
      IF(PAIRE.EQ.OK)GOTO 41
C     EPAISSEUR INPAIRE
      DX=0.
      DY=0.
      GOTO 42
   41 CONTINUE
C     EPAISSEUR PAIRE
      DX=EPSX/2.
      DY=EPSY/2.
   42 CONTINUE
      DO 43 I=1,EPAIS
      X1=V1(1)*COEF+DX
      Y1=V1(2)*COEF+DY
      X2=V2(1)*COEF+DX
      Y2=V2(2)*COEF+DY
      IF(X1.LT.0)X1=0
      IF(X1.GT.IPREC)X1=IPREC
      IF(Y1.LT.0)Y1=0
      IF(X2.LT.0)X2=0
      IF(X2.GT.IPREC)X2=IPREC
      IF(Y2.LT.0)Y2=0
      CALL MOVABS(X2,Y2)
      CALL DSHABS(X1,Y1,ITYP)
      X1=V1(1)*COEF-DX
      Y1=V1(2)*COEF-DY
      X2=V2(1)*COEF-DX
      Y2=V2(2)*COEF-DY
      IF(X1.LT.0)X1=0
      IF(X1.GT.IPREC)X1=IPREC
      IF(Y1.LT.0)Y1=0
      IF(X2.LT.0)X2=0
      IF(X2.GT.IPREC)X2=IPREC
      IF(Y2.LT.0)Y2=0
      CALL MOVABS(X2,Y2)
      CALL DSHABS(X1,Y1,ITYP)
      DX=DX+EPSX
      DY=DY+EPSY
   43 CONTINUE
   44 CONTINUE
      CALL ANMODE
      RETURN
    5 CONTINUE
C     TEXTE
C     I1=NOMBRE DE CARACS
C     V1=POSITION DU TEXTE
C     STRING=TEXT
      IF(ITYP.LT.0)RETURN
      IF(I1.NE.1)THEN
C       CENTRAGE
        X1=(V1(1)-TAILLE*I1*DELTAX)*COEF
        Y1=(V1(2)-TAILLE*DELTAY)*COEF
      ELSE
        X1=V1(1)*COEF-4-ITAIL*4
        Y1=V1(2)*COEF-8-ITAIL*4
      ENDIF
      CALL MOVABS(X1,Y1)
C     IMPRIME SUR PLACE LA CHAINE STRING (CF SUBROUTINE SORTAN)
C      CALL ANMODE
C      WRITE (*,'(A)') STRING(1:I1)
CC      CALL ANSTR(I1,STRING(1:I1))
      DO 51 I=1,I1
c        CALL ANCHO(ICHAR(STRING(I:I)))
C MODIFICATION DU 23-02-1989 PAR J. VAZEILLES
        CALL ANCHO(IASCII(STRING(I:I)))
51    CONTINUE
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
      IF(V1(1).EQ.-1.)RETURN
      TAILLE=V1(1)
      ITAIL=4
      IF(V1(1).LT.0.4524)ITAIL=3
      IF(V1(1).LT.0.3602)ITAIL=2
      IF(V1(1).LT.0.2747)ITAIL=1
      CALL CHRSIZ(5-ITAIL)
      RETURN
    9 CONTINUE
C     DEBUT DE FACETTE
      RETURN
   10 CONTINUE
C     FIN DE FACETTE
       RETURN
   11 CONTINUE
C     CLEAN DE L'ECRAN
      CALL NEWPAG
      CALL CHRSIZ(5-ITAIL)
      RETURN
   12 CONTINUE
C     DISPLAY DU SEGMENT
C     ICH=NOM DU SEGMENT ICH(1),ICH(2),ICH(3)
      CALL TSEND
      RETURN
   13 CONTINUE
C     OPEN DU SEGMENT
C     ICH=NOM DU SEGMENT ICH(1),ICH(2),ICH(3)
      RETURN
   14 CONTINUE
C     CLOSE
      CALL TINPUT(IXFHHH)
      RETURN
   15 CONTINUE
C     KILL DU SEGMENT
C     ICH=NOM DU SEGMENT ICH(1),ICH(2),ICH(3)
      RETURN
   16 CONTINUE
C     REMOVE DU SEGMENT
C     ICH=NOM DU SEGMENT ICH(1),ICH(2),ICH(3)
      RETURN
   17 CONTINUE
C     RENVOIE LES VALEURS DU ONTO DANS V1
C     ONTO = TAILLE DE L'ECRAN EN CENTIMETRES   (XMIN,XMAX,YMIN,YMAX)
      V1(1)=0.
      V1(2)=35.75
      V1(3)=0.
      V1(4)=27.238
      RETURN
C
   18 CONTINUE
C     TESTE SI LE SEGMENT EXISTE
C     ICH=NOM DU SEGMENT ICH(1),ICH(2),ICH(3)
C     RENVOIE DANS I2 :
C            0 SI NOM EXISTE
C            #0 SI NOM N'EXISTE PAS
      RETURN
C
   19 CONTINUE
C     RENVOIE LE NOM DU SEGMENT SUIVANT
C     EN ENTREE:
C       I1=1 INITIALISATION DE LA RECHERCHE DES NOMS
C       I1=0 NOM SUIVANT
C     EN SORTIE:
C       I2=0 SI LA CLE SUIVANTE  XISTE
C       I2=1 S'IL N|Y A PLUS DE CLE
C       ICH(1)..(3) =NOM DE LA CLE
      RETURN
   20 CONTINUE
C     UPDATE DES MODIFICATIONS
      RETURN
   21 CONTINUE
C     FERMETURE FICHIER
      CALL FINITT(0,0)
      RETURN
C
22    CONTINUE
C     STEREO  I1=1 (OUI) I1=0 (NON)
      I2=-1
      RETURN
23    CONTINUE
C      INQCOL: RENVOIE DANS V1(1),V2(1),V3(1) [0...1] LE R,V,B COURANT
       V1(1)=R(COLOR)
       V2(1)=V(COLOR)
       V3(1)=B(COLOR)
       RETURN
24    CONTINUE
C     SETCOL: FORCE V1(1),V2(1),V3(1) [0...1] COMME COULEUR COURANTE
        IF(V1(1).EQ.R(0).AND.V2(1).EQ.V(0).AND.V3(1).EQ.B(0))THEN
          COLOR=0
        ELSE
          COLOR=1
        ENDIF
      RETURN
25    CONTINUE
C     INBCOL: RENVOIE DANS I1 LE NOMBRE DE COULEURS POSSIBLES
      I1=NBCOLO
      RETURN
26    CONTINUE
C        PRINT*,'PERIFA TABLE DE COULEUR NON MODIFIABLE'
c     settbc: in:
c              v1(1:),v2(1:),v3(1:),i1,i2
c             out:
c              i3
c             force v1(1:),v2(1:),v3(1:) [0..1] dans la table de couleur
c                   entre les indices i1 et i2 inclus
c             les indices i1 et i2 varient entre 0 et nbcolo-1
c             renvoie i3=0 si table modifiable sinon i3#0
        I3=-1
      RETURN
27    CONTINUE
c     inqtbc: in:
c               i1,i2
c             out
c               v1(1:),v2(1:),v3(1:)
c             renvoie dans v1(1:),v2(1:),v3(1:) [0...1]
C             LA TABLE DE COULEUR COURANTE ENTRE LES INDICES I1 ET I2
C             INCLUS
c             les indices i1 et i2 varient entre 0 et nbcolo-1
c             on renvoie i2-i1+1 valeurs
c             remarque: pour i1=0 on a la couleur du fond
       J=0
       DO 2701 I=I1,I2
         J=J+1
         V1(J)=R(I)
         V2(J)=V(I)
         V3(J)=B(I)
2701   CONTINUE
      RETURN
28    CONTINUE
C--------  CLIP HARD ------------
C     V1(1:4)
      RETURN
29    CONTINUE
C     INQFAC: I1=0 SI EFFACEMENT SELECTIF
      I1=1
      RETURN
30    CONTINUE
C     INQCUR: I1=0 SI EXISTE DES ENTREES
      I1=0
      RETURN
31    CONTINUE
C     INQMQT: I1=0 SI QUALITEE MAX DU TEXT EST HARD_WARE
C             I1=1 SI QUALITEE MAX DU TEXT EST SOFT_WARE
      I1=1
      RETURN
32    CONTINUE
C     CTRTXT CENTRAGE DES TXTC V1(1) => DELTAX,  V(2)=DELTAY
      DELTAX = V1(1)
      DELTAY = V1(2)
      RETURN
33    CONTINUE
C      INQUIRE DU NOMBRE MAXI DE SEGMENTS GERES---------- ( S.P. INQSGM)
C         OUT: I1=NOMBRE MAXI DE SEGMENTS GERES ( 0= AUCUN )
C     SI I1 >0 CELA SIGNIFIE QUE L'ON GERE CORRECTEMENT TOUTES LES INSTR
C                                                       ======
C                   12   DSPLAY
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
      PRINT*,'PAS DE HARD-COPY POUR PERIFA!'
      RETURN
 
36    CONTINUE
C     COMMENTAIRE
      RETURN
      END
