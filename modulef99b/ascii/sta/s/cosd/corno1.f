      SUBROUTINE CORNO1(NDIM,NN1,NTRIA,NTQUA,NTAB,NCEL,NNO,
     +                  NONEU,NPO,NOPOI,COORP,COORN,NSAMSO)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  LES PARAMETRES :
C  --------------
C  NN1    : NBRE DE POINTS SUR UNE ARETE
C  NTRIA  : NBRE DE NOEUDS INTERNES A UN TRIANGLE
C  NTQUA  : NBRE DE NOEUDS INTERNES A UN RECTANGLE
C  NTAB   : NTAB(3,7) J=1,6
C           NTAB(I,J) NOMBRE DE NOEUDS DE LA J-EME FACE DE L ELEMENT DE
C           CODE NCEL-4=I
C           NTAB(I,7) NOMBRE DE NOEUDS INTERNES A L ELEMENT DE CODE I
C  NCEL   : NUMERO DE CODE DE LA GEOMETRIE DE L ELEMENT
C  NNO    : NBRE DE NOEUDS DE L ELEMENT COURANT
C  NONEU  : LISTE DES NOEUDS DE L ELEMENT COURANT
C  NPO,NOPOI : IDEM POUR LES POINTS
C  COORP  : COORDONNEES DES POINTS
C  NSAMSO : 0 LES SOMMETS SONT DES NOEUDS , 1 SINON
C  COORN  : COORDONNEES DES NOEUDS ( EN SORTIE )
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PROGRAMMEUR : M. VIDRASCU  INRIA
C  ...................................................................
C     ALPHA = 0.21132 (OBTENU D'APRES ZIENKIEWICZ P. 147)
      PARAMETER (ALPHA = (1. - 0.57735 02691 89626) /2.)
      DIMENSION NONEU(*),NOPOI(*),COORP(NDIM,*),COORN(NDIM,*),IPT(3),
     +          IPQ(4),IPTETR(12),IPENT(18),IHEXA(24),NTAB(3,7)
     +         ,NTETR(3,4),NPENT(4,5),NHEXA(4,6)
      DATA IPT /2,3,1/
      DATA IPQ /2,3,4,1/
      DATA IPTETR /1,2, 2,3, 3,1, 1,4, 2,4, 3,4/
      DATA IPENT /1,2, 2,3, 3,1, 1,4, 2,5, 3,6, 4,5, 5,6, 6,4/
      DATA IHEXA /1,2, 2,3, 3,4, 4,1, 1,5, 2,6, 3,7, 4,8, 5,6, 6,7,
     +            7,8, 8,5/
      DATA NTETR/1,3,2,    1,4,3,    1,2,4,    2,3,4/
      DATA NPENT/1,3,2,0,    1,4,6,3,    1,2,5,4,    4,5,6,0,
     +           2,3,6,5/
      DATA NHEXA/1,4,3,2,    1,5,8,4,    1,2,6,5,    5,6,7,8,
     +           2,3,7,6,    3,4,8,7/
  300 FORMAT(' %% ERREUR CORNO1 : CAS NON TRAITE ')
  301 FORMAT(' %% ERREUR CORNO1 : INCOMPATIBILITE DANS LES '
     +        ,'CARACTERSTIQUES D UN ELEMENT DE CODE',I3)
C
      ID=0
      IF(NSAMSO.EQ.1) GO TO 39
         DO 1 I=1,NPO
            DO 1 J=1,NDIM
               COORN(J,NONEU(I))=COORP(J,NOPOI(I))
    1    CONTINUE
         IF(NNO.EQ.NPO)RETURN
C      --------------------------------------
C      ELEMENTS DROITS.POINTS SUR LES ARETES
C      -------------------------------------
         ID=NPO
   39  NBARE=NBARET(NCEL)
       IF(NN1.EQ.0)GO TO 3000
       DO 2 I=1,NBARE
          GO TO (98,98,23,24,25,26,27),NCEL
C         ---   LE TRIANGLE   ---
   23     I1=NOPOI(I)
          I2=NOPOI(IPT(I))
          GO TO 28
C         ---   LE RECTANGLE   ---
   24     I1=NOPOI(I)
          I2=NOPOI(IPQ(I))
          GO TO 28
C         ---   LE TETRAEDRE   ---
   25     I1=NOPOI(IPTETR(2*I-1))
          I2=NOPOI(IPTETR(2*I))
          GO TO 28
C         ---   LE PENTAEDRE   ---
   26     I1=NOPOI(IPENT(2*I-1))
          I2=NOPOI(IPENT(2*I))
          GO TO 28
C         ---   L HEXAEDRE   ---
   27     I1=NOPOI(IHEXA(2*I-1))
          I2=NOPOI(IHEXA(2*I))
C
   28     CONTINUE
C
C SI 2 NOEUDS PAR ARETE, POINTS DE GAUSS-LEGENDRE
          IF (NN1.EQ.2) THEN
             DO 29 K=1,NDIM
                X1 = COORP(K,I1)
                X2 = COORP(K,I2)
                COORN(K,NONEU(ID+1))=(1.-ALPHA)*X1 +     ALPHA *X2
                COORN(K,NONEU(ID+2))=    ALPHA *X1 + (1.-ALPHA)*X2
   29        CONTINUE
C
C SINON, POINTS EQUIDISTANTS
          ELSE
             DO 3 K=1,NDIM
                DELT=(COORP(K,I2)-COORP(K,I1))/(NN1+1)
                DO 3 J=1,NN1
                   COORN(K,NONEU(ID+J))=COORP(K,I1)+J*DELT
    3        CONTINUE
          END IF
          ID=ID+NN1
    2 CONTINUE
      IF(NNO.EQ.ID)RETURN
C
C     RESTRICTION : UN SEUL NOEUD PAR FACE
C     ------------------------------------
      IF(NTRIA.GT.1.OR.NTQUA.GT.1)GO TO 4
C
C     LE BARYCENTRE DES FACES EN 2D OU 3D
C     -----------------------------------
 3000 GO TO (98,98,123,124,125,126,127),NCEL
C
  123 IF(NTRIA.EQ.0)GO TO 5
C     ---   TRIANGLE : UN NOEUD INTERNE   ---
      GOTO 604
C
  124 IF(NTQUA.EQ.0)GO TO 5
C     ---   RECTANGLE :  UN NOEUD INTERNE   ---
      GOTO 604
C
C     LES ELEMENTS TRIDIM : BARYCENTRE DES FACES,NOEUDS INTERNES
C     ----------------------------------------------------------
C     ---  LE TETRAEDRE : LES BARYCENTRES DES FACES   ---
  125 IF(NTRIA.EQ.0)GO TO 401
      DO 400 I=1,4
         ID=ID+1
         DO 400 K=1,NDIM
            COORN(K,NONEU(ID))=(COORP(K,NOPOI(NTETR(1,I)))+
     +       COORP(K,NOPOI(NTETR(2,I)))+COORP(K,NOPOI(NTETR(3,I))))/3.
  400 CONTINUE
      IF(ID.EQ.NNO)RETURN
C     ---   LE TETRAEDRE : LE NOEUD INTERNE   ---
  401 NITETR=NTAB(1,7)
      IF(NITETR.GT.1)GO TO 4
C     ---   LE BARYCENTRE DU TETRAEDRE   ---
      GOTO 604
C     ---   LE PENTAEDRE : BARYCENTRES DES FACES   ---
  126 IF(NTRIA.EQ.0)GO TO 501
C        ---   LES FACES TRIANGULAIRES   ---
      DO 500 I=1,2
         IDF=ID+I
         NFACE = 1
         IF (I .EQ. 2) THEN
          NFACE = 4
          IF (NTQUA .NE. 0)  IDF = 4  + ID
         ENDIF
         DO 500 K=1,NDIM
            COORN(K,NONEU(IDF))=(COORP(K,NOPOI(NPENT(1,NFACE)))+
     + COORP(K,NOPOI(NPENT(2,NFACE)))+COORP(K,NOPOI(NPENT(3,NFACE))))/3.
  500 CONTINUE
C        ---   LES FACES RECTANGULAIRES   ---
  501 IF(NTQUA.EQ.0)GO TO 502
      DO 503 I=1,3
         IF (NTRIA .EQ. 0) THEN
          IDF = ID + I
         ELSE
          IDF=ID+I+1
          IF(I.EQ.3)IDF=ID+5
         ENDIF
         NFACE = I + 1
         IF (I .EQ. 3) NFACE = 5
         DO 503 K=1,NDIM
            COORN(K,NONEU(IDF))=(COORP(K,NOPOI(NPENT(1,NFACE)))+
     +  COORP(K,NOPOI(NPENT(2,NFACE)))+COORP(K,NOPOI(NPENT(3,NFACE)))+
     +       COORP(K,NOPOI(NPENT(4,NFACE))))/4.
  503 CONTINUE
  502 ID=ID+2*NTRIA+3*NTQUA
      IF(NNO.EQ.ID) RETURN
C     ---   LE PENTAEDRE : LE NOEUD INTERNE   ---
      NIPENT = NTAB(2,7)
      IF(NIPENT.GT.1)GO TO 4
      GOTO 604
C     ---   L HEXAEDRE : BARYCENTRE DES FACES   ---
  127 IF(NTQUA.EQ.0)GO TO 601
      DO 600 I=1,6
         ID=ID+1
         DO 600 K=1,NDIM
            COORN(K,NONEU(ID))=(COORP(K,NOPOI(NHEXA(1,I)))+
     +       COORP(K,NOPOI(NHEXA(2,I)))+COORP(K,NOPOI(NHEXA(3,I)))+
     +       COORP(K,NOPOI(NHEXA(4,I))))*0.25
  600 CONTINUE
      IF(ID.EQ.NNO)RETURN
C     ---   L HEXAEDRE : LE NOEUD INTERNE   ---
  601 NIHEXA=NTAB(3,7)
      IF(NIHEXA.GT.1)GO TO 4
  604 CONTINUE
      IF(ID+1.NE.NNO)GO TO 5
C     ---   LE BARYCENTRE D'UN ELEMENT    ---
      DO 602 K=1,NDIM
       S = 0.
       DO 603 KK = 1 , NPO
         S = S + COORP(K,NOPOI(KK))
  603 CONTINUE
      COORN(K,NONEU(NNO)) = S / NPO
  602 CONTINUE
      RETURN
    4 CONTINUE
   98 IMPRIM = IINFO('I')
      WRITE (IMPRIM,300)
      RETURN
    5 CONTINUE
      IMPRIM = IINFO('I')
      WRITE (IMPRIM,301) NCEL
      STOP
      END
