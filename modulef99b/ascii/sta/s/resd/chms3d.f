      SUBROUTINE CHMS3D(J1,J2,MU,LTA,A,EPS,NENTRE,NRETOU)
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C                      S.P. CHMS3D
C                      ----------
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C BUT :
C -----   EFFECTUER LA FACTORISATION DE A=L*TL DE CHOLESKY
C         DES LIGNES J1+1 A J2 DES COLONNES J1+1 A J2 DE LA PAGE A
C         VERSION REELLE DOUBLE PRECISION
C
C PARAMETRES D ENTREE :
C ---------------------
C J1     : NO DE LA COLONNE PRECEDANT LA 1-ERE DE LA PAGE A (OU TL)
C J2     : NO DE LA DERNIER COLONNE DE LA PAGE A
C MU     : MU(1)=0 . MU(I+1)=NO DU I-EME COEFFICIENT DIAGONAL DE A
C LTA    : NO DU COEFFICIENT PRECEDANT LE 1-ER DE LA PAGE A
C A      : LA PAGE DE TRAITEMENT DE LA MATRICE A=TL
C EPS    : SEUIL DE PRECISION DE LA FACTORISATION (IBM REEL SIMPLE:1.E-0
C NENTRE : 0 CONTINUATION DES CALCULS MEME SI PIVOT < EPS*A(I,I)
C          1 ARRET SINON
C
C PARAMETRE DE RETOUR :
C ---------------------
C NRETOU : 0 SI AUCUN PIVOT < EPS * A(I,I)
C          1 SINON
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C PROGRAMMEUR : A.PERRONNET LAN189 ET IRIA PARIS MARS 1978
C ......................................................................
      DOUBLE PRECISION S,SS,A,DSQRT
      DIMENSION MU(*),A(*)
      COMMON /UNITES/ LECTEU,IMPRIM,FILUNI(30)
   19 FORMAT(131('%')/' RESULTATS A VERIFIER : LA VALEUR DU COEFFICIENT
     +DIAGONAL DU ',I8,' EME DEGRE DE LIBERTE EST INFERIEURE'/
     + ' AU SEUIL DE PRECISION',G13.6/131('%'))
   16 FORMAT(' ERREUR : LE COEFFICIENT DIAGONAL DE LA MATRICE L DU ',I8,
     +' EME D.L =RACINE CARREE DE(',G15.7,') < 0'//)
C
      J1P1=J1+1
         DO 1 J=J1P1,J2
         SS=0.D0
         JM1=J-1
         MUJ=MU(J+1)
         JMI=J-MUJ+MU(J)+1
         IA=MUJ-LTA-J
         IF(JMI.EQ.J) GOTO 12
         LMI=MAX0(JMI,J1P1)
         IF(LMI.EQ.J) GOTO 6
C
C        COEFFICIENTS NON DIAGONAUX
C
              DO 2 I=LMI,JM1
              MUI=MU(I+1)
              IMI=I-MUI+MU(I)+1
              KMI=MAX0(JMI,IMI)
              S=0.D0
              IA1=MUI-LTA
              L=I-KMI
              IF(L.LE.0) GOTO 4
              IAA1=IA1-I+KMI-1
              IAA=IA+KMI-1
                   DO 3 K=1,L
                   S=S+A(IAA+K)*A(IAA1+K)
    3              CONTINUE
    4         A(IA+I)=(A(IA+I)-S)/A(IA1)
    2         CONTINUE
C
C        COEFFICIENTS DIAGONAUX
C
    6         DO 5 K=JMI,JM1
              SS=SS+A(IA+K)**2
    5         CONTINUE
   12    S=A(IA+J)
         SS=S-SS
         IF(SS.GT.0) GOTO 13
         WRITE (IMPRIM,16) J,SS
         STOP
   13    IF(SS-EPS*S) 17,17,18
C        ON EST SOUS LE SEUIL DE PRECISION
   17    WRITE (IMPRIM,19) J,EPS
         NRETOU=1
         IF(NENTRE.NE.1) RETURN
   18    A(IA+J)=DSQRT(SS)
    1    CONTINUE
C
      END
