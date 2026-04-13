      SUBROUTINE RCPNTS(N,C1,N1,C2,N2,P1,P2,EPS,HCD,NBHCD,NBPOC)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT : RETROUVER LES POINT EGAUX DES 2 ENSEMBLES DE POINTS
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PARAMETRES :
C  ----------
C  ENTREE :
C       N             DIMENSION DE L'ESPACE 1 ,2, OU 3
C       C1(1:N,1:N1)  TABLEAU DES COORDONNEES DES POINTS DE L'ENSEMBLE 1
C       N1            NB DE POINTS DE L'ENSEMBLE 1
C       C2(1:N,1:N2)  TABLEAU DES COORDONNEES DES POINTS DE L'ENSEMBLE 2
C       N2            NB DE POINTS DE L'ENSEMBLE 2
C       EPS           EPSILON RELATIF DEFINISANT L'EGALITE DE 2 POINTS
C       NBHCD         TAILLE DE LA TABLE DE HCODE (GENERALEMENT 1024)
C       HCD(0:NBHCD-1)TABLEAU DE TRAVAIL
C       P1(1:N1)      TABLEAU DE TRAVAIL
C SORTIE :
C       P2(1:N2)    P(I) = 0  => LE POINT I DE L'ENSEMBLE 2 N'A PAS ETE
C                                 RETROUVE DANS L'ENSEMBLE 1
C                   P(I) > 0  => LE POINT I DE L'ENSEMBLE 2 ETE 'EGAL'
C                                AU POINT P(I) L'ENSEMBLE 1
C       P1(1:N1)    LE STOCKAGE INVERSE
C       NBPOC       NOMBRE DE POINT COMMUN
C
C     RESTRICTION : IL FAUT QUE LES POINTS DE L'ENSEMBLE 1 SOIT SEPARES
C     D'AU MOINS 2*EPSR POUR QUE LE RESULTAT SOIT COHERANT ( SINON UN
C     POINT DE 2 POURAIT ETRE EGAL A 2 POINTS DE 1).
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PROGRAMMEUR :  F.HECHT INRIA  MAI 1986
C  ...................................................................
      INTEGER P1(N1),P2(N2),P,RCPNT1,HCD(0:NBHCD-1),CAS(8)
      REAL C1(N,N1),C2(N,N2),X(2,3)
  200 FORMAT(' %% ERREUR RCPNTS : DIMENSION DE L''ESPACE <1 OU >3 ')
      IMPRIM = IINFO('IMPRIMANTE')
C     --- CALCULE LES EXTREMUMS DES POINTS
      IF(N.GT.3.OR.N.LT.1) THEN
        WRITE (IMPRIM,200) N
        CALL ARRET(200)
        STOP
      ENDIF
      NBPOC = 0
      DO 10 J=1,N
         X(1,J)=C1(J,1)
         X(2,J)=C1(J,1)
   10 CONTINUE
      DO 20 I=2,N1
         DO 20 J=1,N
            X(1,J)=MIN(X(1,J),C1(J,I))
            X(2,J)=MAX(X(2,J),C1(J,I))
   20 CONTINUE
      DO 30 I=1,N2
         DO 30 J=1,N
            X(1,J)=MIN(X(1,J),C2(J,I))
            X(2,J)=MAX(X(2,J),C2(J,I))
   30 CONTINUE
      EPSR = 1.E-20
      DO 35 I=1,N
         EPSR = MAX(EPSR,X(2,I)-X(1,I))
   35 CONTINUE
      COEF = 1./(EPSR*MAX(EPS*2.,1./(2.**10)))
      EPSR = EPSR*EPS
      DO 40 I=0,NBHCD - 1
         HCD(I)=0
   40 CONTINUE
      DO 50 I=1,N1
         K = MOD(RCPNT1(N,X,C1,I,COEF),NBHCD)
         P1(I)=HCD(K)
         HCD(K)=I
   50 CONTINUE
      DO 100 I=1,N2
         CALL RCPNT2(N,X,C2,I,CAS,NBCAS,COEF)
         DO 90 K=1,NBCAS
            P=HCD(MOD(CAS(K),NBHCD))
   70       CONTINUE
            IF(P.NE.0) THEN
               DO 80 L=1,N
                  IF(ABS(C1(L,P)-C2(L,I)).LE.EPSR) GOTO 80
                  P = P1(P)
                  GOTO 70
   80          CONTINUE
C         LES POINT P EST I SONT EGAUX
               NBPOC = NBPOC + 1
               P2(I)=P
               GOTO 100
            ENDIF
   90    CONTINUE
         P2(I) = 0
  100 CONTINUE
      DO 110 I=1,N1
          P1(I) = 0
  110 CONTINUE
      DO 120 I=1,N2
         IF ( P2(I) .NE. 0 ) THEN
            P1(P2(I)) = I
         END IF
  120 CONTINUE
      END
