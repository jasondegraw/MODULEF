      SUBROUTINE CLASSE (IDNC,TVCU,IDNF)
C
C***********************************************************************
C     BUT : CLASSEMENT DANS L'ORDRE CROISSANT DE LA NUMEROTATION DES
C           NOEUDS DU MAILLAGE, DES TABLEAUX IDNC, TVCU ET IDNF.
C-----------------------------------------------------------------------
C     PROGRAMMEUR  J.-C. LATIL  CNRS-LMA, JANVIER 1990                 :
C-----------------------------------------------------------------------
C
      LOGICAL          CDFROT
      INTEGER          IDNC(2,NBNC),IDNF(2,*)
      DOUBLE PRECISION AUX,TVCU(NBNC)
      COMMON /CTFPAR/  CTFPA1(7),NBNC,NBNF,CTFPA2(6)
      COMMON /CTFLOG/  CTFLO1(4),CDFROT,CTFLO2(10)
C
C - - TABLEAUX DU CONTACT
C
      DO 2 I=1,NBNC-1
      DO 2 J=1,NBNC-I
      L = J+1
      IF (IDNC(1,J).GT.IDNC(1,L))  THEN
         DO 1 K=1,2
         NAX       = IDNC(K,J)
         IDNC(K,J) = IDNC(K,L)
    1    IDNC(K,L) = NAX
         AUX       = TVCU(J)
         TVCU(J)   = TVCU(L)
         TVCU(L)   = AUX
      END IF
    2 CONTINUE
C
C - - TABLEAU DU FROTTEMENT
C
      IF (CDFROT)  THEN
         DO 4 I=1,NBNF-1
         DO 4 J=1,NBNF-I
         L = J+1
         IF (IDNF(1,J).GT.IDNF(1,L))  THEN
            DO 3 K=1,2
            NAX       = IDNF(K,J)
            IDNF(K,J) = IDNF(K,L)
    3       IDNF(K,L) = NAX
         END IF
    4    CONTINUE
      END IF
C
      END
