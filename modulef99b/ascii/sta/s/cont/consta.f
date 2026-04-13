      SUBROUTINE CONSTA (NREF,NOFR,RVAL,DVAL,NUND,RVALND,DVALND,
     .                   NUMERO,RVALEU,DVALEU)
C
C***********************************************************************
C     BUT : RECUPERATION DE LA LISTE DES NOEUDS BLOQUES EN C.-L., DES
C           NUMEROS DE D.-L. BLOQUES ET DES VALEURS DE BLOCAGE
C           A PARTIR DES REFERENCES ET DES BLOCAGES ISOLES :
C           NUMERO(2,NB) : TABLEAU ENTIER TEL QUE, POUR CHAQUE
C                          EQUATION BLOQUEE, ON AIT :
C                          NUMERO(1,I) : TYPE DE CARTE (NTYCAR = 1),
C                          NUMERO(2,I) : NUMERO DU NOEUD,
C           R              NUMERO(3,I) : NUMERO DU D.-L.,
C            VALEU(NB)   : TABLEAU REEL S.P./D.P TEL QUE, POUR CHAQUE
C           D              EQUATION BLOQUEE, ON AIT :
C                          VALEU(I) : VALEUR DE BLOCAGE.
C           EN SORTIE, NB EST LE NOMBRE DE D.-L. BLOQUES DECRITS.
C-----------------------------------------------------------------------
C     PROGRAMMEUR  J.-C. LATIL  CNRS-LMA, OCTOBRE 1991                 :
C-----------------------------------------------------------------------
C
      INTEGER          NOFR(2,NBFR),NREF(NOE),NUMERO(3,*),NUND(2,*)
      REAL             RVAL(NBFR),RVALND(*),RVALEU(*)
      DOUBLE PRECISION AUX0,DVAL(NBFR),DVALND(*),DVALEU(*)
      COMMON /CTFPAR/  NTDL,NOE,CTFPA1,NB,CTFPA2(11)
      COMMON /CTFINT/  IBID1,CTFIN1(8),NBCLRF,NBNDBL
      COMMON /CTFMMG/  IBID2,CTFMM1(8),NTYPE,NBFR
C
      NB = 0
C
C - - TYPE DOUBLE PRECISION
C
      IF (NTYPE.EQ.5)  THEN
         DO 1 I=1,NBFR
         NUMREF = NOFR(1,I)
         NUMDL  = NOFR(2,I)
         DO 1 J=1,NOE
         IF (NREF(J).EQ.NUMREF)  THEN
            NB              = NB+1
            NUMERO(1,NB) = 1
            NUMERO(2,NB) = J
            NUMERO(3,NB) = NUMDL
            DVALEU(  NB) = 0.D0
            IF (NBCLRF.GT.0)  DVALEU(NB) = DVAL(I)
         END IF
    1    CONTINUE
*
         NBVAL = NB
         DO 3 I=1,NBNDBL
         NOD = NUND(1,I)
         IDL = NUND(2,I)
         DO 2 K=1,NBVAL
         IF (NUMERO(2,K).EQ.NOD)  THEN
            IF (NUMERO(3,K).EQ.IDL)  THEN
               DVALEU(K) = DVALND(I)
               GOTO 3
            END IF
         END IF
    2    CONTINUE
         NB           = NB+1
         NUMERO(1,NB) = 1
         NUMERO(2,NB) = NOD
         NUMERO(3,NB) = IDL
         DVALEU(  NB) = DVALND(I)
    3    CONTINUE
*
         DO 4 I=1,NB-1
         DO 4 J=1,NB-I
         L = J+1
         IF (NUMERO(2,J).GT.NUMERO(2,L))  THEN
            NAX1 = NUMERO(2,J)
            NAX2 = NUMERO(3,J)
            AUX0 = DVALEU(  J)
            NUMERO(2,J) = NUMERO(2,L)
            NUMERO(3,J) = NUMERO(3,L)
            DVALEU(  J) = DVALEU(  L)
            NUMERO(2,L) = NAX1
            NUMERO(3,L) = NAX2
            DVALEU(  L) = AUX0
         END IF
    4    CONTINUE
C
C - - TYPE SIMPLE PRECISION
C
      ELSE
         DO 5 I=1,NBFR
         NUMREF = NOFR(1,I)
         NUMDL  = NOFR(2,I)
         DO 5 J=1,NOE
         IF (NREF(J).EQ.NUMREF)  THEN
            NB           = NB+1
            NUMERO(1,NB) = 1
            NUMERO(2,NB) = J
            NUMERO(3,NB) = NUMDL
            RVALEU(  NB) = 0.
            IF (NBCLRF.GT.0)  RVALEU(NB) = RVAL(I)
         END IF
    5    CONTINUE
*
         NBVAL = NB
         DO 7 I=1,NBNDBL
         NOD = NUND(1,I)
         IDL = NUND(2,I)
         DO 6 K=1,NBVAL
         IF (NUMERO(2,K).EQ.NOD)  THEN
            IF (NUMERO(3,K).EQ.IDL)  THEN
               RVALEU(K) = RVALND(I)
               GOTO 7
            END IF
         END IF
    6    CONTINUE
         NB           = NB+1
         NUMERO(1,NB) = 1
         NUMERO(2,NB) = NOD
         NUMERO(3,NB) = IDL
         RVALEU(  NB) = RVALND(I)
    7    CONTINUE
*
         DO 8 I=1,NB-1
         DO 8 J=1,NB-I
         L = J+1
         IF (NUMERO(2,J).GT.NUMERO(2,L))  THEN
            NAX1 = NUMERO(2,J)
            NAX2 = NUMERO(3,J)
            AUX1 = RVALEU(  J)
            NUMERO(2,J) = NUMERO(2,L)
            NUMERO(3,J) = NUMERO(3,L)
            RVALEU(  J) = RVALEU(  L)
            NUMERO(2,L) = NAX1
            NUMERO(3,L) = NAX2
            RVALEU(  L) = AUX1
         END IF
    8    CONTINUE
      END IF
C
      END
