      SUBROUTINE CISOLE (NUMREF,NOP,NELR,NPARAM,NISO)
C
C***********************************************************************
C     BUT : PROBLEMES DE CONTACT/FROTTEMENT :
C           ATTRIBUTION D'UN NUMERO DE REFERENCE DE CONTACT A UN NOEUD
C           DE CONTACT DEFINI ISOLEMENT : ON PREND LE NUMERO DE
C           REFERENCE DE CONTACT DE L'ARETE D'UN ELEMENT QUI EST
C           REFERENCE EN CONTACT ET QUI LUI EST CONNECTE.
C-----------------------------------------------------------------------
C     AUTEUR  J.-C. LATIL  CNRS-LMA, EQUIPE MMN, FEVRIER 1992          :
C-----------------------------------------------------------------------
C
      INTEGER          INUM(6),NELR(7,NEFR),NISO(2,NBNDNR),NOP(3,NE),
     .                 NPARAM(3,NE),NUMREF(NBZC)
      COMMON /CTFPAR/  CTFPA1,NOE,NE,CTFPA2(2),NBZC,CTFPA3(3),NEFR,
     .                 CTFPA4(5)
      COMMON /CTFINT/  CTFIN1(5),NBNDNR,CTFIN2(5)
      DATA             INUM /4,2,2,3,3,4/
C
      DO 4 K=1,NBNDNR
      NOD = NISO(1,K)
      DO 3 J=1,NE
      DO 3 I=1,3
      IF (NOP(I,J).EQ.NOD)  THEN
         IAR2 = 2*I
         IAR1 = IAR2-1
         DO 2 L=1,NEFR
         IF (NELR(1,L).EQ.J)  THEN
            NMAE = NPARAM(1,J)
            IF (NMAE.EQ.7)  THEN
               DO 1 M=1,NBZC
               NOREF = NUMREF(M)
               IF (NELR(INUM(IAR1),L).EQ.NOREF .OR.
     .             NELR(INUM(IAR2),L).EQ.NOREF     )  THEN
                  NISO(2,K) = NOREF
                  GO TO 4
               END IF
    1          CONTINUE
            END IF
         END IF
    2    CONTINUE
      END IF
    3 CONTINUE
    4 CONTINUE
C
      END
