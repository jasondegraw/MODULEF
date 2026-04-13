      SUBROUTINE AIGUN0(M,IA2,IA4,IA5,NE,NP,SIMP,ELEM,VOIS,
     +                  POAR,TRIAR)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT   :  CONVERTIR LA S.D. NOPO EN STRUCTURE SIMP,VOIS ET ELEM
C  ---   ELEM : NDSDE  REFA1 REFA2 REFA3 REFS1 REFS2 REFS3
C        WARNING : ARETE 1 EN FACE DE SOMMET 1
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PROGRAMMEUR : P.L. GEORGE
C  ...................................................................
      INTEGER M(*)
      INTEGER SIMP(3,NE),VOIS(3,NE),ELEM(7,NE)
      INTEGER POAR(2,3*NE),TRIAR(3*NE)
      INTEGER S1,S2,S3,NONO(20),NOPO(20),NREF(26)
      REAL COORP(60)
C
      IA = IA5
      IMPRE = IINFO('BAVARD')
C     --------------------------------------
C     ------   REMPLIR SIMP ET ELEM   ------
C     --------------------------------------
      NOCODE = NP + 1
      DO 2 I=1,NE
         CALL CLNOPO(M,M,IA2,IA4,IA,NCGE,NDSDE,NNO,NONO,NPO,NOPO,
     +               COORP,NREF)
C        NCGE EST SUPPOSE EGAL A 3 PARTOUT (DEJA VERIFIE) !!!
         DO 1 J=1,3
            SIMP(J,I) = NONO(J)
            ELEM(J+4,I) = NREF(J)
    1    CONTINUE
         ELEM(1,I) = NDSDE
         ELEM(2,I) = NREF(5)
         ELEM(3,I) = NREF(6)
         ELEM(4,I) = NREF(4)
C
         S1 = SIMP(1,I)
         S2 = SIMP(2,I)
         S3 = SIMP(3,I)
         I1 = 3*(I-1) + 1
         POAR(1,I1) = I
         POAR(2,I1) = 1
         TRIAR(I1)  = MIN(S2,S3) + NOCODE*MAX(S2,S3)
         I1 = 3*(I-1) + 2
         POAR(1,I1) = I
         POAR(2,I1) = 2
         TRIAR(I1)  = MIN(S1,S3) + NOCODE*MAX(S1,S3)
         I1 = 3*I
         POAR(1,I1) = I
         POAR(2,I1) = 3
         TRIAR(I1)  = MIN(S1,S2) + NOCODE*MAX(S1,S2)
    2 CONTINUE
C     ----------------------------
C     ------   CREER VOIS   ------
C     ----------------------------
      LONG = 3 * NE
      CALL TRIRE5(TRIAR,POAR,LONG)
      DO 4 I=1,NE
         DO 3 J=1,3
            VOIS(J,I) = NE+1
    3    CONTINUE
    4 CONTINUE
      I = 1
    5 CONTINUE
      IF ( I .LT. LONG ) THEN
         I1 = I + 1
         NCOD1 = TRIAR(I)
         NCOD2 = TRIAR(I1)
         IF ( NCOD1 .EQ. NCOD2 ) THEN
            IEL1 = POAR(1,I)
            J1   = POAR(2,I)
            IEL2 = POAR(1,I1)
            J2   = POAR(2,I1)
            VOIS(J1,IEL1) = IEL2
            VOIS(J2,IEL2) = IEL1
            I = I + 2
         ELSE
            IEL = POAR(1,I)
            J   = POAR(2,I)
            VOIS(J,IEL) = 0
            I = I + 1
         END IF
         GO TO 5
      ELSE IF ( I .EQ. LONG ) THEN
         IEL = POAR(1,I)
         J   = POAR(2,I)
         VOIS(J,IEL) = 0
      END IF
C
      IF ( IMPRE .GT. 5  .OR. IMPRE .LT. 0 ) THEN
         CALL CONTO2(NE,SIMP,VOIS)
      END IF
      END
