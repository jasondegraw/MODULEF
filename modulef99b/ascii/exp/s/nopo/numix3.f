      SUBROUTINE NUMIX3(NE,NOE,NP,NCOPNP,NDIM,NNEW,NOP5,XNOP4,NP5S,
     +            XNP4S)
C     ............................................................
      DIMENSION NOP5(*),NP5S(*),XNOP4(NDIM,NP),XNP4S(NDIM,NP),
     +          NNEW(NOE)
C     MODIFIER LES COORDONNEES SI NOEUDS ET POINTS COINCIDENT
C
      IF (NCOPNP .EQ. 1) THEN
         DO 1 J = 1,NP
         DO 1 I = 1,NDIM
            XNP4S(I,NNEW(J)) = XNOP4(I,J)
 1       CONTINUE
      END IF
      IA = 0
      DO 2 NEL = 1,NE
         NNO  = NOP5(IA+4)
         NMAE = NOP5(IA+2)
         DO 4 J=1,NNO
            NP5S(IA+J+4) = NNEW(NOP5(IA+J+4))
    4    CONTINUE
         IA = IA + NNO +4
         IF (NCOPNP .NE. 1) IA = IA+NOP5(IA+1) +1
         IA = IA + NMAE
 2    CONTINUE
      END
