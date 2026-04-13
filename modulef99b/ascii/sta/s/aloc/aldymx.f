      SUBROUTINE ALDYMX (M,L)
      INTEGER M(*),L
C-----------------------------------------------------------------------
C     BUT : DONNER LA TAILLE DU PLUS GRAND  SOUS TABLEAU ALLOUABLE
C-----------------------------------------------------------------------
C     IN : M(1:LM) TABLEAU DANS LEQUEL ON VEUT ALLOUER LES SOUS TABLEAUX
C     OUT: L TAILLE DU PLUS GRAND TABLEAU ALLOUABLE
C-------------------------------------------------------------
C    PROGRAMMEUR F.HECHT INRIA LE 13/05/1985
C
      INTEGER NNN,IOUT
      PARAMETER (NNN=5,IOUT=6)
      INTEGER I,LM
      LOGICAL ERREUR
      LM=M(2)
      ERREUR = .FALSE.
      I=M(3)
      L=0
10    CONTINUE
      IF(I.GT.LM.OR.I.LE.0) THEN
        ERREUR=.TRUE.
      ELSEIF(I.NE.1) THEN
        ERREUR = M(I).GT.0.OR.M(I+3).LE.0.OR.M(I+3).GT.LM-2
        IF(.NOT.ERREUR) THEN
          ERREUR = M(M(I+3)+2).NE.I
          IF(.NOT.ERREUR) THEN
          L = MAX(-M(I)-I-4,L)
          I=M(I+2)
            GOTO 10
          ENDIF
        ENDIF
      ENDIF
      IF(ERREUR) THEN
        WRITE (M(IOUT),*) 'FATAL ERROR ALDYMX :FREE LINKS'
     &                   ,' ARE WRONG'
        CALL ALDYIM (M)
        WRITE (M(IOUT),*) 'FATAL ERROR ALDYMX :FREE LINKS'
     &                   ,' ARE WRONG'
        L=0
        RETURN
      ENDIF
      END
