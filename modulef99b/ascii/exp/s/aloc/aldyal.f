      SUBROUTINE ALDYAL (M,L,P)
C-----------------------------------------------------------------------
C     BUT : ALLOUE  UN SOUS TABLEAU
C-----------------------------------------------------------------------
C     IN : M(1:LM) TABLEAU DANS LEQUEL ON VEUT ALLOUE DES SOUS TABLEAUX
C          L       LONGUEUR DU SOUS TABLEAU
C     OUT: P       ADRESSE DU SOUS TABLEAU DANS M OU 0 SI ERREURS
C-----------------------------------------------------------------------
C    PROGRAMMEUR F.HECHT INRIA LE 13/05/1985
C
      INTEGER NNN,IOUT
      PARAMETER (NNN=5,IOUT=6)
      INTEGER M(*),L
      INTEGER I,LM,P
      LOGICAL ERREUR
      IF(L.LE.0) THEN
       WRITE (M(IOUT),*) 'WARNING: YOU WANT TO ALLOCATE '
     &       ,'AN ARRAY WITH A NEGATIVE OR NUL SIZE',L
       P=0
       RETURN
      ENDIF
      LM=M(2)
      ERREUR = .FALSE.
      I=M(3)
10    CONTINUE
      IF(I.GT.LM.OR.I.LE.0) THEN
        ERREUR=.TRUE.
      ELSEIF(I.NE.1) THEN
        ERREUR = M(I).GT.0.OR.M(I+3).LE.0.OR.M(I+3).GT.LM-2
        IF(.NOT.ERREUR) THEN
          ERREUR = M(M(I+3)+2).NE.I
          IF(.NOT.ERREUR) THEN
            IF(-M(I)-I-4 .GT.L) THEN
C             ON ALLOUE
              P = I + 4
              IF(M(NNN).GE.3) WRITE (M(IOUT),*) ' WE ALLOCATE AT ',P
     &              ,' , SIZE =',L
              M(I) = - M(I)
              M(M(I+3)+2) = M(I+2)
              M(M(I+2)+3) = M(I+3)
              M(I+2) = 0
              M(I+3) = L
              CALL ALDYAJ (M,L,P)
              RETURN
            ENDIF
            I=M(I+2)
            GOTO 10
          ENDIF
        ENDIF
      ENDIF
      IF(ERREUR) THEN
        WRITE (M(IOUT),*) 'FATAL ERROR ALDYAL :FREE LINKS '
     &                   ,'ARE WRONG'
        CALL ALDYIMC (M)
        WRITE (M(IOUT),*) 'FATAL ERROR ALDYAL :FREE LINKS '
     &                   ,'ARE WRONG'
      ELSE
        WRITE (M(IOUT),*) ' FATAL ERROR ALDYAL ; THE ARRAY IS FULL '
        WRITE (M(IOUT),*) '                     WE CANNOT ALLOCATE'
     &                    ,L,' WORDS '
        CALL ALDYIMC (M)
        WRITE (M(IOUT),*) ' FATAL ERROR ALDYAL :THE ARRAY IS FULL '
        WRITE (M(IOUT),*) '                     WE CANNOT ALLOCATE '
     &                    ,L,' WORDS '
      ENDIF
      P=0
      END
