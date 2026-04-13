         SUBROUTINE TRIDIS(NUMFAC,LISTPO,NBFF)
C =====================================================================
C BUT : TRI DE LISTPO SUIVANT LA DISTANCE
C =====================================================================
C ======================================================================
C PROGRAMMEUR : A.GOLGOLAB INRIA 1988
C ======================================================================
C
      INTEGER NUMFAC(*),LISTPO(*),NBFF
C
      DO 4 I = 1 ,NBFF
         IPFN = NUMFAC(I)
         DO 5 J = I , NBFF
            IPFG = LISTPO(J)
            IF ( IPFN .EQ. IPFG ) THEN
               IF ( I .NE. J ) THEN
                  CALL SWAPI ( LISTPO(I),LISTPO(J) )
                  GOTO 4
               ENDIF
               GOTO 4
            ENDIF
5        CONTINUE
C        === PROBLEME ===
         CALL TILT
4     CONTINUE
      END
