      SUBROUTINE DRCH1R(MUDL,A,BE,NTDL,NDSM,NIVEAU,BS)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT : DESCENTE ET/OU REMONTEE D'UN SYSTEME LINEAIRE ( CHOLESKY )
C  ---
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  IN :
C  --
C  MUDL,A,NTDL : POINTEUR,MATRICE ET SON ORDRE
C  BE          : LES NDSM SECONDS MEMBRES
C  NDSM        : NOMBRE DE CAS DE CHARGE
C  NIVEAU      : = 0 REMONTEES
C              : = 1 DESCENTES
C              : > 1 DESCENTES ET REMONTEES
C  OUT :
C  ---
C  BS          : LE RESULTAT ( SI NIVEAU > 1 ON PEUT ECRASER )
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PROGRAMMEUR : F HECHT JUIN 84 INRIA
C                MODIFIE MARINA VIDRASCU INRIA
C  ...................................................................
      INTEGER  MUDL(0:*)
      DIMENSION A(*),BE(NDSM,*),BS(NDSM,*)
C      IMPIM = IINFO('I')     OPTIM
      II = MUDL(1)
      IF ( II .EQ. NTDL ) THEN
C     -- MATRICE DIAGONALE  --
         IF ( NIVEAU .NE. 0 ) THEN
C        -- DESCENTES  --
            DO 2 NCAS=1,NDSM
               DO 1 I=1,NTDL
                  BS(NCAS,I) = BE(NCAS,I) / A(I)
    1          CONTINUE
    2       CONTINUE
         END IF
         IF ( NIVEAU .EQ. 1 ) RETURN
C        -- REMONTEES  --
            DO 4 NCAS=1,NDSM
               DO 3 I=1,NTDL
                  BS(NCAS,I) = BS(NCAS,I) / A(I)
    3          CONTINUE
    4       CONTINUE
      ELSE
C     -- MATRICE SYMETRIQUE  --
         IF ( NIVEAU .NE. 0 ) THEN
C        -- DESCENTES  --
            DO 20 I=1,NTDL
               IJ = II + 1
               II = MUDL(I)
               KJ = I  - II
               DO 15 NCAS=1,NDSM
                  Y = SDOT(II-IJ,A(IJ),1,BS(NCAS,IJ+KJ),NDSM)
                  BS(NCAS,I) = ( BE(NCAS,I) - Y ) / A(II)
15             CONTINUE
20          CONTINUE
         END IF
         IF ( NIVEAU .EQ. 1 ) RETURN
C        --  REMONTEES  --
            IJ = MUDL(NTDL) + 1
            DO 40 I = NTDL , 1 , -1
               II = IJ - 1
               IJ = MUDL(I-1) + 1
               KJ =  II - I
               DO 35 NCAS=1,NDSM
                  BS(NCAS,I) =  BS(NCAS,I) / A(II)
                  S = -BS(NCAS,I)
                  CALL SAXPY(I-IJ+KJ,S,A(IJ),1,BS(NCAS,IJ-KJ),NDSM)
35             CONTINUE
40          CONTINUE
      ENDIF
      END
