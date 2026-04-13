      SUBROUTINE DRCH1C(MUDL,A,BE,NTDL,NDSM,NIVEAU,BS)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT : DESCENTE ET/OU REMONTEE D'UN SYSTEME LINEAIRE ( CHOLESKY )
C  ---
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  VOIR DRCH1R ( BIBLIOTHEQUE RESR )
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C PROGRAMMEUR : TECHSONIC        TEL : 93 74 66 58
C D'APRES DRCH1D (F HECHT JUIN 84 INRIA)
C  ...................................................................
      COMMON/UNITES/LECTEU,IMPRIM,FILUNI(30)
      INTEGER  MUDL(0:*)
      COMPLEX A(*),BE(NDSM,*),BS(NDSM,*),Y
      II = MUDL(1)
      IF ( II .EQ. NTDL ) THEN
C     -- MATRICE DIAGONALE  --
         IF ( NIVEAU .NE. 0 ) THEN
C        -- DESCENTES  --
            DO 2 I=1,NTDL
               DO 1 NCAS=1,NDSM
                  BS(NCAS,I) = BE(NCAS,I) / A(I)
    1          CONTINUE
    2       CONTINUE
         END IF
         IF ( NIVEAU .EQ. 1 ) RETURN
C        -- REMONTEES  --
            DO 4 I=1,NTDL
               DO 3 NCAS=1,NDSM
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
                  Y  = 0
                  DO 10 IL=IJ,II-1
                     Y = Y +  A(IL) * BS(NCAS,IL+KJ)
   10             CONTINUE
                  BS(NCAS,I) = ( BE(NCAS,I) - Y ) / A(II)
   15          CONTINUE
   20       CONTINUE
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
                  DO 30 J = IJ-KJ , I - 1
                     BS(NCAS,J) = BS(NCAS,J) - A(J+KJ) * BS(NCAS,I)
   30             CONTINUE
   35          CONTINUE
   40       CONTINUE
      ENDIF
      END
