      SUBROUTINE CHMC1D(MUDL,AE,NTDL,EPS,NENTRE,IMPRE,AS,NRETOU)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT : FACTORISER 'CHOLESKY' LA MATRICE PROFIL AE DANS AS
C  ---
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  VOIR CHMC1R ( BIBLIOTHEQUE RESR )
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PROGRAMMEUR : F HECHT JUIN 84 INRIA
C  ...................................................................
      COMMON/UNITES/LECTEU,IMPRIM,FILUNI(30)
      INTEGER NTDL,MUDL(0:NTDL)
      DOUBLE PRECISION XII,S,AE(*),AS(*)
  100 FORMAT(' ** RESULTATS A VERIFIER : LE COEFFICIENT DIAGONAL DU DL'
     +      ,I6,' EST INFERIEUR AU SEUIL DE PRECISION')
  200 FORMAT(' %% ERREUR CHMC1D : LE COEFFICIENT DIAGONAL DU DL',I6,
     +      ' EST NEGATIF !'/' MATRICE FACTORISEE')
C
      NRETOU = 0
      AS(1) = SQRT(AE(1))
      II    = MUDL(1)
      IF ( II .EQ. NTDL ) THEN
C     -- MATRICE DIAGONALE --
         DO 1 I=1,NTDL
            IF ( AE(I) .LE. 0.D00 ) THEN
               NRETOU = 1
               WRITE (IMPRIM,200) I
            ELSE
               AS(I) = SQRT(AE(I))
            END IF
    1    CONTINUE
      ELSE
C        -- MATRICE SYMETRIQUE  --
         DO 4 I=2,NTDL
            XII = 0
            IMI = II+1
            II  = MUDL(I)
            ID  = I - II
            JJ  = MUDL(IMI+ID-1)
            DO 3 IJ =IMI,II-1
               J   = IJ+ID
               JMI = JJ+1
               JJ  = MUDL(J)
               JID = J - JJ -ID
               S = 0
               DO 2 KJ = MAX( JMI , IMI-JID )  ,  JJ-1
                  S = S + AS( KJ ) * AS( KJ + JID )
    2          CONTINUE
               AS(IJ) = ( AE(IJ) - S ) / AS(JJ)
               XII   = XII + AS(IJ) * AS(IJ)
    3       CONTINUE
            XII = AE(II)  - XII
            IF ( XII .LE. EPS*ABS(AE(II))) THEN
               WRITE (IMPRIM,100) I
               NRETOU = 1
            END IF
            AS(II) = SQRT ( XII )
    4     CONTINUE
      ENDIF
      END
