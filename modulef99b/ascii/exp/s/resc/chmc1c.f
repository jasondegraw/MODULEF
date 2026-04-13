      SUBROUTINE CHMC1C(MUDL,AE,NTDL,EPS,NENTRE,IMPRE,AS,NRETOU)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT : FACTORISER 'CHOLESKY' LA MATRICE PROFIL AE DANS AS
C  ---
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  VOIR CHMC1R ( BIBLIOTHEQUE RESR )
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C PROGRAMMEUR : TECHSONIC        TEL : 93 74 66 58
C               D'APRES CHMC1D (F HECHT JUIN 84 INRIA)
C  ...................................................................
      COMMON/UNITES/LECTEU,IMPRIM,FILUNI(30)
      INTEGER NTDL,MUDL(0:NTDL)
      COMPLEX XII,S,AE(*),AS(*)
  100 FORMAT(' ** RESULTATS A VERIFIER : LE COEFFICIENT DIAGONAL DU DL'
     +      ,I6,' EST INFERIEUR AU SEUIL DE PRECISION')
  200 FORMAT(' %% ERREUR CHMC1C : LE COEFFICIENT DIAGONAL DU DL',I6,
     +      ' EST NEGATIF !'/' MATRICE FACTORISEE')
C
      NRETOU = 0
      AS(1) = CSQRT(AE(1))
      II    = MUDL(1)
      IF ( II .EQ. NTDL ) THEN
C     -- MATRICE DIAGONALE --
         DO 1 I=1,NTDL
            AS(I) = CSQRT(AE(I))
    1    CONTINUE
      ELSE
C        -- MATRICE SYMETRIQUE  --
         DO 4 I=2,NTDL
            XII = (0.,0.)
            IMI = II+1
            II  = MUDL(I)
            ID  = I - II
            JJ  = MUDL(IMI+ID-1)
            DO 3 IJ =IMI,II-1
               J   = IJ+ID
               JMI = JJ+1
               JJ  = MUDL(J)
               JID = J - JJ -ID
               S = (0.,0.)
               DO 2 KJ = MAX( JMI , IMI-JID )  ,  JJ-1
                  S = S + AS( KJ ) * AS( KJ + JID )
    2          CONTINUE
               AS(IJ) = ( AE(IJ) - S ) / AS(JJ)
               XII   = XII + AS(IJ) * AS(IJ)
    3       CONTINUE
            XII = AE(II)  - XII
            IF ( CABS(XII) .LE. EPS*CABS(AE(II))) THEN
               WRITE (IMPRIM,100) I
               NRETOU = 1
            END IF
            AS(II) = CSQRT ( XII )
    4     CONTINUE
      ENDIF
      END
