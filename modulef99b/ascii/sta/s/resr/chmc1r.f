      SUBROUTINE CHMC1R(MUDL,AE,NTDL,EPS,NENTRE,IMPRE,AS,NRETOU)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT : FACTORISER "CHOLESKY" LA MATRICE PROFIL AE DANS AS
C  ---
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  IN :
C  --
C  MUDL,AE,NTDL : POINTEUR,MATRICE(SYMETRIQUE DEFINIE >0) ET SON ORDRE
C  EPS          : TEST POUR LES PIVOTS
C  NENTRE       : = 0 RETURN  SI PIVOT < EPS
C               : = 1 POUSUITE DU CALCUL
C  OUT :
C  ---
C  AS           : MATRICE FACTORISEE
C  NRETOU       : = 0 SI AUCUN PIVOT < EPS
C               : = 1 SINON
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PROGRAMMEUR : F HECHT JUIN 84 INRIA
C                MODIFIE MARINA VIDRASCU INRIA 1989
C  ...................................................................
      COMMON/UNITES/LECTEU,IMPRIM,FILUNI(30)
      INTEGER NTDL,MUDL(0:NTDL)
      REAL AE(*),AS(*)
  100 FORMAT(' ** RESULTATS A VERIFIER : LE COEFFICIENT DIAGONAL DU DL'
     &      ,I6,' EST INFERIEUR AU SEUIL DE PRECISION')
  200 FORMAT(' %% ERREUR CHMC1R : LE COEFFICIENT DIAGONAL DU DL',I6,
     &      ' EST NEGATIF !'/' MATRICE FACTORISEE')
C
      IMPRIM = IINFO('I')
      NRETOU = 0
      AS(1) = SQRT(AE(1))
      II    = MUDL(1)
      IF ( II .EQ. NTDL ) THEN
C     -- MATRICE DIAGONALE --
         DO 1 I=1,NTDL
            IF ( AE(I) .LE.0 ) THEN
               NRETOU = 1
               WRITE (IMPRIM,200) I
            ELSE
               AS(I) = SQRT(AE(I))
            END IF
    1    CONTINUE
      ELSE
C        -- MATRICE SYMETRIQUE  --
         DO 4 I=2,NTDL
            XII = 0.00
            IMI = II+1
            II  = MUDL(I)
            ID  = I - II
            JJ  = MUDL(IMI+ID-1)
            DO 3 IJ =IMI,II-1
               J   = IJ+ID
               JMI = JJ+1
               JJ  = MUDL(J)
               JID = J - JJ -ID
               JMIMAX = MAX( JMI , IMI-JID )
               S      = SDOT(JJ-JMIMAX,AS(JMIMAX),1,AS(JMIMAX+JID),1)
               AS(IJ) = ( AE(IJ) - S ) / AS(JJ)
               XII   = XII + AS(IJ)*AS(IJ)
    3       CONTINUE
            XII = AE(II)  - XII
            IF ( XII .LT. EPS*ABS(AE(II))) THEN
               WRITE (IMPRIM,100) I
               NRETOU = 1
            END IF
            AS(II) = SQRT ( XII )
   4     CONTINUE
      ENDIF
      END
