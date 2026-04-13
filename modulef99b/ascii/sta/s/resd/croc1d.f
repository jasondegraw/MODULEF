      SUBROUTINE CROC1D(MUDL,AE,NTDL,EPS,NENTRE,IMPRE,AS,NRETOU)
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C   BUT: FACTORISER UNE MATRICE SYMETRIQUE INVERSIBLE SOUS LA
C   ---  FORME  A = L * D * TL  DITE DE CROUT
C        L EST TRIANGULAIRE INFERIEURE A DIAGONALE UNITE
C        D EST DIAGONALE. A0 PUIS D,L SONT STOCKEES SOUS FORME PROFIL
C        C-A-D PAR LIGNES DU 1-ER COEFFICIENT NON NUL AU COEFFICIENT
C        DIAGONAL.
C        A0 ET A=(L,D) EN SORTIE,PEUVENT ETRE CONFONDUES EN ENTREE
C
C        VERSION REELLE SIMPLE PRECISION
C
C   PARAMETRES D ENTREE:
C   --------------------
C   MUDL   : POINTEUR SUR LE COEFFICIENT DIAGONAL DE D.L
C            MUDL(1) = 0 , MUDL(I+1) = ADRESSE DANS A DU I-EME COEF DIAG
C                                      DIAGONAL SI A NON DIAGONALE
C                        , MUDL( 2 ) = NTDL SI DIAGONALE
C            SI A EST DIAGONALE AUCUNE FACTORISATION N EST FAITE
C   A0     : MATRICE A FACTORISER L * TL STOCKAGE PROFIL
C   NTDL   : ORDRE DE LA MATRICE A
C   EPS    : PRECISION DES MOTS-MEMOIRE
C   NENTRE : =0 RETOUR AU PROGRAMME APPELANT SI PIVOT<EPS
C            =1 LES CALCULS SE POURSUIVENT SAUF SI PIVOT<0
C   IMPRE  : PARAMETRE D IMPRESSION
C
C   PARAMETRES DE SORTIE :
C   ---------------------
C   A      : MATRICE FACTORISEE L SI NON DIAGONALE
C            MATRICE EGALE A A0 SI DIAGONALE > 0 ( MUDL(2)=NTDL )
C   NRETOU : 0 SI AUCUN PIVOT<EPS
C            1 SI AU MOINS UN PIVOT<EPS
C   ON ENTEND PAR PIVOT (A0(IDIAGONAL)-SA)/A0(IDIAGONAL)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C   PROGRAMMEUR: MARINA VIDRASCU INRIA 1989
C  ...................................................................
      DOUBLE PRECISION AE,AS,TE,S,DDOT,XII
      DIMENSION MUDL(0:NTDL),AE(*),AS(*),TE(10000)
  100 FORMAT(' ** RESULTATS A VERIFIER : LE COEFFICIENT DIAGONAL DU DL'
     +      ,I6,' EST INFERIEUR AU SEUIL DE PRECISION')
      IMPRIM = IINFO('I')
      NRETOU = 0
      EPS0 = SQRT(EPS)
      II    = MUDL(1)
      IF ( II .EQ. NTDL ) THEN
C     -- MATRICE DIAGONALE --
         DO 1 I=1,NTDL
            IF ( AE(I) .LE. EPS ) THEN
               NRETOU = 1
               WRITE (IMPRIM,100) I
            ELSE
               AS(I) = AE(I)
            END IF
    1    CONTINUE
      ELSE
C        -- MATRICE SYMETRIQUE  --
         AS(1) = AE(1)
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
               S      = DDOT(JJ-JMIMAX,AS(JMIMAX),1,
     &                       TE(JMIMAX+JID-IMI+1),1)
               TE(IJ-IMI+1)     =  AE(IJ) - S
               AS(IJ) =  TE(IJ-IMI+1) / AS(JJ)
               XII   = XII + AS(IJ)*TE(IJ-IMI+1)
    3       CONTINUE
            XII = AE(II)  - XII
            IF ( ABS(XII) .LT. EPS0*ABS(AE(II))) THEN
               IF(IMPRE.GT.6)WRITE (IMPRIM,100) I
               NRETOU = NRETOU+1
               XII = ABS(AE(II))
            END IF
            AS(II) = XII
   4     CONTINUE
      ENDIF
      IF (NRETOU.NE.0) WRITE(IMPRIM,105) NRETOU
105   FORMAT(' WARNING CROC1D :',I6,'PIVOTS PETITS')
      END
