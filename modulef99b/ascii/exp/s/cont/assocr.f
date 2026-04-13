      SUBROUTINE ASSOCR (M,NIMUAR)
C
C***********************************************************************
C     BUT : ASSOCIATION DES TABLEAUX LIMLIG ET LIMCOL A LA S.D.S. MUA-R.
C-----------------------------------------------------------------------
C     PROGRAMMEUR  J.-C. LATIL  CNRS-LMA, AVRIL 1990                   :
C-----------------------------------------------------------------------
C
      CHARACTER*4     CHAR4,NOM1,NOM2,TXT1*72,TXT2*72
      INTEGER         M(*),NCMUA(19),TITRE1(18),TITRE2(18)
      COMMON /ALMUA / NEMUA ,NMUA0,IAMUA0,LMUA0, NMUA1,IAMUA1,LMUA1,
     .                       NMUA2,IAMUA2,LMUA2, NMUA3,IAMUA3,LMUA3,
     .                       NMUA4,IAMUA4,LMUA4, NMUA5,IAMUA5,LMUA5
      EQUIVALENCE     (NCMUA(1),NEMUA),(TXT1,TITRE1(1)),(TXT2,TITRE2(1))
C
      M(IAMUA0+31) =  2
      LMUA1        = 44
      CALL READRE (1,CHAR4 (NMUA1),IAMUA1,LMUA1,M,NS)
C
      NOM1         = CHAR4 ('*LR0')
      CALL TROUVE (NTY,NOM1,IALIGN,LLIGN,NUMC,M)
      M(IAMUA1   ) = ICHAR4 (NOM1)
      M(IAMUA1+ 1) = IALIGN
      M(IAMUA1+ 2) = LLIGN
      M(IAMUA1+ 3) = NTY
      TXT1         = 'LIMLIG : DEBUTS DES COLONNES DE A'
      CALL TRTATA (TITRE1,M(IAMUA1+4),18)
*
      NOM2         = CHAR4 ('*CR0')
      CALL TROUVE (NTY,NOM2,IACOLN,LCOLN,NUMC,M)
      M(IAMUA1+22) = ICHAR4 (NOM2)
      M(IAMUA1+23) = IACOLN
      M(IAMUA1+24) = LCOLN
      M(IAMUA1+25) = NTY
      TXT2         = 'LIMCOL : LIMITES EN COLONNES DES LIGNES DE A'
      CALL TRTATA (TITRE2,M(IAMUA1+26),18)
C
      CALL SAUCSD (M,'MUA ',NIMUAR,NCMUA,19,NCSD,IACSD)
C
      IMPRE = IINFO ('BAVARD')
      IF (IMPRE.GT.10)  THEN
         IMPRIM = IINFO ('I')
         WRITE (IMPRIM,'(/'' STRUCTURE DE DONNEES MUA-R DE NIVEAU '',I2/
     .)')               NIMUAR
         WRITE (IMPRIM,'('' PREMIER   TABLEAU ASSOCIE : '',A/''     ADRE
     .SSE : '',I6,''  LONGUEUR : '',I6,''  TYPE : '',I6)')
     .                  NOM1,(M(IAMUA1+I),I=1,3)
         WRITE (IMPRIM,'(5X,A)')  TXT1(:33)
         WRITE (IMPRIM,'('' SECOND    TABLEAU ASSOCIE : '',A/''     ADRE
     .SSE : '',I6,''  LONGUEUR : '',I6,''  TYPE : '',I6)')
     .                  NOM2,(M(IAMUA1+I),I=23,25)
         WRITE (IMPRIM,'(5X,A)')  TXT2(:44)
      END IF
C
      END
