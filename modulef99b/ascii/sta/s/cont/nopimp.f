      SUBROUTINE NOPIMP (M,NOMGEN,LONG,CTITRE)
C
C***********************************************************************
C     BUT : IMPRESSION DES PREMIERES DONNEES.
C-----------------------------------------------------------------------
C     PROGRAMMEUR  J.-C. LATIL  CNRS-LMA, OCTOBRE 1990                 :
C-----------------------------------------------------------------------
C
      CHARACTER*72    CTITRE,NOMFIC,NOMGEN
      LOGICAL         NILOG1,SERVAR
      INTEGER         M(*)
      COMMON /CTFLOG/ NILOG1(15)
C
C - - TITRE
C
      IW     = IINFO ('I')
      WRITE (IW,'(//10X,16(1H-),28X,16(1H-)/28X,''GYPTIS : MISE EN DONNE
     .ES''/10X,16(1H-),28X,16(1H-)//)')
      WRITE (IW,'(4X,72(1H+)/4X,''* '',A/6X,70(1H-)///)')  CTITRE
C
C - - IMPRESSION DU NOM DU FICHIER ET DU NIVEAU DE LA S.D. NOPO
C
      CALL TROUVE (NTY,'*NO1',IANOM,LNOM,NUMC,M)
      CALL TROUVE (NTY,'*NI1',IANIV,LNIV,NUMC,M)
*
      CALL IDTANO (M(IANOM),NOMFIC)
      WRITE (IW,'('' * NOM DU FICHIER DU MAILLAGE (S.D. NOPO DE NIVEAU''
     .,I3,'' ) :''/3X,54(1H-)/3X,A)')  M(IANIV),NOMFIC
C
C - - IMPRESSION DU NOM GENERIQUE DES FICHIERS
C
      LONG = 0
      DO 1 I=72,1,-1
      IF (NOMGEN(I:I).NE.' ')  THEN
         LONG = I
         GOTO 2
      END IF
    1 CONTINUE
    2 WRITE (IW,'(/'' * NOM GENERIQUE DES FICHIERS DU PROBLEME : ''/3X,A
     .//)')  NOMGEN(:LONG)
C
C - - INITIALISATION DU COMMUN /CTFLOG/
C
      SERVAR = NILOG1(12)
      DO 3 I=1,15
    3 NILOG1(I) = .FALSE.
      NILOG1(12) = SERVAR
C
      END
