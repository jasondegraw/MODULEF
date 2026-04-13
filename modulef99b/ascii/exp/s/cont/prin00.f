      SUBROUTINE PRIN00 (TITRE,NOMGEN,NOMNOP,NOMFIC)
C
C***********************************************************************
C     BUT : ESCRIURE LAS DONADAS GENERALAS.
C-----------------------------------------------------------------------
C     PROGRAMMEUR  J.-C. LATIL  CNRS-LMA, OCTOBRE 1991                 :
C-----------------------------------------------------------------------
C
      CHARACTER*72    NOMGEN,NOMNOP,TITRE*80
      LOGICAL         AXISYM,OC,SERVAR
      INTEGER         NOMFIC(18)
      COMMON /CTFLOG/ CTFLO1,AXISYM,CTFLO2(9),SERVAR,CTFLO3(3)
      COMMON /CTFAIO/ OC,CTFAI1,NFDATA,CTFAI2(2)
C
      DO 1 I=80,1,-1
      IF (TITRE(I:I).NE.' ')  THEN
         LONGT = I
         GOTO 2
      END IF
    1 CONTINUE
    2 DO 3 I=72,1,-1
      IF (NOMGEN(I:I).NE.' ')  THEN
         LONGN = I
         GOTO 4
      END IF
    3 CONTINUE
    4 IF (LONGT.GT.70)  LONGT = 70
      WRITE (NFDATA,'(20X,''$ TITRE DU TRAVAIL :''/'''''''',A,'''''''')'
     .)     TITRE(:LONGT)
C
      IMPRE = IINFO ('BAVARD')
      WRITE (NFDATA,'(I15,10X,''$ NIVEAU DE BAVARDAGE'')')  IMPRE
C
      WRITE (NFDATA,'(20X,''$ NOM GENERIQUE DES FICHIERS :''/'''''''',A,
     .'''''''')')  NOMGEN(:LONGN)
C
      WRITE (NFDATA,'(L15,10X,''$ CONSERVATION DES S.D. INTERMEDIAIRES''
     .)')  SERVAR
C
      CALL IDTANO (NOMFIC,NOMNOP)
      DO 5 I=72,1,-1
      IF (NOMNOP(I:I).NE.' ')  THEN
         LONGN = I
         GOTO 6
      END IF
    5 CONTINUE
    6 WRITE (NFDATA,'(20X,''$ FICHIER DE LA S.D. NOPO :''/'''''''',A,
     .'''''''')')       NOMNOP(:LONGN)
C
      IF (.NOT.AXISYM)  THEN
         WRITE (NFDATA,'(L15,10X,''$ AXISYM, PROBLEME D''''ELASTICITE PL
     .ANE'')')       AXISYM
      ELSE
         WRITE (NFDATA,'(L15,10X,''$ AXISYM, PROBLEME A SYMETRIE DE REVO
     .LUTION'')')    AXISYM
      END IF
C
      END
