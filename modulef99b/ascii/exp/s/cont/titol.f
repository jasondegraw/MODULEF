      SUBROUTINE TITOL (FLECHE)
C
C***********************************************************************
C     BUT : IMPRESSION D'UN TITRE EN DEBUT DE TRAVAIL.
C-----------------------------------------------------------------------
C     PROGRAMMEUR  J.-C. LATIL  CNRS-LMA, NOVEMBRE 1991                :
C-----------------------------------------------------------------------
C
      INTEGER  FLECHE
C
      IMPRIM = IINFO ('I')
      GOTO (1,2,3,4,5), FLECHE
C
C - - LOGICIEL GYPTIS
C
    1 WRITE (IMPRIM,'(
     .20X,'' GGGG  Y   Y  PPPP   TTTTT  II    SSSS''/
     .20X,''G       Y Y   P   P    T    II   S    ''/
     .20X,''G  GG    Y    PPPP     T    II    SSS ''/
     .20X,''G   G    Y    P        T    II       S''/
     .20X,'' GGG     Y    P        T    II   SSSS ''/
     .20X,''************* GYPTIS 2.0 *************''/)')
      RETURN
C
C - - LOGICIEL EUXENE
C
    2 WRITE (IMPRIM,'(
     .20X,''EEEEE  U   U  X   X  EEEEE  N   N  EEEEE''/
     .20X,''E      U   U   X X   E      NN  N  E    ''/
     .20X,''EEE    U   U    X    EEE    N N N  EEE  ''/
     .20X,''E      U   U   X X   E      N  NN  E    ''/
     .20X,''EEEEE   UUU   X   X  EEEEE  N   N  EEEEE''/
     .20X,''************** EUXENE 2.1 **************''/)')
      RETURN
C
C - - LOGICIEL GENMAL
C
    3 WRITE (IMPRIM,'(
     .20X,'' GGGG  EEEEE  N   N  M   M    A    L    ''/
     .20X,''G      E      NN  N  MM MM   A A   L    ''/
     .20X,''G  GG  EEE    N N N  M M M  AAAAA  L    ''/
     .20X,''G   G  E      N  NN  M   M  A   A  L    ''/
     .20X,'' GGG   EEEEE  N   N  M   M  A   A  LLLLL''/
     .20X,''************** GENMAL 1.0 **************''/)')
      RETURN
C
C - - LOGICIEL AMIRAR
C
    4 WRITE (IMPRIM,'(
     .20X,''  A     M   M   II   RRRR      A     RRRR''/
     .20X,'' A A    MM MM   II   R   R    A A    R   R ''/
     .20X,''AAAAA   M M M   II   RRRR    AAAAA   RRRR  ''/
     .20X,''A   A   M   M   II   R  R    A   A   R  R  ''/
     .20X,''A   A   M   M   II   R   R   A   A   R   R ''/
     .20X,''************ AMIRAR VERSION 1.0 ***********''/)')
      RETURN
C
C - - LOGICIEL MATIMP
C
    5 WRITE (IMPRIM,'(
     .20X,''M   M    A    TTTTT  II  M   M  PPPP ''/
     .20X,''MM MM   A A     T    II  MM MM  P   P''/
     .20X,''M M M  AAAAA    T    II  M M M  PPPP ''/
     .20X,''M   M  A   A    T    II  M   M  P    ''/
     .20X,''M   M  A   A    T    II  M   M  P    ''/
     .20X,''********* MATIMP VERSION 1.0 ********''/)')
      RETURN
C
      END
