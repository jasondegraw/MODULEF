      SUBROUTINE LIBCDP(DONNEE)
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C           S.P. LIBCDP          (FORMAT LIBRE)
C           -----------
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C BUT :
C     LECTURE D'UNE DONNEE DE TYPE COMPLEXE DOUBLE PRECISION
C
C PARAMETRE DE SORTIE :
C     DONNEE  : DONNEE LUE
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C PROGRAMMEUR : PATRICK LAUG ; INRIA 954 90 20 POSTE 508
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C SI NECESSAIRE, AJOUTER CE S.P. EN S'INSPIRANT DE LIBCSP
C LE TYPE COMPLEXE DOUBLE PRECISION N'EXISTE PAS EN FORTRAN 77
      CALL ARRET(99)
      END
