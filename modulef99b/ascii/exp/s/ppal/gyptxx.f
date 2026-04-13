      PROGRAM GYPTXX
*     LOGICIAL ELEMENTS FINIS CONTACTE/FRETAMENT VERSION 2.0
*
************************************************************************
*                                                                      *
*      JOAN-GLAUDI LATIL                                               *
*      RESOLUCION ELEMENTS FINIS D'UN PROBLEMA DE CONTACTE/FRETAMENT : *
*      TRATAMENT INTERACTIU.                                           *
*      LABORATORI DE MECANICA E ACOUSTICA, MARSELHA                    *
*                                                                      *
************************************************************************
*
      PARAMETER        (LM = 1 500 000)
      INTEGER          M(LM)
      DOUBLE PRECISION DM
      EQUIVALENCE      (M(1),DM)
C
      IMPRE = 1
      NNN   = 0
      CALL ESPION('GYPTXX')
      CALL INITIS (M,LM,IMPRE,NNN)
C
      CALL GYPTIW (M)
C
      END
