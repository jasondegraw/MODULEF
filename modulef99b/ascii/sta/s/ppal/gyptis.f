      PROGRAM GYPTIS
*     LOGICIEL ELEMENTS FINIS VERSION 2.0
*
************************************************************************
*                                                                      *
*     RESOLUTION DE PROBLEMES ELASTIQUES DE CONTACT/FROTTEMENT         *
*     JEAN-CLAUDE LATIL                                                *
*     LABORATOIRE DE MECANIQUE ET ACOUSTIQUE CNRS MARSEILLE            *
*                                                                      *
************************************************************************
*
      PARAMETER        (LM = 1 000 000)
      INTEGER          M(LM)
      DOUBLE PRECISION DM
      EQUIVALENCE      (M(1),DM)
C
      IMPRE = 1
      NNN   = 0
      CALL ESPION('GYPTIS')
      CALL INITIS (M,LM,IMPRE,NNN)
C
      CALL ELASTI (M)
C
      END
