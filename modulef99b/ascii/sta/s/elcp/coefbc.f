      SUBROUTINE   COEFBC(BB,CC,COTE)
C                                                                      *
C***********************************************************************
C     UNIVERSITE DE BRETAGNE OCCIDENTALE   ---   I.U.T. DE LORIENT     *
C***********************************************************************
C           LABORATOIRE DE GENIE MECANIQUE ET PRODUCTIQUE              *
C                        TEL 97.05.94.11                               *
C          CENTRE DE GENIE INDUSTRIEL  56520 GUIDEL-PLAGES             *
C***********************************************************************
C***********************************************************************
C                                                                      *
C     DATE:        22/01/91                                            *
C                                                                $     *
C     AUTEUR:      B-TATHI/G-RIO                                       *
C                                                                $     *
C     PROJET:      ELEMENT FINI PLAQUE MINCE _ MODULEF                 *
C                                                                $     *
C***********************************************************************
C***********************************************************************
C                                                                $     *
C     ''''''''''''''''''''''''''''''''''''''''''''''''''''''''''''     *
C     BUT: CALCUL DES COEFFICIENTS DE CONTINUITE BB ET CC              *
C                                                                      *
C                                                                $     *
C     ''''''''''''''''''''''''''''''''''''''''''''''''''''''''''''     *
C     VARIABLES:                                                       *
C                                                                      *
C                  ..................................... EN ENTREE     *
      DOUBLE PRECISION      COTE(2)
C                                                                      *
C                  ..................................... EN SORTIE     *
C                                                                      *
      DOUBLE PRECISION      BB(2,2,1,2),CC(2,2,1,2)
C                                                                $     *
C                  ...................................... INTERNES     *
C                                                                      *
      DOUBLE PRECISION      X,H
C                                                                      *
C     ''''''''''''''''''''''''''''''''''''''''''''''''''''''''''''     *
C                                                                      *
C***********************************************************************
C***********************************************************************
C                                                                      *
C     CORPS DU PROGRAMME:                                              *
C                                                                      *
        H=COTE(2)-COTE(1)
        CALL DINVEC(BB,8)
        CALL DINVEC(CC,8)
        X=-(4.D0/3.D0/H/H)
        BB(1,2,1,1)=X
        BB(2,2,1,2)=X
        CC(1,2,1,1)=X
        CC(2,2,1,2)=X
        RETURN
        END
