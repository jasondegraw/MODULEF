      SUBROUTINE   ED3QAD (M )
C                                                                $     *
C***********************************************************************
C     UNIVERSITE DE BRETAGNE OCCIDENTALE   ---   I.U.T. DE LORIENT     *
C***********************************************************************
C           LABORATOIRE DE GENIE MECANIQUE ET PRODUCTIQUE              *
C                        TEL 97.05.94.11                               *
C          CENTRE DE GENIE INDUSTRIEL  56520 GUIDEL-PLAGES             *
C***********************************************************************
C***********************************************************************
C                                                                      *
C     DATE:        20/02/91                                            *
C                                                                $     *
C     AUTEUR:      RIO/TATHI                                           *
C                                                                $     *
C     PROJET:     ELEMENT FINI MODULEF                                 *
C                                                                $     *
C***********************************************************************
C***********************************************************************
C                                                                      *
C     ''''''''''''''''''''''''''''''''''''''''''''''''''''''''''''     *
C     BUT:DEFINITION D'UN ELEMENT PLAQUE EPAISSE                       *
C                                                                $     *
C     ''''''''''''''''''''''''''''''''''''''''''''''''''''''''''''     *
C     VARIABLES:                                                       *
C                                                                      *
C      IMPLICIT UNDEFINED (A-Z)
C                                                                      *
C                  ........................ EN ENTREE ET EN SORTIE     *
C
C        LE SUPER TABLEAU
       INTEGER       M(*)
C                                                                $     *
C                  ...................................... INTERNES     *
C                                                                      *
      INTEGER       MD(73),LD
      INTEGER       ICHAR4
      REAL          XD(25),XDP(24)
C                                                                $     *
C     ''''''''''''''''''''''''''''''''''''''''''''''''''''''''''''     *
C     EQUIVALENCE                                                      *
C                                                                      *
      EQUIVALENCE (XD(1),LD) , (XD(2),XDP(1))
C                                                                $     *
C     ''''''''''''''''''''''''''''''''''''''''''''''''''''''''''''     *
C     INITIALISATIONS:                                                 *
C                                                                      *
      DATA   MD / 72,0,0,0,200070,4,
     &       4 , 4 , 0 , 3 , 7 , 1 , 1 , 0 , 1 ,
     &       28*0,
     &       7 ,
     &       1 , 1 , 2 , 1 , 3 , 1 , 4 , 1 , 5 , 1 , 6 , 1 , 7 , 1 ,
     &       1 , 1 , 1 , 2 , 3 , 23 , 24 , 
     &       4*1 , 4*1 /
      DATA   XDP / -1.,-1.,0.,1.,-1.,0.,1.,1.,0.,-1.,1.,0.,
     &             -1.,-1.,0.,1.,-1.,0.,1.,1.,0.,-1.,1.,0./
      DATA   LD / 24/
C                                                                $     *
C                                                                      *
C***********************************************************************
C***********************************************************************
C                                                                      *
C     VERIFICATION:                                                    *
C                                                                $     *
C     ''''''''''''''''''''''''''''''''''''''''''''''''''''''''''''     *
C     MODIFICATIONS:                                                   *
C                                                                      *
C     !  DATE  !   AUTEUR   !       BUT                          !     *
C     ------------------------------------------------------------     *
C     !20/12/91!  TATHI     !                                    !     *
C                                                               $$     *
C                                                                      *
C***********************************************************************
C***********************************************************************
C                                                                      *
C     CORPS DU PROGRAMME:                                              *
C                                                                      *
       MD(2) = ICHAR4('ELAS')
       MD(3) = ICHAR4('QUAD')
       MD(4) = ICHAR4('3QAD')
       CALL TRCHTA ('DEPLACEMENT EN XDEPLACEMENT EN Y',
     &               MD(16), 8)
       CALL TRCHTA ('DEPLACEMENT EN Z                ',
     &               MD(24), 4)
       CALL TRCHTA ('DERIVEE U3 EN X DERIVEE U3 EN Y  ',
     &               MD(28), 8)
       CALL TRCHTA ( 'ROTATION EN X   ROTATION EN Y   ',
     &               MD(36), 8)
       CALL DOMAIL(M,M,MD,XD)
       END
