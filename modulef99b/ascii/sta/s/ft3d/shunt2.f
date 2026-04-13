      SUBROUTINE SHUNT2(LOGIC)
      LOGICAL LOGIC
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++F3OU+
C  BUT : SI LOGIC=.TRUE. PERMET DE NE PAS EXECUTER LA GENERATION DE CODE
C  ---   GRAPHIQUE DES IMAGES A 2 DIMENTIONS  (LIN2TO,MOV2TO,....
C        BIBLIOTHEQUE A DEUX DIMENSIONS,...)
C        A LA PLACE ON EXECUTE LA SUBROUTINE ACTIO2(X1,Y1,X2,Y2)
C                                 """""""""""""""""""""""""""""
C        CETTE SUBROUTINE ACTIO2 EST ECRITE PAR L'UTILISATEUR
C        LES COORDONNEES (X1,Y1)(X2,Y2) SONT EN CENTIMETRES
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
      include 'data_f3d.ins'

      SHNT2=LOGIC
      END
