      SUBROUTINE SHUNT3(LOGIC)
      LOGICAL LOGIC
C  ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++F3OU+
C  BUT : LOGIC=.TRUE. PERMET DE NE PAS EXECUTER LA GENERATION DE CODE
C  ---   GRAPHIQUE DES IMAGES A 3 DIMENTIONS (LIN3TO,MOV3TO,...
C        BIBLIOTHEQUE A TROIS DIMENSION,...)
C        A LA PLACE ON EXECUTE LA SUBROUTINE ACTIO3(X1,Y1,Z1,X2,Y2,Z2)
C                                 """""""""""""""""""""""""""""""""""
C        CETTE SUBROUTINE ACTIO3 EST ECRITE PAR L'UTILISATEUR
C        LES COORDONNEES (X1,Y1)(X2,Y2) SONT EN CENTIMETRES
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
      include 'data_f3d.ins'

      SHNT3=LOGIC
      END
