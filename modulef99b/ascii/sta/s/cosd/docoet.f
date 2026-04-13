         SUBROUTINE DOCOET(CX,CY,CZ,A,B,C,DIST)
C *  *******************
C      DOCOET
C **********************************************************************
C SOUS PROGRAMME APPELE PAR LES SOUS PROGRAMMES DOPR3' '
C CALCUL DES COEFFICIENTS A,B,C DE LA DROITE PERPENDICULAIRE A LA FACE
C TRIANGULAIRE DONNEE PAR SES SOMMETS (CX,CY,CZ)
C DIST : PARAMETRE NON UTILISE
C **********************************************************************
C PROGRAMMEUR : DANIELE LEROY IRIA 954 90 20
C **********************************************************************
           DIMENSION CX(*),CY(*),CZ(*)
C
         A=(CY(2)-CY(1))*(CZ(3)-CZ(1))-(CZ(2)-CZ(1))*(CY(3)-CY(1))
         B=(CZ(2)-CZ(1))*(CX(3)-CX(1))-(CX(2)-CX(1))*(CZ(3)-CZ(1))
         C=(CX(2)-CX(1))*(CY(3)-CY(1))-(CY(2)-CY(1))*(CX(3)-CX(1))
          DIST=1
          END
