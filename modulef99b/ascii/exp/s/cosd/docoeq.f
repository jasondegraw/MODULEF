         SUBROUTINE DOCOEQ(CX,CY,CZ,A,B,C,DIST,XX,YY)
C **********************************************************************
C      DOCOEQ
C **********************************************************************
C SOUS PROGRAMME APPELE PAR LES SOUS PROGRAMMES DOPR3' '
C CALCUL DES COEFFICIENTS DE LA DROITE PERPENDICULAIRE A LA FACE
C QUADRANULAIRE DONNEE PAR LES COORDONNEES DE SES SOMMETS (CX,CY,CZ)
C DIST : PARAMETRE NON UTILISE POUR LE MOMENT
C **********************************************************************
C PROGRAMMEUR : DANIELE LEROY IRIA 954 90 20
C **********************************************************************
           DIMENSION CX(*),CY(*),CZ(*)
C
         A=((CY(2)-CY(1))*(1.-YY)+(CY(3)-CY(4))*YY)
     +     *((CZ(4)-CZ(1))*(1.-XX)+(CZ(3)-CZ(2))*XX)
     +    -((CY(4)-CY(1))*(1.-XX)+(CY(3)-CY(2))*XX)
     +       *((CZ(2)-CZ(1))*(1.-YY)+(CZ(3)-CZ(4))*YY)
         B=((CZ(2)-CZ(1))*(1.-YY)+(CZ(3)-CZ(4))*YY)
     +     *((CX(4)-CX(1))*(1.-XX)+(CX(3)-CX(2))*XX)
     +    -((CZ(4)-CZ(1))*(1.-XX)+(CZ(3)-CZ(2))*XX)
     +       *((CX(2)-CX(1))*(1.-YY)+(CX(3)-CX(4))*YY)
         C=((CX(2)-CX(1))*(1.-YY)+(CX(3)-CX(4))*YY)
     +     *((CY(4)-CY(1))*(1.-XX)+(CY(3)-CY(2))*XX)
     +    -((CX(4)-CX(1))*(1.-XX)+(CX(3)-CX(2))*XX)
     +       *((CY(2)-CY(1))*(1.-YY)+(CY(3)-CY(4))*YY)
          DIST=1
          END
