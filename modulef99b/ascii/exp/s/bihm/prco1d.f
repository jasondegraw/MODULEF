      SUBROUTINE PRCO1D(NFBDCL,NOEFF,ITAB,IND,F,VAL,BCL4)
C .................................................................
C ......................................................................
C BUT
C --
C CE S.P EST APPELE PAR PRCOL,IL MET A JOUR LE TABLEAU BDCL4
C DE LA S.D BDCL
C --------------------------------------------------------------------
C LES PARAMETRES:
C      NFBDCL:NO LOGIQUE DU FICHIER BDCL
C      NOEFF:NB DE NOEUDS FRONTIERE
C      ITAB:TABLEAU DES CORESPONDANCES NO DE FRONTIERE-NO GLOBAL
C      IND:INDICATEUR
C          1 VALEUR DES NOEUDS FRONTIERE EST DONNEE
C          2 LA VALEUR DAANS LA NUMEROTATION GLOBALE
C          3 CETTE VALEUR EST UNE CONSTANTE
C      F:TABLEAU DES VALEURS FRONTIERE
C      VAL:LA VALEUR DE LA CONSTANTE
C --------------------------------------------------------------------
C PROGRAMMEUR:MARINA VIDRASCU     ***  IRIA ***
C -1978-
C ----------------------------------------------------------------------
      DOUBLE PRECISION F,BCL4,VAL
      DIMENSION F(*),ITAB(*),BCL4(*)
      DO 6 I=1,NOEFF
          GO TO (61,62,63),IND
   61     BCL4(I)=F(I)
          GO TO 6
   62     BCL4(I)=F(ITAB(I))
          GO TO 6
   63     BCL4(I)=VAL
C
    6 CONTINUE
      END
