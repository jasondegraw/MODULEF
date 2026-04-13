      SUBROUTINE CLIOGC (M,NIVO)
C
C***********************************************************************
C     BUT : PRISE  EN COMPTE DES CONDITIONS AUX LIMITES,
C           TOUS LES TABLEAUX RESIDANT SIMULTANEMENT EN M. C. ET
C           STOCKAGE MORSE (S.D. AMAT) NON SYMETRIQUE POUR ND = 2 FIXE.
C           U           =  V
C            NOEUD , DL
C
C     PARAMETRES D ENTREE:
C     --------------------
C     M        : TABLEAU DE TRAVAIL,
C     NIVO     : 0 ==> CONDITIONS AUX LIMITES SUR A SEULEMENT,
C                1 ==> CONDITIONS AUX LIMITES SUR A ET B,
C                2 ==> CONDITIONS AUX LIMITES SUR B SEULEMENT,
C     RAPPEL :
C     --------
C     VTG      : VALEUR DE MULTIPLICATION DES COEFFICIENTS DIAGONAUX
C                DES D.L BLOQUES,
C                SI VTG = 1. :
C                   BLOCAGE  A(I,I) = VTG
C                   BLOCAGE  A(I,J) = A(J,I) = 0.
C                   BLOCAGE  B(I  ) = VTG * V
C                   BLOCAGE  B(J  ) = B(J) - A(J,I) * V   POUR I FIXE
C                SI VTG > 1.E15 :
C                   BLOCAGE  A(I,I) = A(I,I)*VTG
C                   BLOCAGE  B(I  ) = VTG * A(I,I) * V
C-----------------------------------------------------------------------
C     PROGRAMMEUR  J.-C. LATIL  CNRS-LMA, SEPTEMBRE 1991               :
C-----------------------------------------------------------------------
C
      LOGICAL         MIXBLR
      INTEGER         M(*)
      COMMON /ALAMAT/ NEAMAT,NAMAT0,IAMAT0,LAMAT0, NAMAT1,IAMAT1,LAMAT1,
     .                       NAMAT2,IAMAT2,LAMAT2, NAMAT3,IAMAT3,LAMAT3,
     .                       NAMAT4,IAMAT4,LAMAT4, NAMAT5,IAMAT5,LAMAT5,
     .                       NAMAT6,IAMAT6,LAMAT6
      COMMON /ALB   / NEB   ,NB0   ,IAB0  ,LB0   , NB1   ,IAB1  ,LB1   ,
     .                       NB2   ,IAB2  ,LB2   , NB3   ,IAB3  ,LB3   ,
     .                       NB4   ,IAB4  ,LB4
      COMMON /ALBDCL/ NEBDCL,NBCL0 ,IABCL0,LBCL0 , NBCL1 ,IABCL1,LBCL1 ,
     .                       NBCL2 ,IABCL2,LBCL2 , NBCL3 ,IABCL3,LBCL3 ,
     .                       NBCL4 ,IABCL4,LBCL4 , NBCL5 ,IABCL5,LBCL5 ,
     .                       NBCL6 ,IABCL6,LBCL6
      COMMON /ALCTFR/ NECTFR,               ALCTF1(12),
     .                       NCTFR4,IACTF4,LCTFR4, NCTFR5,IACTF5,LCTFR5,
     .                       NCTFR6,IACTF6,LCTFR6,      ALCTF3(21)
      COMMON /CTFLOG/ CTFLO1(6),MIXBLR,CTFLO2(8)
C
      IF (M(IAMAT2+4) .NE. 1)  THEN
         WRITE (IINFO ('I'),'(//''  %% ERREUR CLIOGC :''/5X,''LE TABLEAU
     . AMAT6 DE LA S.D. AMAT DOIT CONSTITUER UN SEUL BLOC...'')')
         CALL ARRET (310)
      END IF
C
C - - PRISE EN COMPTE DES NOEUDS MIXTES CONTACT/BLOCAGE
C
      IF (MIXBLR)  CALL ROTACL (M(IABCL3),M(IABCL4),M(IACTF4),M(IACTF6))
C
C - - BLOCAGE DES CONDITIONS AUX LIMITES
C
      CALL CLIGCD (NIVO,M(IABCL3),M(IABCL4),
     .                  M(IAMAT4),M(IAMAT5),M(IAMAT6),M(IAB4))
C
      END
