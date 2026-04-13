      SUBROUTINE MHDPLA(ST1,ST2,Z,SM,EPS,S)
C ----------------------------------------------------------------------
C
C     SOUS-PROGRAMME MHDPLA
C
C ----------------------------------------------------------------------
C
C     BUT:
C     ---
C     CALCUL D'UN FLUX PLAT VERIFIANT LA CONTRAINTE EN Z
C
C     ARGUMENTS D'ENTREE:
C     ------------------
C     ST1,ST2,Z,SM,EPS
C     SM:MAJORANT DE S
C
C     ARGUMENTS DE SORTIE:
C     -------------------
C     S
C
C ----------------------------------------------------------------------
C     PROGRAMMEUR: MICHEL SERMANGE,INRIA,JANVIER 82
C ----------------------------------------------------------------------
C
C     RESOLUTION DE
      COMMON /UNITES/ LECTEU,IMPRIM,FILUNI(30)
   10 FORMAT(' ARRET DU PROGRAMME POUR MAUVAISE VALEUR DE SM')
C           ST1*F1(S-EPS)+ST2*F2(S-EPS) < Z
C     ET
C           Z < ST1*F1(S+EPS)+ST2*F2(S+EPS)
C
C     TEST SUR SM
      F=ST1*F1(1,SM)+ST2*F1(2,SM)-Z
      IF (F.GT.0.) GO TO 1
      WRITE (IMPRIM,10)
      STOP
C     TEST EN 0.
    1 F=ST1*F1(1,EPS)+ST2*F1(2,EPS)-Z
      IF(F.LE.0.) GO TO 2
      S=0.
      RETURN
C     CALCUL DE S PAR DICHOTOMIE
    2 S1=0.
      S2=SM
    3 S=(S1+S2)/2.
      SA=S-EPS
      SB=S+EPS
      FA=ST1*F1(1,SA)+ST2*F1(2,SA)-Z
      FB=ST1*F1(1,SB)+ST2*F1(2,SB)-Z
      IF(FA*FB.LE.0.) GO TO 5
      IF(FA.GT.0.) GO TO 4
      S1=S
      GO TO 3
    4 S2=S
      GO TO 3
    5 RETURN
      END
