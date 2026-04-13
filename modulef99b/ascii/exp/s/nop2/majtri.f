      SUBROUTINE MAJTRI(NOA,NOB,NOP,XP,YP,CI,NP,NPMAX,COOR,
     +                  NE,NEMAX,SIMP) 

C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C BUT : EFFECTUE LA MISE A JOUR DU MAILLAGE.
C ---
C
C IN :
C --
C NOA,NOB,NOP : NUMEROS DES POINTS A, B, P.
C XP,YP  : COORDONNEES DU POINT P.
C CI     : BOOLEEN VALANT : .TRUE. SI P EST UN POINT CI;
C                           .FALSE. SINON.
C NPMAX  : NOMBRE DE POINTS MAXIMAL DU MAILLAGE FINAL.
C NEMAX  : NOMBRE D'ELEMENTS MAXIMAL DU MAILLAGE FINAL.
C
C IN / OUT :
C --------
C NP     : NOMBRE DE POINTS DU MAILLAGE.
C COOR   : TABLEAU DES COORDONNEES DES POINTS DU MAILLAGE.
C NE     : NOMBRE DE TRIANGLES DU MAILLAGE.
C SIMP   : TABLEAU DES NUMEROS DES SOMMETS DES TRIANGLES.
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C PROGRAMMEUR : E. SEVENO - INRIA 1992
C ......................................................................

      INTEGER NOA,NOB,NOP,NP,NPMAX,NE,NEMAX,SIMP(3,NEMAX)
      REAL XP,YP,COOR(2,NPMAX)
      LOGICAL CI

C---- SI UN POINT CI A ETE CHOISI, ON RAJOUTE UN POINT DANS LE MAILLAGE

      IF (CI) THEN
        NP = NP + 1
        COOR(1,NP) = XP
        COOR(2,NP) = YP
      ENDIF

C---- ON RAJOUTE LE TRIANGLE ABP AU MAILLAGE ---------------------------

      NE = NE + 1
      SIMP(1,NE) = NOA
      SIMP(2,NE) = NOB
      SIMP(3,NE) = NOP

      END

