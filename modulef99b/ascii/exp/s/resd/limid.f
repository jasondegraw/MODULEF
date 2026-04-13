      SUBROUTINE LIMID(ICOND,NTDL,B,IGLOB,BCL,NOEFI,IFRON,COEF,VTG)
C ......................................................................
C BUT : PRISE EN COMPTE DES C.L POUR UN PB DE DIRICHLET OU NEUMAN SUR B
C ---   + CL DIRICLET SUR LA FRONTIERE EXTERNE
C ......................................................................
C PARAMETRES :
C ----------
C      ICOND  : 1 PB DIRICHLET
C               2 PB NEUMAN
C               3 PB DIRICHLET MAIS FR EXTERNE INCHANGEE
C      NTDL   : NOMBRE TOTAL DE DL DU SOUS-DOMAINE
C      B      : SECOND MEMBRE
C      BCL    : VALEUR DES C.L
C      IFRON  : TABLEAU IFRON(2,NOEFI)
C               CONTIENT ,EN SEQUENCE PAR SOUS-DOMAINE
C               FRON(1,I) : NR DS LE S.D DU I-EME NOEUD FRONTIERE
C               FRON(2,I) : NR GLOBAL DU I-EME NOEUD FRONTIERE
C      COEF   : COEF(NTDL) COEFFICIENTS DE PROJECTION
C      JLOG   : JLOG(NTDL)
C ......................................................................
      DOUBLE PRECISION BCL,COEF,B
      DIMENSION BCL(IGLOB),IFRON(NOEFI,2),COEF(NOEFI),B(NTDL)
      IF (ICOND .EQ. 1 .OR. ICOND .EQ. 3) THEN
         DO 2 I = 1,NOEFI
            B(IFRON(I,1)) = VTG*BCL(IFRON(I,2))
   2     CONTINUE
      ELSE
         DO 3 I = 1,NOEFI
            B(IFRON(I,1)) = COEF(I)*BCL(IFRON(I,2))
   3     CONTINUE
      END IF
      END
