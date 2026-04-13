      SUBROUTINE LIMB(ICOND,NTDL,B,IGLOB,BCL,NOEFI,IFRON,COEF,
     &                NCART,JLOG,didi,BFIX)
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
C PROGRAMMEUR : MARINA VIDRASCU INRIA 1989
C .....................................................................
      DIMENSION B(NTDL),BCL(IGLOB),IFRON(NOEFI,2),COEF(NOEFI,2),
     &          JLOG(NCART),BFIX(NTDL),didi(ncart)
C  LA FRONTIERE INTERNE
C  --------------------
      IF (ICOND .EQ. 1 .OR. ICOND .EQ. 3) THEN
CDIR$ IVDEP
         DO 2 I = 1,NOEFI
            B(IFRON(I,1)) = coef(i,2)*BCL(IFRON(I,2))
   2     CONTINUE
      ELSE
CDIR$ IVDEP
         DO 3 I = 1,NOEFI
            B(IFRON(I,1)) = COEF(I,1)*BCL(IFRON(I,2))
   3     CONTINUE
      END IF
C
C  LA FRONTIERE EXTERNE
C  --------------------
      IF (ICOND .EQ. 3) THEN
CDIR$ IVDEP
         DO 4 I = 1,NCART
            B(JLOG(I)) = BFIX(JLOG(I))*didi(i)
  4      CONTINUE

C      IF (ICOND .NE. 3) THEN
      ELSE
CDIR$ IVDEP
         DO 1 I = 1,NCART
            B(JLOG(I)) = 0
  1      CONTINUE
      END IF
C
      END





