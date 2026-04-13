      SUBROUTINE LECFIC(M,NFIC, ISAUV,IELECT)
C ...................................................................
C BUT : ECRIRE LE FICHIER INTERMEDIAIRE DESCRIPTEUR DES SOUS-DOMAINES
C ...................................................................
C PARAMETRES :
C      NFIC   : NUMERO DE SUPPORT DU FICHIER
C      NDSD   : NOMBRE DE SOUS-DOMAINES
C      IFRON  : TABLEAU FRON(LFRON,2) 
C               CONTIENT ,EN SEQUENCE PAR SOUS-DOMAINE
C               FRON(I,1) : NR DS LE S.D DU I-EME NOEUD FRONTIERE
C               FRON(I,2) : NR GLOBAL DU I-EME NOEUD FRONTIERE 
C      NBFRO  : TABLEAU NBFRO(NDSD)
C               NBFRO(I) : NBRE DE NOEUDS SUR LA FRONTIERE INTERNE
C      LCOEF  : LONGUEUR DU TABLEAU COEF 
C      IELECT : 1 LECTURE
C               2 ECRITURE
C .................................................................
      PARAMETER (NBTA=4)
      DIMENSION M(*),ISAUV(3,NBTA)
      CHARACTER*4 NOMTAB(NBTA)
      DATA NOMTAB /'DGEN','NFRO','FRON','COEF'/ 
      IF (IELECT .EQ. 1) THEN
C
C       LECTURE
C       -------- 
        READ(NFIC) LE, ((ISAUV(I,J),I=1,3),J=1,NBTA)
        DO 1 I = 1,NBTA
           IF (ISAUV(3,I) .NE. 0)   THEN 
               CALL READRE(ISAUV(1,I),NOMTAB(I),ISAUV(2,I),ISAUV(3,I),
     &                     M,N)
               READ(NFIC) ISAUV(3,I),(M(ISAUV(2,I)+K-1),K=1,ISAUV(3,I))
            END IF
  1     CONTINUE
      ELSE
C
C       ECRITURE
C       -------- 
        LE = 9 
        WRITE(NFIC) LE ,ISAUV
        DO 2 I = 1,NBTA  
           IF (ISAUV(3,I) .NE. 0) 
     &     WRITE(NFIC) ISAUV(3,I), (M(ISAUV(2,I) + K -1),K=1,ISAUV(3,I))
  2     CONTINUE
      END IF
      END
