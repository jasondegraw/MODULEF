      SUBROUTINE PRPARB (NA,NBA,K,NBS,NBCC)
C ----------------------------------------------------------------------
C   BUT : CONSTRUIRE UN ARBRE MAXIMAL DU GRAPHE (NA,NBA,NBS)
C
C   IN : NA(2,NBA)   TABLEAU DES ARCS DU GRAPHE
C        NBA         NB D''ARCS
C        NBS         NB DE SOMMETS
C
C   OUT: NA(2,NBA)    NA(1,IA) < 0 => L 'ARC IA EST DANS L'ARBRE
C ----------------------------------------------------------------------
C PROGRAMMEUR : HECHT INRIA
C             : CARDOT INRIA 1985
C ******************************************************
      DIMENSION NA(2,NBA),K(NBS)
      NBCC=NBS
      DO 10 I=1,NBS
   10  K(I)=I
      DO 30 IA=1,NBA
       IF(  NA(1,IA).GT.NBS  .OR.  NA(2,IA).GT.NBS
     +  .OR.NA(1,IA).LT.1    .OR.  NA(2,IA).LT.1  ) GOTO 30
       KS1=K(NA(1,IA))
       KS2=K(NA(2,IA))
       IF(KS1.EQ.KS2) GOTO 30
       DO 20 I=1,NBS
        IF(K(I).EQ.KS1) K(I)=KS2
   20   CONTINUE
       NA(1,IA)=-NA(1,IA)
       NBCC=NBCC-1
       IF(NBCC.EQ.1) RETURN
   30  CONTINUE
      PRINT 100,NBCC
  100 FORMAT(/' ARBRE : ATTENTION LE GRAPHE N EST PAS CONNEXE .'/
     +' IL A ',I9,' COMPOSANTES CONNEXE '/)
      END
