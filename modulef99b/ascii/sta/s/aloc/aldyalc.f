      SUBROUTINE ALDYALC (M,LL,P,NOM)
      INTEGER M(*),LL,P
      CHARACTER*(*) NOM
C-----------------------------------------------------------------------
C     IDENTIQUE A ALDYAL AVEC NOM EN PLUS. CHAINE DE AU PLUS 32 CARACTERES
C     CETTE ROUTINE EST COMPATIBLE AVEX ALDYIMC
C     BUT : ALLOUE  UN SOUS TABLEAU
C-----------------------------------------------------------------------
C     IN : M(1:LM) TABLEAU DANS LEQUEL ON VEUT ALLOUE DES SOUS TABLEAUX
C          L       LONGUEUR DU SOUS TABLEAU
C     OUT: P       ADRESSE DU SOUS TABLEAU DANS M OU 0 SI ERREURS
C-----------------------------------------------------------------------
C    PROGRAMMEUR F.HECHT INRIA LE 13/05/1985
C
         
      common/aldyyy/maxsiz
      integer maxsiz

      INTEGER IOUT
      PARAMETER (IOUT=6)
      INTEGER I,L

      IF(LL.LE.0) THEN
        WRITE (M(IOUT),*) 'WARNING: YOU WANT TO ALLOCATE '
     &       ,'AN ARRAY WITH A NEGATIVE OR NUL SIZE',LL
        WRITE(M(IOUT),*)'  ARRAY NAME:"',NOM,'"'
        P=0
        RETURN
      ENDIF
C     ON AJOUTE 32 INTEGER A LA TAILLE POUR GARDER 32 CARACTERES
      L=LL+32
      CALL ALDYAL(M,L,P)
      IF(P.LE.0)THEN
        WRITE(M(IOUT),*)'  ARRAY NAME:"',NOM,'"'
      ELSE
        M(P-1)=LL ! ON A LA VRAIE TAILLE DANS M(P-1)
        DO I=1,MIN(LEN(NOM),32)
           M(P+LL+I-1)=ICHAR(NOM(I:I))
        ENDDO
        DO I=LEN(NOM)+1,32
           M(P+LL+I-1)=ICHAR(' ')
        ENDDO
      ENDIF

      call aldymx(m,i)
      if(i.gt.maxsiz)then
        print*,'ALDY LIBERE DE LA PLACE maxsiz=',maxsiz,' -->',i
        maxsiz=i
      endif
      END
