      SUBROUTINE CHGREF(IOBJ,IPF,IREF,ISELFR,M)
C ======================================================================
C BUT : CHANGER LA REFERENCE D'UNE ENTITE GEOMETRIQUE
C ======================================================================
C ENTREE :
C     IOBJ  : TYPE D'ENTITE
C           = 1 --> POINT
C           = 2 --> ARETE
C           = 3 --> FACETTE
C           = 4 --> ELEMENT GROSSIER
C           = 5 --> POINT ARETE FACE
C     IPF  : POINTEUR DE LA FACE DANS GEO4
C     IREF : LA NOUVELLE REFERENCE
C     ISELFR : LISTE DE REFENCE A CONSIDERER ( MEME STRUCTURE QUE ISELFA
C
C SORTIE :
C     IRET = 0 SI TOUT S'EST BIEN PASSE
C          = 1 SINON
C ======================================================================
C PROGRAMMEUR : ARDESHIR GOLGOLAB INRIA MAI 1988
C ======================================================================
C
C
      INTEGER M(*)
      INTEGER NONO(20),NUAR(20),OLDREF,ISELFR(*)
C
      COMMON/ALGEOM/NGEOM,NGEO0,IAGEO0,LGEO0,
     +                    NGEO1,IAGEO1,LGEO1,
     +                    NGEO2,IAGEO2,LGEO2,
     +                    NGEO3,IAGEO3,LGEO3,
     +                    NGEO4,IAGEO4,LGEO4,
     +                    NGEO5,IAGEO5,LGEO5,
     +                    NGEO6,IAGEO6,LGEO6,
     +                    NGEO7,IAGEO7,LGEO7
C
   10 FORMAT(' >> REFERENCE DU POINT ',I6,' CHANGEE DE ',I4,' A ',I4)
   20 FORMAT(' >> REFERENCE DE L''ARETE ',I6,' CHANGEE DE ',I4,' A ',I4)
   30 FORMAT(' >> REFERENCE DE LA FACE ',I6,' CHANGEE DE ',I4,' A ',I4)
   40 FORMAT(' >> REFERENCE DE L''ELEMENT GROSSIER ',I6,
     +       ' CHANGEE DE ',I4,' A ',I4)
C
C      IMP = IINFO('I')    OPTIMISEUR
C
      GOTO ( 1 , 2 , 3 , 4 ,5 ) IOBJ
C
C ===========
    1 CALL COORPF(IPF,M(IAGEO4),M(IAGEO5),M(IAGEO6),NONO,NBRAR,NUAR,N)
      DO 11 I = 1 , NBRAR
         OLDREF = M(IAGEO7+NONO(I)-1)
         CALL VRFREF(OLDREF,ISELFR,*11)
         M(IAGEO7+NONO(I)-1) = IREF
C         WRITE(IMP,10) NONO(I), OLDREF , IREF
   11 CONTINUE
      RETURN
C ==========
    2 CALL COORPF(IPF,M(IAGEO4),M(IAGEO5),M(IAGEO6),NONO,NBRAR,NUAR,N)
      DO 21 I = 1 , NBRAR
         OLDREF = M(IAGEO5+3*NUAR(I)-1)
         CALL VRFREF(OLDREF,ISELFR,*21)
         M(IAGEO5+3*NUAR(I)-1) = IREF
C         WRITE(IMP,20) NUAR(I),OLDREF , IREF
   21 CONTINUE
      RETURN
C ==========
    3 NBRAR = M(IAGEO4+IPF)
C      NUMFAC = M(IAGEO4+IPF-1)     OPTIMISEUR
      OLDREF = M(IAGEO4+IPF+NBRAR+1)
      CALL VRFREF(OLDREF,ISELFR,*31)
      M(IAGEO4+IPF+NBRAR+1) = IREF
C      WRITE(IMP,30) NUMFAC,OLDREF , IREF
   31 CONTINUE
      RETURN
C ==========
    4 PRINT*,' >> CHGREF : ELEMENT GROSSIER NON INSTALLE'
      RETURN
C =========
    5 NBRAR = M(IAGEO4+IPF)
C      NUMFAC = M(IAGEO4+IPF-1)     OPTIMISEUR
      OLDREF = M(IAGEO4+IPF+NBRAR+1)
      CALL VRFREF(OLDREF,ISELFR,*51)
      M(IAGEO4+IPF+NBRAR+1) = IREF
C      WRITE(IMP,30) NUMFAC,OLDREF , IREF
C
   51 CONTINUE
      CALL COORPF(IPF,M(IAGEO4),M(IAGEO5),M(IAGEO6),NONO,NBRAR,NUAR,N)
      DO 52 I = 1 , NBRAR
         OLDREF = M(IAGEO5+3*NUAR(I)-1)
         CALL VRFREF(OLDREF,ISELFR,*52)
         M(IAGEO5+3*NUAR(I)-1) = IREF
C         WRITE(IMP,20) NUAR(I),OLDREF , IREF
   52 CONTINUE
C
       DO 53 I = 1 , NBRAR
         OLDREF = M(IAGEO7+NONO(I)-1)
         CALL VRFREF(OLDREF,ISELFR,*53)
         M(IAGEO7+NONO(I)-1) = IREF
C         WRITE(IMP,10) NONO(I), OLDREF , IREF
   53 CONTINUE
      END
