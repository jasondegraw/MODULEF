      SUBROUTINE INTM1R(M,NBLOCB,NB3,N,NPGB,IAGB,LPB,NFBD,NEB,
     +IGRAND,NO,JPAG,NSMA,NDSM,NINIT,A,XM)
C **********************************************************************
C                            INTM1R
C **********************************************************************
C BUT :  SI NINIT=0 PLACE DANS LE TABLEAU A(NDSM,NSMA)LA S.D. B EN ACCES
C ---    DIRECT GEREE EN M.C. AVEC UNE M.P. DES LIGNES NO A NO+NSMA
C        OPERATION INVERSE SI NINIT=1
C PROGRAMMEUR  : P. VAN INGELANDT    LILLE I   919222
      DIMENSION M(*),XM(*),A(NDSM,*),IAGB(*),NPGB(*),NB3(*)
      NO1=NO
      NDB=NB3(NBLOCB+1)
      IF(NINIT) 2,2,3
    2 DO 1 I1=1,NSMA
        IF(NO1.GT.NDB) RETURN
         CALL NUPAGE(M,NBLOCB,NB3,N,NPGB,IAGB,LPB,NFBD,NEB,IGRAND,NO1,
     +              JPAG,NPMC,IA,LDECAL)
        LDEC1=IA-1 + (LDECAL-1)*NDSM
         DO 4 J1=1,NDSM
    4     A(J1,I1)=XM(LDEC1 + J1)
    1 NO1=NO1 + 1
      RETURN
    3 DO 6 I1=1,NSMA
      IF(NO1.GT.NDB) RETURN
      CALL NUPAGE(M,NBLOCB,NB3,N,NPGB,IAGB,LPB,NFBD,NEB,IGRAND,NO1,
     +         JPAG,NPMC,IA,LDECAL)
        LDEC1=IA-1+(LDECAL-1)*NDSM
      DO 5 J1=1,NDSM
    5    XM(LDEC1 + J1)=A(J1,I1)
    6 NO1=NO1 + 1
      END
