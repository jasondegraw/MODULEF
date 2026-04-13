         SUBROUTINE DOSTS(NST2,CST2,XX,YY,ZZ,IAC,NPOI)
C **********************************************************************
C                 DOSTS
C **********************************************************************
C SOUS PROGRAMME APPELE PAR LES SOUS PROGRAMMES SERVANT POUR LES
C CALCULS DES COORDONNEES DES POINTS PROJETES DANS COMACO
C **********************************************************************
C PROGRAMMEUR : D LEROY INRIA
C **********************************************************************
C
C
         DIMENSION NST2(*),CST2(*)
C
        L=NST2(1)+1
        L2=2*L
        L1=3*(L-1)
C STOCK DES COORD
        NST2(L2)=IAC
        CST2(L1+1)=XX
        CST2(L1+2)=YY
        CST2(L1+3)=ZZ
        NST2(1)=L
        NST2(L2+1)=NPOI
        END
