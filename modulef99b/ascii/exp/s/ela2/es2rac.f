       SUBROUTINE ES2RAC(NOCAL,NMMAST,NTYTA,NINDI,NSTOC,X,Y,
     +                  SUR,LSUR,POINT,LPOINT,NOREF,NDSM,BE)
C   +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C   BUT : CALCUL DES NDSM SECONDS MEMBRES ELEMENTAIRES (ELASTICITE)
C   ---   SEGM2RAC ( POUTRES U,V,TETA)
C   PARAMETRES
C   ----------
C   SUR    :  TABLEAU DES EFFORTS LINEIQUES  (EN X1,EN Y1,MOMENT1,
C                                             EN X2,EN Y2,MOMENT2 )
C   POINT  :  TABLEAU DES EFFORTS PONCTUELS  (EN BOUT DE STRUCTURE)
C   +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PROGRAMMEUR : S.  FAYOLLE    -    IMRIA 1985
C   +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
      DIMENSION X(3),Y(3),XX(2),YY(2),NOREF(3)
      DOUBLE PRECISION SUR(NDSM,*),BE(NDSM,*),POINT(NDSM,*),AL,COT,SOT,
     +                 C2,S2,CS,BE1,BE2,BE3
      COMMON/THELA0/I,INDICS,K,L,COT,SOT,C2,S2,CS,AL,NWW(1008)
C
      NTYTA  = IINFO('REEL2')
      CALL TYPMOT(NTYTA,NBREMO)
      NMMAST = 10*NBREMO*NDSM
      NSTOC = -1
      IF(NOCAL-1) 1,1,2
    1 NINDI = 2
      LSUR = 6*NBREMO*NDSM
      LPOINT = 3*NBREMO*NDSM
      RETURN
C
    2 LSUR1=3*NBREMO*NDSM
      LPOIN1=3*NBREMO*NDSM
      XX(1) = X(1)
      XX(2) = X(2)
      YY(1) = Y(1)
      YY(2) = Y(2)
      CALL ES2POR(NOCAL,NMMAS1,NTYTA,NINDI,NSTOC,XX,YY,SUR,LSUR1,POINT,
     +            LPOIN1,NOREF,NDSM,BE)
      INDICS=0
      XX(1) = X(3)
      XX(2) = X(2)
      YY(1) = Y(3)
      YY(2) = Y(2)
      CALL ES2POR(NOCAL,NMMAS1,NTYTA,NINDI,NSTOC,XX,YY,SUR(NDSM,4),
     +            LSUR1,POINT(NDSM,4),LPOIN1,NOREF,NDSM,BE(NDSM,7))
      BE1=BE(NDSM,7)
      BE2=BE(NDSM,8)
      BE3=BE(NDSM,9)
      BE(NDSM,4)=BE(NDSM,4)+BE(NDSM,10)
      BE(NDSM,5)=BE(NDSM,5)+BE(NDSM,11)
      BE(NDSM,7)=BE(NDSM,12)
      BE(NDSM,8)=BE1
      BE(NDSM,9)=BE2
      BE(NDSM,10)=BE3
      INDICS=0
      END
