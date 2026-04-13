      SUBROUTINE RIORDR(CONTR,AE)
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PURPOSE : UTILITY SUBPROGRAM (FOR THE CLOUGH-TOCHER METHOD) WHICH
C            ORDERS THE VECTOR CONTR (SEE SUBROUTINE RIGID)
C  INPUT PARAMETERS
C        CONTR - OUTPUT OF SUBROUTINE RIGID
C  OUTPUT PARAMETERS
C        AE - VECTOR OF LENGHT (NTOT*(NTOT+1))/2 CONTAINING THE
C        MATRIX CONTR OPPORTUNELY REORDERED
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PROGRAMMER - ** C. CHINOSI ** - LAN- PAVIA -DECEMBER 1979
C ....................................................................
      DOUBLE PRECISION AE,CONTR
      DIMENSION CONTR(*),AE(*),IP(78)
      DATA IP/45,54,55,64,65,66,41,50,60,15,42,51,61,20,21,
     +43,52,62,26,27,28,37,46,56,11,16,22,1,38,47,57,12,17,
     +23,2,3,39,48,58,13,18,24,4,5,6,44,53,63,33,34,35,29,
     +30,31,36,40,49,59,14,19,25,7,8,9,32,10,75,76,77,71,
     +72,73,67,68,69,74,70,78/
      DO 1 I=1,78
    1 AE(I)=CONTR(IP(I))
      END
