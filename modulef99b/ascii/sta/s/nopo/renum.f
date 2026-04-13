      SUBROUTINE RENUM(M,IACOR,COR,IAPER,LNOP5,NE,NNOP5,IAN5,
     &                 NOP5,IANOP5)
C++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C     RENUMEROTATION DES ELEMENTS A PARTIR DU TABLEAU COR
C++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C     PROGRAMMEUR : ALICE TRAYNARD            INRIA MARS 1989
C......................................................................
      INTEGER IAN5(NE),COR(NE),NOP5(LNOP5)
      DIMENSION M(*)
      CHARACTER*4 CHAR4
      CALL SHELL(M(IACOR),NE,M(IAPER))
      CALL READRE(1,':REN',IREN,LNOP5,M,NRET)
      IPER2 = IAPER + NE - 1
      DO 600 IPER = IAPER,IPER2
         IELEM = M(IPER)
         INOP5 = IAN5(IELEM)
         IF (IELEM.NE.NE) THEN
             L = IAN5(IELEM+1) - INOP5
         ELSE
             L = IANOP5+LNOP5- INOP5
         ENDIF
         CALL TRTATA(M(INOP5),M(IREN),L)
         IREN = IREN + L
  600 CONTINUE
      CALL TUER(CHAR4(NNOP5),M)
      CALL RENOMM(':REN',CHAR4(NNOP5),IANOP5,LNOP5,M)
      END
