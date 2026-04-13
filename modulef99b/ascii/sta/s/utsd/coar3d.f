      SUBROUTINE COAR3D (NDIM,NG4,NF,NG5,LG5,NA,K,NS,NAF)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C
C  ...................................................................
C PROGRAMMEUR : F. HECHT - INRIA - 1983
      DIMENSION NG4(*),NG5(3,*),K(NS),KF(20)
  100 FORMAT (/,' NB ARETES = ',I9,' NB ARETE FRONTIERE = ',I9/)
  101 FORMAT (3(1X,25('-'))/3(' |  NB    S1    S2   IP  |')/
     +3(' | ',I5,2X,I4,1X,I4,1X,I4,' |'))
  102 FORMAT(3(1X,25('-'))//1X,19('++++')/
     + ' NO FACE | POINTEUR | NB ARET | NREF | ARETES DE LA FACE'/
     + 1X,19('----'))
  103 FORMAT(1X,I7,' | ',I8,' | ',I7,' | ',I4,' |',8(1X,I5))
  104 FORMAT(1X,19('++++')//)
C
      IMPRE = IINFO('BAVARD')
      IMPRIM = IINFO('IMPRIMANTE')
      DO 1 IS=1,NS
         K(IS)=0
    1 CONTINUE
      I4=0
      NA=0
      NAF=0
      DO 10 JF=1,NF
         I4=I4+2
         NBAF=IABS(NG4(I4))
         NBAF1 = NBAF
         IF (NBAF .EQ. 1 .OR. NBAF .EQ. 2) THEN
           KF(1) = NG4(I4+1)/100000
           DO 13 IS=1,NBAF
            KF(IS+1)=NG4(I4+IS)-(NG4(I4+IS)/100000 )*100000
   13      CONTINUE
           NBAF1 = NBAF + 1
         ELSE
           DO 2 IS=1,NBAF
            KF(IS)=NG4(I4+IS)
    2      CONTINUE
         ENDIF
         DO 9 IA=1,NBAF
            LS1=IA
            LS2=MOD(IA,NBAF1)+1
            IS1=KF(LS1)
            IS2=KF(LS2)
            ISIGNE=+1
            IF(IS1.GT.IS2) GOTO 3
            IS1=IS2
            IS2=KF(LS1)
            ISIGNE=-1
    3       CONTINUE
            IP=K(IS1)
            IPP=IP-1
    4       CONTINUE
            IF(IP.EQ.0) GOTO 6
            IF(IP.LE.IPP) THEN
              CALL ARRET(85)
            END IF
            IF(IS2.NE.NG5(2,IP)) GOTO 5
            NG4(I4+IA)=IP*ISIGNE
            IF(NDIM.EQ.2) THEN
               NG5(1,IP)=-IS1
            ELSE IF(NG4(I4).GT.0.AND.NG5(1,IP).LE.0) THEN
               NG5(1,IP)= IS1
            END IF
            GOTO 9
    5       CONTINUE
            IPP=IP
            IP=NG5(3,IP)
            GOTO 4
    6       CONTINUE
            NA=NA+1
            NG5(1,NA)=ISIGN(IS1,NG4(I4))
            NG5(2,NA)=IS2
            NG5(3,NA)=0
            NG4(I4+IA)=NA*ISIGNE
            IF(IPP.EQ.-1) GOTO 7
            NG5(3,IPP)=NA
            GOTO 9
    7       CONTINUE
            K(IS1)=NA
    9    CONTINUE
         I4=I4+NBAF+1
   10 CONTINUE
      LG5=NA*3
      DO 11 IA=1,NA
         IF(NG5(1,IA).GT.0) NAF=NAF+1
   11 CONTINUE
      IF(IMPRE.GT.-3) RETURN
      WRITE(IMPRIM,100) NA,NAF
      WRITE(IMPRIM,101) (J,(NG5(I,J),I=1,3),J=1,NA)
      WRITE(IMPRIM,102)
      J4=0
      DO 12 JF=1,NF
         IP=J4+1
         NOF=NG4(IP)
         J4=J4+2
         NBAF=NG4(J4)
         II1=J4+1
         II2=J4+IABS(NBAF)
         J4= II2+1
         WRITE(IMPRIM,103) NOF,IP,NBAF,NG4(J4),(NG4(I),I=II1,II2)
   12 CONTINUE
      WRITE(IMPRIM,104)
      END
