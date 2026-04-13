      SUBROUTINE EXEC(COM)
C+++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C BUT : EXECUTER UNE COMMANDE DU SYSTEME HOTE
C
C PARAMETRE D'ENTREE
C     COM : CHAINE CONTENANT LA COMMANDE
C+++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C PROGRAMMEUR : G. SERIANI  - OGS - TRIESTE (ITALY)   SEPTEMBER 1987
C+++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
      IMPLICIT INTEGER (A-Z)
      CHARACTER*(*) COM
      CHARACTER*80  BUFF
*
      LOGFL=IINFO('I')
      STACK=IINFO('STANDARD INPUT')
*
      CALL CMSCMD(COM,CMSRC,NSTACK)
*
      IF(CMSRC.NE.0) THEN
         WRITE (LOGFL,*) ' ERROR  EXECUTING: ',COM
         WRITE (LOGFL,*) ' RETURN CODE : ',CMSRC
*        CALL TILT
      ENDIF
      DO 100,I=1,NSTACK
         READ(STACK,'(A)') BUFF
         WRITE (LOGFL,*) BUFF
 100  CONTINUE
      RETURN
      END
