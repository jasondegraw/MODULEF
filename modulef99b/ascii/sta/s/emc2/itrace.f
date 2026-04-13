      subroutine itrace(ini,numn,trac,mkcas1,mkcas2)
      integer ini,numn,trac,mkcas1,mkcas2
c     si ini=vrais on demande le nom du fichier
c           =faux  on trace sur le fichier trace

c     init de trace sur fichier
       character*256 buf
       integer i,j,nbtrac
       logical bool
      include 'emc2_commons.ins'

         nbtrac=0
15       continue
         if(ini.eq.vrais)then
            call intext('nom du fichier de trace?',100,buf,i)           #FR
C           call intext('name of log file??',100,buf,i)                 #GB
         else
           i=8
           buf='trace   '
1505       continue
           write(buf(6:8),'(i3.3)')nbtrac
           inquire (file=buf(1:i)//extrac,exist=bool)
           if(bool)then
             if(nbtrac.ge.999)then
               call scrtch('ITRACE:FATALE ERREUR TOUS LES FICHIERS'
     +             //      ' DE TRACE EXISTENT')
               call tilt
             else
               nbtrac=nbtrac+1
               goto 1505
             endif
           endif
         endif
         if(trace.ne.0)then
           if(ptintr.eq.0)then
             call scrtch('on ferme la  trace precedante')
             close(trace)
             trace=0
c            demarquage de la trace
             call menumk(numn,trac,unmark)
           else
             call scrtch('on ne peut pas changer de trace car on'
     +                 // ' interprete')
             return
           endif
         endif
         if(i.ne.0)then
c          print*,'on demande de tracer sur:''',buf(1:i)//extrac,''''
c          teste si demande de append + nom du fichier
           if(buf(1:1).eq.'+')then
             buf(1:1)=' '
             j=2
           else
             j=1
           endif
c           print*,'trace: open:''',buf(j:i),''''
           if(fouvri(trace,buf(j:i)//extrac,' ',0).ne.0) then
              trace = 6
               call menumk(numn,trac,unmark)
               call scrtch
     +         ('PB ouverture fichier TRACE: '//buf(j:i)//extrac)
               tracex = '/dev/null'
               call afetat
               return
           endif
           tracex=' '
           tracex(1:i)=buf(1:i)
           if(j.eq.2)then
c            append, on lit jusqu'a la fin sans initialisation du
c            contexte de trace
1503         continue
             read(trace,'(a256)',end=1502,err=1502)buf
             goto 1503
1502         continue
           else
c            initialisation du contexte de trace
c            application courante
             write(trace,*)'''',txmenu(numn),''''
     +               ,' ''',txcase(mkcas2,numn),'''',' 0. 0.'
c            echelle courante
      write(trace,*) '''GESTION_ECRAN   '' ''ECHELLE         '' 0. 0.'
              write(buf,'(f10.4)')echel
              do 1501 i=1,10
                if(buf(i:i).ne.' ')then
      write(trace,*) '''N_CALCULETTE    '' ''',buf(i:i)
     +              ,'               '' 0. 0.'
                endif
1501          continue
      write(trace,*) '''N_CALCULETTE    '' ''=               '' 0. 0.'
c             centre du masque courant
      write(trace,*) '''GESTION_ECRAN   '' ''C_MASQUE        '' 0. 0.'
      write(trace,*) '''ECRAN           '' ''XXXX__YYYY''',
     +        (masque(1)+masque(2))*0.5,(masque(3)+masque(4))*0.5
           endif
         else
           tracex(1:len(tracex))=' '
           call menumk(numn,mkcas1,unmark)
         endif
         call afetat
         return
      end
