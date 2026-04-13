       program fchar
c-----------------------------------------------------------------------
c      but construire 2 tableaux fortran, qui a un character associent
c      un entier
c      Ce program ne sert que pour emc2 ( definir les racourcis)
c--- utilisation: 
c         fchar <  $me/gram/emc2_abrev.fchar  
c               >  $me/include/emc2_abrev.ins 
c             
c-----------------------------------------------------------------------
       integer c(0:127),esc(0:127),error,war,OUT,IN
       PARAMETER (IN=5,OUT=6)
       character * 256 s,ctl*4,nom
       logical l,escape,ctrl
C-Apollo       open(1,file='^1',status='old',iostat=io)
C-Apollo       if(io.ne.0) then
C-Apollo         print *,' error open entree'
C-Apollo         call error_$print (io)
C-Apollo         print *,'fatal erreur syntaxe : typechar nomdufichier.fchar'
C-Apollo         goto 999
C-Apollo       endif
C-Apollo       inquire (1,name = nom)
C-Apollo       kk=index(nom,' ')
C-Apollo       if(kk.eq.0) kk = 257
C-Apollo       kk = kk -1
C-Apollo       open(2,file=nom(1:kk)//'.ins.ftn',iostat=io)
C-Apollo       if(io.ne.0) then
C-Apollo         print *,'erreur open sortie :',nom(1:kk)//'.ins.ftn'
C-Apollo         print *,'fatal erreur syntaxe : fchar nomdufichier.fchar'
C-Apollo         call error_$print (io)
C-Apollo         goto 999
C-Apollo       endif
       l = .true.
       escape = .false.
       ctrl   = .false.
       ctl = ' '
       error  = 0
       war = 0
       j2 = -2
       do 100 i=0,127
        c(i)=-1
        esc(i)=-1
100    continue
1       read (IN,'(a)',end = 10 ) s
        ls=index(s,'--')
        if(ls.eq.0) then
         ls = 256
        else
         ls = ls -1
        endif
c       print *,s
       i = 0
2      if(i.ge.ls) goto 1
        i = i +1
        if(s(i:i).eq.' ') goto 2
        jj = min(i+2,256)
        if(s(i:jj).eq.'esc') then
          i=i+2
          escape=.true.
          goto 2
        endif
        jj = min(i+3,256)
        if(s(i:jj).eq.'ctrl') then
          i=i+3
          ctrl=.true.
          ctl='ctrl'
          goto 2
        endif
        if(l) then
          j = ichar(s(i:i))
          j1 = j
          if(ctrl) j = mod(j,32)
          if(escape) then
            if(esc(j).ne.-1) then
c               print *,'warning caractere deja definie esc '
c     &                ,ctl,' ',char(j1),' = ',esc(j)
              war = war + 1
            endif
            esc(j) = 0
          else
            if(esc(j).ne.-1) then
c               print *,'warning caractere deja definie     '
c     &                ,ctl,' ',char(j1),' = ',c(j)
              war = war + 1
            endif
            c(j)=0
          endif
          l = .false.
        else
          k = ichar(s(i:i))-ichar('0')
          if(k.ge.0.and.k.le.9) then
            j2 = -1
            if(escape) then
              esc(j) = esc(j)*10 + k
            else
              c(j) = c(j)*10 + k
            endif
          else
            if(j2.eq.-1.and.s(i:i).eq.';') then
             if(escape) then
c               print 2000,'esc',ctl,char(j1),esc(j)
2000           format(1x,a,1x,a,1x,a,i12,' ; ')
             else
c               print 2000,'   ',ctl,char(j1),c(j)
             endif
             l = .true.
             escape =.false.
             ctrl   =.false.
             ctl =' '
             j2 = -2
            else
             error = error + 1
             print*,'ERREUR de syntaxe:',error,' on attendait un nombre'
             jj = min(256,ls+20)
c             print *,s(1:jj)
c             print *,(' ',jj=1,i-1),'!'
            endif
          endif 
        endif
        goto 2
10      continue
        if(j2.eq.-1) then
           if(escape) then
c             print 2000,'esc',ctl,char(j1),esc(j)
           else
c             print 2000,'   ',ctl,char(j1),c(j)
           endif
        elseif(.not.l) then
          print *,' ERREUR de syntaxe avant la fin de fichier '
     &           ,' on attendait un nombre'
          error = error + 1
        endif
        do 11 i=0,127
         if(c(i).eq.-1) c(i)=0
         if(esc(i).eq.-1) esc(i)=0
11      continue
        if(error.eq.0) then
c          print *,'on genere dans :',nom(1:kk)//'.ins.ftn'
          write(OUT,1000)
          write(OUT,1001) 'chatyp',(c(i),i=0,127)
          write(OUT,'(5x,''&  /'')')
          write(OUT,1001) 'esctyp',(esc(i),i=0,127)
          write(OUT,'(5x,''&  /'')')
        else
          print *,'nombre d''erreur non nulle (',error
     &           ,'), on ne genere rien .'
        endif
        if(war.ne.0) print *,'nombre de warning :',war
1000    format (6x,'integer chatyp(0:127),esctyp(0:127)')
1001    format ( 6x,'data ',a,' /'/
     &          13(5x,'&',10(i5:,',')/))
999     continue
        close(1)
        close(2)
        end
