      subroutine signat (string,lg)
      integer ndess,lg
      character*(*) string
      character*255 str
      integer l
 
      character date*6,heure*12,utili*40

      character*80 kinfo
      external kinfo
 
      date=kinfo('DATE')
      heure=kinfo('HEURE')
      utili=' '
      utili=kinfo('UTILISATEUR')
      do 1 l=40,1,-1
        if(utili(l:l).ne.' ')goto 2
1     continue
2     continue
      write(str,200)date(5:6),date(3:4),date(1:2)
     &  ,heure(1:2),heure(3:4),utili(1:l)
200   format('le ',a2,':',a2,':19',a2
     &  ,' a ',a2,'h ',a2,'mn.    Utilisateur: ',a)
      string = str
      lg = min(len(string),index(str,'r:')+2+l)
      end
