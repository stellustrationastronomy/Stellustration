ScreenRes 1000,1000,32
dim shared as CSVTable PlanetTbl

sub extractasteroids(FileToLoad as string,OBJ as byte)
	'for asteroids and comets:
	Dim as long a,b,f
	PlanetTbl.Load(FileToLoad & ".csv")
	PlanetTbl.SetUp
	ReDim PlanetLoad(PlanetTbl.RowNum) as KeplerPlanet
	For b=1 to PlanetTbl.RowNum
		with PlanetLoad(a)
			.SemiMajAxis=val(PlanetTbl.cell(b,0))
			.Eccentricity=val(PlanetTbl.cell(b,1))
			.Inclination=val(PlanetTbl.cell(b,2))*PID180
			.LongAscNode=val(PlanetTbl.cell(b,3))*PID180
			.LongPerihelion=.LongAscNode+val(PlanetTbl.cell(b,4))*PID180
			.MeanAnomalyJ2000=val(PlanetTbl.cell(b,5))/360+0.5
			.EpochJ2000=val(PlanetTbl.cell(b,6))-2451545
			.SidOrbitPeriod=1/val(PlanetTbl.cell(b,7))
			.AbsoluteMag=MagDiff^(-val(PlanetTbl.cell(b,8)))
			.PName.Name=PlanetTbl.cell(b,9)
			.PName.OBJtype=		OBJ
			if .SidOrbitPeriod=0 then Continue for
			
			'? .Eccentricity
			'? .Inclination
			'? .LongAscNode
			'? .LongPerihelion
			'? .MeanAnomalyJ2000
			'? .EpochJ2000
			'? .SidOrbitPeriod
			'? .AbsoluteMag
			'? .PName
			'? .SemiMajAxis
			'sleep
			end with
		a+=1
	Next
	a-=1
	ReDim preserve PlanetLoad(a)
	? "Writing file!"
	f= FreeFile
	Open Filetoload & ".planet" For Output As #f
	If Err>0 Then Print "Error opening the file":End
	Put #f, ,a
	Put #f, ,PlanetLoad()
	Close #f
	? "Done writing file!"
end sub

sub extractplanets(FileToLoad as string)
	PlanetTbl.Load(FileToLoad & ".csv")
	PlanetTbl.SetUp
	Dim as long a,b,f
	ReDim PlanetLoad(PlanetTbl.RowNum) as KeplerPlanet
	ReDim KPertur(PlanetTbl.RowNum) as PlanetPertur
	For b=1 to PlanetTbl.RowNum step 2
		with PlanetLoad(a)
			.SemiMajAxis=		val(PlanetTbl.cell(b,1))
			.Eccentricity=		val(PlanetTbl.cell(b,2))
			.Inclination=		val(PlanetTbl.cell(b,3))*PID180
			.LongPerihelion=	val(PlanetTbl.cell(b,5))*PID180
			.MeanAnomalyJ2000=	val(PlanetTbl.cell(b,4))/360+0.5-.LongPerihelion/Pi*0.5
			.SidOrbitPeriod=	val(PlanetTbl.cell(b+1,4))/360/36525
			.LongAscNode=		val(PlanetTbl.cell(b,6))*PID180
			.AbsoluteMag=		MagDiff^(-val(PlanetTbl.cell(b,7)))
			.PName.Name=PlanetTbl.cell(b,0)
			.PName.OBJtype=		2
			.Radius=val(PlanetTbl.cell(b,8))*KmToAU
			'? .SemiMajAxisChg
			'? .EccentricityChg
			'? .InclinationChg
			'? .LongPerihelionChg
			'? .LongAscNodeChg
			'? .PName
		end with
		with KPertur(a)
			.SemiMajAxisChg=	val(PlanetTbl.cell(b+1,1))
			.EccentricityChg=	val(PlanetTbl.cell(b+1,2))
			.InclinationChg=	val(PlanetTbl.cell(b+1,3))*PID180
			.LongPerihelionChg=	val(PlanetTbl.cell(b+1,5))*PID180
			.LongAscNodeChg=	val(PlanetTbl.cell(b+1,6))*PID180
			.b=val(PlanetTbl.cell(b,10))
			.c=val(PlanetTbl.cell(b,11))
			.s=val(PlanetTbl.cell(b,12))
			.f=val(PlanetTbl.cell(b,13))*PID180
			.ma=PlanetLoad(a).MeanAnomalyJ2000
		end with
		a+=1
	Next
	a-=1
	ReDim preserve PlanetLoad(a)
	ReDim preserve KPertur(a)
	f= FreeFile
	Open Filetoload & ".planetp" For Output As #f
	If Err>0 Then Print "Error opening the file":End
	Put #f, ,a
	Put #f, ,KPertur()
	Close #f
	? "Writing file!"
	f= FreeFile
	Open Filetoload & ".planet" For Output As #f
	If Err>0 Then Print "Error opening the file":End
	Put #f, ,a
	Put #f, ,PlanetLoad()
	Close #f
	? "Done writing file!"
end sub

sub extractmoon(FileToLoad as string)
	PlanetTbl.Load(FileToLoad & ".csv")
	PlanetTbl.SetUp
	Moon.SemiMajAxis=		val(PlanetTbl.cell(1,1))*KmToAU
	Moon.Eccentricity=		val(PlanetTbl.cell(1,2))
	Moon.Inclination=		val(PlanetTbl.cell(1,5))*PID180
	Moon.LongAscNode=		val(PlanetTbl.cell(1,6))*PID180
	Moon.LongPerihelion=	Moon.LongAscNode+val(PlanetTbl.cell(1,3))*PID180
	Moon.MeanAnomalyJ2000=	val(PlanetTbl.cell(1,4))/360+0.5
	Moon.SidOrbitPeriod=	1/val(PlanetTbl.cell(1,7))
	Moon.AbsoluteMag=		MagDiff^(-6)
	Moon.PName.name=		PlanetTbl.cell(1,0)
	Moon.PName.OBJtype=		5
	Moon.Radius=			val(PlanetTbl.cell(1,10))*KmToAU
	MoonPertur.LongPerihelionChg=	100/val(PlanetTbl.cell(1,8))*Pi*2
	MoonPertur.LongAscNodeChg=	-100/val(PlanetTbl.cell(1,9))*Pi*2
	MoonPertur.ma=Moon.MeanAnomalyJ2000
	dim as long f=FreeFile
	Open Filetoload & ".planet" For Output As #f
	If Err>0 Then Print "Error opening the file":End
	Put #f, ,Moon
	Put #f, ,MoonPertur
	Close #f
	? "Done writing file!"
end sub

'extractasteroids("PlanetData\Asteroids",3)
'extractasteroids("PlanetData\Comets",4)
'extractplanets("PlanetData\Planets")
'extractplanets("PlanetData\Planets local epoch")
extractmoon("PlanetData\Moon")
'sleep 1000
'end
