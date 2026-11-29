
$Driver = 'mhavocpe'
$FilePrefix = 'mhpe'
$TournamentPrefix = 'te'

#Get Current Build Version
$MinorVersion = (Select-String -Path 'havoc.ah' '^MINOR_VERSION =\s?\$(\d+)\s?$' -AllMatches).Matches.Groups[1].Value
$MajorVersion = (Select-String -Path 'havoc.ah' '^MAJOR_VERSION =\s?\$(\d+)\s?$' -AllMatches).Matches.Groups[1].Value

#$FolderPath = "C:\Users\jaskey\Documents\GitHub\jessaskey\mhavocpe\ROMs\_builds\"
$ScriptLocation = (Get-Location).Path
#echo $ScriptLocation
("Script... " + $ScriptLocation)

$FolderPath = [System.IO.Path]::Combine( $ScriptLocation, "..\..\mhavocpe\ROMs\_builds\" )
#echo $FolderPath
("Output destination... " + (Resolve-Path $FolderPath).Path)

function Build-Edition() {
	param([string]$OutputPath, [string]$LanguageCode, [string]$MajorVersion, [string]$MinorVersion)
	
	Output-ROMS $OutputPath $LanguageCode 'promisedend' $MajorVersion $MinorVersion 'adpcm'
	Output-ROMS $OutputPath $LanguageCode 'tournament' $MajorVersion $MinorVersion 'adpcm'
	Output-ROMS $OutputPath $LanguageCode 'promisedend' $MajorVersion $MinorVersion 'lpc'
	Output-ROMS $OutputPath $LanguageCode 'tournament' $MajorVersion $MinorVersion 'lpc'
}

function Output-ROMS() {
	param([string]$OutputPath, [string]$LanguageCode, [string]$EditionCode, [string]$MajorVersion, [string]$MinorVersion, [string]$SpeechCode)

	$LanguageValue = '0'
	Switch($LanguageCode) {
		'en' {$LanguageValue = '0'}
		'de' {$LanguageValue = '1'}
		'fr' {$LanguageValue = '2'}
	}

	$EditionValue = '0'
	switch($EditionCode) {
		'tournament' {$EditionValue = '1'}
	}
	
	$SpeechValue = '0'
	Switch($SpeechCode) {
		'adpcm' {$SpeechValue = '0'}
		'lpc' {$SpeechValue = '1'}
	}
	
	(Get-Content 'havoc.ah') -replace '^SPEECH = .$', ('SPEECH = ' + $SpeechValue) -replace '^LANGUAGE = .$', ('LANGUAGE = ' + $LanguageValue) -replace '^TOURNAMENT_EDITION = .$', ('TOURNAMENT_EDITION = ' + $EditionValue) -replace '^DEBUG = .$', 'DEBUG = 0' | Set-Content -Path 'havoc.ah'

	$TargetArchive = ($Driver + "_" + $LanguageCode)
    If ($EditionCode -ne 'promisedend') { $TargetArchive = ($TargetArchive + "_" + $EditionCode) }
    $TargetArchive = ($TargetArchive + "_" + $SpeechCode + "_" + $MajorVersion + $MinorVersion)
    $LstArchive = ($TargetArchive + "_listings.zip")
    $TargetArchive = ($TargetArchive + ".zip")
	
    #echo this
    ("Building... " + $TargetArchive)
    $TargetArchive = ($OutputPath + "\\" + $TargetArchive)
    
    $LstPath = $OutputPath + "\\_listings"
    if (![System.IO.Directory]::Exists($LstPath)) {
        New-Item -Path ($LstPath) -ItemType Directory
    }
    $LstArchive = ($LstPath + "\\" + $LstArchive)

    #delete intermdiate output files before building each package.
    remove-Item -Path ".\exp" -Recurse -Force -ErrorAction Ignore
    remove-Item -Path ".\lst" -Recurse -Force -ErrorAction Ignore
    remove-Item -Path ".\obj" -Recurse -Force -ErrorAction Ignore
    remove-Item -Path ".\sym" -Recurse -Force -ErrorAction Ignore

	Build-Files $LanguageCode
	
	$MazeCollectionName = (Select-String -Path 'lst/auxpgm_6.lst' 'MAZECOLLECTION\: ([\S ]*)$' -AllMatches).Matches.Groups[1].Value
	$BuildDate = Get-Date -Format "dddd MM/dd/yyyy HH:mm K"
	
	("BuildDate: " + $BuildDate + "`r`nVersion: " + $MajorVersion + $MinorVersion + "`r`nLanguage: " + $LanguageCode + "`r`nEdition: " + $EditionCode + "`r`nCollection: " + $MazeCollectionName + "`r`nSpeech: " + $SpeechCode) | Set-Content -Path 'rom\buildinfo.txt'
    
    $FileName = ("rom\\" + $FilePrefix)
	If ($LanguageCode -ne 'en') { $FileName = ($FileName + $LanguageCode) }
	If ($EditionCode -eq "tournament") { $FileName = ($FileName + $TournamentPrefix) }	
	$FileName = ($FileName + $MajorVersion + $MinorVersion)
    #If ($SpeechCode -eq "lpc") { $FileName = ($FileName + "_" + $SpeechCode) }
     
	#Copy the Speech ROM to target always
	cmd /c copy /b rom\mhavocpe.x1 ($FileName + ".x1") >$null

	Switch($SpeechCode) {
		'adpcm' {
			Get-ChildItem -Path rom\buildinfo.txt, rom\136002-125.6c,($FileName+".1l"),($FileName+".1mn"),($FileName+".1np"),($FileName+".1q"),($FileName+".6h"),($FileName+".6jk"),($FileName+".6kl"),($FileName+".9s"),($FileName+".x1") | Compress-Archive -Force -DestinationPath $TargetArchive
		}
		'lpc' {
			Get-ChildItem -Path rom\buildinfo.txt, rom\136002-125.6c,($FileName+".1l"),($FileName+".1mn"),($FileName+".1np"),($FileName+".1q"),($FileName+".6h"),($FileName+".6jk"),($FileName+".6kl"),($FileName+"lpc.9s") | Compress-Archive -Force -DestinationPath $TargetArchive
		}
	}
    
    Compress-Archive -Force -Path lst -DestinationPath $LstArchive
	
}

function Build-Files() {
    param([string]$LanguageCode)

    # 3 passes on the entire file set to build
    Compile-All 3

	$FileNamePrefix =  ("rom\" + $FilePrefix)   
    If ($LanguageCode -ne 'en') { $FileNamePrefix = ($FileNamePrefix + $LanguageCode)}
	If ($EditionCode -eq "tournament") { $FileNamePrefix = ($FileNamePrefix + $TournamentPrefix) }
	$FileNamePrefix = ($FileNamePrefix + $MajorVersion + $MinorVersion)	
	#If ($SpeechCode -eq "lpc") { $FileNamePrefix = ($FileNamePrefix + "_" + $SpeechCode) }
	
	.\split obj\mh_alpha.obj 16384 >$null
	cmd /c copy /b obj\mh_alpha.obj.1 ($FileNamePrefix + ".1mn") >$null
	cmd /c copy /b obj\mh_alpha.obj.2 ($FileNamePrefix + ".1l") >$null
	cmd /c copy /b obj\auxpgm_0.obj+obj\auxpgm_1.obj+obj\auxpgm_4.obj+obj\auxpgm_5.obj ($FileNamePrefix + ".1q") >$null
	cmd /c copy /b obj\auxpgm_2.obj+obj\auxpgm_3.obj+obj\auxpgm_6.obj+obj\auxpgm_7.obj ($FileNamePrefix + ".1np") >$null

    cmd /c copy /b obj\mh_vrom.obj ($FileNamePrefix + ".6kl") >$null
	cmd /c copy /b obj\mh_vrom0.obj + obj\mh_vrom1.obj ($FileNamePrefix + ".6h") /B >$null
	cmd /c copy /b obj\mh_vrom2.obj + obj\mh_vrom3.obj ($FileNamePrefix + ".6jk") /B >$null
    
    Switch($SpeechCode) {
		'adpcm' {
			cmd /c copy /b obj\mh_gamma.obj ($FileNamePrefix + ".9s") >$null
		}
		'lpc' {
			cmd /c copy /b obj\mh_gamma.obj ($FileNamePrefix + "lpc.9s") >$null
		}
    }
}

function Compile-All()
{
param([int]$numberCompilerPasses)

    $stdErrFile = [System.IO.Path]::GetTempFileName()

    try {

        for ($i = 1; $i -le $numberCompilerPasses; $i++) {

            Clear-Content -Path $stdErrFile
            [bool]$checkErrors = ($i -eq $numberCompilerPasses)

            Compile-File "mh_beta" $checkErrors
            Compile-File "auxpgm_0" $checkErrors
            Compile-File "auxpgm_1" $checkErrors
            Compile-File "auxpgm_2" $checkErrors
            Compile-File "auxpgm_3" $checkErrors
            Compile-File "auxpgm_4" $checkErrors
            Compile-File "auxpgm_5" $checkErrors
            Compile-File "auxpgm_6" $checkErrors
            Compile-File "auxpgm_7" $checkErrors
            Compile-File "mh_vrom" $checkErrors
            Compile-File "mh_vrom0" $checkErrors
            Compile-File "mh_vrom1" $checkErrors
            Compile-File "mh_vrom2" $checkErrors
            Compile-File "mh_vrom3" $checkErrors
            Compile-File "mh_gamma" $checkErrors
            Compile-File "mh_alpha" $checkErrors
        }
    }
    finally {
        # Clean up the temp file
        if (Test-Path $stdErrFile) { Remove-Item $stdErrFile -Force }
    }
}

function Compile-File()
{
param([string]$sourceFile, [bool]$checkErrors)

    $stdErrFile = [System.IO.Path]::GetTempFileName()

    try {

        # Apparently TASM.exe only outputs to stdout regardless of status.
        $process = Start-Process -FilePath "tasmx.exe" `
                    -ArgumentList "-65 -g3 -c -fff -s -e -ll -y -wmhtext.tab $sourceFile.asm .\obj\$sourceFile.obj .\lst\$sourceFile.lst .\exp\$sourceFile.exp .\sym\$sourceFile.sym" `
                    -RedirectStandardOutput $stdErrFile `
                    -Wait -PassThru -WindowStyle Hidden -ErrorAction Stop

        $compileOutput = Get-Content -Path $stdErrFile -Raw

        #$compileOutput -split "`r?`n" | Select-String -Pattern "Error" -SimpleMatch

        # Search stdout for the Error phrase. This seems to be the best option given TASM always returns 0 and on stdout
        if ($checkErrors -and ($process.ExitCode -ne 0 -or $compileOutput.IndexOf("ERROR:", [System.StringComparison]::OrdinalIgnoreCase) -ge 0)) {
            Write-Error "Process failed (File ($sourceFile) Exit Code $($process.ExitCode)):`n$compileOutput"
            exit 1
        }
    }
    catch {
        Write-Error "Launch failure: $($_.Exception.Message)"
        exit 1
    }
}

#**********************************
#MAIN SCRIPT STARTS HERE
#**********************************

$OutputPath = ($FolderPath + $MajorVersion + "." + $MinorVersion)

if (![System.IO.Directory]::Exists($OutputPath)) {
	New-Item -Path ($OutputPath) -ItemType Directory
}

Build-Edition $OutputPath 'en' $MajorVersion $MinorVersion
Build-Edition $OutputPath 'de' $MajorVersion $MinorVersion
Build-Edition $OutputPath 'fr' $MajorVersion $MinorVersion

#restore default build flags
(Get-Content 'havoc.ah') -replace '^SPEECH = .$', 'SPEECH = 0' -replace '^LANGUAGE = .$', 'LANGUAGE = 0' -replace '^TOURNAMENT_EDITION = .$', 'TOURNAMENT_EDITION = 0' -replace '^DEBUG = .$', 'DEBUG = 0' | Set-Content -Path 'havoc.ah'