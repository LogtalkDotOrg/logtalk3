#############################################################################
##
##   DOT, d2, and PlantUML diagram files to SVG files conversion script
##   Last updated on December 15, 2026
##
##   This file is part of Logtalk <https://logtalk.org/>
##   Copyright 2022-2026 Paulo Moura <pmoura@logtalk.org>
##   Copyright 2022 Hans N. Beck
##   SPDX-License-Identifier: Apache-2.0
##
##   Licensed under the Apache License, Version 2.0 (the "License");
##   you may not use this file except in compliance with the License.
##   You may obtain a copy of the License at
##
##       http://www.apache.org/licenses/LICENSE-2.0
##
##   Unless required by applicable law or agreed to in writing, software
##   distributed under the License is distributed on an "AS IS" BASIS,
##   WITHOUT WARRANTIES OR CONDITIONS OF ANY KIND, either express or implied.
##   See the License for the specific language governing permissions and
##   limitations under the License.
##
#############################################################################


#Requires -Version 7.3

[CmdletBinding()]
param(
	[Parameter()]
	[String]$c = "dot",
	[String]$l = "elk",
	[String]$f = "svg",
	[String]$a = "",
	[Switch]$e,
	[Switch]$v,
	[Switch]$h
)

function Write-Script-Version {
	$myFullName = $MyInvocation.ScriptName
	$myName = Split-Path -Path $myFullName -leaf -Resolve
	Write-Output "$myName 0.19"
}

function Get-Logtalkhome {
	if ($null -eq $env:LOGTALKHOME) {
		Write-Output "The environment variable LOGTALKHOME should be defined first,"
		Write-Output "pointing to your Logtalk installation directory!"
		Write-Output "Trying the default locations for the Logtalk installation..."

		$DEFAULTPATHS = [string[]](
			(Join-Path ${env:ProgramFiles(x86)} "Logtalk"),
			(Join-Path $env:ProgramFiles "Logtalk"),
			(Join-Path $env:LOCALAPPDATA "Logtalk")
		)

		# Checking all default paths
		foreach ($DEFAULTPATH in $DEFAULTPATHS) {
			Write-Output "Looking for: $DEFAULTPATH"
			if (Test-Path $DEFAULTPATH) {
				Write-Output "... using Logtalk installation found at $DEFAULTPATH"
				$env:LOGTALKHOME = $DEFAULTPATH
				break
			}
		}
	}
	# At the end LOGTALKHOME was set already or now is set
}

function Get-Logtalkuser {
	if ($null -eq $env:LOGTALKUSER) {
		Write-Output "After the script completion, you must set the environment variable"
		Write-Output "LOGTALKUSER pointing to your Documents\Logtalk directory."
		$DocumentsPath = [Environment]::GetFolderPath("MyDocuments")
		$env:LOGTALKUSER = Join-Path $DocumentsPath "Logtalk"
	}
	# At the end LOGTALKUSER was set already or now is set
}

function Write-Usage-Help() {
	$myFullName = $MyInvocation.ScriptName
	$myName = Split-Path -Path $myFullName -leaf -Resolve

	Write-Output "This script converts .d2, .dot, and .puml files in the current directory (SVG by default)"
	Write-Output ""
	Write-Output "Usage:"
	Write-Output "  $myName [-c command] [-f format] [-e] [-a arguments]"
	Write-Output "  $myName [-l layout] [-f format] [-e] [-a arguments]"
	Write-Output "  $myName -v"
	Write-Output "  $myName -h"
	Write-Output ""
	Write-Output "Optional arguments:"
	Write-Output "  -c Graphviz command (dot, circo, fdp, or neato; default is $c)"
	Write-Output "  -l d2 layout (dagre, elk, or tala; default is $l)"
	Write-Output "  -f output format (default is $f)"
	Write-Output "  -e embed styles in Graphviz and D2 SVG output (PlantUML embeds its own styles)"
	Write-Output "  -a additional arguments wrapped as a string to be passed to the converter command (no default)"
	Write-Output "  -v print version"
	Write-Output "  -h print help"
	Write-Output ""
	Write-Output "For PlantUML, set PLANTUML_JAR to the JAR path or put plantuml on PATH."
	Write-Output ""
}

function Confirm-Parameters() {

	if ($h -eq $true) {
		Write-Usage-Help
		Exit 0
	}

	if ($v -eq $true) {
		Write-Script-Version
		Exit 0
	}

	if ($c -ne "dot" -and $c -ne "circo" -and $c -ne "fdp" -and $c -ne "neato") {
		Write-Error "Error! Unknown Graphviz command: $c"
		Start-Sleep -Seconds 2
		Exit 1
	}

	if ($l -ne "dagre" -and $l -ne "elk" -and $l -ne "tala") {
		Write-Error "Error! Unknown d2 layout: $l"
		Start-Sleep -Seconds 2
		Exit 1
	}

}


function Add-SvgStyles([System.IO.FileInfo] $Source, [string] $Renderer) {
	$output = Join-Path $PWD "$($Source.BaseName).svg"
	$svg = [System.IO.File]::ReadAllText($output)
	$sourceText = [System.IO.File]::ReadAllText($Source.FullName)
	$selectors = [regex]::Matches($sourceText, '(?m)^# logtalk-hover: (svg(?:[.]d2-svg)?:has[(][.][A-Za-z0-9_.,:() -]+)\r?$')
	$rules = @(
		if ($e) {
			$section = ''
			$css = foreach ($line in [System.IO.File]::ReadLines($stylesheetPath)) {
				if ($line -cmatch '^/\* lgt2svg: ([a-z0-9]+) \*/$') {
					$section = $Matches[1]
				} elseif ($section -eq 'shared' -or $section -eq $Renderer) {
					[System.Security.SecurityElement]::Escape($line)
				}
			}
			if (!$css) {
				throw "Could not find embeddable CSS in $stylesheetPath."
			}
			$css
		}
		foreach ($selector in $selectors) {
			$selector.Groups[1].Value + ' { opacity: 1; }'
		}
	)
	if ($rules.Count -gt 0) {
		$root = [regex]::Match($svg, '<svg(?:\s[^>]*)?>')
		if (!$root.Success) {
			throw "Could not find the SVG root element in $output."
		}
		$svg = $svg.Insert($root.Index + $root.Length, ("`n<style>`n" + ($rules -join "`n") + "`n</style>`n"))
	} elseif ($Renderer -ne 'd2') {
		return
	}
	if ($e) {
		$svg = [regex]::Replace($svg, '(?m)^<\?xml-stylesheet[ \t]+(?:[^>\r\n]*[ \t])?href="diagrams[.]css"(?:[ \t][^>\r\n]*)?\?>[ \t]*\r?\n?', '')
	} elseif ($Renderer -eq 'd2') {
		$stylesheet = '<?xml-stylesheet href="diagrams.css" type="text/css"?>'
		if ($svg -match '^<\?xml[^?]*\?>') {
			$svg = $Matches[0] + "`n" + $stylesheet + "`n" + $svg.Substring($Matches[0].Length)
		} else {
			$svg = $stylesheet + "`n" + $svg
		}
	}
	[System.IO.File]::WriteAllText($output, $svg, [System.Text.UTF8Encoding]::new($false))
}


###################### here it starts ############################

Confirm-Parameters

Get-Logtalkhome

# Check for existence
if (Test-Path $env:LOGTALKHOME) {
	$output = "Found LOGTALKHOME at: $env:LOGTALKHOME"
	Write-Output $output
} else {
	Write-Error "... unable to locate Logtalk installation directory!"
	Start-Sleep -Seconds 2
	Exit 1
}

Get-Logtalkuser

# Check for existence
if (Test-Path $env:LOGTALKUSER) {
	$VersionFile = "VERSION.txt"
	if (!(Test-Path (Join-Path $env:LOGTALKUSER $VersionFile))) {
		Write-Output "Cannot find $VersionFile in the Logtalk user directory at $env:LOGTALKUSER!"
		Write-Output "Creating an up-to-date Logtalk user directory..."
		logtalk_user_setup
	} else {
		$system_version = Get-Content (Join-Path $env:LOGTALKHOME $VersionFile)
		$user_version   = Get-Content (Join-Path $env:LOGTALKUSER $VersionFile)
		if ($user_version -lt $system_version) {
			Write-Output "Logtalk user directory at $env:LOGTALKUSER is outdated: "
			Write-Output "    $user_version < $system_version"
			Write-Output "Creating an up-to-date Logtalk user directory..."
			logtalk_user_setup
		}
	}
} else {
	Write-Output "Cannot find the Logtalk user directory at $env:LOGTALKUSER!"
	Write-Output "Running the logtalk_user_setup shell script to create the directory:"
	logtalk_user_setup
}

$d2_failed_flag = $false
$dot_failed_flag = $false
$puml_failed_flag = $false

$d2_count = Get-ChildItem -Path . -Filter *.d2 | Measure-Object | ForEach-Object{$_.Count}
$dot_count = Get-ChildItem -Path . -Filter *.dot | Measure-Object | ForEach-Object{$_.Count}
$puml_files = @(Get-ChildItem -LiteralPath . -Filter "*.puml" -File)

if ($d2_count -gt 0) {
	if ($null -eq (Get-Command "d2" -ErrorAction SilentlyContinue)) {
		Write-Error "Error: d2 command-line executable not found!"
		Write-Error "See https://d2lang.com/ for installation instructions."
		Exit 1
	}
}

if ($dot_count -gt 0) {
	if ($null -eq (Get-Command "$c" -ErrorAction SilentlyContinue)) {
		Write-Error "Error: $c command-line executable not found!"
		Write-Error "See https://graphviz.org/ for installation instructions."
		Exit 1
	}
}

if ($puml_files.Count -gt 0) {
	$plantuml_arguments = @()
	if ($env:PLANTUML_JAR) {
		if (!(Test-Path -LiteralPath $env:PLANTUML_JAR -PathType Leaf)) {
			Write-Error "PLANTUML_JAR must point to a PlantUML JAR file."
			Exit 1
		}
		if ($null -eq (Get-Command "java" -ErrorAction SilentlyContinue)) {
			Write-Error "Cannot find java to run PLANTUML_JAR."
			Exit 1
		}
		$plantuml_command = "java"
		$plantuml_arguments = @("-Djava.awt.headless=true", "-jar", $env:PLANTUML_JAR)
	} elseif ($null -ne (Get-Command "plantuml" -ErrorAction SilentlyContinue)) {
		$plantuml_command = "plantuml"
	} else {
		Write-Error "Cannot find plantuml. Install it or set PLANTUML_JAR to the JAR path."
		Write-Error "See https://plantuml.com/ for installation instructions."
		Exit 1
	}

	# PlantUML's named format flags avoid the PNG fallback of --format.
	$plantuml_format = "--$f"
	$plantuml_options = @("--no-error-image")
	if ($f -ceq "svg") {
		$plantuml_options += @("--pragma", "svginteractive=true")
	} else {
		$in_format_list = $false
		$format_flags = foreach ($line in (& $plantuml_command @plantuml_arguments --help-more)) {
			if ($line -match '^Available formats:\s*$') {
				$in_format_list = $true
			} elseif ($in_format_list) {
				if ($line -match '^\s+(--\S+)') {
					$Matches[1]
				} else {
					break
				}
			}
		}
		if ($plantuml_format -cnotin $format_flags) {
			Write-Error "PlantUML does not advertise an output format named '$f'. See its --help-more output."
			Exit 1
		}
	}
}

$stylesheetPath = Join-Path $env:LOGTALKUSER 'tools/diagrams/diagrams.css'
if (($d2_count -gt 0 -or $dot_count -gt 0) -and $f -eq "svg" -and !$e) {
	Copy-Item -LiteralPath $stylesheetPath -Destination .
}

if ($d2_count -gt 0) {
	Write-Output "Converting .d2 files to .$f files ..."
	Get-ChildItem -Path . -Filter *.d2 |
	Foreach-Object {
		Write-Host -NoNewline "  converting $($_.Name)"
		if ($a -ne "") {
			& d2 --layout $l (-Split $a) $_.Name "$($_.BaseName).$f"
		} else {
			& d2 --layout $l $_.Name "$($_.BaseName).$f"
		}
		if ($?) {
			if ($f -eq "svg") {
				try {
					Add-SvgStyles $_ d2
					Write-Output " done"
				} catch {
					$d2_failed_flag = $true
					Write-Error "Failed to add SVG styles: $_"
				}
			} else {
				Write-Output " done"
			}
		} else {
			$d2_failed_flag = $true
			Write-Output " failed"
		}
	}
}

if ($dot_count -gt 0) {
	Write-Output "Converting .dot files to .$f files ..."
	Get-ChildItem -Path . -Filter *.dot |
	Foreach-Object {
		Write-Host -NoNewline "  converting $($_.Name)"
		$converted = $false
		$counter = 24

		# Retry logic to handle Graphviz's random crashes
		while (-not $converted -and $counter -gt 0) {
			try {
				if ($a -ne "") {
					& $c -q "-T$f" -Gfontnames=svg -o "$($_.BaseName).$f" (-Split $a) $_.Name
				} else {
					& $c -q "-T$f" -Gfontnames=svg -o "$($_.BaseName).$f" $_.Name
				}

				# Check if command succeeded
				if ($?) {
					$converted = $true
				}
			}
			catch {
				# Continue on error
				Write-Host -NoNewline "."
			}

			$counter--
		}

		# Report conversion status
		if (-not $converted) {
			$dot_failed_flag = $true
			Write-Output " failed"
		} elseif ($f -eq "svg") {
			try {
				Add-SvgStyles $_ dot
				Write-Output " done"
			} catch {
				$dot_failed_flag = $true
				Write-Error "Failed to add SVG styles: $_"
			}
		} else {
			Write-Output " done"
		}
	}
}

if ($puml_files.Count -gt 0) {
	Write-Output "Converting .puml files to $f format ..."
	$puml_paths = @($puml_files.FullName)
	$extra_arguments = @()
	if ($a -ne "") {
		$extra_arguments = -Split $a
	}
	$puml_diagnostics = New-TemporaryFile -ErrorAction Stop
	try {
		& $plantuml_command @plantuml_arguments $plantuml_format @plantuml_options @extra_arguments @puml_paths 2> $puml_diagnostics.FullName
		# PlantUML can report a failed render on stderr and still return success.
		if (!$? -or (Select-String -Quiet -LiteralPath $puml_diagnostics.FullName -Pattern '^Warning: no image in ')) {
			$puml_failed_flag = $true
		}
		[Console]::Error.Write([System.IO.File]::ReadAllText($puml_diagnostics.FullName))
	} finally {
		Remove-Item -LiteralPath $puml_diagnostics.FullName
	}
}

if ($d2_count -eq 0 -and $dot_count -eq 0 -and $puml_files.Count -eq 0) {
	Write-Output "No diagram files found for .$f output in the current directory!"
	Write-Output ""
	Exit 0
} elseif (-not $d2_failed_flag -and -not $dot_failed_flag -and -not $puml_failed_flag) {
	Write-Output "Conversion done."
	Write-Output ""
	Exit 0
} else {
	Write-Error "One or more files could not be converted!"
	Write-Error ""
	Exit 1
}
