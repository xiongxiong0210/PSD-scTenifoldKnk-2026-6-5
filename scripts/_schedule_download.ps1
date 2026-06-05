# ================================================================
#  Paper 5 - Windows 计划任务 (PowerShell版本, 推荐使用)
#  右键 -> 以管理员身份运行 PowerShell
#  执行: .\scripts\_schedule_download.ps1
# ================================================================

$TaskName = "Paper5_Download_GSE276202"
$RscriptPath = "C:\Program Files\R\R-4.3.2\bin\Rscript.exe"
$ScriptPath = "$PSScriptRoot\_download_GSE276202.R"

# 尝试自动检测R路径
if (-not (Test-Path $RscriptPath)) {
    $possiblePaths = @(
        "C:\Program Files\R\R-4.4.0\bin\Rscript.exe",
        "C:\Program Files\R\R-4.3.3\bin\Rscript.exe", 
        "C:\Program Files\R\R-4.3.2\bin\Rscript.exe",
        "C:\Program Files\R\R-4.3.1\bin\Rscript.exe",
        "C:\Program Files\R\R-4.2.3\bin\Rscript.exe"
    )
    foreach ($p in $possiblePaths) {
        if (Test-Path $p) { $RscriptPath = $p; break }
    }
}

Write-Host "==========================================" -ForegroundColor Cyan
Write-Host " Paper 5 - GSE276202 Download Scheduler" -ForegroundColor Cyan
Write-Host "==========================================" -ForegroundColor Cyan
Write-Host ""
Write-Host " R Script:  $ScriptPath" -ForegroundColor Yellow
Write-Host " Rscript:   $RscriptPath" -ForegroundColor Yellow
Write-Host " Schedule:  TODAY 03:00 AM" -ForegroundColor Yellow
Write-Host ""

# 检查R是否存在
if (-not (Test-Path $RscriptPath)) {
    Write-Host "[ERROR] Rscript.exe not found!" -ForegroundColor Red
    Write-Host "Please install R from https://cran.r-project.org/"
    Write-Host "Or manually run: Rscript $ScriptPath"
    Read-Host "Press Enter to exit"
    exit 1
}

# 创建计划任务
$Action = New-ScheduledTaskAction -Execute $RscriptPath `
    -Argument $ScriptPath `
    -WorkingDirectory (Get-Location).Path

$Trigger = New-ScheduledTaskTrigger -Once -At (Get-Date -Hour 3 -Minute 0 -Second 0)

$Settings = New-ScheduledTaskSettingsSet `
    -AllowStartIfOnBatteries `
    -DontStopIfGoingOnBatteries `
    -StartWhenAvailable `
    -MultipleInstances IgnoreNew

try {
    Register-ScheduledTask -TaskName $TaskName `
        -Action $Action `
        -Trigger $Trigger `
        -Settings $Settings `
        -Description "Download GSE276202 stroke repair snRNA-seq data at 3AM" `
        -Force `
        -ErrorAction Stop

    Write-Host "[SUCCESS] Scheduled task created: $TaskName" -ForegroundColor Green
    Write-Host "[TIME] Will execute at 03:00 AM TODAY (or tomorrow if past 3AM)"
    Write-Host ""
    Write-Host "  View tasks:  Get-ScheduledTask -TaskName '$TaskName'"
    Write-Host "  Delete task: Unregister-ScheduledTask -TaskName '$TaskName' -Confirm:`$false"
    
} catch {
    Write-Host "[FAILED] Cannot create scheduled task: $_" -ForegroundColor Red
    Write-Host ""
    Write-Host "Fallback: Run manually now"
    & $RscriptPath $ScriptPath
}

Write-Host ""
Read-Host "Press Enter to exit"