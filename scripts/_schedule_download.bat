@echo off
REM ================================================================
REM  Paper 5 - GSE276202 数据定时下载 (凌晨3:00执行)
REM  使用方法:
REM    1. 以管理员身份打开PowerShell
REM    2. 运行: .\scripts\_schedule_download.ps1
REM    3. 或手动创建计划任务
REM ================================================================

echo ==========================================
echo  GSE276202 Download Scheduler
echo ==========================================
echo.

set RSCRIPT_PATH="C:\Program Files\R\R-4.3.2\bin\Rscript.exe"
set SCRIPT_PATH="%~dp0_download_GSE276202.R"
set TASK_NAME="Paper5_Download_GSE276202"

echo Rscript: %RSCRIPT_PATH%
echo Script:  %SCRIPT_PATH%
echo.

REM 方法1: 检查是否有schtasks权限
where schtasks >nul 2>&1
if %ERRORLEVEL% EQU 0 (
    echo 正在创建Windows计划任务...
    schtasks /Create /TN %TASK_NAME% /TR "%RSCRIPT_PATH% %SCRIPT_PATH%" /SC ONCE /ST 03:00 /F
    if %ERRORLEVEL% EQU 0 (
        echo.
        echo [成功] 计划任务已创建: %TASK_NAME%
        echo [时间] 将于今天凌晨 03:00 或明天凌晨 03:00 执行
        echo.
        echo 查看任务: schtasks /Query /TN %TASK_NAME%
        echo 删除任务: schtasks /Delete /TN %TASK_NAME% /F
    ) else (
        echo [失败] 无法创建计划任务, 请以管理员身份运行
        echo.
        echo 手动执行: %RSCRIPT_PATH% %SCRIPT_PATH%
    )
) else (
    echo schtasks 不可用, 请直接使用Rscript运行:
    echo %RSCRIPT_PATH% %SCRIPT_PATH%
)

echo.
echo ==========================================
pause