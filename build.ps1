# build.ps1
# 自動編譯 OCaml 或 Lwt 程式
# 支援資料夾中唯一的 .ml 檔案

$outdir = "bin"
$outfile = Join-Path $outdir "a.exe"

# 建立輸出資料夾
if (-not (Test-Path $outdir)) {
    New-Item -ItemType Directory -Path $outdir | Out-Null
}

# 停用 debugger socket 避免 Lwt seek 錯誤
$env:OCAMLRUNPARAM = "b=0"

# 偵測資料夾中唯一的 .ml 檔案
$mlFiles = Get-ChildItem -Path . -Filter "*.ml"
if ($mlFiles.Count -eq 0) {
    Write-Error "No .ml file found in the current folder."
    exit 1
} elseif ($mlFiles.Count -gt 1) {
    Write-Error "Multiple .ml files found. Please keep only one in this folder or modify the script."
    exit 1
}

$source = $mlFiles[0].Name
Write-Host "Detected source file: $source"

# 判斷是否使用 Lwt
$content = Get-Content $source -Raw
if ($content -match "Lwt") {
    Write-Host "Detected Lwt in source, using ocamlfind to compile..."
    ocamlfind ocamlopt -linkpkg -package lwt,lwt.unix -o $outfile $source
} else {
    Write-Host "Pure OCaml detected, using ocamlopt..."
    ocamlopt -o $outfile $source
}

# 執行程式
Write-Host "Running $outfile ..."
& $outfile
