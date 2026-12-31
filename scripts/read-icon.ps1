# What Windows' icon loader reads from an .ico. Run by tests/icon-tools-test.lisp.
#   powershell -File scripts/read-icon.ps1 FILE PIXELS 16,32,256
# Prints "width height" for each size and writes the RGBA pixels to PIXELS.
# It calls user32's LoadImage: the .NET Framework's Icon(path, 256, 256)
# returns the next smaller image, for a file written by Pillow too.
param([string]$Path, [string]$Pixels, [string]$Sizes)
$ErrorActionPreference = 'Stop'
Add-Type -AssemblyName System.Drawing
Add-Type -Namespace Native -Name User32 -MemberDefinition @'
[DllImport("user32.dll", CharSet = CharSet.Unicode, SetLastError = true)]
public static extern IntPtr LoadImage(IntPtr instance, string name, uint type, int width, int height, uint flags);
'@
$out = New-Object System.IO.MemoryStream
foreach ($side in $Sizes.Split(',')) {
    $handle = [Native.User32]::LoadImage([IntPtr]::Zero, $Path, 1, [int]$side, [int]$side, 0x10)  # icon, from a file
    if ($handle -eq [IntPtr]::Zero) { throw "LoadImage failed for $side" }
    $bitmap = [System.Drawing.Icon]::FromHandle($handle).ToBitmap()
    "$($bitmap.Width) $($bitmap.Height)"
    $rect = New-Object System.Drawing.Rectangle(0, 0, $bitmap.Width, $bitmap.Height)
    $data = $bitmap.LockBits($rect, 'ReadOnly', 'Format32bppArgb')
    $bytes = New-Object byte[] ($bitmap.Width * $bitmap.Height * 4)
    [System.Runtime.InteropServices.Marshal]::Copy($data.Scan0, $bytes, 0, $bytes.Length)
    $bitmap.UnlockBits($data)
    for ($i = 0; $i -lt $bytes.Length; $i += 4) {   # BGRA to RGBA
        $b = $bytes[$i]; $bytes[$i] = $bytes[$i + 2]; $bytes[$i + 2] = $b
    }
    $out.Write($bytes, 0, $bytes.Length)
}
[System.IO.File]::WriteAllBytes($Pixels, $out.ToArray())
