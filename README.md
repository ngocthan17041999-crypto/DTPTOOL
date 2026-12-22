# DTP Tool cho AutoCAD

Bộ công cụ được đóng gói thành **một file cài đặt duy nhất: `DTPTool-Setup.exe`**.
Người dùng cuối chỉ cần bấm đúp file đó, bấm **CÀI ĐẶT** là xong — không cần `NETLOAD`,
không cần biết AutoCAD hay .NET là gì.

`DTPTool-Setup.exe` tự mang theo .NET runtime (self-contained single-file), máy người
dùng không cần cài thêm gì.

## File cài đặt làm gì
- **CÀI ĐẶT**: chép plugin vào `%APPDATA%\Autodesk\ApplicationPlugins\DTPTool.bundle`
  (đúng chuẩn bundle của Autodesk, AutoCAD tự nạp mỗi lần khởi động — không cần `NETLOAD`
  nữa). Nếu AutoCAD đang đóng, hỏi có muốn tự mở AutoCAD luôn không. Nếu đang mở sẵn, báo
  đóng/mở lại AutoCAD một lần.
- **GỠ CÀI ĐẶT**: xoá bỏ bundle (yêu cầu đóng AutoCAD trước), có sao lưu `PC_ThuVien.dwg`
  (thư viện block) vào thư mục Documents trước khi xoá.

## Lệnh trong AutoCAD
- `DTPTOOL`: mở bảng công cụ
- `DTPGO`: gọi lại file cài đặt để gỡ (an toàn hơn tự xoá khi file đang được AutoCAD dùng)

## Build trên GitHub (khuyên dùng, build đủ cả 3 đời AutoCAD)
1. Tạo repository (nên để Private), đưa toàn bộ nội dung thư mục này lên nhánh `main`,
   gồm cả `.github`. Chép `PC_ThuVien.dwg` vào thư mục `lisp/` trước nếu có.
2. Tab **Actions** chạy 2 job nối tiếp: `plugin` (build + làm rối mã riêng cho từng đời
   AutoCAD) rồi `setup` (gộp cả 3 bản lại, đóng gói thành 1 file `DTPTool-Setup.exe`
   duy nhất, chạy được trên mọi đời AutoCAD mà không cần hỏi người dùng đang dùng bản nào).
3. Tải `DTPTool-Setup.exe` ở mục Artifacts (hoặc tạo tag, ví dụ `v1.0.0`, để có trên trang
   Releases).

## Build offline (không cần internet, trừ lần đầu tải Obfuscar)
Cần: máy đã cài sẵn **một** đời AutoCAD, **.NET SDK 8** (AutoCAD 2021-2024 cần thêm .NET
Framework 4.8 Developer Pack; AutoCAD 2027 cần SDK 10).

Bấm đúp `build.bat`. Script tự dò AutoCAD đã cài, build plugin, làm rối mã, rồi đóng gói
thành `out\setup\DTPTool-Setup.exe`. Bản build offline chỉ hỗ trợ đúng đời AutoCAD có trên
máy đó (không hỗ trợ đủ cả 3 đời như bản build trên GitHub).

Nếu máy cài AutoCAD ở ổ/thư mục khác thường lệ, chỉ rõ đường dẫn:
`build.bat "D:\Autodesk\AutoCAD 2024"`

## Giấu mã nguồn (làm rối mã - obfuscation)
Plugin AutoCAD bắt buộc phải là .NET assembly (DLL) được nạp vào tiến trình AutoCAD; đây là
giới hạn của AutoCAD, không có cách nào thay bằng file `.exe` chạy độc lập. File
`DTPTool-Setup.exe` mà bạn phân phát là một **chương trình cài đặt riêng** ôm theo các DLL
đó, không phải bản thân plugin đổi đuôi.

DLL và EXE đều chỉ là IL (bytecode trung gian), ai cũng dịch ngược ra gần như nguyên code
C# bằng ILSpy/dnSpy — đổi đuôi file không giấu được gì. Cách thật sự có tác dụng là **làm
rối mã (obfuscation)**: đổi tên lớp/hàm/biến thành ký hiệu vô nghĩa. `build.bat` và GitHub
Actions tự làm bước này bằng Obfuscar (mã nguồn mở, miễn phí, MIT license) trước khi nhúng
DLL vào file cài đặt.

- Lần build đầu tiên cần internet để tải Obfuscar một lần, các lần sau dùng lại được.
- Tên lệnh `DTPTOOL`, `DTPGO` và lớp khởi động plugin được giữ nguyên tên (xem
  `obfuscar.xml`) để AutoCAD vẫn nạp được bình thường.
- Làm rối mã chỉ gây khó, không phải bất khả xâm phạm. Cần mức bảo vệ chặt hơn (mã hoá
  chuỗi, chống debug) thì phải dùng bản trả phí như ConfuserEx Pro hoặc Eazfuscator.
