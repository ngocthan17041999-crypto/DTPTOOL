using System;
using System.Collections.Generic;
using System.Diagnostics;
using System.IO;
using System.Linq;
using System.Reflection;
using System.Text;
using System.Threading;
using System.Windows.Forms;

namespace DTPTool.Setup;

internal static class Installer
{
	private const string Title = "DTP Tool";
	private const string ProductCode = "{9C1F6A52-4B7E-4D0A-9E35-7A2C8D14F6B1}";

	// ten series AutoCAD noi bo -> (ten resource DLL nhung, SeriesMin, SeriesMax, ten hien thi)
	private static readonly (string Series, string Res, string Min, string Max, string Display)[] Map =
	{
		("R24", "R24.dll", "R24.0", "R24.3", "AutoCAD 2021 - 2024"),
		("R25", "R25.dll", "R25.0", "R25.1", "AutoCAD 2025 - 2026"),
		("R26", "R26.dll", "R26.0", "R26.0", "AutoCAD 2027"),
	};

	private static string Root => Path.Combine(
		Environment.GetFolderPath(Environment.SpecialFolder.ApplicationData),
		"Autodesk", "ApplicationPlugins", "DTPTool.bundle");

	public static bool IsInstalled() =>
		File.Exists(Path.Combine(Root, "PackageContents.xml"));

	// Danh sach ban AutoCAD co trong chinh file cai dat nay (doc tu resource nhung san)
	private static List<(string Series, string Res, string Min, string Max, string Display)> Bundled()
	{
		var names = new HashSet<string>(Assembly.GetExecutingAssembly().GetManifestResourceNames(), StringComparer.OrdinalIgnoreCase);
		return Map.Where(m => names.Contains(m.Res)).ToList();
	}

	public static string DescribeAvailablePackage()
	{
		var have = Bundled();
		if (have.Count == 0)
			return "CANH BAO: file cai dat nay khong mang theo du lieu plugin (build loi).";
		return "File cai dat nay ho tro: " + string.Join(", ", have.Select(h => h.Display)) + ".";
	}

	public static void Install(Action<string> log, Func<string, bool> offerLaunchAutoCad)
	{
		var have = Bundled();
		if (have.Count == 0)
		{
			log("LOI: khong tim thay du lieu plugin trong file cai dat nay.");
			return;
		}

		log("Dang tao thu muc cai dat...");
		Directory.CreateDirectory(Root);

		var asm = Assembly.GetExecutingAssembly();
		string[] lispNames = asm.GetManifestResourceNames()
			.Where(n => n.EndsWith(".lsp", StringComparison.OrdinalIgnoreCase) || n.EndsWith(".dwg", StringComparison.OrdinalIgnoreCase))
			.ToArray();

		foreach (var m in have)
		{
			string dir = Path.Combine(Root, "Contents", m.Series);
			Directory.CreateDirectory(dir);
			ExtractResource(asm, m.Res, Path.Combine(dir, "DTPTool.dll"));
			foreach (string ln in lispNames)
				ExtractResource(asm, ln, Path.Combine(dir, ln));
			log("Da nap ban cho " + m.Display);
		}

		WriteManifest(have.Select(h => h.Series).ToList());
		log("Da ghi PackageContents.xml.");

		CopySelfIntoBundle(log);

		log("CAI DAT XONG.");

		bool running = Process.GetProcessesByName("acad").Length > 0
			|| Process.GetProcessesByName("accoreconsole").Length > 0;
		if (running)
		{
			log("AutoCAD dang mo san. Hay DONG va MO LAI AutoCAD de lenh DTPTOOL co the dung duoc.");
			return;
		}

		string acadExe = FindAcadExe();
		if (acadExe == null)
		{
			log("Mo AutoCAD va go lenh DTPTOOL de bat dau su dung.");
			return;
		}
		if (offerLaunchAutoCad(acadExe))
		{
			try
			{
				Process.Start(new ProcessStartInfo(acadExe) { UseShellExecute = true });
				log("Da mo AutoCAD. Go lenh DTPTOOL khi AutoCAD khoi dong xong.");
			}
			catch (Exception ex)
			{
				log("Khong tu mo duoc AutoCAD (" + ex.Message + "). Hay mo thu cong.");
			}
		}
		else
		{
			log("Mo AutoCAD va go lenh DTPTOOL khi ban san sang.");
		}
	}

	public static void Uninstall(Action<string> log)
	{
		if (!IsInstalled())
		{
			log("DTP Tool chua duoc cai dat.");
			return;
		}

		var confirm = MessageBox.Show(
			"Ban co chac muon GO CAI DAT DTP Tool?",
			Title, MessageBoxButtons.YesNo, MessageBoxIcon.Question);
		if (confirm != DialogResult.Yes)
		{
			log("Da huy go cai dat.");
			return;
		}

		bool running = Process.GetProcessesByName("acad").Length > 0;
		if (running)
		{
			MessageBox.Show("Hay DONG AutoCAD roi chay lai DTPTool-Setup.exe de go cai dat.", Title,
				MessageBoxButtons.OK, MessageBoxIcon.Warning);
			log("Da huy: AutoCAD dang chay.");
			return;
		}

		BackupLibraryFiles(log);

		string selfPath = Environment.ProcessPath;
		bool selfInsideRoot = !string.IsNullOrEmpty(selfPath)
			&& selfPath.StartsWith(Root, StringComparison.OrdinalIgnoreCase);

		if (!selfInsideRoot)
		{
			DeleteRoot(log);
			return;
		}

		// Dang chay chinh ban sao da cai: khong tu xoa duoc file cua minh trong luc dang chay.
		// Chep ra thu muc tam, nho ban sao do xoa not sau khi tien trinh nay thoat.
		log("Dang hoan tat go cai dat (khoi dong lai qua thu muc tam)...");
		try
		{
			string temp = Path.Combine(Path.GetTempPath(), "DTPTool-Setup-" + Guid.NewGuid().ToString("N") + ".exe");
			File.Copy(selfPath, temp, true);
			Process.Start(new ProcessStartInfo(temp, "-finishuninstall \"" + Root + "\"") { UseShellExecute = true });
		}
		catch (Exception ex)
		{
			log("LOI: " + ex.Message);
			return;
		}
		Environment.Exit(0);
	}

	// Duoc goi boi ban sao tam (xem Uninstall o tren), sau khi tien trinh goc da thoat va nha khoa file.
	public static void FinishUninstall(string root)
	{
		Thread.Sleep(800);
		try
		{
			if (Directory.Exists(root)) Directory.Delete(root, true);
			MessageBox.Show("DA GO CAI DAT DTP Tool xong.", Title, MessageBoxButtons.OK, MessageBoxIcon.Information);
		}
		catch (Exception ex)
		{
			MessageBox.Show("Go cai dat chua xong:\r\n" + ex.Message +
				"\r\n\r\nHay dong moi cua so AutoCAD (neu con mo) roi chay lai file cai dat.",
				Title, MessageBoxButtons.OK, MessageBoxIcon.Warning);
		}
	}

	private static void BackupLibraryFiles(Action<string> log)
	{
		try
		{
			string docs = Environment.GetFolderPath(Environment.SpecialFolder.MyDocuments);
			var dwgs = Directory.Exists(Root) ? Directory.GetFiles(Root, "*.dwg", SearchOption.AllDirectories) : Array.Empty<string>();
			foreach (string dwg in dwgs)
				File.Copy(dwg, Path.Combine(docs, "DTPTool_backup_" + Path.GetFileName(dwg)), true);
			if (dwgs.Length > 0) log("Da sao luu " + dwgs.Length + " file thu vien block vao thu muc Documents.");
		}
		catch (Exception ex)
		{
			log("Khong sao luu duoc thu vien block: " + ex.Message);
		}
	}

	private static void DeleteRoot(Action<string> log)
	{
		try
		{
			Directory.Delete(Root, true);
			log("DA GO CAI DAT XONG.");
		}
		catch (Exception ex)
		{
			log("LOI khi xoa: " + ex.Message + "\r\nHay dong AutoCAD neu con mo roi thu lai.");
		}
	}

	private static void CopySelfIntoBundle(Action<string> log)
	{
		try
		{
			string selfPath = Environment.ProcessPath;
			if (string.IsNullOrEmpty(selfPath)) return;
			string target = Path.Combine(Root, "DTPTool-Setup.exe");
			if (string.Equals(Path.GetFullPath(selfPath), Path.GetFullPath(target), StringComparison.OrdinalIgnoreCase))
				return; // dang chay chinh ban da cai, khoi chep lai
			File.Copy(selfPath, target, true);
			log("Da luu lai file cai dat (" + target + ") de dung khi can go cai dat sau nay.");
		}
		catch (Exception ex)
		{
			log("Khong luu duoc ban sao file cai dat (khong anh huong den viec su dung DTP Tool): " + ex.Message);
		}
	}

	private static void ExtractResource(Assembly asm, string name, string targetPath)
	{
		using Stream src = asm.GetManifestResourceStream(name);
		using FileStream dst = File.Create(targetPath);
		src.CopyTo(dst);
	}

	private static void WriteManifest(List<string> seriesInstalled)
	{
		var x = new StringBuilder();
		x.AppendLine("<?xml version=\"1.0\" encoding=\"utf-8\"?>");
		x.AppendLine("<ApplicationPackage SchemaVersion=\"1.0\" AppVersion=\"1.0.0\" Name=\"DTPTool\" ProductCode=\"" + ProductCode + "\">");
		foreach (var m in Map.Where(m => seriesInstalled.Contains(m.Series)))
		{
			x.AppendLine("  <Components>");
			x.AppendLine($"    <RuntimeRequirements OS=\"Win64\" Platform=\"AutoCAD*\" SeriesMin=\"{m.Min}\" SeriesMax=\"{m.Max}\" />");
			x.AppendLine($"    <ComponentEntry AppName=\"DTPTool\" ModuleName=\"./Contents/{m.Series}/DTPTool.dll\" LoadOnAutoCADStartup=\"True\" />");
			x.AppendLine("  </Components>");
		}
		x.AppendLine("</ApplicationPackage>");
		File.WriteAllText(Path.Combine(Root, "PackageContents.xml"), x.ToString(), new UTF8Encoding(false));
	}

	private static string FindAcadExe()
	{
		try
		{
			string pf = Environment.GetFolderPath(Environment.SpecialFolder.ProgramFiles);
			string autodesk = Path.Combine(pf, "Autodesk");
			if (!Directory.Exists(autodesk)) return null;
			return Directory.GetDirectories(autodesk, "AutoCAD*")
				.OrderByDescending(d => d)
				.Select(d => Path.Combine(d, "acad.exe"))
				.FirstOrDefault(File.Exists);
		}
		catch
		{
			return null;
		}
	}
}
