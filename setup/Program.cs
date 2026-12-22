using System;
using System.Windows.Forms;

namespace DTPTool.Setup;

internal static class Program
{
	[STAThread]
	private static void Main(string[] args)
	{
		Application.SetHighDpiMode(HighDpiMode.SystemAware);
		Application.EnableVisualStyles();
		Application.SetCompatibleTextRenderingDefault(false);

		// Che do noi bo: ban sao tam tu xoa thu muc cai dat cu sau khi ban goc (dang bi khoa file) da thoat.
		// Khong danh cho nguoi dung goi truc tiep.
		if (args.Length == 2 && args[0] == "-finishuninstall")
		{
			Installer.FinishUninstall(args[1]);
			return;
		}

		bool startOnUninstallTab = args.Length == 1 && args[0] == "-uninstall";
		Application.Run(new MainForm(startOnUninstallTab));
	}
}
