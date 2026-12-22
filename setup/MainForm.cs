using System;
using System.Drawing;
using System.Windows.Forms;

namespace DTPTool.Setup;

internal sealed class MainForm : Form
{
	private readonly TextBox log;
	private readonly Button btnInstall;
	private readonly Button btnUninstall;
	private readonly Label status;

	public MainForm(bool startOnUninstall)
	{
		Text = "DTP Tool - Cai dat";
		Width = 560;
		Height = 460;
		StartPosition = FormStartPosition.CenterScreen;
		FormBorderStyle = FormBorderStyle.FixedDialog;
		MaximizeBox = false;
		MinimizeBox = true;
		Font = new Font("Segoe UI", 9.5f);

		var title = new Label
		{
			Text = "DTP Tool cho AutoCAD",
			Font = new Font("Segoe UI", 14f, FontStyle.Bold),
			AutoSize = true,
			Location = new Point(20, 18)
		};

		var desc = new Label
		{
			Text = Installer.DescribeAvailablePackage() +
				"\r\n\r\nBam CAI DAT de nap bo cong cu vao AutoCAD (tu dong, chi can bam 1 lan)." +
				"\r\nBam GO CAI DAT de xoa bo cong cu da cai truoc do.",
			AutoSize = false,
			Location = new Point(20, 56),
			Size = new Size(510, 80)
		};

		btnInstall = new Button
		{
			Text = "CAI DAT",
			Location = new Point(20, 150),
			Size = new Size(240, 44),
			Font = new Font("Segoe UI", 11f, FontStyle.Bold),
			BackColor = Color.FromArgb(45, 150, 90),
			ForeColor = Color.White,
			FlatStyle = FlatStyle.Flat
		};
		btnInstall.Click += (s, e) => RunSafely(() => Installer.Install(AppendLog, OfferLaunchAutoCad));

		btnUninstall = new Button
		{
			Text = "GO CAI DAT",
			Location = new Point(280, 150),
			Size = new Size(240, 44),
			Font = new Font("Segoe UI", 11f, FontStyle.Bold),
			BackColor = Color.FromArgb(170, 60, 60),
			ForeColor = Color.White,
			FlatStyle = FlatStyle.Flat
		};
		btnUninstall.Click += (s, e) => RunSafely(() => Installer.Uninstall(AppendLog));

		status = new Label
		{
			Text = Installer.IsInstalled() ? "Trang thai: DA CAI DAT" : "Trang thai: CHUA CAI DAT",
			AutoSize = true,
			Location = new Point(20, 205),
			Font = new Font("Segoe UI", 9.5f, FontStyle.Italic)
		};

		log = new TextBox
		{
			Multiline = true,
			ReadOnly = true,
			ScrollBars = ScrollBars.Vertical,
			Location = new Point(20, 235),
			Size = new Size(500, 165),
			BackColor = Color.White
		};

		Controls.AddRange(new Control[] { title, desc, btnInstall, btnUninstall, status, log });

		if (startOnUninstall)
		{
			Shown += (s, e) => btnUninstall.PerformClick();
		}
	}

	private void AppendLog(string line)
	{
		if (InvokeRequired) { Invoke(new Action(() => AppendLog(line))); return; }
		log.AppendText(line + Environment.NewLine);
	}

	private void RefreshStatus()
	{
		status.Text = Installer.IsInstalled() ? "Trang thai: DA CAI DAT" : "Trang thai: CHUA CAI DAT";
	}

	private void RunSafely(Action action)
	{
		btnInstall.Enabled = false;
		btnUninstall.Enabled = false;
		try
		{
			action();
		}
		catch (Exception ex)
		{
			AppendLog("LOI: " + ex.Message);
			MessageBox.Show("Co loi xay ra:\r\n" + ex.Message, "DTP Tool", MessageBoxButtons.OK, MessageBoxIcon.Error);
		}
		finally
		{
			RefreshStatus();
			btnInstall.Enabled = true;
			btnUninstall.Enabled = true;
		}
	}

	private bool OfferLaunchAutoCad(string acadExe)
	{
		var r = MessageBox.Show(this,
			"Cai dat xong.\r\n\r\nMo AutoCAD ngay bay gio de su dung DTP Tool?",
			"DTP Tool", MessageBoxButtons.YesNo, MessageBoxIcon.Question);
		return r == DialogResult.Yes;
	}
}
