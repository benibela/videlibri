package de.benibela.videlibri.activities

import android.annotation.SuppressLint
import android.app.Activity
import android.content.Context
import android.content.Intent
import android.content.pm.PackageManager
import android.content.res.Configuration
import android.net.Uri
import android.os.Build
import android.os.Bundle
import android.os.Parcelable
import android.view.*
import android.widget.ImageView
import android.widget.Toast
import androidx.annotation.LayoutRes
import androidx.appcompat.app.ActionBarDrawerToggle
import androidx.appcompat.app.AppCompatActivity
import androidx.core.view.GravityCompat
import androidx.core.view.ViewCompat
import androidx.core.view.WindowInsetsCompat
import androidx.drawerlayout.widget.DrawerLayout
import androidx.viewbinding.ViewBinding
import com.google.android.material.navigation.NavigationView
import de.benibela.videlibri.*
import de.benibela.videlibri.jni.Bridge
import de.benibela.videlibri.notifications.PERMISSION_REQUEST_CODE_NOTIFICATIONS
import de.benibela.videlibri.utils.*
import kotlin.reflect.KMutableProperty0

@SuppressLint("Registered")
open class VideLibriBaseActivity: AppCompatActivity(){


    private var mDrawerLayout: DrawerLayout? = null
    private var mDrawerToggle: ActionBarDrawerToggle? = null

    private var loadingItem: MenuItem? = null

    private var savedInstanceState: Bundle? = null

    override fun onCreate(savedInstanceState: Bundle?) {
        super.onCreate(savedInstanceState)
        this.savedInstanceState = savedInstanceState
        VideLibriApp.initializeAll(this)
        if (Build.VERSION.SDK_INT < Build.VERSION_CODES.N)
            VideLibriApp.overrideResourcesLocale(this)
    }

    override fun attachBaseContext(base: Context?) {
        val newBase = base?.let { VideLibriApp.overrideResourcesLocale(it) }
        super.attachBaseContext(newBase)
    }

    override fun onRestoreInstanceState(savedInstanceState: Bundle) {
        super.onRestoreInstanceState(savedInstanceState)
        this.savedInstanceState = null
    }

    override fun onResume() {
        super.onResume()

        refreshLoadingIcon()
        checkMainIcon()
    }

    override fun onPostResume() {
        super.onPostResume()
        VideLibriApp.currentActivity = this
        handlePendingActivityResults()
        for (b in VideLibriApp.pendingDialogs)
            showPreparedDialog(this, b)
        VideLibriApp.pendingDialogs.clear()
    }

    override fun onPause() {
        if (VideLibriApp.currentActivity === this) VideLibriApp.currentActivity = null
        super.onPause()
    }

    override fun onSaveInstanceState(outState: Bundle) {
        super.onSaveInstanceState(outState)
        registeredStates.forEach { outState.putParcelable(it.key, it.value()) }
        if (VideLibriApp.currentActivity === this) VideLibriApp.currentActivity = null
    }

    override fun onDestroy() {
        if (VideLibriApp.currentActivity === this) VideLibriApp.currentActivity = null
        super.onDestroy()
    }


    override fun setContentView(@LayoutRes layoutResID: Int) {
        super.setContentView(layoutResID)
        afterSetContentView()
    }

    override fun setContentView(view: View) {
        super.setContentView(view)
        afterSetContentView()
    }

    private fun afterSetContentView(){
        initActionBar()
        handleEdgeToEdge()
    }

    private fun handleEdgeToEdge() {
        if (Build.VERSION.SDK_INT < 35) return          // older Android: not edge-to-edge, nothing to do
        val content = findViewById<ViewGroup>(android.R.id.content) ?: return
        val toolbar = findViewById<View>(R.id.actionbar)
        val toolbarHeight = toolbar?.layoutParams?.height ?: 0
        val toolbarPaddingTop = toolbar?.paddingTop ?: 0

        ViewCompat.setOnApplyWindowInsetsListener(content) { v, insets ->
            val bars = insets.getInsets(
                WindowInsetsCompat.Type.systemBars() or WindowInsetsCompat.Type.displayCutout())
            // adjustResize no longer works by itself under edge-to-edge, so include the keyboard
            val bottom = maxOf(bars.bottom, insets.getInsets(WindowInsetsCompat.Type.ime()).bottom)

            if (toolbar != null) {
                v.setPadding(bars.left, 0, bars.right, bottom)
                toolbar.setPadding(toolbar.paddingLeft, toolbarPaddingTop + bars.top,
                    toolbar.paddingRight, toolbar.paddingBottom)
                toolbar.layoutParams = toolbar.layoutParams.apply { height = toolbarHeight + bars.top }
            } else {
                v.setPadding(bars.left, bars.top, bars.right, bottom)
            }
            WindowInsetsCompat.CONSUMED
        }
        ViewCompat.requestApplyInsets(content)
    }

    private fun initActionBar(){
        setSupportActionBar(findViewById(R.id.actionbar))
        mDrawerLayout = findViewById(R.id.drawer_layout)
        supportActionBar?.apply {
            setDisplayHomeAsUpEnabled(true)
            setHomeButtonEnabled(true)
        }
        findViewById<NavigationView>(R.id.navigation)?.let { navi ->
            navi.inflateHeaderView(R.layout.naviheader)
            navi.setNavigationItemSelectedListener { item ->
                mDrawerLayout?.closeDrawer(GravityCompat.START)
                onOptionsItemIdSelected(item.itemId)
            }
        }
    }

    fun setVideLibriView(@LayoutRes layoutResID: Int) {
        setContentView(R.layout.videlibribaselayout)
        layoutInflater.inflate(layoutResID, findViewById(R.id.content_holder), true)
    }

    fun <T: ViewBinding> setVideLibriView(viewBindingInflate:  (LayoutInflater, ViewGroup, Boolean) -> T): T = run {
        setContentView(R.layout.videlibribaselayout)
        viewBindingInflate(layoutInflater, findViewById(R.id.content_holder), true)
    }



    private val registeredStates = mutableMapOf<String, () -> Parcelable>()
    fun <T: Parcelable> registerState(name: String, property: KMutableProperty0<T>){
        if (!registeredStates.containsKey(name))
            registeredStates[name] = property::get
        if (savedInstanceState?.containsKey(name) == true) {
            val value = savedInstanceState?.getParcelable<T>(name)
            if (value != null) {
                property.set(value)
                return
            }
        }
    }
    inline fun <reified T: Parcelable> registerState(property: KMutableProperty0<T>){
        //combine property name and class name, so the name is unique
        //(although the class name is not necessarily necessary, since subclasses cannot add a property of the same name)
        //this works without the kotlin reflect library, although it looks like reflection (kotlin class name was reflection)
        val name = "${property.name}:${T::class.java.name}"
        //Log.i("STATE", name)
        registerState(name, property)
    }

    protected fun createDrawerToggle() {
        val layout = mDrawerLayout ?: return
        if (mDrawerToggle == null)
            mDrawerToggle = ActionBarDrawerToggle(
                    this,
                    layout,
                    R.string.drawer_open,
                    R.string.drawer_close
            ).also { toggle ->
                layout.addDrawerListener(toggle)
            }
    }

    override fun onPostCreate(savedInstanceState: Bundle?) {
        super.onPostCreate(savedInstanceState)
        mDrawerToggle?.syncState()
    }

    override fun onConfigurationChanged(newConfig: Configuration) {
        super.onConfigurationChanged(newConfig)
        mDrawerToggle?.onConfigurationChanged(newConfig)
    }

    override fun onOptionsItemSelected(item: MenuItem): Boolean =
        (mDrawerToggle?.onOptionsItemSelected(item) ?: false) ||
                onOptionsItemIdSelected(item.itemId) ||
                super.onOptionsItemSelected(item)


    override fun onCreateOptionsMenu(menu: Menu): Boolean {
        val inflater = menuInflater
        inflater.inflate(R.menu.basemenu, menu)
        onCreateOptionsMenuPrimary(menu, inflater)
        inflater.inflate(R.menu.loadingmenu, menu)
        onCreateOptionsMenuOverflow(menu, inflater)
        loadingItem = menu.findItem(R.id.loading)?.apply {
            setActionView(R.layout.actionbar_loading)
            actionView?.setOnClickListener { showLoadingInfo() }
            isVisible = this@VideLibriBaseActivity.isLoading
        }
        return super.onCreateOptionsMenu(menu)
    }
    protected open fun onCreateOptionsMenuPrimary(menu: Menu, inflater: MenuInflater) = Unit
    protected open fun onCreateOptionsMenuOverflow(menu: Menu, inflater: MenuInflater) = Unit
    protected open fun setOptionMenuVisibility(menu: Menu?) = Unit

    override fun onPrepareOptionsMenu(menu: Menu?): Boolean {
        val x = super.onPrepareOptionsMenu(menu)
        menu ?: return false
        loadingItem = menu.findItem(R.id.loading)
        refreshLoadingIcon()
        setOptionMenuVisibility(menu)

        return x
    }


    internal var currentMainIcon: Int = 0
    fun checkMainIcon() {
        if (VideLibriApp.mainIcon != currentMainIcon) {
            /*ActionBar ab = getSupportActionBar();
            if (ab != null) {
                currentMainIcon = VideLibriApp.getMainIcon();
                ab.setHomeAsUpIndicator(currentMainIcon);
            }*/
            currentMainIcon = VideLibriApp.mainIcon

            val iconView = findViewById<NavigationView>(R.id.navigation)?.getHeaderView(0)?.findViewById<ImageView>(R.id.icon)
            iconView?.setImageResource(currentMainIcon)
        }
    }


    open val isLoading
            get() = accounts.hasRunningUpdates || CoverLoader.isActive() || LibraryUpdateLoader.isActive
    open fun listLoadingTasksStrings(tasks: MutableList<Int>){}

    internal fun refreshLoadingIcon(){
        loadingItem?.isVisible = isLoading
    }

    private fun showLoadingInfo() {
        val tasks =  mutableListOf<Int>()
        if (accounts.hasRunningUpdates) tasks += R.string.loading_account_update
        if (CoverLoader.isActive()) tasks += R.string.loading_cover
        if (LibraryUpdateLoader.isActive) tasks += R.string.loading_search_install_library
        listLoadingTasksStrings(tasks)

        showMessage(tasks.joinToString("\n") { getString(it) })
    }

    open fun onOptionsItemIdSelected(id: Int): Boolean {
        when (id) {
            android.R.id.home -> onBackPressed()
            R.id.search -> VideLibriApp.newSearchActivity()
            R.id.accounts -> startActivity<LendingList>()
            R.id.options -> startActivity<Options>()
            R.id.refresh -> VideLibriApp.updateAccount(null, false, false)
            R.id.renew -> showMessageYesNo(R.string.base_renewallconfirm) {
                VideLibriApp.updateAccount(null, false, true)
                withActivity<RenewList> { onBackPressed() }
            }
            R.id.renewlist -> startActivity<RenewList>()
            R.id.import_ -> startActivity<Import>()
            R.id.export -> startActivity<Export>()
            R.id.libinfo -> startActivityForResultOk<LibraryList>("reason" to getString(R.string.base_chooselibhomepage), "search" to true) { showLibraryPageInBrowser(true) }
            R.id.libcatalogue -> startActivityForResultOk<LibraryList>("reason" to getString(R.string.base_chooselibcat), "search" to true)  { showLibraryPageInBrowser(false) }
            R.id.newlib -> startActivityForResultOk<NewLibrary> { withActivity<LibraryList> { refreshLibraryList() } }
            R.id.feedback -> startActivity<Feedback>()
            R.id.debuglog -> startActivity<DebugLogViewer>()
            R.id.about -> startActivity<About>()
            else -> return false
        }
        return true
    }

    override fun onActivityResult(requestCode: Int, resultCode: Int, data: Intent?) {
        handleActivityResult(requestCode, resultCode, data)
        super.onActivityResult(requestCode, resultCode, data)
    }


    override fun onRequestPermissionsResult(requestCode: Int, permissions: Array<out String>, grantResults: IntArray) {
        super.onRequestPermissionsResult(requestCode, permissions, grantResults)
        if (requestCode == PERMISSION_REQUEST_CODE_NOTIFICATIONS) {
            if (grantResults.isNotEmpty()) {
                if (grantResults[0] == PackageManager.PERMISSION_DENIED)
                    showToast(getString(R.string.notifications_duedate_permission_missing), length = Toast.LENGTH_LONG)
            }
        }
    }

    private fun showLibraryPageInBrowser(homepage: Boolean) {
        Bridge.VLGetLibraryDetails(LibraryList.lastSelectedLibId ?: return, true)?.apply {
            var uri = if (homepage) fhomepageUrl else fcatalogueUrl
            if (uri == "") uri = fcatalogueUrl
            if (uri == "") uri = fcatalogueUrlFromTemplate
            if (uri == "") uri = fhomepageUrl
            showUriInBrowser(uri)
        }
    }

    private fun showUriInBrowser(uri: String) {
        try {
            startActivity(Intent(Intent.ACTION_VIEW, Uri.parse(uri)))
        } catch (e: android.content.ActivityNotFoundException) {
            showMessage(getString(R.string.err_uri_open_failed, uri))
        }
    }

    protected fun finishWithResult(){
        setResult(Activity.RESULT_OK, Intent())
        finish()
    }

}