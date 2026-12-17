package com.client.core.controller;


import jakarta.validation.Valid;
import org.springframework.web.bind.annotation.GetMapping;
import org.springframework.web.bind.annotation.PostMapping;
import org.springframework.web.bind.annotation.RequestBody;
import org.springframework.web.bind.annotation.RequestMapping;
import org.springframework.web.bind.annotation.RestController;
import com.client.core.dto.ServiceAuthAdminServiceRequest;
import com.client.core.dto.ServiceAuthAdminServiceResponse;
import com.client.core.service.ServiceAuthAdminServiceService;
import com.client.core.service.ServiceAuthAdminServiceService.ModernizedOperationResult;
import io.swagger.v3.oas.annotations.Operation;
import io.swagger.v3.oas.annotations.tags.Tag;
import lombok.RequiredArgsConstructor;
import lombok.extern.slf4j.Slf4j;
import org.springframework.http.ResponseEntity;
import org.springframework.web.bind.annotation.*;

import java.util.Map;

/**
 * Modernized Spring Boot REST Controller: ServiceAuthAdminServiceController
 *
 * RESTful HTTP boundary for modernized COBOL module: service_auth-admin-service
 * Generation Strategy: Enterprise Modernization
 */
@Slf4j
@RestController
@RequestMapping("/api/v1/core/service_auth_admin_service")
@Tag(name = "ServiceAuthAdminServiceController", description = "REST API Controller for service_auth-admin-service")
public class ServiceAuthAdminServiceController {

    private final ServiceAuthAdminServiceService service;

    public ServiceAuthAdminServiceController(ServiceAuthAdminServiceService service) {
        this.service = service;
    }

    @GetMapping("/health")
    @Operation(summary = "Health check and module status", description = "Verifies ServiceAuthAdminServiceService status and legacy metadata")
    public ResponseEntity<Map<String, Object>> getHealth() {
        return ResponseEntity.ok(Map.of(
            "moduleId", service.getModuleId(),
            "sourcePath", service.getSourcePath(),
            "status", "ACTIVE",
            "framework", "Spring Boot 3.3.0"
        ));
    }

    @PostMapping("/serviceauthadminservice001")
    @Operation(summary = "Execute service_auth-admin-service Transaction Processing", description = "Endpoint invoking ServiceAuthAdminServiceService#executeServiceAuthAdminService001 (Rule BR-SERVICE_AUTH-ADMIN-SERVICE-001)")
    public ResponseEntity<ServiceAuthAdminServiceResponse> handleServiceAuthAdminService001(@Valid @RequestBody(required = false) ServiceAuthAdminServiceRequest request) {
        log.info("REST POST /api/v1/core/service_auth_admin_service/serviceauthadminservice001 invoked");
        ServiceAuthAdminServiceResponse result = service.executeServiceAuthAdminService001(request);
        return ResponseEntity.ok(result);
    }
}
